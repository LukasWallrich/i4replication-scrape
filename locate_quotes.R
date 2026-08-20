#' Build recode_outcomes/prep.csv: the coding input for the outcome recode.
#'
#' Aligns the two prior label sets (recode_outcomes/prior_labels_granular.csv
#' and prior_labels_coarse.csv), picks the quote set of record, and locates each
#' quote in the cached report PDFs so every quote can carry a document and page.
#'
#' Offline: reads cache/pdfs, cache/pdf_pages.rds (built here on first run) and
#' cache/osf_node_meta.rds. No network calls.

suppressPackageStartupMessages({
  library(readr); library(dplyr); library(stringr); library(tibble); library(purrr)
})

script_dir <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  fa <- sub("^--file=", "", grep("^--file=", args, value = TRUE))
  if (length(fa) == 1 && nzchar(fa)) return(dirname(normalizePath(fa)))
  getwd()
}
root <- script_dir()
rec  <- file.path(root, "recode_outcomes")

coarse   <- read_csv(file.path(rec, "prior_labels_coarse.csv"),   show_col_types = FALSE)
granular <- read_csv(file.path(rec, "prior_labels_granular.csv"), show_col_types = FALSE)
diag     <- read_csv(file.path(root, "i4replication_pairs_diagnostics.csv"), show_col_types = FALSE)
stopifnot(nrow(coarse) == 191, nrow(diag) == 191)

# The granular file carries 193 rows: two (url_r, doi_o) pairs appear twice. The
# 191-row coarse file is the spine; granular labels join on the key.
gran_key <- granular |>
  mutate(key = paste(url_r, doi_o)) |>
  select(key, outcome_computation, outcome_robustness,
         gq_comp = outcome_computation_quote, gq_rob = outcome_robustness_quote) |>
  distinct(key, .keep_all = TRUE)
coarse   <- coarse |> mutate(key = paste(url_r, doi_o))
stopifnot(all(coarse$key %in% gran_key$key))
granular <- left_join(coarse["key"], gran_key, by = "key")

# ---- per-page PDF text ---------------------------------------------------

pages_cache <- file.path(root, "cache", "pdf_pages.rds")
pdf_pages <- if (file.exists(pages_cache)) readRDS(pages_cache) else list()
files <- list.files(file.path(root, "cache", "pdfs"), pattern = "\\.pdf$", full.names = TRUE)
todo <- setdiff(files, names(pdf_pages))
if (length(todo)) {
  message("extracting per-page text from ", length(todo), " new PDFs")
  add <- map(todo, ~ tryCatch(pdftools::pdf_text(.x), error = function(e) character(0)))
  names(add) <- todo
  pdf_pages <- c(pdf_pages, add)
  saveRDS(pdf_pages, pages_cache)
}
cat("pdfs with text:", sum(lengths(pdf_pages) > 0), "/", length(pdf_pages), "\n")

# ---- quote location ------------------------------------------------------

norm <- function(x) {
  x <- coalesce(x, "")
  x <- stringi::stri_trans_general(x, "NFKD; Latin-ASCII")  # expands fi / fl ligatures
  str_replace_all(str_to_lower(x), "[^a-z0-9]", "")
}
page_norm <- map(pdf_pages, norm)
pair_norm <- map(page_norm, function(p) {
  if (length(p) < 2) return(character(0))
  map_chr(seq_len(length(p) - 1), ~ paste0(p[.x], p[.x + 1]))
})
doc_norm <- map_chr(page_norm, ~ paste(.x, collapse = ""))

# Some quotes come from an OSF project description rather than a report PDF.
node_meta <- readRDS(file.path(root, "cache", "osf_node_meta.rds"))
desc_norm <- norm(map_chr(node_meta, function(m) {
  d <- tryCatch(m$data$attributes$description, error = function(e) NULL)
  if (is.null(d) || !is.character(d)) "" else d
}))
names(desc_norm) <- names(node_meta)

# Quotes accepted by the lenient retry pass are not always verbatim (stitched
# fragments, dropped Greek letters), so matching steps down from the whole
# normalised quote to shorter opening fragments and records which step hit.
locate_quote <- function(q) {
  nq <- norm(q)
  none <- list(doc = NA_character_, page = NA_integer_, npages = NA_integer_, match = NA_character_)
  if (nchar(nq) < 30) return(none)
  for (len in c(nchar(nq), 120L, 60L, 40L)) {
    if (nchar(nq) < len) next
    needle <- substr(nq, 1, len)
    lbl <- if (len == nchar(nq)) "full" else paste0("prefix", len)
    hits <- which(str_detect(doc_norm, fixed(needle)))
    if (length(hits)) {
      h <- hits[which.min(nchar(doc_norm[hits]))]   # shortest match: avoids compendium PDFs
      pg <- which(str_detect(page_norm[[h]], fixed(needle)))
      if (length(pg) == 0) {
        pgp <- which(str_detect(pair_norm[[h]], fixed(needle)))   # quote spans a page break
        pg <- if (length(pgp)) pgp[1] else NA_integer_
      } else pg <- pg[1]
      return(list(doc = names(doc_norm)[h], page = as.integer(pg),
                  npages = length(page_norm[[h]]), match = lbl))
    }
    dh <- which(nchar(desc_norm) > 0 & str_detect(desc_norm, fixed(needle)))
    if (length(dh)) return(list(doc = paste0("osf_description::", names(desc_norm)[dh[1]]),
                                page = NA_integer_, npages = NA_integer_, match = lbl))
  }
  none
}

# The granular run holds the retry-filled quote set (8 / 20 NA against 36 / 45);
# it is the quote set of record, with the coarse quote used where it is empty.
comp_quote <- coalesce(granular$gq_comp, coarse$outcome_quote)
rob_quote  <- coalesce(granular$gq_rob,  coarse$robustness_quote)

# Rows whose quotes were re-extracted from a corrected report PDF. The earlier
# file picker could land on an author response instead of the report; these
# rows carry quotes read from the report itself.
ovr_path <- file.path(rec, "quote_overrides.csv")
if (file.exists(ovr_path)) {
  ovr <- read_csv(ovr_path, show_col_types = FALSE)
  # Keyed on row, not url_r: two rows share https://osf.io/twmh9/.
  for (i in seq_len(nrow(ovr))) {
    j <- ovr$row[i]
    stopifnot(j >= 1, j <= nrow(coarse))
    comp_quote[j] <- ovr$comp_quote[i]
    rob_quote[j]  <- ovr$rob_quote[i]
  }
  cat("quote overrides applied:", nrow(ovr), "\n")
}

message("locating quotes")
loc_c <- map(comp_quote, locate_quote)
loc_r <- map(rob_quote,  locate_quote)

prep <- tibble(
  row               = seq_len(191),
  url_r             = coarse$url_r,
  title             = diag$scraped_title,
  ref_r             = coarse$ref_r,
  prior_coarse_comp = coarse$outcome,
  prior_coarse_rob  = coarse$robustness,
  prior_gran_comp   = granular$outcome_computation,
  prior_gran_rob    = granular$outcome_robustness,
  sheet_outcome     = diag$outcome,
  sheet_match_score = diag$match_score,
  comp_quote        = comp_quote,
  rob_quote         = rob_quote,
  comp_doc          = map_chr(loc_c, "doc"),
  comp_page         = map_int(loc_c, "page"),
  comp_npages       = map_int(loc_c, "npages"),
  comp_match        = map_chr(loc_c, "match"),
  rob_doc           = map_chr(loc_r, "doc"),
  rob_page          = map_int(loc_r, "page"),
  rob_npages        = map_int(loc_r, "npages"),
  rob_match         = map_chr(loc_r, "match")
)

cat("comp quotes:", sum(!is.na(prep$comp_quote)), " located:", sum(!is.na(prep$comp_doc)), "\n")
cat("rob  quotes:", sum(!is.na(prep$rob_quote)),  " located:", sum(!is.na(prep$rob_doc)),  "\n")
write_excel_csv(prep, file.path(rec, "prep.csv"), na = "")
cat("wrote", file.path(rec, "prep.csv"), "\n")
