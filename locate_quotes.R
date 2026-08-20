#' Build recode_outcomes/prep.csv: the coding input for the outcome recode.
#'
#' Takes the row spine (recode_outcomes/spine.csv), picks the quote of record
#' for each row, and locates each quote in the cached report PDFs so every
#' quote can carry a document and page.
#'
#' Quote of record:
#'   coded rows  - the granular prior-label quote, falling back to the coarse one
#'   new rows    - recode_outcomes/new_row_quotes.csv, written by the quote
#'                 extraction pass over rows the recode had not seen
#'   either      - recode_outcomes/quote_overrides.csv wins where it has a row
#'
#' Offline: reads cache/pdfs, cache/pdf_pages.rds (topped up here) and
#' cache/osf_node_meta.rds. No network calls.

suppressPackageStartupMessages({
  library(readr); library(dplyr); library(stringr); library(tibble); library(purrr)
  library(rlang)
})

script_dir <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  fa <- sub("^--file=", "", grep("^--file=", args, value = TRUE))
  if (length(fa) == 1 && nzchar(fa)) return(dirname(normalizePath(fa)))
  getwd()
}
root <- script_dir()
rec  <- file.path(root, "recode_outcomes")

spine <- read_csv(file.path(rec, "spine.csv"), show_col_types = FALSE)
N <- nrow(spine)
stopifnot(nrow(spine) > 0, all(spine$row == seq_len(N)))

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

# The documents that belong to a given row, under the three naming schemes the
# pipeline downloads under: the digest of the report URL (classify_remaining.R),
# the OSF file guid or id chosen by repick_reports.R, and the EconStor fallback
# for projects that hold only the authors' response.
pdf_dir <- file.path(root, "cache", "pdfs")
repick <- if (file.exists(file.path(rec, "repick_report_choice.csv")))
  read_csv(file.path(rec, "repick_report_choice.csv"), show_col_types = FALSE) else NULL
pick_guid <- rep(NA_character_, N)
if (!is.null(repick) && "new_guid" %in% names(repick)) pick_guid[repick$row] <- repick$new_guid

# Several projects hold only the authors' response and link the report itself in
# the project description, usually as an EconStor I4R Discussion Paper. Those
# were downloaded under the digest of that external URL.
node_desc <- map_chr(node_meta, function(m) {
  d <- tryCatch(m$data$attributes$description, error = function(e) NULL)
  if (is.null(d) || !is.character(d)) "" else d
})
digest12 <- function(u) substr(rlang::hash(u), 1, 12)

# The document each already-coded quote was read from. Some of those PDFs were
# downloaded under a name derived from a redirect target rather than from the
# report URL, so the naming schemes below cannot re-derive them.
doc_record <- if (file.exists(file.path(rec, "quote_docs.csv")))
  read_csv(file.path(rec, "quote_docs.csv"), show_col_types = FALSE) else NULL
recorded <- rep(list(character(0)), N)
if (!is.null(doc_record)) {
  for (k in seq_len(nrow(doc_record))) {
    recorded[[doc_record$row[k]]] <-
      file.path(pdf_dir, na.omit(c(doc_record$comp_doc[k], doc_record$rob_doc[k])))
  }
}

row_docs <- function(i) {
  u <- spine$url_r[i]
  guid <- str_match(u, "osf\\.io/([a-z0-9]{5})")[, 2]
  desc <- if (!is.na(guid) && guid %in% names(node_desc)) node_desc[[guid]] else ""
  ext <- str_extract_all(desc, "https?://[^\\s\"'<>]+")[[1]]
  cand <- c(recorded[[i]],
            file.path(pdf_dir, paste0(digest12(u), ".pdf")),
            if (!is.na(pick_guid[i])) file.path(pdf_dir, paste0(pick_guid[i], ".pdf")),
            file.path(pdf_dir, sprintf("econstor_%d.pdf", spine$row[i])),
            file.path(pdf_dir, paste0(digest12(ext), ".pdf")))
  intersect(cand, names(doc_norm))
}

# Quotes accepted by the lenient retry pass are not always verbatim (stitched
# fragments, dropped Greek letters), so matching steps down from the whole
# normalised quote to shorter opening fragments and records which step hit. A
# short prefix is generic enough to appear in an unrelated report, so the row's
# own documents are searched first and the whole corpus only as a fallback.
search_docs <- function(nq, docs) {
  for (len in c(nchar(nq), 120L, 60L, 40L)) {
    if (nchar(nq) < len) next
    needle <- substr(nq, 1, len)
    lbl <- if (len == nchar(nq)) "full" else paste0("prefix", len)
    hits <- docs[str_detect(doc_norm[docs], fixed(needle))]
    if (length(hits)) {
      h <- hits[which.min(nchar(doc_norm[hits]))]   # shortest match: avoids compendium PDFs
      pg <- which(str_detect(page_norm[[h]], fixed(needle)))
      if (length(pg) == 0) {
        pgp <- which(str_detect(pair_norm[[h]], fixed(needle)))   # quote spans a page break
        pg <- if (length(pgp)) pgp[1] else NA_integer_
      } else pg <- pg[1]
      return(list(doc = h, page = as.integer(pg),
                  npages = length(page_norm[[h]]), match = lbl))
    }
    dh <- which(nchar(desc_norm) > 0 & str_detect(desc_norm, fixed(needle)))
    if (length(dh)) return(list(doc = paste0("osf_description::", names(desc_norm)[dh[1]]),
                                page = NA_integer_, npages = NA_integer_, match = lbl))
  }
  NULL
}

locate_quote <- function(q, i) {
  nq <- norm(q)
  if (nchar(nq) < 30)
    return(list(doc = NA_character_, page = NA_integer_, npages = NA_integer_,
                match = NA_character_))
  own <- row_docs(i)
  hit <- if (length(own)) search_docs(nq, own) else NULL
  if (is.null(hit)) hit <- search_docs(nq, names(doc_norm))
  hit %||% list(doc = NA_character_, page = NA_integer_, npages = NA_integer_,
                match = NA_character_)
}

# ---- quote of record -----------------------------------------------------

# The granular run holds the retry-filled quote set; it is the quote set of
# record on the coded rows, with the coarse quote used where it is empty.
comp_quote <- coalesce(spine$prior_gran_comp_quote, spine$prior_coarse_comp_quote)
rob_quote  <- coalesce(spine$prior_gran_rob_quote,  spine$prior_coarse_rob_quote)

apply_quote_file <- function(path, label) {
  if (!file.exists(path)) return(invisible(NULL))
  q <- read_csv(path, show_col_types = FALSE)
  stopifnot(all(q$row >= 1), all(q$row <= N), !anyDuplicated(q$row))
  comp_quote[q$row] <<- q$comp_quote
  rob_quote[q$row]  <<- q$rob_quote
  cat(label, "applied:", nrow(q), "\n")
}

# Rows the recode had not seen: their quotes come from the extraction pass.
apply_quote_file(file.path(rec, "new_row_quotes.csv"), "new-row quotes")
# Rows whose quotes were re-extracted from a corrected report PDF, because the
# earlier file picker could land on an author response instead of the report.
# Keyed on row, not url_r: two rows share https://osf.io/twmh9/.
apply_quote_file(file.path(rec, "quote_overrides.csv"), "quote overrides")

message("locating quotes")
loc_c <- map2(comp_quote, seq_len(N), locate_quote)
loc_r <- map2(rob_quote,  seq_len(N), locate_quote)

prep <- tibble(
  row               = spine$row,
  url_r             = spine$url_r,
  title             = spine$title,
  ref_r             = spine$ref_r,
  prior_coarse_comp = spine$prior_coarse_comp,
  prior_coarse_rob  = spine$prior_coarse_rob,
  prior_gran_comp   = spine$prior_gran_comp,
  prior_gran_rob    = spine$prior_gran_rob,
  sheet_outcome     = spine$sheet_outcome,
  sheet_match_score = spine$sheet_match_score,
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
