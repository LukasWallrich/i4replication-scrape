#' Build recode_outcomes/spine.csv: one row per report, in scrape order, with
#' the bibliographic columns and whatever prior outcome labels exist.
#'
#' The spine is what fixes row numbers. Rows 1..191 are the reports coded in the
#' August 2026 recode; their bibliographic columns are taken verbatim from
#' recode_outcomes/prior_labels_coarse.csv (whose `ref_r` is the citation
#' extracted from the report PDF, not the OSF one) and are asserted to be
#' unchanged. Later rows come from i4replication_pairs_base.csv and carry no
#' prior labels.
#'
#' Consumed by locate_quotes.R, apply_recode.R and check_recode.R. Offline.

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

base     <- read_csv(file.path(root, "i4replication_pairs_base.csv"), show_col_types = FALSE)
diag     <- read_csv(file.path(root, "i4replication_pairs_diagnostics.csv"), show_col_types = FALSE)
coarse   <- read_csv(file.path(rec, "prior_labels_coarse.csv"),   show_col_types = FALSE)
granular <- read_csv(file.path(rec, "prior_labels_granular.csv"), show_col_types = FALSE)

N     <- nrow(base)
N_old <- nrow(coarse)
# The coded block is fixed at 191 rows. Raise this when a further batch has been
# coded, adjudicated and folded into the prior-label files.
stopifnot(N_old == 191L, nrow(diag) == N, N >= N_old)

# The prior-label rows must still line up with the scrape they were coded from.
old <- seq_len(N_old)
stopifnot(identical(coarse$url_r, base$url_r[old]),
          identical(coarse$doi_o, base$doi_o[old]))

# The granular file carries a few duplicated (url_r, doi_o) pairs; the coarse
# file is the spine, granular labels join on that key.
gran_key <- granular |>
  mutate(key = paste(url_r, doi_o)) |>
  select(key, gran_comp = outcome_computation, gran_rob = outcome_robustness,
         gran_comp_quote = outcome_computation_quote,
         gran_rob_quote   = outcome_robustness_quote) |>
  distinct(key, .keep_all = TRUE)
gran <- left_join(tibble(key = paste(coarse$url_r, coarse$doi_o)), gran_key, by = "key")
stopifnot(nrow(gran) == N_old, !any(is.na(gran$gran_comp)))

pad <- function(x, type) c(x, rep(if (type == "chr") NA_character_ else NA_real_, N - N_old))

spine <- tibble(
  row     = seq_len(N),
  is_new  = c(rep(FALSE, N_old), rep(TRUE, N - N_old)),
  title   = diag$scraped_title,
  ref_o   = base$ref_o,
  doi_o   = base$doi_o,
  url_o   = base$url_o,
  study_o = base$study_o,
  # ref_r on the coded rows is the PDF-extracted citation, which the base table
  # does not carry. Later rows take the citation extracted from their own report
  # title page where there is one, and the OSF project citation otherwise.
  ref_r   = c(coarse$ref_r, base$ref_r[setdiff(seq_len(N), old)]),
  doi_r   = base$doi_r,
  url_r   = base$url_r,
  prior_coarse_comp       = pad(coarse$outcome,          "chr"),
  prior_coarse_rob        = pad(coarse$robustness,       "chr"),
  prior_coarse_comp_quote = pad(coarse$outcome_quote,    "chr"),
  prior_coarse_rob_quote  = pad(coarse$robustness_quote, "chr"),
  prior_gran_comp         = pad(gran$gran_comp,       "chr"),
  prior_gran_rob          = pad(gran$gran_rob,        "chr"),
  prior_gran_comp_quote   = pad(gran$gran_comp_quote, "chr"),
  prior_gran_rob_quote    = pad(gran$gran_rob_quote,  "chr"),
  sheet_outcome     = diag$outcome,
  sheet_match_score = diag$match_score
)

refs_path <- file.path(rec, "new_row_refs.csv")
if (file.exists(refs_path)) {
  refs <- read_csv(refs_path, show_col_types = FALSE) |> filter(!is.na(ref_r))
  stopifnot(all(refs$row > N_old), all(refs$row <= N), !anyDuplicated(refs$row))
  spine$ref_r[refs$row] <- refs$ref_r
  cat("report citations from the title page:", nrow(refs), "\n")
}

# ref_o came from the same cached Crossref lookups, so the coded rows must not
# have moved.
stopifnot(identical(spine$ref_o[old], coarse$ref_o))

# A rerun must not move a coded row. This catches a refreshed Brodeur snapshot,
# a re-resolved DOI, or a reordered scrape before any of it reaches them. Rows
# past the coded block are still being built and are expected to change.
spine_path <- file.path(rec, "spine.csv")
if (file.exists(spine_path)) {
  prev <- read_csv(spine_path, show_col_types = FALSE)
  stopifnot(nrow(prev) >= N_old)
  moved <- map_lgl(intersect(names(prev), names(spine)), function(v)
    !identical(as.character(prev[[v]][old]), as.character(spine[[v]][old])))
  if (any(moved)) {
    stop("spine.csv already covers the coded rows with different values in: ",
         paste(intersect(names(prev), names(spine))[moved], collapse = ", "))
  }
  cat("coded spine rows unchanged:", N_old, "\n")
}

write_excel_csv(spine, spine_path, na = "")
cat(sprintf("wrote %s: %d rows (%d coded, %d new)\n",
            file.path(rec, "spine.csv"), N, N_old, N - N_old))
cat("new rows with an original DOI:", sum(!is.na(spine$doi_o[spine$is_new])),
    "/", sum(spine$is_new), "\n")
