#' Write i4replication_pairs.csv from the coder output in recode_outcomes/.
#'
#' Inputs:
#'   recode_outcomes/spine.csv         the row spine and bibliographic columns
#'   recode_outcomes/prep.csv          quotes, prior labels, quote locations
#'   recode_outcomes/results/*.json    the coding pass (one file per chunk)
#'   recode_outcomes/adjudication.csv  row-level overrides decided by hand
#' Outputs:
#'   i4replication_pairs.csv           the 13-column table
#'   cache/recode_audit.csv            per-row reasons, confidences, locations

suppressPackageStartupMessages({
  library(readr); library(dplyr); library(stringr); library(tibble)
  library(purrr); library(jsonlite)
})

script_dir <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  fa <- sub("^--file=", "", grep("^--file=", args, value = TRUE))
  if (length(fa) == 1 && nzchar(fa)) return(dirname(normalizePath(fa)))
  getwd()
}
root <- script_dir()
rec  <- file.path(root, "recode_outcomes")

COMP_VALS <- c("computationally reproducible", "computational issues",
               "technical failure", "not checked")
ROB_VALS  <- c("robust", "robustness challenges", "not checked")

# Computational values come from results/, robustness from results_rob/: the
# robustness dimension was coded in its own pass under tightened definitions.
comp <- list.files(file.path(rec, "results"), pattern = "\\.json$", full.names = TRUE) |>
  map_dfr(~ as_tibble(fromJSON(.x))) |>
  arrange(row) |>
  select(row, outcome_computational, computational_confidence, computational_reason)
rob <- list.files(file.path(rec, "results_rob"), pattern = "\\.json$", full.names = TRUE) |>
  map_dfr(~ as_tibble(fromJSON(.x))) |>
  arrange(row) |>
  select(row, outcome_robustness, robustness_confidence, robustness_reason)
base <- read_csv(file.path(rec, "spine.csv"), show_col_types = FALSE)
N <- nrow(base)
stopifnot(identical(comp$row, seq_len(N)), identical(rob$row, seq_len(N)))
coded <- left_join(comp, rob, by = "row")
stopifnot(all(coded$outcome_computational %in% COMP_VALS),
          all(coded$outcome_robustness    %in% ROB_VALS))

adj <- read_csv(file.path(rec, "adjudication.csv"), show_col_types = FALSE)
for (i in seq_len(nrow(adj))) {
  coded[[adj$field[i]]][coded$row == adj$row[i]] <- adj$value[i]
}
cat("adjudicated overrides applied:", nrow(adj), "\n")

# The bibliographic columns below are taken from `base` in spine order while the
# outcomes come from `prep`, so prep must be the same rows in the same order.
prep <- read_csv(file.path(rec, "prep.csv"), show_col_types = FALSE)
stopifnot(nrow(prep) == N, all(prep$row == seq_len(N)),
          identical(prep$url_r, base$url_r))

# Rows where the i4replication listing gave a link to the wrong report.
link_path <- file.path(rec, "report_link_overrides.csv")
if (file.exists(link_path)) {
  lnk <- read_csv(link_path, show_col_types = FALSE)
  for (i in seq_len(nrow(lnk))) {
    j <- lnk$row[i]
    base$url_r[j] <- lnk$url_r_new[i]
    base$ref_r[j] <- lnk$ref_r_new[i]
  }
  cat("report link overrides applied:", nrow(lnk), "\n")
}
d <- left_join(prep, coded, by = "row")

# ---- quote source strings ------------------------------------------------

source_str <- function(quote, doc, page, sheet_outcome) {
  if (is.na(quote) || !nzchar(quote)) {
    return(if (!is.na(sheet_outcome)) "Brodeur results sheet" else NA_character_)
  }
  if (is.na(doc))                            return("report, page not identified")
  if (str_detect(doc, "^osf_description::")) return("OSF project description")
  if (is.na(page))                           return("report PDF")
  sprintf("report PDF, p. %d", page)
}

d <- d |> mutate(
  comp_source = pmap_chr(list(comp_quote, comp_doc, comp_page, sheet_outcome), source_str),
  rob_source  = pmap_chr(list(rob_quote, rob_doc, rob_page, rep(NA_character_, n())), source_str)
)

out <- tibble(
  ref_o   = base$ref_o,
  doi_o   = base$doi_o,
  url_o   = base$url_o,
  study_o = base$study_o,
  ref_r   = base$ref_r,
  doi_r   = base$doi_r,
  outcome_computational          = factor(d$outcome_computational, levels = COMP_VALS),
  outcome_computational_quote    = d$comp_quote,
  out_quote_computational_source = d$comp_source,
  outcome_robustness             = factor(d$outcome_robustness, levels = ROB_VALS),
  outcome_robustness_quote       = d$rob_quote,
  out_quote_robust_source        = d$rob_source,
  url_r   = base$url_r
)
write_excel_csv(out, file.path(root, "i4replication_pairs.csv"))

audit <- d |> transmute(
  row, url_r, title,
  prior_gran_comp, prior_coarse_comp, prior_gran_rob, prior_coarse_rob,
  outcome_computational, computational_confidence, computational_reason,
  outcome_robustness, robustness_confidence, robustness_reason,
  comp_source, rob_source, comp_match, rob_match, comp_doc, rob_doc
)
write_excel_csv(audit, file.path(root, "cache", "recode_audit.csv"))

cat("\n--- outcome_computational ---\n"); print(count(out, outcome_computational, .drop = FALSE))
cat("\n--- outcome_robustness ---\n");    print(count(out, outcome_robustness,    .drop = FALSE))
cat("\nwrote", file.path(root, "i4replication_pairs.csv"), "\n")
