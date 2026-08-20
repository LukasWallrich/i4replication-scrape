#' Write recode_outcomes/flora_reproduction_list.csv: every coded row in the
#' column layout of the "reproduction list" tab of the FLoRA entry sheet
#' (docs.google.com/spreadsheets/d/1yxdCTETI-xa1HwblWtmo9S8RszKe_9i14RBjXz0uTFE).
#'
#' Quote-source strings follow the conventions already in that tab
#' ("p. 16, fulltext", "abstract"). Rows whose original paper is already in the
#' tab are listed in recode_outcomes/flora_sheet_duplicates.csv.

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

pairs <- read_csv(file.path(root, "i4replication_pairs.csv"), show_col_types = FALSE)
prep  <- read_csv(file.path(rec, "prep.csv"), show_col_types = FALSE)
stopifnot(nrow(pairs) == nrow(prep))

# Repo source strings -> the tab's own vocabulary.
to_sheet_source <- function(src) {
  case_when(
    is.na(src)                                  ~ NA_character_,
    str_detect(src, "^report PDF, p\\. \\d+$")  ~ str_replace(src, "^report PDF, ", "") |>
                                                    paste0(", fulltext"),
    src == "report PDF"                         ~ "fulltext",
    src == "report, page not identified"        ~ "fulltext",
    src == "OSF project description"            ~ "OSF project description",
    src == "Brodeur results sheet"              ~ "I4R results sheet",
    TRUE                                        ~ src
  )
}

# Stable ids: a v5-style UUID derived from the report URL and original DOI, so
# re-running the export does not mint new ids for the same rows.
uuid_from <- function(x) {
  h <- vapply(x, function(s) digest::digest(s, algo = "sha1", serialize = FALSE), character(1))
  sprintf("%s-%s-5%s-%s%s-%s",
          substr(h, 1, 8), substr(h, 9, 12), substr(h, 14, 16),
          c("8","9","a","b")[strtoi(substr(h, 17, 17), 16L) %% 4 + 1],
          substr(h, 18, 20), substr(h, 21, 32))
}

# The two batches were coded by different models, so each row names its own.
spine <- read_csv(file.path(rec, "spine.csv"), show_col_types = FALSE)
stopifnot(nrow(spine) == nrow(pairs))
coder_label <- ifelse(
  spine$is_new,
  "i4replication_scrape pipeline (Claude Opus coding, human-adjudicated)",
  "i4replication_scrape pipeline (Claude Sonnet coding, human-adjudicated)")

out <- tibble(
  id      = uuid_from(paste(pairs$url_r, pairs$doi_o)),
  ref_o   = pairs$ref_o,
  doi_o   = pairs$doi_o,
  url_o   = pairs$url_o,
  study_o = pairs$study_o,
  ref_r   = pairs$ref_r,
  doi_r   = pairs$doi_r,
  url_r   = pairs$url_r,
  abstract_r = NA_character_,
  outcome_computational          = as.character(pairs$outcome_computational),
  outcome_computational_quote    = pairs$outcome_computational_quote,
  out_quote_computational_source = to_sheet_source(pairs$out_quote_computational_source),
  outcome_robustness             = as.character(pairs$outcome_robustness),
  outcome_robustness_quote       = pairs$outcome_robustness_quote,
  out_quote_robust_source        = to_sheet_source(pairs$out_quote_robust_source),
  blank_1 = NA_character_,
  id_challenge = NA_character_,
  Coder = coder_label,
  blank_2 = NA_character_,
  validation = NA_character_,
  validator = NA_character_,
  validator_notes = NA_character_
)

# The tab has two unnamed columns; match its header row exactly.
names(out) <- c("id","ref_o","doi_o","url_o","study_o","ref_r","doi_r","url_r",
                "abstract_r","outcome_computational","outcome_computational_quote",
                "out_quote_computational_source","outcome_robustness",
                "outcome_robustness_quote","out_quote_robust_source","",
                "id challenge","Coder","","validation","validator","validator_notes")

write_excel_csv(out, file.path(rec, "flora_reproduction_list.csv"), na = "")
cat("wrote", file.path(rec, "flora_reproduction_list.csv"), nrow(out), "rows\n")

summary_tbl <- out
names(summary_tbl) <- make.names(names(summary_tbl), unique = TRUE)

cat("\n--- out_quote_computational_source ---\n")
print(summary_tbl |> mutate(k = str_replace(coalesce(out_quote_computational_source, "NA"),
                                            "p\\. \\d+", "p. N")) |> count(k, sort = TRUE))
cat("\n--- out_quote_robust_source ---\n")
print(summary_tbl |> mutate(k = str_replace(coalesce(out_quote_robust_source, "NA"),
                                            "p\\. \\d+", "p. N")) |> count(k, sort = TRUE))

# What the tab currently holds, as of the last `sh refresh_sheet_state.sh`.
lc <- function(x) tolower(trimws(x))
existing_doi <- lc(read_lines(file.path(rec, "sheet_existing_doi_o.txt")))
existing_ids <- trimws(read_lines(file.path(rec, "sheet_existing_ids.txt")))
existing_doi <- existing_doi[nzchar(existing_doi)]

# `id` is derived from url_r and doi_o, so a row already in the tab matches on
# it. The rows to append are the rest; of those, any whose original paper is
# already in the tab would duplicate it and is held back instead.
in_sheet <- summary_tbl$id %in% existing_ids
to_append <- summary_tbl[!in_sheet, ]
dupes <- to_append |> filter(lc(doi_o) %in% existing_doi)
write_excel_csv(dupes |> select(id, doi_o, ref_o, url_r, outcome_computational, outcome_robustness),
                file.path(rec, "flora_sheet_duplicates.csv"))
write_excel_csv(to_append |> filter(!lc(doi_o) %in% existing_doi),
                file.path(rec, "flora_rows_to_append.csv"), na = "")

cat("\nalready in the tab:", sum(in_sheet), "\n")
cat("to append:", nrow(to_append) - nrow(dupes), "\n")
cat("held back, original paper already in the tab:", nrow(dupes), "\n")
