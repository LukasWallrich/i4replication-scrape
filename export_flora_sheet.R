#' Write recode_outcomes/flora_reproduction_list.csv: the 191 rows in the column
#' layout of the "reproduction list" tab of the FLoRA entry sheet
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
stopifnot(nrow(pairs) == 191, nrow(prep) == 191)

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
  Coder = "i4replication_scrape pipeline (Claude Sonnet coding, human-adjudicated)",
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

# Rows whose original paper already appears in the tab.
existing <- read_lines(file.path(rec, "sheet_existing_doi_o.txt"))
dupes <- summary_tbl |> filter(tolower(trimws(doi_o)) %in% tolower(trimws(existing[nzchar(existing)])))
write_excel_csv(dupes |> select(id, doi_o, ref_o, url_r, outcome_computational, outcome_robustness),
                file.path(rec, "flora_sheet_duplicates.csv"))
cat("\nrows whose doi_o is already in the tab:", nrow(dupes), "\n")
