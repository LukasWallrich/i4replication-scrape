#' Fold the coding of the newly added rows into the four coder-output
#' directories, so the rest of the pipeline sees one uniform set of results.
#'
#' Inputs:
#'   recode_outcomes/new_coding/*.json     the coding pass (quote + level)
#'   recode_outcomes/new_verify/*.json     the blind pass (level from the quote)
#' Outputs, one file each, covering the rows the earlier recode did not:
#'   recode_outcomes/results/result_new.json
#'   recode_outcomes/results_rob/rob_new.json
#'   recode_outcomes/verify/vresult_new.json
#'   recode_outcomes/verify_rob/vrob_new.json
#'
#' Rerunnable: it overwrites those four files and nothing else.

suppressPackageStartupMessages({
  library(readr); library(dplyr); library(tibble); library(purrr); library(jsonlite)
})

script_dir <- function() {
  a <- commandArgs(trailingOnly = FALSE)
  fa <- sub("^--file=", "", grep("^--file=", a, value = TRUE))
  if (length(fa) == 1 && nzchar(fa)) return(dirname(normalizePath(fa)))
  getwd()
}
root <- script_dir()
rec  <- file.path(root, "recode_outcomes")

read_pass <- function(dir) {
  list.files(file.path(rec, dir), pattern = "\\.json$", full.names = TRUE) |>
    map_dfr(function(f) {
      map_dfr(fromJSON(f, simplifyDataFrame = FALSE), function(o) tibble(
        row = as.integer(o$row),
        outcome_computational    = o$outcome_computational,
        computational_confidence = o$computational_confidence,
        computational_reason     = o$computational_reason,
        outcome_robustness       = o$outcome_robustness,
        robustness_confidence    = o$robustness_confidence,
        robustness_reason        = o$robustness_reason))
    }) |> arrange(row)
}

code  <- read_pass("new_coding")
blind <- read_pass("new_verify")
stopifnot(nrow(code) > 0, identical(code$row, blind$row), !anyDuplicated(code$row))

spine <- read_csv(file.path(rec, "spine.csv"), show_col_types = FALSE)
new_rows <- spine$row[spine$is_new]
stopifnot(identical(code$row, as.integer(new_rows)))

# Hand-decided values live in adjudication.csv, applied by apply_recode.R; these
# files stay as the coders left them.
write_json(code, file.path(rec, "results", "result_new.json"),
           auto_unbox = TRUE, pretty = TRUE, na = "null")
write_json(code |> select(row, outcome_robustness, robustness_confidence, robustness_reason),
           file.path(rec, "results_rob", "rob_new.json"),
           auto_unbox = TRUE, pretty = TRUE, na = "null")
write_json(blind, file.path(rec, "verify", "vresult_new.json"),
           auto_unbox = TRUE, pretty = TRUE, na = "null")
write_json(blind |> select(row, outcome_robustness, robustness_confidence, robustness_reason),
           file.path(rec, "verify_rob", "vrob_new.json"),
           auto_unbox = TRUE, pretty = TRUE, na = "null")

agree_c <- sum(code$outcome_computational == blind$outcome_computational)
agree_r <- sum(code$outcome_robustness    == blind$outcome_robustness)
cat(sprintf("folded %d rows (%d-%d)\n", nrow(code), min(code$row), max(code$row)))
cat(sprintf("coding vs blind pass on these rows: computational %d/%d, robustness %d/%d\n",
            agree_c, nrow(code), agree_r, nrow(code)))
