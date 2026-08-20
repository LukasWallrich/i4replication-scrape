#' Attach the i4replication "results" Google Sheet label to each row, as the
#' `outcome` column of i4replication_pairs_diagnostics.csv.
#'
#' Source: https://docs.google.com/spreadsheets/d/1uBzLBu0sws4_uySV98O3-Ga50lYFMAu_DNR6r4g3Z4w/edit?gid=1253362503
#' (Sheet is publicly readable; we use the CSV export endpoint.)
#'
#' Rule (per user spec):
#'   - if computational_reproduction == 1 AND perfect_reproduction == "Yes":
#'         outcome = "computationally reproducible"
#'   - if computational_reproduction == 1 AND perfect_reproduction == "No":
#'         outcome = "computational issues"
#'   - otherwise: outcome stays NA.
#'
#' Matching to the pairs table is by fuzzy title (Jaro-Winkler on a
#' normalised title string). Diagnostics for low-confidence matches are
#' written to a side CSV.

suppressPackageStartupMessages({
  library(readr); library(dplyr); library(stringr)
  library(stringdist); library(tidyr); library(tibble)
})

SHEET_ID <- "1uBzLBu0sws4_uySV98O3-Ga50lYFMAu_DNR6r4g3Z4w"
GID      <- "1253362503"
SHEET_URL <- sprintf("https://docs.google.com/spreadsheets/d/%s/export?format=csv&gid=%s",
                     SHEET_ID, GID)

script_dir <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  fa <- sub("^--file=", "", grep("^--file=", args, value = TRUE))
  if (length(fa) == 1 && nzchar(fa)) return(dirname(normalizePath(fa)))
  getwd()
}

root      <- script_dir()
pairs_in  <- file.path(root, "i4replication_pairs_base.csv")
diag_in   <- file.path(root, "i4replication_pairs_diagnostics.csv")
sheet_csv <- file.path(root, "cache", "i4r_outcomes_sheet.csv")
dir.create(dirname(sheet_csv), showWarnings = FALSE, recursive = TRUE)

# ---- 1. The sheet snapshot -----------------------------------------------

# The snapshot in cache/ is the version of record: the labels it yields feed
# `sheet_outcome` in the recode, so a live re-download would move labels on rows
# that are already coded and adjudicated. Set I4R_REFRESH_SHEET=1 to pull a new
# snapshot deliberately.
if (!file.exists(sheet_csv) || identical(Sys.getenv("I4R_REFRESH_SHEET"), "1")) {
  message("Downloading sheet snapshot...")
  download.file(SHEET_URL, sheet_csv, quiet = TRUE)
} else {
  message("Using cached sheet snapshot: ", sheet_csv)
}
sheet <- read_csv(sheet_csv, show_col_types = FALSE)
message(sprintf("  %d rows, %d cols", nrow(sheet), ncol(sheet)))

normalize <- function(s) {
  s |> str_to_lower() |>
    str_replace_all("[^a-z0-9 ]+", " ") |>
    str_squish()
}

sheet <- sheet |>
  mutate(
    title_norm = normalize(paper_title),
    outcome = case_when(
      computational_reproduction == 1 & perfect_reproduction == "Yes" ~ "computationally reproducible",
      computational_reproduction == 1 & perfect_reproduction == "No"  ~ "computational issues",
      TRUE ~ NA_character_
    )
  )

# Some titles repeat across replicator teams. Reduce to one row per title;
# if any team flagged "Yes" we use "computationally reproducible" — but if
# *any* team flagged "No" we surface "computational issues" since that's
# the more conservative reading. (None of the rule-relevant pairs in the
# current snapshot disagree across teams.)
sheet_dedup <- sheet |>
  filter(!is.na(outcome)) |>
  group_by(title_norm) |>
  summarise(
    paper_title = first(paper_title),
    outcome = if (any(outcome == "computational issues"))
                "computational issues" else "computationally reproducible",
    n_teams = n(),
    .groups = "drop"
  )

# ---- 2. Load pairs + diagnostics, match by title --------------------------

pairs <- read_csv(pairs_in, show_col_types = FALSE)
diag  <- read_csv(diag_in,  show_col_types = FALSE)
stopifnot(nrow(pairs) == nrow(diag))

# Use diagnostics' scraped_title (= the i4replication card title); fall back
# to Crossref item title if it differs sharply (rare).
pairs$title_norm <- normalize(diag$scraped_title)

# Token-based overlap: proportion of the (4+-char) tokens in the pair title
# that also appear in the sheet title. Robust to subtitle/punctuation.
pair_token_overlap <- function(a, b) {
  wa <- unique(strsplit(a, " ")[[1]]); wa <- wa[nchar(wa) >= 4]
  wb <- unique(strsplit(b, " ")[[1]]); wb <- wb[nchar(wb) >= 4]
  if (length(wa) == 0) return(0)
  length(intersect(wa, wb)) / length(wa)
}

match_one <- function(tn) {
  if (!nzchar(tn)) return(list(outcome = NA_character_, score = NA_real_,
                               matched_title = NA_character_, n_teams = NA_integer_))
  jw  <- 1 - stringdist(tn, sheet_dedup$title_norm, method = "jw", p = 0.1)
  k   <- which.max(jw)
  ov  <- pair_token_overlap(tn, sheet_dedup$title_norm[k])
  # Accept a match if either the JW similarity is very high, or it's
  # reasonably high AND the pair's distinctive tokens are mostly in the
  # sheet title (which catches subtitle truncation cases like "Brahmin
  # Left versus Merchant Right" vs the sheet's longer subtitled version).
  ok <- jw[k] >= 0.92 || (jw[k] >= 0.85 && ov >= 0.6)
  list(
    outcome       = if (ok) sheet_dedup$outcome[k] else NA_character_,
    score         = jw[k],
    matched_title = if (ok) sheet_dedup$paper_title[k] else NA_character_,
    n_teams       = if (ok) sheet_dedup$n_teams[k] else NA_integer_
  )
}

hits <- lapply(pairs$title_norm, match_one)
pairs$outcome <- vapply(hits, `[[`, character(1), "outcome")
match_score   <- vapply(hits, `[[`, numeric(1),   "score")
matched_title <- vapply(hits, `[[`, character(1), "matched_title")
n_teams       <- vapply(hits, `[[`, integer(1),   "n_teams")

# ---- 3. Write back --------------------------------------------------------

# The sheet label lands in the diagnostics only. build_table.R owns the base
# table, so writing an extra column back into it would be silently undone the
# next time that script runs.
out <- pairs |> mutate(outcome = pairs$outcome)

# Diagnostics
diag2 <- diag |>
  mutate(matched_sheet_title = matched_title,
         match_score = round(match_score, 3),
         n_teams = n_teams,
         outcome = pairs$outcome)
write_excel_csv(diag2, diag_in)
cat("Wrote", diag_in, "\n\n")

cat("Outcome counts:\n")
print(out |> count(outcome))

cat("\nSheet rows that did not feed into any pairs row (paper not in the listing):\n")
matched_sheet_titles <- na.omit(unique(matched_title))
unmatched <- sheet_dedup |>
  filter(!paper_title %in% matched_sheet_titles)
cat(sprintf("  %d / %d sheet titles unmatched\n",
            nrow(unmatched), nrow(sheet_dedup)))
if (nrow(unmatched) > 0 && nrow(unmatched) <= 20) {
  unmatched |> select(paper_title, outcome) |>
    mutate(paper_title = str_trunc(paper_title, 90)) |>
    print(n = Inf, width = Inf)
}
