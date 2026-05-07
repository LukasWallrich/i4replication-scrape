#' Replace the generic `osf.io/w7vpu/files/osfstorage` links with the
#' paper-specific PDFs in the AER Robustness Project's
#' "Robustness reports" folder.
#'
#' Each file in that folder has its own OSF guid → shareable URL
#' `https://osf.io/<guid>/`. We list the folder, match filenames to the
#' scraped paper titles by token overlap, and rewrite the URL for any
#' row whose current URL is the generic w7vpu placeholder. Confidence
#' is recorded so any uncertain matches can be eyeballed.

suppressPackageStartupMessages({
  library(readr); library(dplyr); library(stringr)
  library(jsonlite); library(stringdist); library(tidyr)
})

ROBUSTNESS_FOLDER <- "https://api.osf.io/v2/nodes/w7vpu/files/osfstorage/6602c3a3d9031c00de039fc1/?page%5Bsize%5D=100"

script_dir <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  fa <- sub("^--file=", "", grep("^--file=", args, value = TRUE))
  if (length(fa) == 1 && nzchar(fa)) return(dirname(normalizePath(fa)))
  getwd()
}

root <- script_dir()
csv_path <- file.path(root, "i4replication_reports_checked.csv")

# ---- 1. List the Robustness reports folder ----------------------------------

folder <- fromJSON(ROBUSTNESS_FOLDER, simplifyDataFrame = FALSE)
files <- tibble(
  file_id   = vapply(folder$data, function(x) x$id, character(1)),
  filename  = vapply(folder$data, function(x) x$attributes$name, character(1))
)

# Each file's stable shareable URL is osf.io/<guid>/. The guid lives in
# /v2/files/<file_id>/ and is also embedded in the iri link.
files$guid <- vapply(files$file_id, function(id) {
  m <- fromJSON(paste0("https://api.osf.io/v2/files/", id, "/"))
  m$data$attributes$guid
}, character(1))
files$osf_url <- paste0("https://osf.io/", files$guid, "/")

# Tokenize the filename (without extension/date suffix) for matching.
filename_tokens <- function(s) {
  s |>
    str_remove("\\.pdf$") |>
    # Split CamelCase: insert a space between a lowercase and an uppercase
    # letter (e.g. "SelfEnforcingTradeAgreements" → "Self Enforcing Trade Agreements").
    str_replace_all("([a-z])([A-Z])", "\\1 \\2") |>
    str_replace_all("[_-]+", " ") |>
    str_to_lower() |>
    str_replace_all("(?i)\\b(robustness|report|response|institute|for|replication|final|mar|feb|jan|apr|may|jun|jul|aug|sep|oct|nov|dec)\\b", " ") |>
    str_replace_all("[0-9]+", " ") |>
    str_replace_all("[^a-z ]+", " ") |>
    str_squish()
}
files$tokens <- filename_tokens(files$filename)

# ---- 2. Read CSV, find rows to replace --------------------------------------

d <- read_csv(csv_path, show_col_types = FALSE)
needs <- d |>
  mutate(.row = row_number()) |>
  filter(url == "https://osf.io/w7vpu/files/osfstorage")

title_tokens <- function(s) {
  s |>
    str_to_lower() |>
    str_replace_all("[^a-z0-9 ]+", " ") |>
    str_replace_all("\\b(of|the|and|a|an|in|on|to|for|from|with|evidence|effects)\\b", " ") |>
    str_squish()
}

token_overlap <- function(a, b) {
  wa <- unique(strsplit(a, " ")[[1]]); wa <- wa[nchar(wa) >= 4]
  wb <- unique(strsplit(b, " ")[[1]]); wb <- wb[nchar(wb) >= 4]
  if (length(wa) == 0 || length(wb) == 0) return(0)
  length(intersect(wa, wb)) / length(wa)
}

needs$title_tokens <- title_tokens(needs$title)

match_one <- function(i) {
  ov <- vapply(files$tokens, token_overlap, numeric(1), a = needs$title_tokens[i])
  ord <- order(-ov)
  list(
    file = files$filename[ord[1]],
    url  = files$osf_url[ord[1]],
    score = ov[ord[1]],
    runner_up = ov[ord[2]]
  )
}

needs <- needs |>
  mutate(match = lapply(seq_len(n()), match_one),
         new_filename = vapply(match, `[[`, character(1), "file"),
         new_url      = vapply(match, `[[`, character(1), "url"),
         match_score  = vapply(match, `[[`, numeric(1),  "score"),
         runner_up    = vapply(match, `[[`, numeric(1),  "runner_up")) |>
  select(-match)

cat("=== AER → paper-specific URL mapping ===\n")
needs |>
  select(post_id, match_score, runner_up, title, new_filename, new_url) |>
  print(n = Inf, width = Inf)

# ---- 3. Apply updates -------------------------------------------------------

low_conf <- needs |> filter(match_score < 0.5 | (match_score - runner_up) < 0.1)
if (nrow(low_conf) > 0) {
  cat("\nWARNING: low-confidence matches (review these):\n")
  print(low_conf |> select(post_id, match_score, runner_up, title, new_filename),
        n = Inf, width = Inf)
}

d$url[needs$.row]          <- needs$new_url
d$flag[needs$.row]         <- "ok_aer_specific"
d$osf_citation[needs$.row] <- NA_character_
d$osf_title[needs$.row]    <- NA_character_
d$sim_jw[needs$.row]       <- NA_real_
d$word_coverage[needs$.row]<- NA_real_

write_excel_csv(d, csv_path)
cat("\nWrote", csv_path, "\n")

# Also write a side-mapping file for easy review.
needs |>
  select(post_id, title, old_url = url, new_url, new_filename, match_score, runner_up) |>
  write_excel_csv(file.path(root, "aer_link_replacements.csv"))
cat("Wrote", file.path(root, "aer_link_replacements.csv"), "\n")
