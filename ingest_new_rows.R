#' Append reports that the live i4replication.org listing carries and
#' i4replication_reports.csv does not.
#'
#' Rows are appended in listing order after the rows already on file, because
#' row indices 1..N are the spine of the outcome recode: recode_outcomes/
#' quote_overrides.csv, adjudication.csv and report_link_overrides.csv are all
#' keyed on row, and cache/pdfs/econstor_<row>.pdf bakes the index into a
#' filename. Existing rows are never reordered or rewritten.
#'
#' The Next.js payload carries no post_id, so appended rows leave `page` and
#' `post_id` empty. Rerunning appends nothing once the listing is covered.

suppressPackageStartupMessages({
  library(readr); library(dplyr); library(stringr); library(tibble)
})

script_dir <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  fa <- sub("^--file=", "", grep("^--file=", args, value = TRUE))
  if (length(fa) == 1 && nzchar(fa)) return(dirname(normalizePath(fa)))
  getwd()
}
root <- script_dir()
rec  <- file.path(root, "recode_outcomes")
source(file.path(root, "fetch_listing.R"))

csv <- file.path(root, "i4replication_reports.csv")
stored <- read_csv(csv, show_col_types = FALSE, col_types = cols(post_id = col_character()))
live   <- fetch_live_listing()

links <- if (file.exists(file.path(rec, "report_link_overrides.csv")))
  read_csv(file.path(rec, "report_link_overrides.csv"), show_col_types = FALSE) else NULL
have_url   <- c(i4r_norm_url(stored$url),
                if (!is.null(links)) i4r_norm_url(links$url_r_new))
have_title <- i4r_norm_title(stored$title)

new <- live |>
  filter(!i4r_norm_url(url) %in% have_url, !i4r_norm_title(title) %in% have_title) |>
  transmute(page = NA_integer_, post_id = NA_character_, title, url, journal, status)

cat(sprintf("stored: %d | live: %d | to append: %d\n",
            nrow(stored), nrow(live), nrow(new)))

if (nrow(new) == 0) {
  cat("nothing to append\n")
} else {
  out <- bind_rows(stored, new)
  stopifnot(identical(out$url[seq_len(nrow(stored))], stored$url))
  write_excel_csv(out, csv)
  cat("appended rows", nrow(stored) + 1, "-", nrow(out), "->", csv, "\n")
}
