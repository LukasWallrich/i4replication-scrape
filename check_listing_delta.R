#' Compare the live i4replication.org report listing with the scrape on file.
#'
#' Writes recode_outcomes/listing_delta.csv. Leaves the stored scrape alone;
#' ingest_new_rows.R is what appends the missing rows.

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

live   <- fetch_live_listing()
stored <- read_csv(file.path(root, "i4replication_reports.csv"), show_col_types = FALSE)
pairs  <- read_csv(file.path(root, "i4replication_pairs.csv"), show_col_types = FALSE)
links  <- if (file.exists(file.path(rec, "report_link_overrides.csv")))
  read_csv(file.path(rec, "report_link_overrides.csv"), show_col_types = FALSE) else NULL

have_url   <- c(i4r_norm_url(stored$url), i4r_norm_url(pairs$url_r),
                if (!is.null(links)) i4r_norm_url(links$url_r_new))
have_title <- i4r_norm_title(stored$title)

cat(sprintf("\nlive listing: %d | stored scrape: %d | pairs table: %d\n",
            nrow(live), nrow(stored), nrow(pairs)))

missing <- live |>
  filter(!i4r_norm_url(url) %in% have_url, !i4r_norm_title(title) %in% have_title)
dropped <- stored |>
  filter(!i4r_norm_url(url) %in% i4r_norm_url(live$url),
         !i4r_norm_title(title) %in% i4r_norm_title(live$title))

delta <- bind_rows(
  missing |> transmute(side = "on site, not in our data", title, url, journal, status),
  dropped |> transmute(side = "in our data, no longer listed", title, url, journal, status)
)
write_excel_csv(delta, file.path(rec, "listing_delta.csv"))

cat("\non the site but not in our data:", nrow(missing), "\n")
if (nrow(missing)) print(missing |> mutate(title = str_trunc(title, 62)) |>
                         select(title, journal, status) |> as.data.frame())
cat("\nin our data but no longer listed:", nrow(dropped), "\n")
if (nrow(dropped)) print(dropped |> mutate(title = str_trunc(title, 62)) |>
                         select(title, url) |> as.data.frame())
cat("\nwrote", file.path(rec, "listing_delta.csv"), "\n")
