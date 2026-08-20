#' Compare the live i4replication.org report listing with the scrape on file.
#'
#' The site is a Next.js app: the listing is embedded in the page as a React
#' Server Components payload, in `self.__next_f.push([1,"..."])` chunks, and
#' carries one object per report with journal, reportUrl, slug, status, title.
#'
#' Writes recode_outcomes/listing_delta.csv. Leaves the stored scrape alone.

suppressPackageStartupMessages({
  library(readr); library(dplyr); library(stringr); library(tibble)
  library(httr2); library(jsonlite); library(purrr)
})

script_dir <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  fa <- sub("^--file=", "", grep("^--file=", args, value = TRUE))
  if (length(fa) == 1 && nzchar(fa)) return(dirname(normalizePath(fa)))
  getwd()
}
root <- script_dir()
rec  <- file.path(root, "recode_outcomes")
UA   <- "i4replication-scraper/1.0 (+research use; contact: lukas.wallrich@gmail.com)"

html <- request("https://www.i4replication.org/reports") |>
  req_user_agent(UA) |> req_timeout(60) |> req_perform() |> resp_body_string()

chunks <- str_match_all(html, '(?s)self\\.__next_f\\.push\\(\\[1,"(.*?)"\\]\\)')[[1]][, 2]
payload <- paste0(map_chr(chunks, ~ fromJSON(paste0('"', .x, '"'))), collapse = "")

start <- str_locate(payload, '"reports":\\[')[, "end"]
depth <- 0L; end <- NA_integer_
ch <- strsplit(substr(payload, start, nchar(payload)), "")[[1]]
for (k in seq_along(ch)) {
  if (ch[k] == "[") depth <- depth + 1L
  else if (ch[k] == "]") { depth <- depth - 1L; if (depth == 0L) { end <- k; break } }
}
live <- fromJSON(substr(payload, start, start + end - 1)) |>
  as_tibble() |>
  transmute(title, url = reportUrl, journal, status,
            slug = slug$current)

stored <- read_csv(file.path(root, "i4replication_reports.csv"), show_col_types = FALSE)
pairs  <- read_csv(file.path(root, "i4replication_pairs.csv"), show_col_types = FALSE)
links  <- if (file.exists(file.path(rec, "report_link_overrides.csv")))
  read_csv(file.path(rec, "report_link_overrides.csv"), show_col_types = FALSE) else NULL

norm_url   <- function(x) str_remove(str_to_lower(coalesce(x, "")), "/+$")
norm_title <- function(x) str_replace_all(str_to_lower(coalesce(x, "")), "[^a-z0-9]", "")

have_url   <- c(norm_url(stored$url), norm_url(pairs$url_r),
                if (!is.null(links)) norm_url(links$url_r_new))
have_title <- norm_title(stored$title)

cat(sprintf("\nlive listing: %d | stored scrape: %d | pairs table: %d\n",
            nrow(live), nrow(stored), nrow(pairs)))

missing <- live |>
  filter(!norm_url(url) %in% have_url, !norm_title(title) %in% have_title)
dropped <- stored |>
  filter(!norm_url(url) %in% norm_url(live$url),
         !norm_title(title) %in% norm_title(live$title))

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
