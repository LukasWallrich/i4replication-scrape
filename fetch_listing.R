#' Fetch the live i4replication.org report listing.
#'
#' The site is a Next.js app: the listing is embedded in the page as a React
#' Server Components payload, in `self.__next_f.push([1,"..."])` chunks, and
#' carries one object per report with journal, reportUrl, slug, status, title.
#' There is no post_id.
#'
#' Sourced by check_listing_delta.R and ingest_new_rows.R.

suppressPackageStartupMessages({
  library(dplyr); library(stringr); library(tibble)
  library(httr2); library(jsonlite); library(purrr)
})

I4R_UA <- "i4replication-scraper/1.0 (+research use; contact: lukas.wallrich@gmail.com)"

fetch_live_listing <- function(url = "https://www.i4replication.org/reports") {
  html <- request(url) |>
    req_user_agent(I4R_UA) |> req_timeout(60) |>
    req_retry(max_tries = 3, backoff = function(i) 2 * i) |>
    req_perform() |> resp_body_string()

  chunks <- str_match_all(html, '(?s)self\\.__next_f\\.push\\(\\[1,"(.*?)"\\]\\)')[[1]][, 2]
  payload <- paste0(map_chr(chunks, ~ fromJSON(paste0('"', .x, '"'))), collapse = "")

  start <- str_locate(payload, '"reports":\\[')[, "end"]
  if (is.na(start)) stop("no \"reports\" array in the Next.js payload")
  depth <- 0L; end <- NA_integer_
  ch <- strsplit(substr(payload, start, nchar(payload)), "")[[1]]
  for (k in seq_along(ch)) {
    if (ch[k] == "[") depth <- depth + 1L
    else if (ch[k] == "]") { depth <- depth - 1L; if (depth == 0L) { end <- k; break } }
  }
  if (is.na(end)) stop("unterminated \"reports\" array in the Next.js payload")

  fromJSON(substr(payload, start, start + end - 1)) |>
    as_tibble() |>
    transmute(title, url = reportUrl, journal, status, slug = slug$current)
}

# Matching keys. The new payload carries no post_id, so rows are matched on a
# normalised reportUrl with a normalised-title fallback.
i4r_norm_url   <- function(x) str_remove(str_to_lower(dplyr::coalesce(x, "")), "/+$")
i4r_norm_title <- function(x) str_replace_all(str_to_lower(dplyr::coalesce(x, "")), "[^a-z0-9]", "")
