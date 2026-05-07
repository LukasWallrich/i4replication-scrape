#' Scrape replication report listings from i4replication.org
#'
#' The site renders the report grid via a WordPress AJAX endpoint
#' (`admin-ajax.php` with action `cpt_filter`). This script:
#'   1. Fetches the listing page to obtain the per-session nonce.
#'   2. Pages through the AJAX endpoint until no further posts are returned.
#'   3. Parses each card to extract title, external report URL, journal,
#'      replication status, and the WP post id.
#'   4. Writes a UTF-8 CSV (with BOM) to `i4replication_reports.csv`.
#'
#' Run from the script's directory or any working directory; output is
#' written next to this script.

suppressPackageStartupMessages({
  library(httr2)
  library(rvest)
  library(dplyr)
  library(purrr)
  library(readr)
  library(stringr)
  library(tibble)
})

LISTING_URL <- "https://i4replication.org/reports/?cpt=replication-report"
AJAX_URL    <- "https://i4replication.org/wp-admin/admin-ajax.php"
POST_TYPE   <- "replication-report"
PER_PAGE    <- 12
USER_AGENT  <- "i4replication-scraper/1.0 (+research use; contact: lukas.wallrich@gmail.com)"

# ---- 1. Fetch the listing page and extract the AJAX nonce ----------------

fetch_nonce <- function() {
  res <- request(LISTING_URL) |>
    req_user_agent(USER_AGENT) |>
    req_perform()
  html <- resp_body_string(res)
  m <- str_match(html, '"nonce"\\s*:\\s*"([a-f0-9]+)"')
  nonce <- m[1, 2]
  if (is.na(nonce)) stop("Could not extract cpt_filter nonce from listing page.")
  nonce
}

# ---- 2. Fetch one page of results via AJAX -------------------------------

fetch_page <- function(page, nonce) {
  res <- request(AJAX_URL) |>
    req_user_agent(USER_AGENT) |>
    req_body_form(
      action    = "cpt_filter",
      post_type = POST_TYPE,
      page      = page,
      per_page  = PER_PAGE,
      nonce     = nonce
    ) |>
    req_perform()
  payload <- resp_body_json(res)
  if (!isTRUE(payload$success)) {
    stop(sprintf("AJAX call for page %d failed: %s",
                 page, payload$data %||% "unknown error"))
  }
  payload$html %||% ""
}

# ---- 3. Parse a chunk of card HTML into a tibble -------------------------

parse_cards <- function(html_chunk) {
  if (!nzchar(html_chunk)) return(tibble())
  doc <- read_html(paste0("<div>", html_chunk, "</div>"))
  cards <- html_elements(doc, "article.post-card")
  if (length(cards) == 0) return(tibble())

  tibble(
    post_id = html_attr(cards, "id") |> str_remove("^post-"),
    title   = cards |>
      html_element(".card-title a") |>
      html_text2() |>
      str_squish(),
    url     = cards |>
      html_element(".card-title a") |>
      html_attr("href"),
    journal = cards |>
      html_element(".journal-name") |>
      html_text2() |>
      str_squish(),
    status  = cards |>
      html_element(".card-footer .badge") |>
      html_text2() |>
      str_squish()
  )
}

# ---- 4. Loop until the AJAX endpoint returns no more cards ---------------

scrape_all <- function(max_pages = 100, sleep_seconds = 0.5) {
  nonce <- fetch_nonce()
  message("Got nonce: ", nonce)

  pages <- list()
  for (p in seq_len(max_pages)) {
    message(sprintf("Fetching page %d...", p))
    html_chunk <- fetch_page(p, nonce)
    rows <- parse_cards(html_chunk)
    if (nrow(rows) == 0) {
      message("No cards returned; stopping.")
      break
    }
    pages[[p]] <- rows |> mutate(page = p, .before = 1)
    Sys.sleep(sleep_seconds)
  }
  bind_rows(pages)
}

# ---- 5. Resolve script location (works under Rscript or source()) -------

script_dir <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  file_arg <- sub("^--file=", "", grep("^--file=", args, value = TRUE))
  if (length(file_arg) == 1 && nzchar(file_arg)) return(dirname(normalizePath(file_arg)))
  sourced <- tryCatch(sys.frame(1)$ofile, error = function(e) NULL)
  if (!is.null(sourced) && nzchar(sourced)) return(dirname(normalizePath(sourced)))
  getwd()
}

# ---- 6. Run and write -----------------------------------------------------

reports <- scrape_all()

message(sprintf("Scraped %d reports across %d pages.",
                nrow(reports), max(reports$page)))

out_path <- file.path(script_dir(), "i4replication_reports.csv")
write_excel_csv(reports, out_path)
message("Wrote ", out_path)
