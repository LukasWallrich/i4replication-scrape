#' Extract `ref_r` (the replication report citation) from each report PDF.
#'
#' The previous version copied OSF's APA citation, which always reports the
#' OSF account holder as the author ("Brodeur, A."). The actual report
#' authors live inside the PDFs (either on the title page or in the
#' "Suggested Citation:" line of the I4R EconStor format). We send the first
#' ~5000 characters of each cached PDF to Claude Sonnet 4.6 and ask for a
#' structured authors / year / title extraction, then format APA-style.
#'
#' For rows where no PDF is available (broken upstream link) or the
#' extraction fails, we fall back to the OSF citation already in
#' `i4replication_pairs.csv`.
#'
#' Cache: cache/ref_extractions.rds (key = PDF path).

suppressPackageStartupMessages({
  library(readr); library(dplyr); library(stringr); library(tibble); library(tidyr)
  library(httr2); library(jsonlite); library(rlang); library(pdftools)
})

ANTHROPIC_KEY   <- Sys.getenv("ANTHROPIC_API_KEY")
ANTHROPIC_MODEL <- "claude-sonnet-4-6"
USER_AGENT      <- "i4replication-refextractor/1.0 (mailto:lukas.wallrich@gmail.com)"
if (!nzchar(ANTHROPIC_KEY)) stop("ANTHROPIC_API_KEY not set")

# ---- Paths ---------------------------------------------------------------

script_dir <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  fa <- sub("^--file=", "", grep("^--file=", args, value = TRUE))
  if (length(fa) == 1 && nzchar(fa)) return(dirname(normalizePath(fa)))
  getwd()
}
root <- script_dir()
pairs_path <- file.path(root, "i4replication_pairs.csv")
diag_path  <- file.path(root, "i4replication_pairs_diagnostics.csv")
text_cache <- file.path(root, "cache", "pdf_text.rds")
node_cache <- file.path(root, "cache", "osf_node_meta.rds")
ref_cache_path <- file.path(root, "cache", "ref_extractions.rds")

text_cache_data <- if (file.exists(text_cache)) readRDS(text_cache) else list()
node_cache_data <- if (file.exists(node_cache)) readRDS(node_cache) else list()
ref_cache       <- if (file.exists(ref_cache_path)) readRDS(ref_cache_path) else list()
llm_cache_data  <- list()

# Reuse PDF-resolution helpers from classify_remaining.R.
helper_src <- readLines(file.path(root, "classify_remaining.R"))
end <- grep("^# ---- Run ---", helper_src)[1] - 1
eval(parse(text = paste(helper_src[1:end], collapse = "\n")))

# ---- Sonnet extractor ----------------------------------------------------

EXTRACTOR_SYSTEM <- 'You are extracting bibliographic metadata from the first pages of an academic replication / robustness report PDF. The report is one of:

  - an Institute for Replication (I4R) discussion paper hosted on EconStor (the title page begins with author names like "Last, First; Last, First", followed by the title, then a "Suggested Citation:" line you should treat as ground truth);
  - a stand-alone replication / reproduction / comment paper with author names directly under the title.

Return ONLY a single JSON object, nothing else, with these keys:

{
  "authors":   array of author names in "Last, First M." format (e.g. "Smith, Jane A."), in document order;
  "year":      4-digit publication year of the report (integer);
  "title":     the report title, exactly as it appears on the title page (no surrounding quotes, no trailing period; collapse internal whitespace to single spaces);
  "confidence": "high" | "low"
}

Rules:
  - If the document has a "Suggested Citation:" line, use that as the source of truth (it is canonical).
  - For author names, prefer "Last, First M." (initial after first name if shown). Strip affiliation markers like *, †, [1], superscripts, and email addresses.
  - If the year is not visible on the first pages, use the year from any "Suggested Citation:" line; otherwise the most prominent date on the cover page.
  - If you cannot reliably identify authors AND title, set "confidence": "low" but still return your best guess in the other fields (or empty arrays / empty string if nothing usable).
  - DO NOT infer authors from the original paper being replicated — those are not the report authors.'

call_extractor <- function(pdf_text) {
  if (nchar(pdf_text) > 6000) pdf_text <- substr(pdf_text, 1, 6000)
  body <- list(
    model = ANTHROPIC_MODEL,
    max_tokens = 600,
    system = EXTRACTOR_SYSTEM,
    messages = list(list(
      role = "user",
      content = sprintf("--- BEGIN PDF FIRST PAGES ---\n%s\n--- END PDF FIRST PAGES ---",
                        pdf_text)
    ))
  )
  res <- tryCatch({
    request("https://api.anthropic.com/v1/messages") |>
      req_headers(
        `x-api-key` = ANTHROPIC_KEY,
        `anthropic-version` = "2023-06-01",
        `content-type` = "application/json"
      ) |>
      req_body_json(body) |>
      req_timeout(120) |>
      req_retry(max_tries = 3, backoff = function(i) 2 * i) |>
      req_perform()
  }, error = function(e) e)
  if (inherits(res, "error")) return(list(error = conditionMessage(res)))
  payload <- resp_body_json(res)
  raw <- payload$content[[1]]$text %||% ""
  json_str <- str_extract(raw, "(?s)\\{.*\\}")
  parsed <- tryCatch(fromJSON(json_str), error = function(e) NULL)
  if (is.null(parsed)) return(list(error = "parse_failed", raw = raw))
  parsed
}

# ---- APA formatting ------------------------------------------------------

# Build the author chunk of an APA reference: "Smith, J. A., Doe, J., & Roe, P."
format_apa_authors <- function(authors) {
  authors <- authors[nzchar(authors)]
  if (length(authors) == 0) return(NA_character_)
  # If a name is "Last, First M." keep only "Last, F. M." (APA initials).
  abbreviate <- function(name) {
    if (!str_detect(name, ",")) return(name)
    parts <- str_split_fixed(name, ",\\s*", 2)
    last  <- str_squish(parts[1])
    given <- str_squish(parts[2])
    # Split given into tokens; for each, take the first letter and add a dot.
    # Hyphenated tokens ("Louis-Philippe") become "L.-P.".
    toks <- str_split(given, "\\s+")[[1]]
    inits <- vapply(toks, function(tok) {
      tok <- str_replace_all(tok, "\\.", "")
      tok <- str_squish(tok)
      if (!nzchar(tok)) return("")
      if (str_detect(tok, "-")) {
        parts <- str_split(tok, "-")[[1]]
        parts <- parts[nzchar(parts)]
        return(paste0(paste0(toupper(substr(parts, 1, 1)), "."), collapse = "-"))
      }
      paste0(toupper(substr(tok, 1, 1)), ".")
    }, character(1))
    paste0(last, ", ", paste(inits[nzchar(inits)], collapse = " "))
  }
  abbr <- vapply(authors, abbreviate, character(1))
  if (length(abbr) == 1L) return(abbr)
  if (length(abbr) == 2L) return(paste0(abbr[1], ", & ", abbr[2]))
  paste0(paste(abbr[-length(abbr)], collapse = ", "), ", & ", abbr[length(abbr)])
}

format_apa_ref <- function(authors, year, title, url) {
  auth_str <- format_apa_authors(authors)
  if (is.na(auth_str) || is.null(year) || !nzchar(title)) return(NA_character_)
  title <- str_squish(title)
  # Trailing period if the title doesn't already end with one.
  if (!str_detect(title, "[\\.!?]$")) title <- paste0(title, ".")
  paste0(auth_str, " (", year, "). ", title, " Retrieved from ", url)
}

# ---- Run -----------------------------------------------------------------

pairs <- read_csv(pairs_path, show_col_types = FALSE)

n <- nrow(pairs)
new_ref_r <- pairs$ref_r           # start from existing values
status <- character(n)
hit    <- 0L; ok <- 0L; pdf_only <- 0L; failed <- 0L

message(sprintf("Extracting report citations from PDFs (%d rows)...", n))

for (i in seq_len(n)) {
  url <- pairs$url_r[i]
  if (is.na(url) || !nzchar(url) || url == "https://example.com/article1") {
    status[i] <- "no_url"
    next
  }

  pdf_path <- tryCatch(find_report_pdf(url), error = function(e) NA_character_)
  if (is.na(pdf_path) || !file.exists(pdf_path)) {
    status[i] <- "no_pdf"
    next
  }
  pdf_only <- pdf_only + 1L

  cached <- ref_cache[[pdf_path]]
  if (is.null(cached)) {
    txt <- text_cache_data[[pdf_path]]
    if (is.null(txt) || is.na(txt) || !nzchar(txt)) {
      txt <- tryCatch(paste(pdftools::pdf_text(pdf_path), collapse = "\n\n"),
                      error = function(e) NA_character_)
      if (!is.na(txt)) text_cache_data[[pdf_path]] <- txt
    }
    if (is.null(txt) || is.na(txt) || nchar(txt) < 200) {
      status[i] <- "no_text"
      next
    }
    cached <- call_extractor(txt)
    ref_cache[[pdf_path]] <- cached
    if (i %% 5 == 0) saveRDS(ref_cache, ref_cache_path)
    Sys.sleep(0.2)
  } else {
    hit <- hit + 1L
  }

  if (!is.null(cached$error)) {
    status[i] <- paste0("err: ", cached$error)
    failed <- failed + 1L
    next
  }
  authors <- cached$authors %||% character()
  year    <- cached$year
  title   <- cached$title  %||% ""
  conf    <- cached$confidence %||% "low"

  if (length(authors) == 0L || !is.numeric(year) || !nzchar(title) || conf == "low") {
    status[i] <- sprintf("low_conf(authors=%d, year=%s, title_chars=%d)",
                         length(authors), as.character(year), nchar(title))
    failed <- failed + 1L
    next
  }

  apa <- format_apa_ref(authors, year, title, url)
  if (is.na(apa)) {
    status[i] <- "apa_format_failed"
    failed <- failed + 1L
    next
  }
  new_ref_r[i] <- apa
  status[i]   <- "ok"
  ok <- ok + 1L

  if (i %% 25 == 0 || i == n) {
    message(sprintf("  %3d / %d (ok=%d cached=%d failed=%d)", i, n, ok, hit, failed))
  }
}

saveRDS(ref_cache, ref_cache_path)
saveRDS(text_cache_data, text_cache)

# ---- Write back ---------------------------------------------------------

pairs$ref_r <- new_ref_r
write_excel_csv(pairs, pairs_path)

cat("\n--- Extraction summary ---\n")
cat(sprintf("Rows total:               %d\n", n))
cat(sprintf("Rows with PDF available:  %d\n", pdf_only + hit))
cat(sprintf("Rows updated from PDF:    %d\n", ok))
cat(sprintf("Rows kept OSF fallback:   %d\n", n - ok))
cat("\nStatus breakdown:\n")
print(table(status, useNA = "ifany"))

cat("\nWrote", pairs_path, "\n")
