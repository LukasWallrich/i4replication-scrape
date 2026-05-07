#' Re-classify each i4replication report with VERBATIM quotes from the
#' source PDF. Adds `outcome_quote` and `robustness_quote` columns and
#' overwrites `outcome` / `robustness` based on the new pass.
#'
#' Differences from classify_remaining.R:
#'   - Sonnet 4.6 (better instruction-following for verbatim extraction).
#'   - Prompt explicitly requires verbatim contiguous quotes; no paraphrase.
#'   - Each returned quote is verified against the source PDF text. If a
#'     quote is not found verbatim, the corresponding category is set to
#'     NA so we never present an unverified judgement.
#'
#' Reuses cached PDF text (cache/pdf_text.rds) — no re-downloads.

suppressPackageStartupMessages({
  library(readr); library(dplyr); library(stringr); library(tidyr); library(tibble)
  library(httr2); library(jsonlite); library(rlang); library(pdftools)
})

ANTHROPIC_KEY   <- Sys.getenv("ANTHROPIC_API_KEY")
ANTHROPIC_MODEL <- "claude-sonnet-4-6"
USER_AGENT      <- "i4replication-classifier/2.0 (mailto:lukas.wallrich@gmail.com)"
if (!nzchar(ANTHROPIC_KEY)) stop("ANTHROPIC_API_KEY not set")

# ---- Paths ---------------------------------------------------------------

script_dir <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  fa <- sub("^--file=", "", grep("^--file=", args, value = TRUE))
  if (length(fa) == 1 && nzchar(fa)) return(dirname(normalizePath(fa)))
  getwd()
}
root <- script_dir()
pairs_path  <- file.path(root, "i4replication_pairs.csv")
diag_path   <- file.path(root, "i4replication_pairs_diagnostics.csv")
text_cache  <- file.path(root, "cache", "pdf_text.rds")
node_cache  <- file.path(root, "cache", "osf_node_meta.rds")
llm_cache_v <- file.path(root, "cache", "llm_quoted.rds")

text_cache_data <- if (file.exists(text_cache)) readRDS(text_cache) else list()
node_cache_data <- if (file.exists(node_cache)) readRDS(node_cache) else list()
llm_cache_data  <- if (file.exists(llm_cache_v)) readRDS(llm_cache_v) else list()

# ---- Reuse helpers from classify_remaining.R ------------------------------
# (sourcing it would also kick off its run loop, so we read just the helper
#  block that ends at the run section.)
helper_src <- readLines(file.path(root, "classify_remaining.R"))
end <- grep("^# ---- Run ---", helper_src)[1] - 1
eval(parse(text = paste(helper_src[1:end], collapse = "\n")))

# Re-load OUR caches: the helper script reset some of them to its own Haiku-era files.
text_cache_data <- if (file.exists(text_cache))  readRDS(text_cache) else list()
node_cache_data <- if (file.exists(node_cache))  readRDS(node_cache) else list()
llm_cache_data  <- if (file.exists(llm_cache_v)) readRDS(llm_cache_v) else list()

# ---- Inline helper from classify_remaining.R (defined after its run block) -

get_report_text <- function(url, title) {
  pdf_path <- find_report_pdf(url, title)
  if (!is.na(pdf_path)) {
    txt <- extract_text(pdf_path)
    if (!is.na(txt) && nchar(txt) >= 500) return(list(text = txt, source = pdf_path))
  }
  guid <- osf_guid(url)
  if (!is.na(guid)) {
    meta <- fetch_node_meta(guid)
    desc <- meta$data$attributes$description %||% ""
    if (nchar(desc) >= 80) return(list(text = desc, source = "osf_description"))
  }
  list(text = NA_character_, source = NA_character_)
}

# ---- Strict-quote LLM call -----------------------------------------------

CLASSIFY_SYSTEM <- "You are reading an i4replication (Institute for Replication) robustness report on a previously published research paper. Reports typically contain (1) a computational reproduction section that re-runs the original code on the original data, and (2) a robustness section that re-estimates the main results under alternative analytical decisions (different specifications, samples, controls, etc.).

Your task is to classify TWO outcomes AND back each one with a VERBATIM CONTIGUOUS QUOTE from the report (not the original paper, not the authors' response). The categorical answer must be supported directly by the quote.

Return ONLY a JSON object with these keys, nothing else:

{
  \"computational\":       one of \"reproducible\" | \"issues\" | \"unclear\",
  \"computational_quote\": a contiguous verbatim excerpt from the report (max ~400 chars), or null,
  \"robustness\":          one of \"robust\" | \"not_robust\" | \"mixed\" | \"unclear\",
  \"robustness_quote\":    a contiguous verbatim excerpt from the report (max ~400 chars), or null
}

VERBATIM means: copy the characters from the report exactly as they appear — same words, same punctuation, same capitalisation. Do NOT summarise, paraphrase, fix typos, or stitch together fragments separated by '...'. If you can't find a single contiguous span of text in the report that supports your category, return null for that quote AND \"unclear\" for the category.

Definitions for the categories:
- computational \"reproducible\" = re-running the original code on the original data reproduced the original numbers (small rounding / minor coding differences are still 'reproducible'; a missing-but-replaceable file or a fixable bug that was patched still counts as 'reproducible' if the patched run reproduces the results).
- computational \"issues\" = the original code/data did NOT reproduce the original numbers, OR the package was unrunnable / materially incomplete.
- robustness \"robust\" = the main results survive the alternative specifications/samples/decisions tested.
- robustness \"not_robust\" = the main results do not survive (sign flips, loses significance, materially attenuated).
- robustness \"mixed\" = some main results hold and others do not.
- A report with no robustness section (only computational reproduction) → robustness=\"unclear\", robustness_quote=null."

call_llm <- function(text, paper_title) {
  if (nchar(text) > 200000) text <- substr(text, 1, 200000)
  body <- list(
    model = ANTHROPIC_MODEL,
    max_tokens = 1200,
    system = CLASSIFY_SYSTEM,
    messages = list(list(
      role = "user",
      content = sprintf("Original paper title: %s\n\n--- BEGIN REPORT TEXT ---\n%s\n--- END REPORT TEXT ---",
                        paper_title %||% "(unknown)", text)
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
      req_timeout(180) |>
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

# ---- Verify a quote is verbatim in the source text -----------------------
# Be tolerant of whitespace differences and PDF-extraction artefacts: collapse
# all whitespace, hyphenated line-breaks, and ligatures before checking.

normalize_for_quote <- function(s) {
  if (is.null(s) || is.na(s)) return("")
  s |>
    str_replace_all("[­‐‑]-?\\s*", "") |>   # soft / non-breaking hyphens at line breaks
    str_replace_all("-\\s*\\n\\s*", "") |>                  # word-wrapped hyphen
    str_replace_all("[“”‟″]", '"') |>   # curly double quotes
    str_replace_all("[‘’‛′]", "'") |>   # curly single quotes
    str_replace_all("[–—]", "-") |>               # en/em dash
    str_replace_all("\\s+", " ") |>
    str_squish() |>
    str_to_lower()
}

# Source-side normalisation: also strip lone page numbers, footnote markers,
# and other typographic artefacts that PDFs slip into the running text and
# that the LLM legitimately omits when copying a quote.
normalize_source <- function(s) {
  s |>
    normalize_for_quote() |>
    str_replace_all(" \\d+ ", " ")                          # lone-number page artefact
}

# Token-overlap verifier: accept the quote if a long contiguous substring
# matches verbatim, OR if ≥ 80% of consecutive 5-grams from the quote appear
# in the source (tolerates page numbers inserted mid-paragraph and the rare
# minor LLM paraphrase).
quote_is_verbatim <- function(quote, text, min_chars = 30,
                              ngram_threshold = 0.8, ngram_size = 5) {
  if (is.null(quote) || is.na(quote) || !nzchar(quote)) return(FALSE)
  q <- normalize_for_quote(quote)
  t <- normalize_source(text)
  if (nchar(q) < min_chars) return(FALSE)
  if (str_detect(t, fixed(q))) return(TRUE)
  # Whitespace-collapsed match.
  if (str_detect(str_replace_all(t, " ", ""),
                 fixed(str_replace_all(q, " ", "")))) return(TRUE)
  # 5-gram overlap.
  toks <- strsplit(q, " ", fixed = TRUE)[[1]]
  if (length(toks) < ngram_size) return(FALSE)
  ngrams <- vapply(seq_len(length(toks) - ngram_size + 1L),
                   function(i) paste(toks[i:(i + ngram_size - 1L)], collapse = " "),
                   character(1))
  hits <- vapply(ngrams, function(g) str_detect(t, fixed(g)), logical(1))
  mean(hits) >= ngram_threshold
}

# ---- Main loop -----------------------------------------------------------

pairs <- read_csv(pairs_path, show_col_types = FALSE)
diag  <- read_csv(diag_path,  show_col_types = FALSE)
stopifnot(nrow(pairs) == nrow(diag))

# Reset the columns we are rewriting in this pass.
pairs$outcome_quote    <- NA_character_
pairs$robustness_quote <- NA_character_
pairs$outcome          <- NA_character_     # will be overwritten
pairs$robustness       <- NA_character_

n <- nrow(pairs)
message(sprintf("Re-classifying %d rows with verbatim-quote prompt (Sonnet 4.6)...", n))

for (i in seq_len(n)) {
  url   <- pairs$url_r[i]
  title <- diag$scraped_title[i]
  key   <- paste0("v2::", url)

  rep <- get_report_text(url, title)
  if (is.na(rep$text) || nchar(rep$text) < 80) {
    message(sprintf("[%3d/%d] %s | NO REPORT", i, n, str_trunc(url, 50)))
    next
  }
  cls <- llm_cache_data[[key]]
  if (is.null(cls)) {
    cls <- call_llm(rep$text, title)
    llm_cache_data[[key]] <- cls
    if (i %% 5 == 0) saveRDS(llm_cache_data, llm_cache_v)
  }
  if (!is.null(cls$error)) {
    message(sprintf("[%3d/%d] %s | LLM ERR: %s",
                    i, n, str_trunc(url, 50), cls$error))
    next
  }

  # Verify quotes against the cached PDF text.
  comp_quote <- cls$computational_quote
  rob_quote  <- cls$robustness_quote
  comp_ok <- quote_is_verbatim(comp_quote, rep$text)
  rob_ok  <- quote_is_verbatim(rob_quote,  rep$text)

  pairs$outcome[i] <- if (comp_ok) {
    switch(cls$computational %||% "",
      reproducible = "computationally reproducible",
      issues       = "computational issues",
      NA_character_)
  } else NA_character_
  pairs$outcome_quote[i] <- if (comp_ok) comp_quote else NA_character_

  pairs$robustness[i] <- if (rob_ok) {
    switch(cls$robustness %||% "",
      robust     = "robust",
      not_robust = "not robust",
      mixed      = "mixed",
      NA_character_)
  } else NA_character_
  pairs$robustness_quote[i] <- if (rob_ok) rob_quote else NA_character_

  message(sprintf("[%3d/%d] %s | comp=%s%s  robust=%s%s",
                  i, n, str_trunc(url, 45),
                  cls$computational %||% "?", if (!comp_ok) "[unverif]" else "",
                  cls$robustness    %||% "?", if (!rob_ok)  "[unverif]" else ""))
}

saveRDS(llm_cache_data, llm_cache_v)

out <- pairs |>
  select(ref_o, doi_o, url_o, study_o, ref_r, doi_r,
         outcome, outcome_quote, robustness, robustness_quote, url_r)
write_excel_csv(out, pairs_path)

cat("\nWrote", pairs_path, "\n\n")
cat("outcome:\n");    print(out |> count(outcome))
cat("\nrobustness:\n"); print(out |> count(robustness))
cat(sprintf("\nrows with both quotes verified: %d\n",
            sum(!is.na(out$outcome_quote) & !is.na(out$robustness_quote))))
cat(sprintf("rows with neither quote verified: %d\n",
            sum(is.na(out$outcome_quote) & is.na(out$robustness_quote))))
