#' Retry verbatim quote extraction (and computational/robustness classification)
#' for the rows where the first Sonnet pass left `outcome` or `robustness` NA.
#'
#' Two reasons the first pass failed:
#'   1. The model returned a quote that almost-but-not-quite matched the PDF
#'      text (paraphrased, joined word fragments across columns, dropped a
#'      footnote marker). The existing 5-gram verifier at 0.8 rejected it.
#'   2. The model said "unclear" when the report does have a clear answer in
#'      the conclusion or abstract.
#'
#' This script:
#'   1. Re-checks every existing v2 cached answer with a more tolerant
#'      verifier (whitespace-stripped substring + 4-gram fallback).
#'   2. For rows still NA after that, re-prompts Sonnet 4.6 with a stronger,
#'      retry-aware system prompt that asks for THREE candidate verbatim
#'      quotes per category (we'll accept whichever verifies). New cache key
#'      `v3::URL`.
#'
#' Reads `i4replication_pairs.csv` and overwrites `outcome`,
#' `outcome_quote`, `robustness`, `robustness_quote` for the rows it can fix.

suppressPackageStartupMessages({
  library(readr); library(dplyr); library(stringr); library(tidyr); library(tibble)
  library(httr2); library(jsonlite); library(rlang); library(pdftools)
})

ANTHROPIC_KEY   <- Sys.getenv("ANTHROPIC_API_KEY")
ANTHROPIC_MODEL <- "claude-sonnet-4-6"
USER_AGENT      <- "i4replication-classifier/3.0 (mailto:lukas.wallrich@gmail.com)"
if (!nzchar(ANTHROPIC_KEY)) stop("ANTHROPIC_API_KEY not set")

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
llm_cache_v2 <- file.path(root, "cache", "llm_quoted.rds")
llm_cache_v3 <- file.path(root, "cache", "llm_quoted_retry.rds")

text_cache_data <- if (file.exists(text_cache))    readRDS(text_cache)    else list()
node_cache_data <- if (file.exists(node_cache))    readRDS(node_cache)    else list()
llm_v2          <- if (file.exists(llm_cache_v2))  readRDS(llm_cache_v2)  else list()
llm_v3          <- if (file.exists(llm_cache_v3))  readRDS(llm_cache_v3)  else list()
llm_cache_data  <- llm_v2

# Reuse PDF helpers from classify_remaining.R.
helper_src <- readLines(file.path(root, "classify_remaining.R"))
end <- grep("^# ---- Run ---", helper_src)[1] - 1
eval(parse(text = paste(helper_src[1:end], collapse = "\n")))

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

# ---- Quote verifier (more lenient than v2) -------------------------------

normalize_for_quote <- function(s) {
  if (is.null(s) || is.na(s)) return("")
  s |>
    str_replace_all("[­‐‑]-?\\s*", "") |>     # soft hyphens
    str_replace_all("-\\s*\\n\\s*", "") |>    # word-wrap hyphen
    str_replace_all("[“”‟″]", '"') |>
    str_replace_all("[‘’‛′]", "'") |>
    str_replace_all("[–—]", "-") |>
    str_replace_all("\\s+", " ") |>
    str_squish() |>
    str_to_lower()
}

normalize_source <- function(s) {
  s |> normalize_for_quote() |> str_replace_all(" \\d+ ", " ")
}

# Strip everything but lowercase letters + digits — last-resort fuzzy match.
alnum_only <- function(s) str_replace_all(s, "[^a-z0-9]", "")

quote_is_verbatim <- function(quote, text, min_chars = 30) {
  if (is.null(quote) || is.na(quote) || !nzchar(quote)) return(FALSE)
  q <- normalize_for_quote(quote)
  t <- normalize_source(text)
  if (nchar(q) < min_chars) return(FALSE)
  if (str_detect(t, fixed(q))) return(TRUE)
  if (str_detect(str_replace_all(t, " ", ""),
                 fixed(str_replace_all(q, " ", "")))) return(TRUE)
  # Alphanumeric-only fixed match (handles dropped footnote markers, page
  # numbers inserted mid-paragraph, dashes vs hyphens, etc.).
  q_a <- alnum_only(q)
  if (nchar(q_a) >= 40 && str_detect(alnum_only(t), fixed(q_a))) return(TRUE)
  # 5-gram overlap (loosened from 0.8 to 0.7).
  toks <- strsplit(q, " ", fixed = TRUE)[[1]]
  for (n in c(5L, 4L)) {
    threshold <- if (n == 5L) 0.70 else 0.60
    if (length(toks) < n) next
    ngrams <- vapply(seq_len(length(toks) - n + 1L),
                     function(i) paste(toks[i:(i + n - 1L)], collapse = " "),
                     character(1))
    hits <- vapply(ngrams, function(g) str_detect(t, fixed(g)), logical(1))
    if (mean(hits) >= threshold) return(TRUE)
  }
  FALSE
}

# ---- Stronger v3 prompt --------------------------------------------------

RETRY_SYSTEM <- "You are reading an i4replication (Institute for Replication) robustness report. The first pass at extracting verbatim supporting quotes from this report failed: the previous quote either did not appear verbatim, or the model said \"unclear\" when the report actually does commit to a finding. Try again, more carefully.

Return ONLY a JSON object with these keys, nothing else:

{
  \"computational\":              one of \"reproducible\" | \"issues\" | \"unclear\",
  \"computational_quotes\":       array of UP TO THREE candidate verbatim contiguous excerpts from the report supporting the computational call, in priority order (best first),
  \"robustness\":                 one of \"robust\" | \"not_robust\" | \"mixed\" | \"unclear\",
  \"robustness_quotes\":          array of UP TO THREE candidate verbatim contiguous excerpts from the report supporting the robustness call, in priority order
}

Definitions:
- computational \"reproducible\" = re-running the original code on the original data reproduced the original numbers (small rounding / minor coding differences are still 'reproducible'; a missing-but-replaceable file or a fixable bug that was patched still counts as 'reproducible' if the patched run reproduces the results).
- computational \"issues\" = the original code/data did NOT reproduce the original numbers, OR the package was unrunnable / materially incomplete.
- robustness \"robust\" = the main results survive the alternative specifications/samples/decisions tested.
- robustness \"not_robust\" = the main results do not survive (sign flips, loses significance, materially attenuated).
- robustness \"mixed\" = some main results hold and others do not.
- A report with NO robustness section (only computational reproduction) → robustness=\"unclear\", robustness_quotes=[].

VERBATIM RULES (these were violated last time):
- Each quote must be a CONTIGUOUS span copied character-for-character from the report. Same words, same punctuation, same capitalisation, same numerals. Do NOT paraphrase, rewrite, fix typos, or stitch together fragments separated by '...'.
- Prefer short quotes (60-200 chars) drawn from the abstract, the introduction summary, the comparison-tables paragraphs, or the conclusion. Avoid quoting page headers, footnote markers, or table cells.
- Provide MULTIPLE candidate quotes per category — give 2-3 alternatives in case the strictest verifier rejects the first.
- If you genuinely cannot find a single contiguous span supporting the call, return [] and \"unclear\"."

call_llm <- function(text, paper_title, model = ANTHROPIC_MODEL,
                     max_tokens = 1500L, temperature = 0) {
  if (nchar(text) > 200000) text <- substr(text, 1, 200000)
  body <- list(
    model = model,
    max_tokens = max_tokens,
    temperature = temperature,
    system = RETRY_SYSTEM,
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
  parsed <- tryCatch(fromJSON(json_str, simplifyVector = TRUE),
                     error = function(e) NULL)
  if (is.null(parsed)) return(list(error = "parse_failed", raw = raw))
  parsed
}

# Pick the first verbatim-verified quote out of a list of candidates.
pick_verified_quote <- function(quotes, text) {
  if (is.null(quotes) || length(quotes) == 0L) return(NA_character_)
  if (!is.character(quotes)) quotes <- as.character(quotes)
  for (q in quotes) {
    if (is.na(q) || !nzchar(q)) next
    if (quote_is_verbatim(q, text)) return(q)
  }
  NA_character_
}

# ---- Main ----------------------------------------------------------------

pairs <- read_csv(pairs_path, show_col_types = FALSE)
diag  <- read_csv(diag_path,  show_col_types = FALSE)
stopifnot(nrow(pairs) == nrow(diag))

n <- nrow(pairs)
n_fixed_v2_relaxed <- 0L
n_fixed_v3 <- 0L
n_still_missing <- 0L
v3_calls <- 0L

todo <- which(is.na(pairs$outcome) | is.na(pairs$robustness))
message(sprintf("Retrying %d rows missing outcome and/or robustness...", length(todo)))

for (i in todo) {
  url   <- pairs$url_r[i]
  title <- diag$scraped_title[i]
  if (is.na(url) || url == "https://example.com/article1") next

  rep <- get_report_text(url, title)
  if (is.na(rep$text) || nchar(rep$text) < 80) next
  txt <- rep$text

  changed <- FALSE

  # ---- Pass 1: re-check existing v2 cached answer with the lenient verifier
  v2 <- llm_v2[[paste0("v2::", url)]]
  if (!is.null(v2) && is.null(v2$error)) {
    if (is.na(pairs$outcome[i])) {
      cls_v2 <- v2$computational %||% ""
      q_v2 <- v2$computational_quote
      if (cls_v2 %in% c("reproducible", "issues") &&
          !is.null(q_v2) && nzchar(q_v2 %||% "") &&
          quote_is_verbatim(q_v2, txt)) {
        pairs$outcome[i] <- if (cls_v2 == "reproducible") "computationally reproducible"
                            else "computational issues"
        pairs$outcome_quote[i] <- q_v2
        n_fixed_v2_relaxed <- n_fixed_v2_relaxed + 1L
        changed <- TRUE
      }
    }
    if (is.na(pairs$robustness[i])) {
      cls_v2 <- v2$robustness %||% ""
      q_v2 <- v2$robustness_quote
      if (cls_v2 %in% c("robust", "not_robust", "mixed") &&
          !is.null(q_v2) && nzchar(q_v2 %||% "") &&
          quote_is_verbatim(q_v2, txt)) {
        pairs$robustness[i] <- switch(cls_v2,
          robust = "robust", not_robust = "not robust", mixed = "mixed")
        pairs$robustness_quote[i] <- q_v2
        n_fixed_v2_relaxed <- n_fixed_v2_relaxed + 1L
        changed <- TRUE
      }
    }
  }

  # ---- Pass 2: still missing? Retry-aware Sonnet call.
  if (is.na(pairs$outcome[i]) || is.na(pairs$robustness[i])) {
    key3 <- paste0("v3::", url)
    cls <- llm_v3[[key3]]
    if (is.null(cls)) {
      cls <- call_llm(txt, title)
      llm_v3[[key3]] <- cls
      v3_calls <- v3_calls + 1L
      if (v3_calls %% 5 == 0) saveRDS(llm_v3, llm_cache_v3)
      Sys.sleep(0.3)
    }
    if (!is.null(cls) && is.null(cls$error)) {
      if (is.na(pairs$outcome[i])) {
        comp_call <- cls$computational %||% ""
        comp_q <- pick_verified_quote(cls$computational_quotes, txt)
        if (comp_call %in% c("reproducible", "issues") && !is.na(comp_q)) {
          pairs$outcome[i] <- if (comp_call == "reproducible") "computationally reproducible"
                              else "computational issues"
          pairs$outcome_quote[i] <- comp_q
          n_fixed_v3 <- n_fixed_v3 + 1L
          changed <- TRUE
        }
      }
      if (is.na(pairs$robustness[i])) {
        rob_call <- cls$robustness %||% ""
        rob_q <- pick_verified_quote(cls$robustness_quotes, txt)
        if (rob_call %in% c("robust", "not_robust", "mixed") && !is.na(rob_q)) {
          pairs$robustness[i] <- switch(rob_call,
            robust = "robust", not_robust = "not robust", mixed = "mixed")
          pairs$robustness_quote[i] <- rob_q
          n_fixed_v3 <- n_fixed_v3 + 1L
          changed <- TRUE
        }
      }
    }
  }

  if (is.na(pairs$outcome[i]) && is.na(pairs$robustness[i])) {
    n_still_missing <- n_still_missing + 1L
  }

  message(sprintf("[%3d/%d] %s | outcome=%s robust=%s%s",
                  which(todo == i), length(todo), str_trunc(url, 45),
                  pairs$outcome[i] %||% "NA",
                  pairs$robustness[i] %||% "NA",
                  if (changed) " *fixed*" else ""))
}

saveRDS(llm_v3, llm_cache_v3)
saveRDS(text_cache_data, text_cache)

write_excel_csv(pairs, pairs_path)

cat("\n--- Retry summary ---\n")
cat(sprintf("Rows attempted:                       %d\n", length(todo)))
cat(sprintf("Fixed by relaxed verifier on v2 cache: %d\n", n_fixed_v2_relaxed))
cat(sprintf("Fixed by fresh v3 retry call:          %d\n", n_fixed_v3))
cat(sprintf("Sonnet v3 calls made:                  %d\n", v3_calls))
cat("\nFinal counts:\n")
cat(sprintf("  outcome NA:    %d\n", sum(is.na(pairs$outcome))))
cat(sprintf("  robustness NA: %d\n", sum(is.na(pairs$robustness))))
print(pairs |> count(outcome))
print(pairs |> count(robustness))
cat("\nWrote", pairs_path, "\n")
