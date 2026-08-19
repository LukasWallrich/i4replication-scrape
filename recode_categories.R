#' Build the granular prior label set from the coarse one, reading the verbatim
#' quote already on file.
#'
#'   recode_outcomes/prior_labels_coarse.csv  ->  recode_outcomes/prior_labels_granular.csv
#'      outcome / outcome_quote        -> outcome_computation (5 levels) + quote
#'      robustness / robustness_quote  -> outcome_robustness  (4 levels) + quote
#'
#' Both label sets feed the current recode as context (see locate_quotes.R);
#' neither is the published schema.
#'
#' Categories:
#'
#'   outcome_computation:
#'     - "precise"                          numerically identical (or rounding only)
#'     - "minor deviations"                 any beyond-rounding numeric difference,
#'                                          but the same conclusions go through
#'     - "major deviations"                 substantial numeric differences
#'                                          (sign flips, significance changes,
#'                                          headline magnitudes off)
#'     - "uninformative/technical failure"  code/data unrunnable or materially
#'                                          incomplete; reproduction not possible
#'     - "not checked"                      report exists but does not attempt
#'                                          computational reproduction
#'
#'   outcome_robustness:
#'     - "robust"            main results survive the alternative specifications
#'     - "minor challenges"  some specifications wobble; headline conclusions hold
#'     - "major challenges"  substantial subset of main results does not survive
#'     - "not checked"       no robustness section / report does not probe this
#'
#' Sonnet 4.6 is instructed to flag any row it is uncertain about (with a
#' question that points at the definitional ambiguity). Those are printed at
#' the end so we can refine the definitions and re-run.
#'
#' Cache: cache/recode.rds (key = url_r).

suppressPackageStartupMessages({
  library(readr); library(dplyr); library(stringr); library(tibble); library(tidyr)
  library(httr2); library(jsonlite); library(rlang)
})

ANTHROPIC_KEY   <- Sys.getenv("ANTHROPIC_API_KEY")
ANTHROPIC_MODEL <- "claude-sonnet-4-6"
USER_AGENT      <- "i4replication-recoder/1.0 (mailto:lukas.wallrich@gmail.com)"
if (!nzchar(ANTHROPIC_KEY)) stop("ANTHROPIC_API_KEY not set")

script_dir <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  fa <- sub("^--file=", "", grep("^--file=", args, value = TRUE))
  if (length(fa) == 1 && nzchar(fa)) return(dirname(normalizePath(fa)))
  getwd()
}
root <- script_dir()
pairs_path <- file.path(root, "recode_outcomes", "prior_labels_coarse.csv")
diag_path  <- file.path(root, "i4replication_pairs_diagnostics.csv")
cache_path <- file.path(root, "cache", "recode.rds")
recode_cache <- if (file.exists(cache_path)) readRDS(cache_path) else list()

# ---- Sonnet prompt -------------------------------------------------------

RECODE_SYSTEM <- 'You are recoding a previously-extracted summary of an i4replication report into a more granular categorical schema.

You will receive, per row:
  - the report\'s verbatim quote about computational reproduction (may be empty),
  - the report\'s verbatim quote about robustness checks (may be empty),
  - the prior coarse classification we had assigned (informative but NOT authoritative; the quote is the ground truth),
  - the original paper title (for context).

Assign each row TWO categorical values, drawn ONLY from these vocabularies, and base your judgement on what the QUOTE says. Use the prior label only as a sanity check:

outcome_computation (about whether re-running the original code on the original data reproduced the original numbers):
  - "precise"                           numerical results match the published numbers exactly, or differ only by floating-point rounding. Any explicitly mentioned numeric deviation beyond rounding is NOT "precise".
  - "minor deviations"                  the report reproduces the same conclusions but mentions concrete numeric differences beyond rounding (alternative software produced slightly different point estimates, a fixed-bug rerun produces slightly different magnitudes, an off-by-N decimal point estimate, etc.). Sign / significance / qualitative conclusions still hold.
  - "major deviations"                  substantial numerical differences: a sign flips, a result loses (or gains) significance, a headline magnitude changes meaningfully, key tables fail to reproduce.
  - "uninformative/technical failure"   the original code/data could not be run at all (missing files that cannot be supplied, unrunnable software environment, materially incomplete package). Reproduction was not actually attempted because the inputs do not allow it.
  - "not checked"                       the report does not attempt computational reproduction (e.g. a robustness-only commentary, or a systematic-review-style replication). The quote is empty/NA AND there is no evidence in the prior label that any rerun happened.

outcome_robustness (about whether the main results survive alternative specifications, samples, controls, etc. that the report tested):
  - "robust"            the main / headline results survive the alternative specifications the report tested.
  - "minor challenges"  some specifications wobble (different magnitudes, smaller / larger standard errors, sensitivity in a subset of robustness checks) but the headline conclusions still hold and the report reads as confirmatory overall.
  - "major challenges"  a substantial subset of the main results does not survive: sign flips, significance loss in a headline result, material attenuation of the main effect, or the report concludes the original is not robust.
  - "not checked"       the report has no robustness section, OR the quote is empty/NA AND the prior label gave no usable signal.

Output a single JSON object, no surrounding text:

{
  "outcome_computation":  one of the five strings above,
  "outcome_robustness":   one of the four strings above,
  "uncertain":            true | false,
  "uncertainty_reason":   short string explaining what made you uncertain (or empty if uncertain=false),
  "definition_question":  short clarifying question pointing at the definitional ambiguity (or empty if uncertain=false)
}

Mark uncertain=true whenever the quote is genuinely ambiguous between two of the categories above (e.g. a "mixed" robustness quote that could be read either as minor or major challenges; a computational quote that says "we reproduce the results" without committing to whether numbers match exactly). The uncertainty_reason and definition_question will be aggregated and shown to a human so they can refine the category definitions before a final pass.'

call_recoder <- function(comp_quote, rob_quote, prior_outcome, prior_robust, title) {
  user_msg <- sprintf(
    paste0(
      "Original paper title: %s\n\n",
      "Prior outcome label (coarse): %s\n",
      "Prior robustness label (coarse): %s\n\n",
      "Computational reproduction quote (verbatim from report):\n%s\n\n",
      "Robustness quote (verbatim from report):\n%s\n"
    ),
    title %||% "(unknown)",
    prior_outcome %||% "NA",
    prior_robust  %||% "NA",
    if (is.na(comp_quote) || !nzchar(comp_quote %||% "")) "(none)" else comp_quote,
    if (is.na(rob_quote)  || !nzchar(rob_quote %||% ""))  "(none)" else rob_quote
  )
  body <- list(
    model = ANTHROPIC_MODEL,
    max_tokens = 700,
    temperature = 0,
    system = RECODE_SYSTEM,
    messages = list(list(role = "user", content = user_msg))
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

# ---- Run -----------------------------------------------------------------

pairs <- read_csv(pairs_path, show_col_types = FALSE)
diag  <- read_csv(diag_path,  show_col_types = FALSE)
stopifnot(nrow(pairs) == nrow(diag))

n <- nrow(pairs)
out_comp <- character(n)
out_rob  <- character(n)
uncertain_idx <- integer(0)
uncertain_notes <- character(0)
uncertain_qs    <- character(0)

OUTCOME_VALS    <- c("precise", "minor deviations", "major deviations",
                     "uninformative/technical failure", "not checked")
ROBUSTNESS_VALS <- c("robust", "minor challenges", "major challenges", "not checked")

message(sprintf("Recoding %d rows with Sonnet 4.6...", n))

for (i in seq_len(n)) {
  url <- pairs$url_r[i]
  key <- paste0("recode::", url)
  cls <- recode_cache[[key]]
  if (is.null(cls)) {
    cls <- call_recoder(
      pairs$outcome_quote[i], pairs$robustness_quote[i],
      pairs$outcome[i], pairs$robustness[i],
      diag$scraped_title[i]
    )
    recode_cache[[key]] <- cls
    if (i %% 10 == 0) saveRDS(recode_cache, cache_path)
    Sys.sleep(0.2)
  }
  if (!is.null(cls$error)) {
    out_comp[i] <- NA_character_
    out_rob[i]  <- NA_character_
    next
  }
  comp_v <- cls$outcome_computation %||% NA_character_
  rob_v  <- cls$outcome_robustness  %||% NA_character_
  out_comp[i] <- if (comp_v %in% OUTCOME_VALS)    comp_v else NA_character_
  out_rob[i]  <- if (rob_v  %in% ROBUSTNESS_VALS) rob_v  else NA_character_
  if (isTRUE(cls$uncertain)) {
    uncertain_idx   <- c(uncertain_idx, i)
    uncertain_notes <- c(uncertain_notes, cls$uncertainty_reason %||% "")
    uncertain_qs    <- c(uncertain_qs,    cls$definition_question %||% "")
  }
  if (i %% 25 == 0 || i == n) {
    message(sprintf("  %3d / %d", i, n))
  }
}

saveRDS(recode_cache, cache_path)

# ---- Rebuild output CSV --------------------------------------------------

new_pairs <- tibble(
  ref_o   = pairs$ref_o,
  doi_o   = pairs$doi_o,
  url_o   = pairs$url_o,
  study_o = pairs$study_o,
  ref_r   = pairs$ref_r,
  doi_r   = pairs$doi_r,
  outcome_computation       = factor(out_comp, levels = OUTCOME_VALS),
  outcome_computation_quote = pairs$outcome_quote,
  outcome_robustness        = factor(out_rob,  levels = ROBUSTNESS_VALS),
  outcome_robustness_quote  = pairs$robustness_quote,
  url_r   = pairs$url_r
)

write_excel_csv(new_pairs, file.path(root, "recode_outcomes", "prior_labels_granular.csv"))

cat("\n--- Distribution: outcome_computation ---\n")
print(new_pairs |> count(outcome_computation, .drop = FALSE))
cat("\n--- Distribution: outcome_robustness ---\n")
print(new_pairs |> count(outcome_robustness, .drop = FALSE))

# ---- Surface uncertainty -------------------------------------------------

cat(sprintf("\nUncertain rows flagged by Sonnet: %d / %d\n",
            length(uncertain_idx), n))
if (length(uncertain_idx) > 0L) {
  uncertainty_csv <- file.path(root, "i4replication_recode_uncertainty.csv")
  unc <- tibble(
    row = uncertain_idx,
    paper = str_trunc(diag$scraped_title[uncertain_idx], 80),
    url   = pairs$url_r[uncertain_idx],
    outcome_computation = out_comp[uncertain_idx],
    outcome_robustness  = out_rob[uncertain_idx],
    reason   = uncertain_notes,
    question = uncertain_qs,
    outcome_quote    = str_trunc(pairs$outcome_quote[uncertain_idx]    %||% "", 200),
    robustness_quote = str_trunc(pairs$robustness_quote[uncertain_idx] %||% "", 200)
  )
  write_excel_csv(unc, uncertainty_csv)
  cat("Wrote", uncertainty_csv, "\n")

  cat("\n--- 8 sample clarifying questions ---\n")
  show_idx <- head(seq_along(uncertain_idx), 8)
  for (k in show_idx) {
    cat(sprintf("\n[row %d] %s\n", uncertain_idx[k],
                str_trunc(diag$scraped_title[uncertain_idx[k]], 70)))
    cat(sprintf("  comp=%s  rob=%s\n",
                out_comp[uncertain_idx[k]], out_rob[uncertain_idx[k]]))
    cat(sprintf("  reason: %s\n", uncertain_notes[k]))
    cat(sprintf("  Q: %s\n", uncertain_qs[k]))
  }
}

cat("\nWrote", file.path(root, "recode_outcomes", "prior_labels_granular.csv"), "\n")
