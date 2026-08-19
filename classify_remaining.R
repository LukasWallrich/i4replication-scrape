#' Classify the i4replication reports that we couldn't tag from the
#' Brodeur "results" sheet. Two new signals per row:
#'
#'   - outcome    : "computationally reproducible" / "computational issues"
#'                  (same vocabulary as the sheet-derived rows)
#'   - robustness : "robust" / "not robust" / "mixed" / "unclear"
#'
#' Method:
#'   1. Locate a report PDF via the OSF API (or follow a URL embedded in
#'      the OSF node description, or fall back to the URL we already
#'      have in the table for non-OSF links).
#'   2. Extract text with pdftools.
#'   3. Ask Claude Haiku 4.5 for a structured classification.
#'
#' Both PDF text and LLM responses are cached so reruns are cheap.

suppressPackageStartupMessages({
  library(readr); library(dplyr); library(stringr); library(tidyr); library(tibble)
  library(httr2); library(jsonlite); library(rlang); library(pdftools)
})

ANTHROPIC_KEY   <- Sys.getenv("ANTHROPIC_API_KEY")
ANTHROPIC_MODEL <- "claude-haiku-4-5-20251001"
USER_AGENT      <- "i4replication-classifier/1.0 (mailto:lukas.wallrich@gmail.com)"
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
pdf_dir    <- file.path(root, "cache", "pdfs")
text_cache <- file.path(root, "cache", "pdf_text.rds")
llm_cache  <- file.path(root, "cache", "llm_classifications.rds")
node_cache <- file.path(root, "cache", "osf_node_meta.rds")
dir.create(pdf_dir, showWarnings = FALSE, recursive = TRUE)

text_cache_data <- if (file.exists(text_cache)) readRDS(text_cache) else list()
llm_cache_data  <- if (file.exists(llm_cache))  readRDS(llm_cache)  else list()
node_cache_data <- if (file.exists(node_cache)) readRDS(node_cache) else list()

# ---- OSF helpers ---------------------------------------------------------

osf_guid <- function(u) str_match(u, "osf\\.io/([a-z0-9]+)")[, 2]

fetch_node_meta <- function(guid) {
  cached <- node_cache_data[[guid]]
  if (!is.null(cached)) return(cached)
  meta <- tryCatch(
    fromJSON(paste0("https://api.osf.io/v2/nodes/", guid, "/"),
             simplifyVector = FALSE),
    error = function(e) NULL
  )
  if (is.null(meta)) {
    fmeta <- tryCatch(
      fromJSON(paste0("https://api.osf.io/v2/files/", guid, "/"),
               simplifyVector = FALSE),
      error = function(e) NULL
    )
    if (!is.null(fmeta)) {
      node_id <- fmeta$data$relationships$target$data$id
      meta <- tryCatch(
        fromJSON(paste0("https://api.osf.io/v2/nodes/", node_id, "/"),
                 simplifyVector = FALSE),
        error = function(e) NULL
      )
      if (!is.null(meta)) meta$resolved_node_id <- node_id
      meta$is_file <- TRUE
      meta$file_guid <- guid
    }
  }
  node_cache_data[[guid]] <<- meta
  meta
}

list_osfstorage_files <- function(node_id) {
  pages <- list()
  url <- paste0("https://api.osf.io/v2/nodes/", node_id,
                "/files/osfstorage/?page%5Bsize%5D=100")
  while (!is.null(url)) {
    d <- tryCatch(fromJSON(url, simplifyVector = FALSE),
                  error = function(e) NULL)
    if (is.null(d)) break
    pages <- c(pages, d$data)
    url <- d$links$`next`
  }
  if (length(pages) == 0) return(tibble(name = character(), kind = character(),
                                        size = integer(), file_guid = character()))
  tibble(
    name      = vapply(pages, function(x) x$attributes$name,  character(1)),
    kind      = vapply(pages, function(x) x$attributes$kind,  character(1)),
    size      = vapply(pages, function(x) as.integer(x$attributes$size %||% NA_integer_), integer(1)),
    file_guid = vapply(pages, function(x) x$attributes$guid %||% "", character(1))
  )
}

# ---- PDF download --------------------------------------------------------

download_pdf <- function(url, dest) {
  if (file.exists(dest) && file.info(dest)$size > 1000) return(TRUE)
  ok <- tryCatch({
    res <- request(url) |>
      req_user_agent(USER_AGENT) |>
      req_timeout(60) |>
      req_perform()
    bytes <- resp_body_raw(res)
    if (length(bytes) < 1000) return(FALSE)
    writeBin(bytes, dest)
    TRUE
  }, error = function(e) FALSE)
  ok
}

# Rank the PDFs in an OSF node folder by how plausibly each is the replication
# report, best first. Documents written by the original authors (a response, a
# reply, a rejoinder) are dropped: they are never the report, and they can be
# larger than the report they answer. Size only separates otherwise equal
# candidates. The caller checks the first page of its pick and can fall through
# to the next candidate, so this returns the whole ranking.
#
# "Comment" is deliberately absent from the response vocabulary: "A comment on
# X" is the standard title of an I4R report.
RESPONSE_PAT <- "response|reply|rejoinder|author.?statement"
REPORT_PAT   <- "report|reproduc|replicat|robustness|i4r|comment"

rank_report_pdfs <- function(files, paper_title = NULL) {
  all_pdfs <- files |>
    filter(kind == "file", grepl("\\.pdf$", name, ignore.case = TRUE)) |>
    mutate(lname = str_to_lower(name))
  pdfs <- all_pdfs |> filter(!str_detect(lname, RESPONSE_PAT))
  # A project whose only PDF carries response wording still gets ranked: the
  # name can mislead ("Reanalysis ... after author response"), and
  # first_page_is_response() settles it.
  if (nrow(pdfs) == 0) pdfs <- all_pdfs
  if (nrow(pdfs) == 0) return(character(0))
  pdfs |>
    mutate(is_report = str_detect(lname, REPORT_PAT)) |>
    arrange(desc(is_report), desc(coalesce(size, 0L))) |>
    pull(file_guid)
}

# A downloaded PDF is the wrong document when its first page reads as a
# response by the original authors.
first_page_is_response <- function(pdf_path) {
  txt <- tryCatch(pdftools::pdf_text(pdf_path)[1], error = function(e) NA_character_)
  if (is.na(txt)) return(FALSE)
  head <- str_to_lower(str_squish(substr(txt, 1, 300)))
  str_detect(head, "^(a )?(response|reply) (to|on)|response to the comment|author.?s? response|: a reply")
}

pick_report_pdf <- function(files, paper_title = NULL) {
  r <- rank_report_pdfs(files, paper_title)
  if (length(r) == 0) return(NULL)
  r[1]
}

# Resolve a RePEc landing page to its underlying econstor.eu PDF URL by
# scraping the page (the PDF link is always shown on the landing page).
resolve_repec_landing <- function(url) {
  txt <- tryCatch(
    request(url) |>
      req_user_agent(USER_AGENT) |>
      req_timeout(20) |>
      req_perform() |>
      resp_body_string(),
    error = function(e) NULL
  )
  if (is.null(txt)) return(NA_character_)
  m <- str_match(txt, "(https?://[^\"' >]+\\.pdf)")
  m[1, 2]
}

# Find external PDF URL from a node description.
extract_external_pdf_url <- function(desc) {
  if (is.null(desc) || !nzchar(desc)) return(character())
  # Direct .pdf URLs.
  pdfs <- str_extract_all(desc, "https?://\\S+?\\.pdf\\b")[[1]]
  # RePEc landing pages — fetch and extract the embedded .pdf link.
  rep_html <- str_extract_all(desc,
    "https?://(?:ideas|econpapers)\\.repec\\.org/\\S+?\\.html?\\b")[[1]]
  rep_pdfs <- character()
  for (h in rep_html) {
    pdf <- resolve_repec_landing(h)
    if (!is.na(pdf) && nzchar(pdf)) rep_pdfs <- c(rep_pdfs, pdf)
  }
  # OSF preprints
  osf_preprints <- str_extract_all(desc,
    "https?://osf\\.io/preprints/osf/[a-z0-9]+/?")[[1]]
  osf_preprint_pdfs <- str_replace(osf_preprints,
    "https?://osf\\.io/preprints/osf/([a-z0-9]+)/?",
    "https://osf.io/download/\\1/")
  # OSF in-text links to file guids (osf.io/<5char>) — last-resort fallback.
  osf_guid_links <- str_extract_all(desc, "https?://osf\\.io/[a-z0-9]+/?")[[1]]
  unique(c(pdfs, rep_pdfs, osf_preprint_pdfs, osf_guid_links))
}

# Find a report PDF for a given URL row. Returns local path to the PDF or NA.
find_report_pdf <- function(url, paper_title = NULL) {
  if (str_detect(url, "github\\.com")) {
    raw <- url |>
      str_replace("github\\.com", "raw.githubusercontent.com") |>
      str_replace("/blob/", "/")
    dest <- file.path(pdf_dir, paste0(digest_url(raw), ".pdf"))
    if (download_pdf(raw, dest)) return(dest)
    return(NA_character_)
  }
  guid <- osf_guid(url)
  if (is.na(guid)) return(NA_character_)

  # 1. If the URL is itself a file guid, download it directly.
  fmeta <- tryCatch(
    fromJSON(paste0("https://api.osf.io/v2/files/", guid, "/"),
             simplifyVector = FALSE),
    error = function(e) NULL
  )
  if (!is.null(fmeta) && identical(fmeta$data$attributes$kind, "file")) {
    dest <- file.path(pdf_dir, paste0(guid, ".pdf"))
    if (download_pdf(paste0("https://osf.io/download/", guid, "/"), dest))
      return(dest)
  }

  # 2. Resolve to a node and try its osfstorage files, best candidate first.
  #    A candidate whose first page reads as an author response is skipped, and
  #    when none survives the search falls through to the description below.
  meta <- fetch_node_meta(guid)
  if (is.null(meta)) return(NA_character_)
  node_id <- meta$resolved_node_id %||% meta$data$id
  files <- list_osfstorage_files(node_id)
  for (pick in rank_report_pdfs(files, paper_title)) {
    dest <- file.path(pdf_dir, paste0(pick, ".pdf"))
    if (!download_pdf(paste0("https://osf.io/download/", pick, "/"), dest)) next
    if (first_page_is_response(dest)) next
    return(dest)
  }

  # 3. Fall back to URLs embedded in the description.
  desc <- meta$data$attributes$description %||% ""
  for (cand in extract_external_pdf_url(desc)) {
    # If the URL is already an OSF download URL or a direct .pdf, download
    # as-is. Otherwise, if it's a plain osf.io/<guid> page, normalise to
    # /download/<guid>/.
    cand_url <- if (str_detect(cand, "osf\\.io/download/") ||
                    str_detect(cand, "\\.pdf($|\\?)")) {
      cand
    } else {
      g_cand <- osf_guid(cand)
      if (!is.na(g_cand) && g_cand != "preprints") {
        paste0("https://osf.io/download/", g_cand, "/")
      } else {
        cand
      }
    }
    name_id <- str_match(cand_url, "osf\\.io/(?:download/)?([a-z0-9]+)")[, 2]
    dest <- file.path(pdf_dir, paste0(coalesce(name_id, digest_url(cand_url)), ".pdf"))
    if (download_pdf(cand_url, dest)) return(dest)
  }
  NA_character_
}

digest_url <- function(u) substr(rlang::hash(u), 1, 12)

# ---- Text extraction -----------------------------------------------------

extract_text <- function(pdf_path) {
  if (is.na(pdf_path) || !file.exists(pdf_path)) return(NA_character_)
  cached <- text_cache_data[[pdf_path]]
  if (!is.null(cached)) return(cached)
  txt <- tryCatch({
    pages <- pdftools::pdf_text(pdf_path)
    paste(pages, collapse = "\n\n")
  }, error = function(e) NA_character_)
  text_cache_data[[pdf_path]] <<- txt
  txt
}

# ---- LLM classification --------------------------------------------------

CLASSIFY_SYSTEM <- "You are reading an i4replication (Institute for Replication) robustness report on a previously published research paper. Reports typically contain (1) a computational reproduction section that re-runs the original code on the original data, and (2) a robustness section that re-estimates the main results under alternative analytical decisions (different specifications, samples, controls, etc.).

Return ONLY a JSON object with these keys, nothing else:

{
  \"computational\": one of \"reproducible\", \"issues\", \"unclear\",
  \"robustness\":   one of \"robust\", \"not_robust\", \"mixed\", \"unclear\",
  \"computational_evidence\": short quote or paraphrase from the report supporting the computational call,
  \"robustness_evidence\": short quote or paraphrase from the report supporting the robustness call
}

Definitions:
- computational \"reproducible\" = re-running the original code on the original data reproduced the original numbers (small rounding / minor coding differences are still 'reproducible'; a missing-but-replaceable file or a fixable bug that was patched still counts as 'reproducible' if the patched run reproduces the results).
- computational \"issues\" = the original code/data did NOT reproduce the original numbers, OR the package was unrunnable / materially incomplete.
- robustness \"robust\" = the main results survive the alternative specifications/samples/decisions tested.
- robustness \"not_robust\" = the main results do not survive (sign flips, loses significance, materially attenuated).
- robustness \"mixed\" = some main results hold and others do not.
- Use \"unclear\" if the report does not commit to an answer or you cannot tell.

Important:
- The report's main author conclusions matter, not isolated qualifiers.
- A report with NO robustness section (only computational reproduction) → robustness=\"unclear\"."

classify_text <- function(key, text, paper_title) {
  if (!is.null(llm_cache_data[[key]])) return(llm_cache_data[[key]])
  if (is.na(text) || !nzchar(text)) {
    out <- list(error = "no_text")
    llm_cache_data[[key]] <<- out
    return(out)
  }

  # Cap text at ~120k chars (~30k tokens) to stay well within context.
  if (nchar(text) > 120000) text <- substr(text, 1, 120000)

  body <- list(
    model = ANTHROPIC_MODEL,
    max_tokens = 600,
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
      req_timeout(120) |>
      req_retry(max_tries = 3, backoff = function(i) 2 * i) |>
      req_perform()
  }, error = function(e) e)
  if (inherits(res, "error")) {
    out <- list(error = conditionMessage(res))
    llm_cache_data[[key]] <<- out
    return(out)
  }
  payload <- resp_body_json(res)
  txt_out <- payload$content[[1]]$text %||% ""
  parsed <- tryCatch(fromJSON(str_extract(txt_out, "\\{[\\s\\S]*\\}")),
                     error = function(e) NULL)
  if (is.null(parsed)) parsed <- list(raw = txt_out, error = "parse_failed")
  llm_cache_data[[key]] <<- parsed
  parsed
}

# ---- Run -----------------------------------------------------------------

pairs <- read_csv(pairs_path, show_col_types = FALSE)
diag  <- read_csv(diag_path,  show_col_types = FALSE)
stopifnot(nrow(pairs) == nrow(diag))

todo_idx <- which(is.na(pairs$outcome))
message(sprintf("Classifying %d rows...", length(todo_idx)))

if (!"robustness" %in% colnames(pairs)) pairs$robustness <- NA_character_

get_report_text <- function(url, title) {
  pdf_path <- find_report_pdf(url, title)
  if (!is.na(pdf_path)) {
    txt <- extract_text(pdf_path)
    if (!is.na(txt) && nchar(txt) >= 500) return(list(text = txt, source = pdf_path))
  }
  # Fall back to OSF node description (some "reports" are just a paragraph).
  guid <- osf_guid(url)
  if (!is.na(guid)) {
    meta <- fetch_node_meta(guid)
    desc <- meta$data$attributes$description %||% ""
    if (nchar(desc) >= 80) return(list(text = desc, source = "osf_description"))
  }
  list(text = NA_character_, source = NA_character_)
}

for (k in seq_along(todo_idx)) {
  i <- todo_idx[k]
  url <- pairs$url_r[i]
  title <- diag$scraped_title[i]
  cache_key <- paste0("v1::", url)

  message(sprintf("[%3d/%d] %s | %s", k, length(todo_idx),
                  url, str_trunc(title, 60)))

  rep <- get_report_text(url, title)
  if (is.na(rep$text) || nchar(rep$text) < 80) {
    message("       no usable report text")
    saveRDS(node_cache_data, node_cache)
    next
  }
  txt <- rep$text
  message(sprintf("       %d chars from %s", nchar(txt), basename(rep$source)))

  cls <- classify_text(cache_key, txt, title)
  if (!is.null(cls$error)) {
    message("       LLM error: ", cls$error)
  } else {
    message(sprintf("       comp=%s  robust=%s",
                    cls$computational %||% "?",
                    cls$robustness    %||% "?"))
    pairs$outcome[i] <- switch(
      cls$computational %||% "",
      reproducible = "computationally reproducible",
      issues       = "computational issues",
      NA_character_
    )
    pairs$robustness[i] <- switch(
      cls$robustness %||% "",
      robust     = "robust",
      not_robust = "not robust",
      mixed      = "mixed",
      NA_character_
    )
  }

  if (k %% 5 == 0 || k == length(todo_idx)) {
    saveRDS(text_cache_data, text_cache)
    saveRDS(llm_cache_data, llm_cache)
    saveRDS(node_cache_data, node_cache)
  }
}

# Also enrich rows that already had outcome from the sheet (those don't get
# robustness from the sheet — populate via the same LLM where possible).
todo_robust <- which(!is.na(pairs$outcome) & is.na(pairs$robustness) &
                       grepl("osf.io|github.com", pairs$url_r, fixed = FALSE))
message(sprintf("\nFilling robustness for %d sheet-derived rows...",
                length(todo_robust)))

for (k in seq_along(todo_robust)) {
  i <- todo_robust[k]
  url <- pairs$url_r[i]
  title <- diag$scraped_title[i]
  cache_key <- paste0("v1::", url)
  message(sprintf("[%3d/%d] %s | %s", k, length(todo_robust),
                  url, str_trunc(title, 60)))

  rep <- get_report_text(url, title)
  if (is.na(rep$text) || nchar(rep$text) < 80) {
    message("       no usable report text"); next
  }
  cls <- classify_text(cache_key, rep$text, title)
  if (!is.null(cls$error)) {
    message("       LLM error: ", cls$error); next
  }
  message(sprintf("       comp=%s  robust=%s",
                  cls$computational %||% "?", cls$robustness %||% "?"))
  pairs$robustness[i] <- switch(
    cls$robustness %||% "",
    robust     = "robust",
    not_robust = "not robust",
    mixed      = "mixed",
    NA_character_
  )
  if (k %% 5 == 0 || k == length(todo_robust)) {
    saveRDS(text_cache_data, text_cache)
    saveRDS(llm_cache_data, llm_cache)
  }
}

saveRDS(text_cache_data, text_cache)
saveRDS(llm_cache_data,  llm_cache)
saveRDS(node_cache_data, node_cache)

# Reorder columns for readable output.
out <- pairs |>
  select(ref_o, doi_o, url_o, study_o, ref_r, doi_r, outcome, robustness, url_r)
write_excel_csv(out, pairs_path)
cat("\nWrote", pairs_path, "\n\n")

cat("Outcome:\n");    print(out |> count(outcome))
cat("\nRobustness:\n"); print(out |> count(robustness))
