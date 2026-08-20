#' Build a FReD-style table from the verified i4replication scrape.
#'
#' Output columns (only the four marked * are populated; the rest are
#' empty placeholders the downstream pipeline expects):
#'   ref_o*   - APA reference of the original paper
#'   doi_o*   - DOI of the original paper (Crossref)
#'   url_o    - empty
#'   study_o  - empty
#'   ref_r*   - APA reference of the replication report (from OSF)
#'   doi_r    - empty
#'   url_r*   - URL of the replication report
#'
#' For each scraped row we ask Crossref for the original paper using the
#' title plus a journal-name filter (the i4replication "journal" field is
#' an abbreviation, so a small lookup table maps those to full Crossref
#' container-title strings). Crossref usually returns the published
#' version as the top hit when the journal filter is set; we then fetch
#' an APA string from the Crossref `transform` endpoint.
#'
#' Writes i4replication_pairs_base.csv — the bibliographic base table, one row
#' per scraped report in scrape order. The outcome columns are added later by
#' apply_recode.R, which writes i4replication_pairs.csv.
#'
#' Both lookups are cached. Reruns are cheap.

suppressPackageStartupMessages({
  library(readr); library(dplyr); library(stringr)
  library(httr2); library(jsonlite); library(stringdist); library(tibble)
  library(purrr); library(tidyr)
})

USER_AGENT <- "i4replication-table-builder/1.0 (mailto:lukas.wallrich@gmail.com)"

JOURNAL_MAP <- c(
  "AER"                    = "American Economic Review",
  "AER: Insights"          = "American Economic Review: Insights",
  "AEJ: Applied"           = "American Economic Journal: Applied Economics",
  "AEJ: Econ Policy"       = "American Economic Journal: Economic Policy",
  "AEJ: Macro"             = "American Economic Journal: Macroeconomics",
  "AEJ: Micro"             = "American Economic Journal: Microeconomics",
  "EJ"                     = "The Economic Journal",
  "JPE"                    = "Journal of Political Economy",
  "QJE"                    = "The Quarterly Journal of Economics",
  "Restud"                 = "The Review of Economic Studies",
  "Restat"                 = "The Review of Economics and Statistics",
  "JOP"                    = "The Journal of Politics",
  "AJPS"                   = "American Journal of Political Science",
  "APSR"                   = "American Political Science Review",
  "Nature Human Behaviour" = "Nature Human Behaviour",
  "Psychological Science"  = "Psychological Science"
)

# ---- Locate paths ---------------------------------------------------------

script_dir <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  fa <- sub("^--file=", "", grep("^--file=", args, value = TRUE))
  if (length(fa) == 1 && nzchar(fa)) return(dirname(normalizePath(fa)))
  getwd()
}

root      <- script_dir()
csv_in    <- file.path(root, "i4replication_reports_checked.csv")
csv_out   <- file.path(root, "i4replication_pairs_base.csv")
cache_dir <- file.path(root, "cache")
crossref_cache_path <- file.path(cache_dir, "crossref_originals.rds")
apa_cache_path      <- file.path(cache_dir, "crossref_apa.rds")
osf_citations_path  <- file.path(cache_dir, "osf_citations.rds")
dir.create(cache_dir, showWarnings = FALSE, recursive = TRUE)

load_cache <- function(p) if (file.exists(p)) readRDS(p) else list()
save_cache <- function(x, p) saveRDS(x, p)

cr_cache  <- load_cache(crossref_cache_path)
apa_cache <- load_cache(apa_cache_path)
osf_cache <- load_cache(osf_citations_path)

# ---- Helpers --------------------------------------------------------------

normalize <- function(s) {
  if (is.na(s)) return("")
  s |> str_to_lower() |> str_replace_all("[^a-z0-9 ]+", " ") |> str_squish()
}

# Resolve original paper: title (+ optional journal filter) -> first acceptable Crossref hit.
# An "acceptable" hit needs (a) Jaro-Winkler title similarity >= 0.85, and
# (b) item title NOT prefixed "Reproduction"/"Replication" (those are reports of replications).
resolve_original <- function(title, journal_full) {
  req <- request("https://api.crossref.org/works") |>
    req_user_agent(USER_AGENT) |>
    req_url_query(`query.bibliographic` = title, rows = 7)
  if (!is.na(journal_full) && nzchar(journal_full)) {
    req <- req |> req_url_query(`query.container-title` = journal_full)
  }
  res <- tryCatch(req |> req_perform() |> resp_body_json(),
                  error = function(e) NULL)
  if (is.null(res)) return(list(doi = NA_character_, item_title = NA_character_,
                                journal_match = NA_character_, score = NA_real_,
                                fallback_used = FALSE))

  items <- res$message$items
  pick <- function(items) {
    for (it in items) {
      ti <- paste(unlist(it$title), collapse = " ")
      if (str_detect(ti, "(?i)^\\s*(Codes\\s+for\\s+)?(Reproduction|Replication)\\b")) next
      sim <- 1 - stringdist(normalize(title), normalize(ti), method = "jw", p = 0.1)
      if (sim >= 0.85) {
        return(list(doi = it$DOI %||% NA_character_,
                    item_title = ti,
                    journal_match = paste(unlist(it$`container-title`), collapse = " "),
                    score = sim,
                    fallback_used = FALSE))
      }
    }
    NULL
  }
  out <- pick(items)
  # Retry without journal filter if nothing acceptable came back.
  if (is.null(out) && !is.na(journal_full) && nzchar(journal_full)) {
    res2 <- tryCatch(
      request("https://api.crossref.org/works") |>
        req_user_agent(USER_AGENT) |>
        req_url_query(`query.bibliographic` = title, rows = 10) |>
        req_perform() |> resp_body_json(),
      error = function(e) NULL
    )
    if (!is.null(res2)) {
      out <- pick(res2$message$items)
      if (!is.null(out)) out$fallback_used <- TRUE
    }
  }
  if (is.null(out)) return(list(doi = NA_character_, item_title = NA_character_,
                                journal_match = NA_character_, score = NA_real_,
                                fallback_used = FALSE))
  out
}

apa_from_doi <- function(doi) {
  if (is.na(doi)) return(NA_character_)
  url <- paste0("https://api.crossref.org/works/", doi,
                "/transform/text/x-bibliography")
  res <- tryCatch(
    request(url) |>
      req_user_agent(USER_AGENT) |>
      req_headers(Accept = "text/x-bibliography; style=apa") |>
      req_perform(),
    error = function(e) NULL
  )
  if (is.null(res)) return(NA_character_)
  body <- resp_body_string(res) |> str_squish()
  if (!nzchar(body)) NA_character_ else body
}

# ---- Run ------------------------------------------------------------------

d <- read_csv(csv_in, show_col_types = FALSE)

d <- d |> mutate(journal_full = unname(JOURNAL_MAP[journal]))

resolve_one <- function(i) {
  key <- paste0(d$title[i], "||", d$journal_full[i] %||% "")
  hit <- cr_cache[[key]]
  if (is.null(hit)) {
    hit <- resolve_original(d$title[i], d$journal_full[i])
    cr_cache[[key]] <<- hit
    if (i %% 10 == 0) save_cache(cr_cache, crossref_cache_path)
    Sys.sleep(0.25)
  }
  hit
}

message(sprintf("Resolving %d originals via Crossref (cached: %d)...",
                nrow(d), length(cr_cache)))
hits <- vector("list", nrow(d))
for (i in seq_len(nrow(d))) {
  hits[[i]] <- resolve_one(i)
  if (i %% 25 == 0 || i == nrow(d)) message(sprintf("  %3d / %d", i, nrow(d)))
}
save_cache(cr_cache, crossref_cache_path)

d$doi_o          <- vapply(hits, function(x) x$doi %||% NA_character_, character(1))
d$cr_item_title  <- vapply(hits, function(x) x$item_title %||% NA_character_, character(1))
d$cr_journal     <- vapply(hits, function(x) x$journal_match %||% NA_character_, character(1))
d$cr_score       <- vapply(hits, function(x) x$score %||% NA_real_, numeric(1))
d$cr_fallback    <- vapply(hits, function(x) isTRUE(x$fallback_used), logical(1))

# APA for each unique DOI
unique_dois <- unique(na.omit(d$doi_o))
todo <- setdiff(unique_dois, names(apa_cache))
message(sprintf("Fetching %d APA refs (cached: %d)...",
                length(todo), length(apa_cache)))
for (i in seq_along(todo)) {
  apa_cache[[todo[i]]] <- apa_from_doi(todo[i])
  if (i %% 20 == 0) save_cache(apa_cache, apa_cache_path)
  Sys.sleep(0.2)
}
save_cache(apa_cache, apa_cache_path)

d$ref_o <- vapply(d$doi_o, function(x) {
  if (is.na(x)) NA_character_ else (apa_cache[[x]] %||% NA_character_)
}, character(1))

# ref_r from OSF citation cache (already populated for the original URLs we
# scraped). The 14 AER-Robustness-Project rows now point at paper-specific
# file guids (e.g. osf.io/hpd8s/) that aren't in the cache yet — fetch them
# now (the file's "citation/apa/" returns the umbrella project's citation,
# which is what the report is hosted under).
needs_osf <- str_detect(d$url, "^https?://osf\\.io/") &
  vapply(d$url, function(u) {
    v <- osf_cache[[u]]; is.null(v) || length(v) == 0 || is.na(v)
  }, logical(1))

# Vendor-light: only attempt the simplest (node) endpoint here — file guids
# 404 at /nodes/ but their parent project has the citation we want, so try
# /files/<guid>/ to find the parent node id and then fetch the node citation.
fetch_file_or_node_citation <- function(url) {
  m <- str_match(url, "^https?://osf\\.io/([a-z0-9]{4,})")[, 2]
  if (is.na(m)) return(NA_character_)
  apa <- tryCatch(
    fromJSON(paste0("https://api.osf.io/v2/nodes/", m, "/citation/apa/"),
             simplifyVector = FALSE)$data$attributes$citation,
    error = function(e) NULL
  )
  if (!is.null(apa)) return(apa)
  # File guid → walk to its parent node via relationships.target.
  fmeta <- tryCatch(
    fromJSON(paste0("https://api.osf.io/v2/files/", m, "/"),
             simplifyVector = FALSE),
    error = function(e) NULL
  )
  if (is.null(fmeta)) return(NA_character_)
  node_id <- fmeta$data$relationships$target$data$id
  if (is.null(node_id)) return(NA_character_)
  tryCatch(
    fromJSON(paste0("https://api.osf.io/v2/nodes/", node_id, "/citation/apa/"),
             simplifyVector = FALSE)$data$attributes$citation,
    error = function(e) NA_character_
  )
}

if (any(needs_osf)) {
  message(sprintf("Fetching %d additional OSF citations for replaced URLs...", sum(needs_osf)))
  for (u in unique(d$url[needs_osf])) {
    osf_cache[[u]] <- fetch_file_or_node_citation(u)
    Sys.sleep(0.3)
  }
  saveRDS(osf_cache, osf_citations_path)
}

d$ref_r <- vapply(d$url, function(u) {
  v <- osf_cache[[u]]
  if (is.null(v) || length(v) == 0 || is.na(v)) NA_character_ else as.character(v) |> str_squish()
}, character(1))

# Retry missing original DOIs using the OSF-extracted "true" title (parsed
# from each replication report's APA citation in check_osf_citations.R) —
# helpful when the i4replication listing uses a renamed/abbreviated title.
checked <- read_csv(csv_in, show_col_types = FALSE)
d$osf_title_alt <- checked$osf_title

retry_idx <- which(is.na(d$doi_o) & !is.na(d$osf_title_alt) &
                     d$osf_title_alt != d$title)
if (length(retry_idx) > 0) {
  message(sprintf("Retrying %d missing originals using OSF-extracted titles...",
                  length(retry_idx)))
  for (i in retry_idx) {
    key <- paste0(d$osf_title_alt[i], "||", d$journal_full[i] %||% "")
    hit <- cr_cache[[key]]
    if (is.null(hit)) {
      hit <- resolve_original(d$osf_title_alt[i], d$journal_full[i])
      cr_cache[[key]] <- hit
      Sys.sleep(0.3)
    }
    if (!is.na(hit$doi)) {
      d$doi_o[i]         <- hit$doi
      d$cr_item_title[i] <- hit$item_title
      d$cr_journal[i]    <- hit$journal_match
      d$cr_score[i]      <- hit$score
      d$cr_fallback[i]   <- isTRUE(hit$fallback_used)
      if (is.null(apa_cache[[hit$doi]])) {
        apa_cache[[hit$doi]] <- apa_from_doi(hit$doi)
        Sys.sleep(0.2)
      }
      d$ref_o[i] <- apa_cache[[hit$doi]] %||% NA_character_
    }
  }
  save_cache(cr_cache,  crossref_cache_path)
  save_cache(apa_cache, apa_cache_path)
}

# ---- Hand-supplied DOIs ---------------------------------------------------

# Crossref's bibliographic search misses a few originals whose DOI is not in
# doubt (typographic apostrophes in the title are one cause).
# recode_outcomes/doi_o_overrides.csv carries those, keyed on the report URL.
ovr_path <- file.path(root, "recode_outcomes", "doi_o_overrides.csv")
if (file.exists(ovr_path)) {
  ovr <- read_csv(ovr_path, show_col_types = FALSE)
  hit <- 0L
  for (k in seq_len(nrow(ovr))) {
    idx <- which(d$url == ovr$url_r[k])
    # Exactly one target, so a typo in the URL fails here rather than silently
    # doing nothing or rewriting several rows at once.
    stopifnot(length(idx) == 1)
    if (is.null(apa_cache[[ovr$doi_o[k]]])) {
      apa_cache[[ovr$doi_o[k]]] <- apa_from_doi(ovr$doi_o[k])
      Sys.sleep(0.2)
    }
    d$doi_o[idx]         <- ovr$doi_o[k]
    d$ref_o[idx]         <- apa_cache[[ovr$doi_o[k]]] %||% NA_character_
    d$cr_item_title[idx] <- NA_character_
    d$cr_score[idx]      <- NA_real_
    hit <- hit + length(idx)
  }
  save_cache(apa_cache, apa_cache_path)
  cat(sprintf("hand-supplied DOIs applied: %d rows\n", hit))
}

# ---- Build output table ---------------------------------------------------

out <- tibble(
  ref_o   = d$ref_o,
  doi_o   = d$doi_o,
  url_o   = NA_character_,
  study_o = NA_character_,
  ref_r   = d$ref_r,
  doi_r   = NA_character_,
  url_r   = d$url
)

# Diagnostics
diag <- d |>
  transmute(post_id, journal,
            scraped_title = title,
            cr_item_title, cr_journal, cr_score, cr_fallback,
            doi_o, ref_o = str_trunc(replace_na(ref_o, ""), 120),
            ref_r = str_trunc(replace_na(d$ref_r, ""), 120),
            url_r = url)

write_excel_csv(out,  csv_out)
write_excel_csv(diag, file.path(root, "i4replication_pairs_diagnostics.csv"))

cat(sprintf("\nRows total: %d\n", nrow(out)))
cat(sprintf("  with doi_o: %d\n", sum(!is.na(out$doi_o))))
cat(sprintf("  with ref_o: %d\n", sum(!is.na(out$ref_o))))
cat(sprintf("  with ref_r: %d\n", sum(!is.na(out$ref_r))))
cat(sprintf("  cr fallback (no journal match): %d\n", sum(d$cr_fallback)))
cat(sprintf("  no original DOI found: %d\n", sum(is.na(out$doi_o))))

cat("\nWrote", csv_out, "\n")
cat("Wrote", file.path(root, "i4replication_pairs_diagnostics.csv"), "\n")
