#' For every OSF link in the scraped i4replication report list, retrieve
#' the OSF-side APA citation and check whether it matches the title that
#' i4replication.org claims the report is replicating. The citations
#' returned by the OSF API typically follow:
#'
#'   "<authors>. (<date>). Reproduction of \"<original title>\". Retrieved..."
#'
#' so we can pull the quoted title and fuzzy-match it against the
#' scraped title to flag mis-pointed links.
#'
#' Output: `i4replication_reports_checked.csv` with the citation, the
#' extracted OSF title, a similarity score, and a `flag` column.
#'
#' Citations are cached to `cache/osf_citations.rds` so reruns are cheap.

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(stringr)
  library(stringdist)
  library(tibble)
  library(jsonlite)
})

# ---- Vendored from fred_data/R/osf_citation.R ----------------------------
# Slightly hardened: returns a list(apa=, bib=) and never errors on a
# single bad URL; original lives at
#   /Users/lukaswallrich/Documents/Coding/fred_data/R/osf_citation.R

# Pull the guid out of any osf.io URL (handles trailing /files/..., /overview, etc.)
osf_guid <- function(url) {
  m <- str_match(url, "^https?://osf\\.io/([a-z0-9]{4,})")
  m[, 2]
}

generate_osf_citation <- function(url, format = c("apa", "bibtex", "both_tibble")) {
  format <- match.arg(format)
  res <- tryCatch({
    id <- osf_guid(url)
    if (is.na(id)) stop("could not parse osf guid from ", url)
    out <- suppressWarnings(try(
      fromJSON(paste0("https://api.osf.io/v2/nodes/", id, "/citation/apa/")),
      silent = TRUE
    ))
    if (inherits(out, "try-error")) {
      # Fall back: maybe a registration or preprint guid.
      out <- suppressWarnings(try(
        fromJSON(paste0("https://api.osf.io/v2/registrations/", id, "/citation/apa/")),
        silent = TRUE
      ))
    }
    if (inherits(out, "try-error")) {
      out <- fromJSON(paste0("https://api.osf.io/v2/preprints/", id, "/citation/apa/"))
    }
    bib <- if (format != "apa") {
      fromJSON(paste0("https://api.osf.io/v2/nodes/", id, "/citation/bibtex/"))$data$attributes$citation
    } else NA_character_
    list(apa = out$data$attributes$citation, bib = bib)
  }, error = function(e) list(apa = NA_character_, bib = NA_character_))
  if (format == "both_tibble") return(tibble(url = url, apa = res$apa, bibtex = res$bib))
  if (format == "apa") res$apa else res$bib
}

# ---- Helpers --------------------------------------------------------------

normalize_title <- function(s) {
  out <- s |>
    str_to_lower() |>
    str_replace_all("[^a-z0-9 ]+", " ") |>
    str_squish()
  out[is.na(s)] <- NA_character_
  out
}

# Extract the replicated paper's title from an OSF citation. Vectorized.
# Handles the variants we've seen on i4replication-linked OSF nodes:
#   "Authors. (Date). Reproduction of \"Title\". Retrieved..."
#   "Authors. (Date). Replication and Response: \"Title\". Retrieved..."
#   "Authors. (Date). Reproduction: Title. Retrieved..."
#   "Authors. (Date). Title. Retrieved..."
extract_quoted_title <- function(citation) {
  # Prefer a quoted segment if there is one (ASCII or curly quotes).
  quoted <- str_match(citation, '["“]([^"”]+)["”]')[, 2]

  # Otherwise: drop the "<authors>. (<date>)." prefix and any trailing
  # "Retrieved from ..." or "https://..." suffix, then strip leading
  # "Reproduction"/"Replication" framing.
  body <- str_match(citation, "\\)\\.\\s*(.*?)\\.?\\s*(?:Retrieved\\s+from|https?://)")[, 2]
  # If neither suffix is present, take everything after ").".
  no_suffix <- is.na(body)
  if (any(no_suffix)) {
    body[no_suffix] <- str_match(citation[no_suffix], "\\)\\.\\s*(.+?)\\s*$")[, 2] |>
      str_replace("\\.$", "")
  }
  body <- body |>
    str_replace("^(Reproduction(\\s+and\\s+Response)?|Replication(\\s+and\\s+Response)?)\\s*(of|:)\\s*", "") |>
    str_replace_all('^["“]|["”]$', "") |>
    str_trim()
  body[!nzchar(body)] <- NA_character_

  ifelse(!is.na(quoted), quoted, body)
}

# ---- Locate inputs / outputs relative to the script ----------------------

script_dir <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  file_arg <- sub("^--file=", "", grep("^--file=", args, value = TRUE))
  if (length(file_arg) == 1 && nzchar(file_arg)) return(dirname(normalizePath(file_arg)))
  sourced <- tryCatch(sys.frame(1)$ofile, error = function(e) NULL)
  if (!is.null(sourced) && nzchar(sourced)) return(dirname(normalizePath(sourced)))
  getwd()
}

root      <- script_dir()
in_path   <- file.path(root, "i4replication_reports.csv")
out_path  <- file.path(root, "i4replication_reports_checked.csv")
cache_dir <- file.path(root, "cache")
cache_path<- file.path(cache_dir, "osf_citations.rds")

dir.create(cache_dir, showWarnings = FALSE, recursive = TRUE)

reports <- read_csv(in_path, show_col_types = FALSE)

# ---- Fetch citations (with cache) ----------------------------------------

cache <- if (file.exists(cache_path)) readRDS(cache_path) else list()

is_osf <- str_detect(reports$url, "^https?://osf\\.io/")
osf_urls <- unique(reports$url[is_osf])
todo <- setdiff(osf_urls, names(cache))

if (length(todo) > 0) {
  message(sprintf("Fetching %d OSF citations (cached: %d)...",
                  length(todo), length(cache)))
  for (i in seq_along(todo)) {
    u <- todo[i]
    cache[[u]] <- generate_osf_citation(u, "apa")
    if (i %% 10 == 0 || i == length(todo)) {
      message(sprintf("  %3d / %d  %s", i, length(todo), u))
      saveRDS(cache, cache_path)  # checkpoint
    }
    Sys.sleep(0.3)
  }
  saveRDS(cache, cache_path)
} else {
  message("All OSF URLs already cached.")
}

# ---- Score relevance ------------------------------------------------------

lookup_citation <- function(u, in_osf) {
  if (!in_osf) return(NA_character_)
  v <- cache[[u]]
  if (is.null(v) || length(v) == 0) NA_character_ else as.character(v)
}

reports <- reports |>
  mutate(
    osf_citation   = mapply(lookup_citation, url, is_osf, USE.NAMES = FALSE),
    osf_title      = extract_quoted_title(osf_citation),
    title_norm     = normalize_title(title),
    osf_title_norm = normalize_title(osf_title),
    # Jaro-Winkler similarity (1 = identical). Word-level coverage is also
    # useful — what fraction of the scraped title's words appear in the OSF
    # title — because OSF sometimes truncates or appends "(replication)".
    sim_jw = ifelse(
      !is.na(osf_title_norm) & nzchar(osf_title_norm),
      1 - stringdist(title_norm, osf_title_norm, method = "jw", p = 0.1),
      NA_real_
    ),
    word_coverage = mapply(function(a, b) {
      if (is.na(a) || is.na(b) || !nzchar(a) || !nzchar(b)) return(NA_real_)
      wa <- unique(str_split(a, " ", simplify = TRUE)[1, ])
      wb <- unique(str_split(b, " ", simplify = TRUE)[1, ])
      wa <- wa[nchar(wa) > 2]   # ignore stop-ish tokens
      if (length(wa) == 0) return(NA_real_)
      mean(wa %in% wb)
    }, title_norm, osf_title_norm),
    flag = case_when(
      !is_osf                                ~ "non_osf_url",
      is.na(osf_citation)                    ~ "osf_lookup_failed",
      is.na(osf_title)                       ~ "no_quoted_title_in_citation",
      sim_jw >= 0.90 | word_coverage >= 0.80 ~ "ok",
      sim_jw >= 0.75 | word_coverage >= 0.60 ~ "review",
      TRUE                                   ~ "mismatch"
    )
  ) |>
  select(-title_norm, -osf_title_norm)

# ---- Report --------------------------------------------------------------

flag_summary <- reports |> count(flag, sort = TRUE)
message("Flag summary:")
print(flag_summary)

write_excel_csv(reports, out_path)
message("Wrote ", out_path)

mismatches <- reports |>
  filter(flag %in% c("mismatch", "review", "osf_lookup_failed", "no_quoted_title_in_citation")) |>
  select(post_id, flag, sim_jw, word_coverage, title, osf_title, url)

if (nrow(mismatches) > 0) {
  message(sprintf("\nSuspect rows (%d):", nrow(mismatches)))
  print(mismatches, n = nrow(mismatches), width = Inf)
}
