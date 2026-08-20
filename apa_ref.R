#' APA formatting for a replication report's citation.
#'
#' Sourced by extract_refs_from_pdfs.R and fold_new_refs.R so both batches of
#' rows get a `ref_r` in the same shape.

suppressPackageStartupMessages(library(stringr))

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
    # A parenthesised familiar name ("Linxi (Cindy)") is not a given name and
    # would otherwise initialise to "(.".
    given <- str_squish(str_remove_all(given, "\\([^)]*\\)"))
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

