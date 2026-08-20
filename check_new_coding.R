#' Check the coding pass over rows that had no quote, and write the quote file.
#'
#' Verifies that every row in recode_outcomes/new_chunks_*.json comes back
#' exactly once, that the levels are in the codebook vocabularies, that each
#' quote is a contiguous verbatim span of the row's report text, and that the
#' page it cites is the page the quote actually sits on.
#'
#' Writes recode_outcomes/new_row_quotes.csv, which locate_quotes.R reads.
#' Pass a directory name as the first argument to check a different pass
#' (default "new_coding"); with --no-write it only reports.

suppressPackageStartupMessages({
  library(readr); library(dplyr); library(stringr); library(tibble)
  library(purrr); library(jsonlite)
})

args <- commandArgs(trailingOnly = TRUE)
sub_dir  <- if (length(args) >= 1 && !startsWith(args[1], "--")) args[1] else "new_coding"
write_out <- !("--no-write" %in% args)

script_dir <- function() {
  a <- commandArgs(trailingOnly = FALSE)
  fa <- sub("^--file=", "", grep("^--file=", a, value = TRUE))
  if (length(fa) == 1 && nzchar(fa)) return(dirname(normalizePath(fa)))
  getwd()
}
root <- script_dir()
rec  <- file.path(root, "recode_outcomes")

COMP_VALS <- c("computationally reproducible", "computational issues",
               "technical failure", "not checked")
ROB_VALS  <- c("robust", "robustness challenges", "not checked")

fails <- character(0)
chk <- function(ok, msg) if (!isTRUE(ok)) fails <<- c(fails, msg) else cat("ok  ", msg, "\n")

expected <- list.files(rec, pattern = "^new_chunks_\\d+\\.json$", full.names = TRUE) |>
  map_dfr(~ as_tibble(fromJSON(.x))) |> arrange(row)

coded <- list.files(file.path(rec, sub_dir), pattern = "\\.json$", full.names = TRUE) |>
  map_dfr(function(f) {
    x <- fromJSON(f, simplifyDataFrame = FALSE)
    map_dfr(x, function(o) tibble(
      row = as.integer(o$row),
      outcome_computational   = o$outcome_computational %||% NA_character_,
      computational_confidence = o$computational_confidence %||% NA_character_,
      computational_reason    = o$computational_reason %||% NA_character_,
      comp_quote = o$computational_quote %||% NA_character_,
      comp_page  = as.integer(o$computational_page %||% NA_integer_),
      outcome_robustness      = o$outcome_robustness %||% NA_character_,
      robustness_confidence   = o$robustness_confidence %||% NA_character_,
      robustness_reason       = o$robustness_reason %||% NA_character_,
      rob_quote  = o$robustness_quote %||% NA_character_,
      rob_page   = as.integer(o$robustness_page %||% NA_integer_),
      src = basename(f)))
  }) |> arrange(row)

chk(identical(coded$row, expected$row), "every expected row coded exactly once")
chk(!anyDuplicated(coded$row), "no duplicated rows")
chk(all(coded$outcome_computational %in% COMP_VALS), "outcome_computational in vocabulary")
chk(all(coded$outcome_robustness    %in% ROB_VALS),  "outcome_robustness in vocabulary")
chk(all(coded$computational_confidence %in% c("high","medium","low")),
    "computational_confidence in vocabulary")
chk(all(coded$robustness_confidence %in% c("high","medium","low")),
    "robustness_confidence in vocabulary")

# ---- quotes are contiguous verbatim spans of the row's report text --------

norm <- function(x) {
  x <- coalesce(x, "")
  x <- stringi::stri_trans_general(x, "NFKD; Latin-ASCII")
  str_replace_all(str_to_lower(x), "[^a-z0-9]", "")
}

verify_one <- function(row_i, quote, page) {
  if (is.na(quote) || !nzchar(quote)) return(tibble(verbatim = NA, page_ok = NA, marker = NA))
  path <- file.path(root, expected$text_file[expected$row == row_i])
  txt <- read_file(path)
  pages <- str_split(txt, "\\[\\[page \\d+\\]\\]")[[1]][-1]
  tibble(
    verbatim = str_detect(norm(txt), fixed(norm(quote))),
    page_ok  = !is.na(page) && page >= 1 && page <= length(pages) &&
                 str_detect(norm(pages[page]), fixed(norm(quote))),
    marker   = str_detect(quote, "\\[\\[page \\d+\\]\\]")
  )
}

vc <- pmap_dfr(list(coded$row, coded$comp_quote, coded$comp_page), verify_one)
vr <- pmap_dfr(list(coded$row, coded$rob_quote,  coded$rob_page),  verify_one)

chk(all(vc$verbatim %in% c(TRUE, NA)), sprintf("computational quotes verbatim (%d bad)",
                                               sum(vc$verbatim %in% FALSE)))
chk(all(vr$verbatim %in% c(TRUE, NA)), sprintf("robustness quotes verbatim (%d bad)",
                                               sum(vr$verbatim %in% FALSE)))
chk(all(vc$page_ok %in% c(TRUE, NA)), sprintf("computational pages correct (%d bad)",
                                              sum(vc$page_ok %in% FALSE)))
chk(all(vr$page_ok %in% c(TRUE, NA)), sprintf("robustness pages correct (%d bad)",
                                              sum(vr$page_ok %in% FALSE)))
chk(!any(c(vc$marker, vr$marker) %in% TRUE), "no page marker inside a quote")

# A quote is only evidence if it says something; a level with no quote has to be
# `not checked`, which is what the codebook prescribes for silent reports.
chk(all(coded$outcome_computational[is.na(coded$comp_quote)] == "not checked"),
    "computational level is `not checked` wherever there is no quote")
chk(all(coded$outcome_robustness[is.na(coded$rob_quote)] == "not checked"),
    "robustness level is `not checked` wherever there is no quote")

bad <- coded |>
  mutate(comp_verbatim = vc$verbatim, comp_page_ok = vc$page_ok,
         rob_verbatim = vr$verbatim, rob_page_ok = vr$page_ok) |>
  filter(comp_verbatim %in% FALSE | rob_verbatim %in% FALSE |
         comp_page_ok %in% FALSE | rob_page_ok %in% FALSE)
if (nrow(bad)) {
  cat("\nrows failing verification:\n")
  print(bad |> select(row, src, comp_verbatim, comp_page_ok, rob_verbatim, rob_page_ok) |>
          as.data.frame())
}

cat("\n--- outcome_computational ---\n"); print(count(coded, outcome_computational))
cat("\n--- outcome_robustness ---\n");    print(count(coded, outcome_robustness))
cat("quotes: computational", sum(!is.na(coded$comp_quote)),
    "| robustness", sum(!is.na(coded$rob_quote)), "of", nrow(coded), "\n")

if (write_out) {
  write_excel_csv(coded |> select(row, comp_quote, rob_quote),
                  file.path(rec, "new_row_quotes.csv"), na = "")
  cat("\nwrote", file.path(rec, "new_row_quotes.csv"), "\n")
}

cat("\n")
if (length(fails)) { cat("FAILED CHECKS:\n", paste0(" - ", fails, collapse = "\n"), "\n"); quit(status = 1) }
cat("all checks passed\n")
