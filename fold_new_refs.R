#' Turn the report-title-page extraction for the newly added rows into a
#' `ref_r` citation, so those rows carry the report's own authors rather than
#' the OSF project citation.
#'
#' Input:  recode_outcomes/new_refs/*.json  (row, authors, year, title, confidence)
#' Output: recode_outcomes/new_row_refs.csv (row, ref_r, confidence)
#'         read by build_spine.R for the rows that have no prior labels.

suppressPackageStartupMessages({
  library(readr); library(dplyr); library(tibble); library(purrr); library(jsonlite)
})

script_dir <- function() {
  a <- commandArgs(trailingOnly = FALSE)
  fa <- sub("^--file=", "", grep("^--file=", a, value = TRUE))
  if (length(fa) == 1 && nzchar(fa)) return(dirname(normalizePath(fa)))
  getwd()
}
root <- script_dir()
rec  <- file.path(root, "recode_outcomes")
source(file.path(root, "apa_ref.R"))

spine <- read_csv(file.path(rec, "spine.csv"), show_col_types = FALSE)

ext <- list.files(file.path(rec, "new_refs"), pattern = "\\.json$", full.names = TRUE) |>
  map_dfr(function(f) {
    map_dfr(fromJSON(f, simplifyDataFrame = FALSE), function(o) tibble(
      row        = as.integer(o$row),
      authors    = list(as.character(o$authors %||% character(0))),
      year       = if (is.null(o$year)) NA_integer_ else as.integer(o$year),
      title      = o$title %||% NA_character_,
      confidence = o$confidence %||% NA_character_))
  }) |> arrange(row)

stopifnot(nrow(ext) > 0, !anyDuplicated(ext$row),
          all(ext$row %in% spine$row[spine$is_new]))

# Most of these reports print no date, so a year can only come from PDF metadata
# or the OSF record. `year_on_page` records whether the title page itself
# corroborates it, which is the difference between a cited year and a guess.
idx <- read_csv(file.path(rec, "new_row_index.csv"), show_col_types = FALSE)
title_page <- setNames(
  vapply(idx$text_file, function(f) substr(read_file(file.path(root, f)), 1, 6000),
         character(1)),
  as.character(idx$row))

url <- setNames(spine$url_r, spine$row)
out <- ext |>
  mutate(
    year_on_page = map2_lgl(row, year, function(r, y)
      !is.na(y) && grepl(as.character(y), title_page[[as.character(r)]], fixed = TRUE)),
    ref_r = pmap_chr(list(authors, year, title, url[as.character(row)]),
                     function(a, y, t, u) {
                       if (length(a) == 0 || is.na(y) || is.na(t) || !nzchar(t))
                         return(NA_character_)
                       format_apa_ref(a, y, t, u)
                     })) |>
  select(row, ref_r, confidence, year_on_page)

write_excel_csv(out, file.path(rec, "new_row_refs.csv"), na = "")
cat(sprintf("rows: %d | with a citation: %d | low confidence: %d | year printed on the title page: %d\n",
            nrow(out), sum(!is.na(out$ref_r)), sum(out$confidence == "low", na.rm = TRUE),
            sum(out$year_on_page & !is.na(out$ref_r))))
if (any(is.na(out$ref_r)))
  print(out |> filter(is.na(ref_r)) |> as.data.frame())
cat("wrote", file.path(rec, "new_row_refs.csv"), "\n")
