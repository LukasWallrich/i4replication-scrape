#' Prepare the coding input for rows the recode has not seen.
#'
#' For every spine row with no quote of record, take the report PDF chosen by
#' repick_reports.R and write its text to recode_outcomes/new_row_text/<row>.txt
#' with one "[[page N]]" marker per page, so a coder can cite a page and the
#' quote can be located again afterwards. Also writes an index of the rows to
#' code and splits them into chunks for the coding agents.
#'
#' Offline apart from the per-page text extraction, which is cached in
#' cache/pdf_pages.rds alongside the rest of the pipeline.

suppressPackageStartupMessages({
  library(readr); library(dplyr); library(stringr); library(tibble); library(purrr)
})

CHUNKS <- 10

script_dir <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  fa <- sub("^--file=", "", grep("^--file=", args, value = TRUE))
  if (length(fa) == 1 && nzchar(fa)) return(dirname(normalizePath(fa)))
  getwd()
}
root <- script_dir()
rec  <- file.path(root, "recode_outcomes")
txt_dir <- file.path(rec, "new_row_text")
dir.create(txt_dir, showWarnings = FALSE, recursive = TRUE)

spine  <- read_csv(file.path(rec, "spine.csv"), show_col_types = FALSE)
repick <- read_csv(file.path(rec, "repick_report_choice.csv"), show_col_types = FALSE)

todo <- spine |>
  filter(is_new) |>
  left_join(repick |> select(row, status, new_guid, new_name), by = "row")

pages_cache <- file.path(root, "cache", "pdf_pages.rds")
pdf_pages <- if (file.exists(pages_cache)) readRDS(pages_cache) else list()
pdf_path <- function(guid) file.path(root, "cache", "pdfs", paste0(guid, ".pdf"))
page_text <- function(path) {
  if (is.null(pdf_pages[[path]])) {
    pdf_pages[[path]] <<- tryCatch(pdftools::pdf_text(path), error = function(e) character(0))
  }
  pdf_pages[[path]]
}

rows <- vector("list", nrow(todo))
for (i in seq_len(nrow(todo))) {
  r <- todo$row[i]
  guid <- todo$new_guid[i]
  path <- if (is.na(guid)) NA_character_ else pdf_path(guid)
  txt <- if (is.na(path) || !file.exists(path)) character(0) else page_text(path)
  file_out <- file.path(txt_dir, sprintf("%d.txt", r))
  if (length(txt)) {
    write_lines(paste0(sprintf("[[page %d]]\n", seq_along(txt)), txt), file_out)
  } else if (file.exists(file_out)) {
    file.remove(file_out)
  }
  rows[[i]] <- tibble(
    row = r, title = todo$title[i], url_r = todo$url_r[i],
    status = todo$status[i], doc = path %||% NA_character_,
    doc_name = todo$new_name[i], npages = length(txt),
    chars = sum(nchar(txt)),
    text_file = if (length(txt)) file.path("recode_outcomes/new_row_text",
                                           sprintf("%d.txt", r)) else NA_character_
  )
}
saveRDS(pdf_pages, pages_cache)

idx <- bind_rows(rows)
write_excel_csv(idx, file.path(rec, "new_row_index.csv"), na = "")

# Chunk the rows that have text, so the coding agents get comparable workloads.
ok <- idx |> filter(!is.na(text_file))
assign_chunk <- rep(seq_len(CHUNKS), length.out = nrow(ok))
for (k in seq_len(CHUNKS)) {
  part <- ok[assign_chunk == k, ]
  if (!nrow(part)) next
  jsonlite::write_json(part |> select(row, title, url_r, text_file, npages),
                       file.path(rec, sprintf("new_chunks_%d.json", k)),
                       auto_unbox = TRUE, pretty = TRUE)
}

cat(sprintf("rows to code: %d | with report text: %d | without: %d\n",
            nrow(idx), nrow(ok), sum(is.na(idx$text_file))))
cat("median pages:", median(ok$npages), " median chars:", round(median(ok$chars)), "\n")
if (any(is.na(idx$text_file))) {
  cat("\nno usable report text:\n")
  print(idx |> filter(is.na(text_file)) |> select(row, title, url_r, status) |> as.data.frame())
}
cat("\nwrote", file.path(rec, "new_row_index.csv"), "and", CHUNKS, "chunk files\n")
