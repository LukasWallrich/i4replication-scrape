#' Re-pick the report PDF for every row under the current selection rule and
#' report where the choice differs from the document each row's quotes came
#' from.
#'
#' Selection: drop PDFs whose name reads as a response by the original authors,
#' prefer report-vocabulary names, then size; verify the first page of the pick
#' and fall through to the next candidate when it reads as a response.
#'
#' Runs over the row spine (recode_outcomes/spine.csv), so it also serves as
#' the PDF-discovery step for rows that have no quotes yet: it downloads the
#' picked PDF into cache/pdfs/<file guid>.pdf. Where recode_outcomes/prep.csv
#' already holds a document for a row, the pick is compared against it.
#'
#' Writes recode_outcomes/repick_report_choice.csv. Caches the OSF file
#' listings in cache/osf_file_lists.rds so reruns need no network.

suppressPackageStartupMessages({
  library(readr); library(dplyr); library(stringr); library(purrr)
  library(tibble); library(httr2); library(jsonlite)
})

script_dir <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  fa <- sub("^--file=", "", grep("^--file=", args, value = TRUE))
  if (length(fa) == 1 && nzchar(fa)) return(dirname(normalizePath(fa)))
  getwd()
}
root <- script_dir()
rec  <- file.path(root, "recode_outcomes")
pdf_dir <- file.path(root, "cache", "pdfs")
UA <- "i4replication-repick/1.0 (mailto:lukas.wallrich@gmail.com)"

RESPONSE_PAT <- "response|reply|rejoinder|author.?statement"
REPORT_PAT   <- "report|reproduc|replicat|robustness|i4r|comment"

list_cache_path <- file.path(root, "cache", "osf_file_lists.rds")
list_cache <- if (file.exists(list_cache_path)) readRDS(list_cache_path) else list()

api_get <- function(url) {
  tryCatch(
    request(url) |> req_user_agent(UA) |> req_timeout(40) |>
      req_retry(max_tries = 3, backoff = function(i) 2 * i) |>
      req_perform() |> resp_body_json(simplifyVector = FALSE),
    error = function(e) NULL
  )
}

LIST_COLS <- c("name", "kind", "size", "file_guid", "file_id", "download")

list_node_pdfs <- function(guid) {
  cached <- list_cache[[guid]]
  if (!is.null(cached) && all(LIST_COLS %in% names(cached))) return(cached)
  out <- tibble(name = character(), kind = character(), size = integer(),
                file_guid = character(), file_id = character(), download = character())
  url <- sprintf("https://api.osf.io/v2/nodes/%s/files/osfstorage/?page[size]=100", guid)
  while (!is.null(url)) {
    d <- api_get(url)
    if (is.null(d) || is.null(d$data)) break
    out <- bind_rows(out, tibble(
      name      = map_chr(d$data, ~ .x$attributes$name %||% NA_character_),
      kind      = map_chr(d$data, ~ .x$attributes$kind %||% NA_character_),
      size      = map_int(d$data, ~ as.integer(.x$attributes$size %||% NA_integer_)),
      # A file nobody has opened on osf.io has no guid; its internal id and the
      # download link the API gives are the only way to fetch it.
      file_guid = map_chr(d$data, ~ .x$attributes$guid %||% NA_character_),
      file_id   = map_chr(d$data, ~ .x$id %||% NA_character_),
      download  = map_chr(d$data, ~ .x$links$download %||% NA_character_)
    ))
    url <- d$links$`next`
  }
  list_cache[[guid]] <<- out
  out
}

rank_report_pdfs <- function(files) {
  all_pdfs <- files |>
    filter(kind == "file", grepl("\\.pdf$", name, ignore.case = TRUE)) |>
    mutate(lname = str_to_lower(name))
  pdfs <- all_pdfs |> filter(!str_detect(lname, RESPONSE_PAT))
  # A project whose only PDF carries response wording still gets ranked: the
  # name can mislead ("Reanalysis ... after author response"), and the caller
  # settles it on the first page.
  if (nrow(pdfs) == 0) pdfs <- all_pdfs
  if (nrow(pdfs) == 0) return(pdfs)
  pdfs |>
    mutate(is_report = str_detect(lname, REPORT_PAT)) |>
    arrange(desc(is_report), desc(coalesce(size, 0L)))
}

download_pdf <- function(url, dest) {
  if (file.exists(dest) && file.info(dest)$size > 1000) return(TRUE)
  ok <- tryCatch({
    res <- request(url) |> req_user_agent(UA) |> req_timeout(120) |>
      req_retry(max_tries = 4, backoff = function(i) 3 * i) |> req_perform()
    b <- resp_body_raw(res)
    if (length(b) < 1000) return(FALSE)
    writeBin(b, dest); TRUE
  }, error = function(e) FALSE)
  ok
}

first_page <- function(path) {
  t <- tryCatch(pdftools::pdf_text(path)[1], error = function(e) NA_character_)
  if (is.na(t)) NA_character_ else str_squish(substr(t, 1, 400))
}
reads_as_response <- function(head) {
  if (is.na(head)) return(FALSE)
  str_detect(str_to_lower(head),
             "^(a )?(response|reply) (to|on)|response to the comment|author.?s? response|: a reply")
}

spine <- read_csv(file.path(rec, "spine.csv"), show_col_types = FALSE)

# The document a row's quotes currently come from, where there is one. Rows
# added since the last coding pass have no entry and simply get a pick.
prep_path <- file.path(rec, "prep.csv")
cur_guid <- rep(NA_character_, nrow(spine))
if (file.exists(prep_path)) {
  prep <- read_csv(prep_path, show_col_types = FALSE)
  g <- str_match(basename(coalesce(prep$comp_doc, prep$rob_doc, "")),
                 "^([a-z0-9]{5})\\.pdf$")[, 2]
  cur_guid[prep$row] <- g
}

node_guid <- str_match(spine$url_r, "osf\\.io/([a-z0-9]{5})")[, 2]

res <- vector("list", nrow(spine))
for (i in seq_len(nrow(spine))) {
  g <- node_guid[i]
  if (is.na(g)) { res[[i]] <- tibble(row = spine$row[i], status = "not an OSF url"); next }
  files <- list_node_pdfs(g)
  if (nrow(files) == 0) {
    # A url_r that is itself a file guid has no node listing and no choice to make.
    fm <- api_get(sprintf("https://api.osf.io/v2/files/%s/", g))
    st <- if (!is.null(fm) && identical(fm$data$attributes$kind, "file"))
            "url_r is a file guid" else "no node file listing"
    res[[i]] <- tibble(row = spine$row[i], status = st, node = g); next
  }
  ranked <- rank_report_pdfs(files)
  if (nrow(ranked) == 0) {
    st <- "node holds no PDF"
    res[[i]] <- tibble(row = spine$row[i], status = st, node = g); next
  }
  # verify the pick's first page, falling through when it reads as a response
  pick <- NA_character_; pick_name <- NA_character_; head <- NA_character_
  for (k in seq_len(nrow(ranked))) {
    gg <- coalesce(ranked$file_guid[k], ranked$file_id[k])
    if (is.na(gg)) next
    dl <- coalesce(ranked$download[k], sprintf("https://osf.io/download/%s/", gg))
    dest <- file.path(pdf_dir, paste0(gg, ".pdf"))
    if (!download_pdf(dl, dest)) next
    h <- first_page(dest)
    if (reads_as_response(h)) next
    pick <- gg; pick_name <- ranked$name[k]; head <- h; break
  }
  if (is.na(pick)) {
    res[[i]] <- tibble(row = spine$row[i], status = "all candidates failed to download",
                       node = g); next
  }
  res[[i]] <- tibble(row = spine$row[i], status = "ok",
                     node = g, new_guid = pick, new_name = pick_name,
                     new_first_page = str_trunc(coalesce(head, ""), 160))
  if (i %% 20 == 0) { saveRDS(list_cache, list_cache_path); message(i, " / ", nrow(spine)) }
}
saveRDS(list_cache, list_cache_path)

out <- bind_rows(res) |>
  mutate(cur_guid = cur_guid,
         changed  = !is.na(new_guid) & !is.na(cur_guid) & new_guid != cur_guid,
         cur_unknown = is.na(cur_guid))
write_excel_csv(out, file.path(rec, "repick_report_choice.csv"))

cat("\nstatus:\n"); print(count(out, status))
cat("\nrows whose quotes came from an OSF file guid:", sum(!is.na(cur_guid)), "\n")
cat("choice changes:", sum(out$changed, na.rm = TRUE), "\n\n")
print(out |> filter(changed) |> select(row, node, cur_guid, new_guid, new_name) |> as.data.frame())
