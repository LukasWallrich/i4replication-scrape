#' Checks on i4replication_pairs.csv: schema, level vocabularies, quote
#' integrity, carried-over columns, and an independent re-search of every cited
#' page in the cached PDF text. Also reports agreement between the coding pass
#' (recode_outcomes/results) and the blind verification pass
#' (recode_outcomes/verify), writing the disagreements to a CSV.

suppressPackageStartupMessages({
  library(readr); library(dplyr); library(stringr); library(purrr)
  library(tibble); library(jsonlite)
})

script_dir <- function() {
  args <- commandArgs(trailingOnly = FALSE)
  fa <- sub("^--file=", "", grep("^--file=", args, value = TRUE))
  if (length(fa) == 1 && nzchar(fa)) return(dirname(normalizePath(fa)))
  getwd()
}
root <- script_dir()
rec  <- file.path(root, "recode_outcomes")

out  <- read_csv(file.path(root, "i4replication_pairs.csv"), show_col_types = FALSE)
base <- read_csv(file.path(rec, "spine.csv"), show_col_types = FALSE)
prep <- read_csv(file.path(rec, "prep.csv"), show_col_types = FALSE)
N <- nrow(base)

fails <- character(0)
chk <- function(ok, msg) if (!isTRUE(ok)) fails <<- c(fails, msg) else cat("ok  ", msg, "\n")

expected <- c("ref_o","doi_o","url_o","study_o","ref_r","doi_r",
              "outcome_computational","outcome_computational_quote",
              "out_quote_computational_source","outcome_robustness",
              "outcome_robustness_quote","out_quote_robust_source","url_r")
chk(identical(names(out), expected), "column names and order match the spec")
chk(nrow(out) == N, sprintf("%d rows", N))
chk(nrow(prep) == N && all(prep$row == seq_len(N)),
    sprintf("prep.csv is rows 1..%d in order", N))
chk(identical(prep$url_r, base$url_r), "prep.csv is aligned with the spine")

COMP_VALS <- c("computationally reproducible","computational issues","technical failure","not checked")
ROB_VALS  <- c("robust","robustness challenges","not checked")
chk(all(out$outcome_computational %in% COMP_VALS), "outcome_computational values in vocabulary")
chk(all(out$outcome_robustness    %in% ROB_VALS),  "outcome_robustness values in vocabulary")
chk(!any(is.na(out$outcome_computational)), "no missing outcome_computational")
chk(!any(is.na(out$outcome_robustness)),    "no missing outcome_robustness")

# url_r and ref_r may differ on the rows listed in report_link_overrides.csv.
link_path <- file.path(rec, "report_link_overrides.csv")
lnk_rows <- if (file.exists(link_path))
  read_csv(link_path, show_col_types = FALSE)$row else integer(0)
for (v in c("ref_o","doi_o","url_o","study_o","doi_r")) {
  chk(identical(out[[v]], base[[v]]), sprintf("column %s carried over unchanged", v))
}
for (v in c("ref_r","url_r")) {
  keep <- setdiff(seq_len(nrow(out)), lnk_rows)
  chk(identical(out[[v]][keep], base[[v]][keep]),
      sprintf("column %s unchanged except on link-override rows", v))
}
chk(all(out$url_r[lnk_rows] != base$url_r[lnk_rows]),
    "link-override rows carry the corrected report URL")
chk(identical(out$outcome_computational_quote, prep$comp_quote), "computational quotes unchanged")
chk(identical(out$outcome_robustness_quote,    prep$rob_quote),  "robustness quotes unchanged")
chk(all(is.na(out$out_quote_robust_source) == is.na(out$outcome_robustness_quote)),
    "robustness source present iff quote present")
chk(all(!is.na(out$out_quote_computational_source) ==
        (!is.na(out$outcome_computational_quote) | !is.na(prep$sheet_outcome))),
    "computational source present iff quote or sheet outcome present")

# ---- independent re-search of every cited page ---------------------------

pp <- readRDS(file.path(root, "cache", "pdf_pages.rds"))
norm <- function(x) { x <- coalesce(x, ""); x <- stringi::stri_trans_general(x, "NFKD; Latin-ASCII")
  str_replace_all(str_to_lower(x), "[^a-z0-9]", "") }
page_norm <- map(pp, norm)

page_holds_quote <- function(doc, page, quote) {
  if (is.na(doc) || is.na(page) || is.na(quote)) return(NA)
  pn <- page_norm[[doc]]
  if (is.null(pn) || page > length(pn)) return(FALSE)
  nq <- norm(quote)
  span <- paste0(pn[page], if (page < length(pn)) pn[page + 1] else "")
  for (len in c(nchar(nq), 120L, 60L, 40L)) {
    if (nchar(nq) >= len && str_detect(span, fixed(substr(nq, 1, len)))) return(TRUE)
  }
  FALSE
}
cited_page <- function(src) as.integer(str_match(src, "p\\. (\\d+)$")[, 2])
cp <- cited_page(out$out_quote_computational_source)
rp <- cited_page(out$out_quote_robust_source)

ok_c <- pmap_lgl(list(prep$comp_doc, cp, out$outcome_computational_quote),
                 function(d, p, q) is.na(p) || isTRUE(page_holds_quote(d, p, q)))
ok_r <- pmap_lgl(list(prep$rob_doc, rp, out$outcome_robustness_quote),
                 function(d, p, q) is.na(p) || isTRUE(page_holds_quote(d, p, q)))
chk(all(ok_c), sprintf("every cited computational page contains its quote (%d bad)", sum(!ok_c)))
chk(all(ok_r), sprintf("every cited robustness page contains its quote (%d bad)", sum(!ok_r)))

# ---- coding pass against blind verification pass -------------------------

rd <- function(dir) list.files(file.path(rec, dir), pattern = "\\.json$", full.names = TRUE) |>
  map_dfr(~ as_tibble(fromJSON(.x))) |> arrange(row)
a  <- rd("results");     b  <- rd("verify")        # computational pass
ar <- rd("results_rob"); br <- rd("verify_rob")    # robustness pass
stopifnot(identical(a$row, b$row), identical(ar$row, br$row), identical(a$row, ar$row))
cat(sprintf("\ncoding vs blind verification: computational %d/%d, robustness %d/%d\n",
            sum(a$outcome_computational == b$outcome_computational), nrow(a),
            sum(ar$outcome_robustness   == br$outcome_robustness),   nrow(ar)))
dis <- tibble(row = a$row,
              comp_a = a$outcome_computational, comp_b = b$outcome_computational,
              rob_a  = ar$outcome_robustness,   rob_b  = br$outcome_robustness,
              conf_c = a$computational_confidence, conf_r = ar$robustness_confidence,
              reason_c_a = a$computational_reason, reason_c_b = b$computational_reason,
              reason_r_a = ar$robustness_reason,   reason_r_b = br$robustness_reason) |>
  filter(comp_a != comp_b | rob_a != rob_b) |>
  left_join(prep |> select(row, url_r, title, comp_quote, rob_quote,
                           prior_gran_comp, prior_gran_rob), by = "row")
write_excel_csv(dis, file.path(rec, "disagreements.csv"))
cat("disagreeing rows:", nrow(dis), "-> recode_outcomes/disagreements.csv\n")

cat("\n")
if (length(fails)) { cat("FAILED CHECKS:\n", paste0(" - ", fails, collapse = "\n"), "\n"); quit(status = 1) }
cat("all checks passed\n")
