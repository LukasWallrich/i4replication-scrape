# i4replication.org scrape & classification

> ⚠️ **Work in progress.** This is exploratory parsing of the public
> [i4replication.org](https://i4replication.org/) report listing,
> intended as an ingestion pathway for inclusion of these replications
> into [**FLoRA**](https://forrt.org/projects/flora/) (a meta-database
> of replication results curated by FORRT). Outputs have not yet been
> reviewed line-by-line; expect mistakes, edge cases, and column
> changes. **Do not cite the CSVs as final.**

## What's here

A pipeline that turns the <https://www.i4replication.org/reports> listing into a
FLoRA-style table pairing each replicated paper with its i4replication report.

Row numbers are the spine of everything downstream: the hand-decided overrides
in `recode_outcomes/` are keyed on the integer row, and some cached PDFs carry
it in their filename. New reports are therefore appended after the rows already
on file, never merged into them, and `build_spine.R` asserts that the rows
already coded have not moved.

| script                      | what it does                                                                                  |
|----------------------------|-----------------------------------------------------------------------------------------------|
| `fetch_listing.R`          | Parses the live i4replication.org listing out of the Next.js React-Server-Components payload. Sourced by the two scripts below; not run on its own. |
| `check_listing_delta.R`    | Compares the live listing with the scrape on file and writes `recode_outcomes/listing_delta.csv`. |
| `ingest_new_rows.R`        | Appends listing rows the scrape does not cover to `i4replication_reports.csv`, after the rows already on file. Append-only: existing rows are never reordered or rewritten. |
| `check_osf_citations.R`    | For every OSF link, fetches the OSF citation and flags links whose target doesn't match.      |
| `update_aer_links.R`       | Replaces 14 generic *AER Robustness Project* links with the paper-specific PDFs in the project's `Robustness reports/` folder. |
| `build_table.R`            | Resolves each paper to its Crossref DOI (using a journal-abbreviation map) and APA reference; pairs with the OSF citation of the report. Writes `i4replication_pairs_base.csv`. DOIs Crossref's search cannot find are supplied by hand in `recode_outcomes/doi_o_overrides.csv`. |
| `add_outcomes.R`           | Joins the public Brodeur "results" Google Sheet on title to attach a categorical outcome where available, as the `outcome` column of the diagnostics. Uses the snapshot in `cache/`; set `I4R_REFRESH_SHEET=1` to pull a new one. |
| `build_spine.R`            | Writes `recode_outcomes/spine.csv`, the row spine: one row per report in scrape order, with the bibliographic columns and whatever prior labels exist. Asserts that the coded rows have not moved. |
| `classify_remaining.R`     | Downloads the report PDF (osfstorage → external URLs in OSF descriptions → GitHub) and classifies the remaining rows with Claude Haiku 4.5. *(Superseded by the next step but still useful for PDF discovery.)* |
| `classify_with_quotes.R`   | Re-classifies all rows with Claude Sonnet 4.6 under a strict-quote prompt. Adds `outcome_quote` and `robustness_quote` columns; every populated category is backed by a verbatim contiguous quote that is verified against the source PDF text. |
| `retry_quotes.R`           | Retry pass for rows the strict-quote pass left as NA: re-checks the cached answers with a more lenient verbatim verifier (alphanumeric-only fixed match + 4-gram overlap), then re-prompts Sonnet 4.6 for up to three candidate quotes per category and accepts whichever verifies. |
| `extract_refs_from_pdfs.R` | Replaces the OSF-derived `ref_r` (which always reads "Brodeur, A.") with an APA-formatted citation built from authors / year / title that Sonnet 4.6 extracts from the report PDF's title page (or the I4R EconStor "Suggested Citation:" line). |
| `apa_ref.R`                | The APA formatting of a report citation, shared by that script and `fold_new_refs.R`. |
| `recode_categories.R`      | Builds the granular prior label set (`recode_outcomes/prior_labels_granular.csv`, 5 + 4 levels) from the coarse one, using each row's verbatim quote as evidence. Also surfaces uncertain rows for human review. |
| `locate_quotes.R`          | Builds `recode_outcomes/prep.csv`: picks the quote of record for each spine row and finds it in the cached per-page PDF text so it can carry a document and page. Searches the row's own documents first. Offline. |
| `apply_recode.R`           | Writes `i4replication_pairs.csv` from the coder output — computational values from `recode_outcomes/results/`, robustness from `recode_outcomes/results_rob/` — plus the hand-decided overrides in `recode_outcomes/adjudication.csv` and the quote locations. |
| `repick_reports.R`         | Picks the report PDF for every spine row under the current selection rule, downloads it, and reports where the choice differs from the document a row's quotes came from. Writes `recode_outcomes/repick_report_choice.csv`. |
| `build_new_chunks.R`       | For rows with no quote yet, writes the chosen report's text to `recode_outcomes/new_row_text/<row>.txt` with `[[page N]]` markers, and splits those rows into chunks for the coding agents. |
| `check_new_coding.R`       | Checks that pass: every row coded once, levels in vocabulary, each quote a contiguous verbatim span of its report text on the page it cites. Writes `recode_outcomes/new_row_quotes.csv`. |
| `fold_new_coding.R`        | Folds the coding and blind passes for those rows into `results/`, `results_rob/`, `verify/` and `verify_rob/`, so the rest of the pipeline sees one uniform set of results. |
| `fold_new_refs.R`          | Turns the report title-page extraction for those rows into a `ref_r` citation (`recode_outcomes/new_row_refs.csv`). |
| `refresh_sheet_state.sh`   | Records what the FLoRA entry sheet's *reproduction list* tab currently holds (`recode_outcomes/sheet_existing_ids.txt`, `sheet_existing_doi_o.txt`), which the export checks new rows against. |
| `check_recode.R`           | Checks the written table: schema, level vocabularies, quotes unchanged, carried-over columns unchanged, every cited page re-searched for its quote. Also reports agreement between the coding and verification passes. |
| `export_flora_sheet.R`     | Writes `recode_outcomes/flora_reproduction_list.csv` in the 22-column layout of the *reproduction list* tab of the [FLoRA entry sheet](https://docs.google.com/spreadsheets/d/1yxdCTETI-xa1HwblWtmo9S8RszKe_9i14RBjXz0uTFE), with that tab's own quote-source wording, plus `flora_rows_to_append.csv` — the rows not yet in that tab. |

## Outputs

| file                                  | description                                                                                                     |
|---------------------------------------|-----------------------------------------------------------------------------------------------------------------|
| `i4replication_reports.csv`           | The listing on file (241 rows × 6 cols). `page` and `post_id` are empty on rows appended since the site moved to Next.js. |
| `i4replication_reports_checked.csv`   | Raw scrape + OSF-citation check + flagged link issues.                                                          |
| `aer_link_replacements.csv`           | Old → new URL mapping for the 14 AER-Robustness-Project rows.                                                  |
| `i4replication_pairs_base.csv`        | Bibliographic base table (241 rows × 7 cols), before the outcome columns.                                       |
| **`i4replication_pairs.csv`**         | **The main output.** 241 rows × 13 cols (see schema below).                                                     |
| `i4replication_pairs_diagnostics.csv` | Per-row Crossref scores, sheet-match scores, and other diagnostics.                                             |
| `recode_outcomes/spine.csv`           | The row spine: one row per report, bibliographic columns, prior labels where they exist, and `is_new`.           |
| `recode_outcomes/`                    | Inputs and record of the outcome coding: `codebook.md` and its `codebook_new_rows.md` addendum, the prior label sets, `prep.csv`, the coder chunks and their JSON output, the blind passes, `adjudication.csv`, `adjudication_notes.csv`, `disagreements.csv`. |
| `recode_outcomes/flora_reproduction_list.csv` | All 241 rows in the FLoRA entry sheet's *reproduction list* layout. |
| `recode_outcomes/flora_rows_to_append.csv`    | The subset of those not yet in that tab. |
| `recode_outcomes/flora_sheet_duplicates.csv`  | Rows held back because their original paper is already in that tab. |
| `cache/recode_audit.csv`              | Per-row coding reason, confidence, quote source and matched document.                                           |

### `i4replication_pairs.csv` schema

| column              | filled? | description                                                                                                |
|---------------------|---------|------------------------------------------------------------------------------------------------------------|
| `ref_o`             | ✓       | APA reference of the original paper (Crossref `transform/text/x-bibliography`).                            |
| `doi_o`             | ✓       | DOI of the original paper.                                                                                 |
| `url_o`             | —       | Empty placeholder.                                                                                         |
| `study_o`           | —       | Empty placeholder.                                                                                         |
| `ref_r`             | ✓       | APA citation of the replication report, built from authors / year / title read off the report's title page; falls back to OSF's `/citation/apa/` endpoint where the report's authors cannot be confirmed. Most of these reports print no date, so the year often comes from the PDF's creation date or the OSF record rather than from the page. |
| `doi_r`             | —       | Empty placeholder.                                                                                         |
| `outcome_computational`          | ✓ | `computationally reproducible` / `computational issues` / `technical failure` / `not checked`. About re-running the original code on the original data. |
| `outcome_computational_quote`    | 233/241 | Verbatim span from the report supporting the `outcome_computational` value. |
| `out_quote_computational_source` | 240/241 | Where that quote sits: `report PDF, p. N`, `OSF project description`, `report, page not identified`, or `Brodeur results sheet` for rows carrying a sheet label and no quote. |
| `outcome_robustness`             | ✓ | `robust` / `robustness challenges` / `not checked`. About whether main results survive the alternative specifications/samples/decisions the report tested. |
| `outcome_robustness_quote`       | 219/241 | Verbatim span from the report supporting the `outcome_robustness` value. |
| `out_quote_robust_source`        | 219/241 | Same location vocabulary as the computational source column. |
| `url_r`             | ✓       | URL of the replication report (mostly OSF; some GitHub; AER rows replaced with paper-specific PDF guids).  |

Level definitions are in `recode_outcomes/codebook.md`, and match the vocabulary
of the FLoRA entry sheet's *reproduction list* tab:

- `not checked` — the reproduction authors did not or could not test numerical
  reproducibility, for example because no data was available.
- `technical failure` — data was available but no numbers could be generated
  from the materials, so no comparison of reported and reproduced numbers was
  possible. An error in the original code that stops it running belongs here.
- `computational issues` — the comparison was possible but there were deviations
  that were not accounted for. Anything short of full agreement counts, so 17 of
  18 values matching is `computational issues`.
- `computationally reproducible` — the comparison was possible and every
  reproduced number was identical to the reported number.

Robustness applies the same strictness: `robust` requires that nothing the
report tested failed, or that the report's own authors state the findings are
robust — an explicit author verdict outweighs an individual estimate that moved.
Any main result shown failing, including a hedge such as "robust in 74% of
checks", is `robustness challenges`. `not checked` means the report has no
robustness analysis.

`p. N` is the page index in the PDF file, not the printed page number. Rows with
no quote for a dimension take their level from the prior label sets and the
Brodeur results sheet, or are `not checked` where the report says nothing about
that dimension.

## Running the pipeline

```sh
# Required R packages
install.packages(c(
  "httr2", "rvest", "dplyr", "purrr", "readr", "stringr", "tibble",
  "tidyr", "stringdist", "jsonlite", "rlang", "pdftools", "digest"
))
```

### Adding the reports the site has published since the last run

```sh
# 1. See what the live listing carries that we do not
Rscript check_listing_delta.R

# 2. Append those rows after the rows already on file
Rscript ingest_new_rows.R

# 3. OSF citations, AER link replacement, DOIs, sheet labels, spine
Rscript check_osf_citations.R
Rscript update_aer_links.R
Rscript build_table.R
Rscript add_outcomes.R
Rscript build_spine.R

# 4. Pick and download each row's report PDF (~30 min over a full listing)
Rscript repick_reports.R

# 5. Write the report text for the rows still to code, in chunks
Rscript build_new_chunks.R
```

Steps 6 and 7 are the coding itself, done by Claude agents rather than by a
script, one agent per chunk:

- **coding pass** — read `recode_outcomes/codebook.md` and its
  `codebook_new_rows.md` addendum, read one `recode_outcomes/new_chunks_*.json`,
  extract a verbatim quote per dimension from the report text and code both
  dimensions. Output to `recode_outcomes/new_coding/`.
- **blind pass** — a second set of agents sees the quotes alone, with no report
  and no other coding, and codes from them. Output to
  `recode_outcomes/new_verify/`.
- **report citations** — agents read each report's title page and return
  authors / year / title. Output to `recode_outcomes/new_refs/`.

```sh
# 8. Check the coding pass and write the quote file
Rscript check_new_coding.R

# 9. Fold both passes and the citations into the pipeline's own files
Rscript fold_new_coding.R
Rscript fold_new_refs.R
Rscript build_spine.R          # picks up the citations

# 10. Locate every quote, write the table, check it
Rscript locate_quotes.R
Rscript apply_recode.R
Rscript check_recode.R

# 11. Adjudicate by hand every row where the two passes disagree
#     (recode_outcomes/disagreements.csv). Value changes go in
#     adjudication.csv, the decision and its reason in adjudication_notes.csv,
#     a corrected quote in quote_overrides.csv. Then re-run step 10.

# 12. Export in the FLoRA entry-sheet layout
sh refresh_sheet_state.sh      # what the tab holds right now
Rscript export_flora_sheet.R
```

The rows to append are then in `recode_outcomes/flora_rows_to_append.csv`.

### Re-running the earlier stages

`classify_remaining.R`, `classify_with_quotes.R`, `retry_quotes.R`,
`recode_categories.R` and `extract_refs_from_pdfs.R` are the API-based path that
produced the first 191 rows. They need `ANTHROPIC_API_KEY` and are not needed to
add rows; the agent route above replaces them.

`cache/` is checked in (including the ~180 MB of downloaded report PDFs) so
re-running the pipeline is fully offline up to the LLM calls; the LLM responses
themselves are also cached in `cache/llm_quoted.rds`, so the only network calls
needed for a full reproduction are the listing, the OSF metadata and the
original-paper Crossref metadata.

## Last run

241 reports (listing read 2026-08-20). Rows 1-191 were scraped 2026-05-08 and
coded 2026-08-19; rows 192-241 were added and coded 2026-08-20. Rows 1-191 of
`i4replication_pairs.csv`, `recode_outcomes/prep.csv` and
`recode_outcomes/flora_reproduction_list.csv` are unchanged by that addition.

Computational reproducibility (`outcome_computational`):
- computationally reproducible: 126
- computational issues: 104
- technical failure: 6
- not checked: 5

Robustness (`outcome_robustness`):
- robust: 98
- robustness challenges: 117
- not checked: 26

Quotes: 233 computational and 219 robustness. 223 and 205 carry a PDF page; 9
and 7 come from an OSF project description; 1 and 7 could not be located in the
cached text; 7 rows carry an I4R-results-sheet label with no quote.

Coding reliability. Each batch was coded twice: once from the evidence, once
blind from the quotes alone with no prior labels and no other coding. The two
passes agreed on 220/241 computational and 228/241 robustness values (172/191
and 181/191 on the first batch, 48/50 and 47/50 on the second). Every
disagreeing row was adjudicated by hand. Value changes are in
`recode_outcomes/adjudication.csv`; the second batch's five decisions and their
reasons, including the four that confirmed the first coder, are in
`adjudication_notes.csv`.

Report links. The listing gave one row a link to a report about a different
paper (`https://osf.io/twmh9/` appears against two papers, and its report only
addresses Ciria et al. 2023); `recode_outcomes/report_link_overrides.csv`
carries the corrected `url_r` and `ref_r`.

Report selection. Nine of the first 191 rows carried quotes read from the wrong
document, seven of them an author response and one a report about another
paper. `recode_outcomes/quote_overrides.csv` holds the quotes re-extracted from
the correct report and `adjudication.csv` the levels coded from them. Five
projects hold only the authors' response and link the report on EconStor,
fetched as `cache/pdfs/econstor_<row>.pdf`. Re-running `repick_reports.R` over
all 241 rows reports no change of document for any coded row.

Where a project holds two independent I4R reports on the same paper, the picker
chooses between them on file size, which is arbitrary. Row 15 is the case in
the current data.

Report citations. 45 of the 50 new rows carry a `ref_r` built from their own
report's title page; the other five keep the OSF project citation, because the
extractor could not confirm the authors (three reports name none, and two give
a single name only in the PDF's `/Author` field). Most of these reports print no
date: the year is corroborated by the title page on 20 of the 45, and otherwise
comes from the PDF's creation date or the OSF record, either of which can be
later than the year the report was written. `recode_outcomes/new_row_refs.csv`
records which is which in `year_on_page`.

FLoRA entry sheet. 186 of the first 191 rows sit in the *reproduction list* tab
at rows 295-480 (appended 2026-08-19). The other five are held back and listed
with the evidence in `recode_outcomes/flora_sheet_duplicates.csv`: four cover
the same report PDF as a row already in the tab, and one
(10.1162/rest_a_01182) is coded from the original authors' response rather than
from a reproduction report. None of the 50 new rows duplicated a paper already
in the tab, and all 50 were appended on 2026-08-20 at rows 481-530, verified
cell by cell against the export.
