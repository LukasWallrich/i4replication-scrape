# i4replication.org scrape & classification

> ⚠️ **Work in progress.** This is exploratory parsing of the public
> [i4replication.org](https://i4replication.org/) report listing,
> intended as an ingestion pathway for inclusion of these replications
> into [**FLoRA**](https://forrt.org/projects/flora/) (a meta-database
> of replication results curated by FORRT). Outputs have not yet been
> reviewed line-by-line; expect mistakes, edge cases, and column
> changes. **Do not cite the CSVs as final.**

## What's here

A four-stage pipeline that turns the
<https://i4replication.org/reports/?cpt=replication-report> listing
into a FLoRA-style table pairing each replicated paper with its
i4replication report:

| script                      | what it does                                                                                  |
|----------------------------|-----------------------------------------------------------------------------------------------|
| `scrape_i4replication.R`   | Pages through the WordPress `cpt_filter` AJAX endpoint; extracts title, URL, journal, status. |
| `check_osf_citations.R`    | For every OSF link, fetches the OSF citation and flags links whose target doesn't match.      |
| `update_aer_links.R`       | Replaces 14 generic *AER Robustness Project* links with the paper-specific PDFs in the project's `Robustness reports/` folder. |
| `build_table.R`            | Resolves each paper to its Crossref DOI (using a journal-abbreviation map) and APA reference; pairs with the OSF citation of the report. |
| `add_outcomes.R`           | Joins the public Brodeur "results" Google Sheet on title to attach a categorical outcome where available. |
| `classify_remaining.R`     | Downloads the report PDF (osfstorage → external URLs in OSF descriptions → GitHub) and classifies the remaining rows with Claude Haiku 4.5. *(Superseded by the next step but still useful for PDF discovery.)* |
| `classify_with_quotes.R`   | Re-classifies all rows with Claude Sonnet 4.6 under a strict-quote prompt. Adds `outcome_quote` and `robustness_quote` columns; every populated category is backed by a verbatim contiguous quote that is verified against the source PDF text. |
| `retry_quotes.R`           | Retry pass for rows the strict-quote pass left as NA: re-checks the cached answers with a more lenient verbatim verifier (alphanumeric-only fixed match + 4-gram overlap), then re-prompts Sonnet 4.6 for up to three candidate quotes per category and accepts whichever verifies. |
| `extract_refs_from_pdfs.R` | Replaces the OSF-derived `ref_r` (which always reads "Brodeur, A.") with an APA-formatted citation built from authors / year / title that Sonnet 4.6 extracts from the report PDF's title page (or the I4R EconStor "Suggested Citation:" line). |
| `recode_categories.R`      | Builds the granular prior label set (`recode_outcomes/prior_labels_granular.csv`, 5 + 4 levels) from the coarse one, using each row's verbatim quote as evidence. Also surfaces uncertain rows for human review. |
| `locate_quotes.R`          | Builds `recode_outcomes/prep.csv`: joins both prior label sets, picks the quote set of record, and finds each quote in the cached per-page PDF text so it can carry a document and page. Offline. |
| `apply_recode.R`           | Writes `i4replication_pairs.csv` from the coder output — computational values from `recode_outcomes/results/`, robustness from `recode_outcomes/results_rob/` — plus the hand-decided overrides in `recode_outcomes/adjudication.csv` and the quote locations. |
| `repick_reports.R`         | Re-picks the report PDF for every row under the current selection rule and reports where the choice differs from the document a row's quotes came from. Writes `recode_outcomes/repick_report_choice.csv`. |
| `check_listing_delta.R`    | Compares the live i4replication.org listing with the scrape on file and writes `recode_outcomes/listing_delta.csv`. The site now serves the listing as a Next.js payload rather than the WordPress AJAX endpoint `scrape_i4replication.R` uses. |
| `check_recode.R`           | Checks the written table: schema, level vocabularies, quotes unchanged, carried-over columns unchanged, every cited page re-searched for its quote. Also reports agreement between the coding and verification passes. |
| `export_flora_sheet.R`     | Writes `recode_outcomes/flora_reproduction_list.csv` in the 22-column layout of the *reproduction list* tab of the [FLoRA entry sheet](https://docs.google.com/spreadsheets/d/1yxdCTETI-xa1HwblWtmo9S8RszKe_9i14RBjXz0uTFE), with that tab's own quote-source wording. |

## Outputs

| file                                  | description                                                                                                     |
|---------------------------------------|-----------------------------------------------------------------------------------------------------------------|
| `i4replication_reports.csv`           | Raw scrape (191 rows × 6 cols).                                                                                 |
| `i4replication_reports_checked.csv`   | Raw scrape + OSF-citation check + flagged link issues.                                                          |
| `aer_link_replacements.csv`           | Old → new URL mapping for the 14 AER-Robustness-Project rows.                                                  |
| **`i4replication_pairs.csv`**         | **The main output.** 191 rows × 13 cols (see schema below).                                                     |
| `i4replication_pairs_diagnostics.csv` | Per-row Crossref scores, sheet-match scores, and other diagnostics.                                             |
| `recode_outcomes/`                    | Inputs and record of the outcome coding: `codebook.md`, the two prior label sets, `prep.csv`, the coder chunks and their JSON output, the blind verification pass, `adjudication.csv`, `disagreements.csv`. |
| `recode_outcomes/flora_reproduction_list.csv` | The 191 rows in the FLoRA entry sheet's *reproduction list* layout, ready to paste into that tab. |
| `recode_outcomes/flora_sheet_duplicates.csv`  | The 5 rows whose original paper is already in that tab. |
| `cache/recode_audit.csv`              | Per-row coding reason, confidence, quote source and matched document.                                           |

### `i4replication_pairs.csv` schema

| column              | filled? | description                                                                                                |
|---------------------|---------|------------------------------------------------------------------------------------------------------------|
| `ref_o`             | ✓       | APA reference of the original paper (Crossref `transform/text/x-bibliography`).                            |
| `doi_o`             | ✓       | DOI of the original paper.                                                                                 |
| `url_o`             | —       | Empty placeholder.                                                                                         |
| `study_o`           | —       | Empty placeholder.                                                                                         |
| `ref_r`             | ✓       | APA citation of the replication report. Authors / year / title extracted from the PDF title page (Sonnet 4.6); falls back to OSF's `/citation/apa/` endpoint when no PDF is available. |
| `doi_r`             | —       | Empty placeholder.                                                                                         |
| `outcome_computational`          | ✓ | `computationally reproducible` / `computational issues` / `technical failure` / `not checked`. About re-running the original code on the original data. |
| `outcome_computational_quote`    | 183/191 | Verbatim span from the report supporting the `outcome_computational` value. |
| `out_quote_computational_source` | 190/191 | Where that quote sits: `report PDF, p. N`, `OSF project description`, `report, page not identified`, or `Brodeur results sheet` for rows carrying a sheet label and no quote. |
| `outcome_robustness`             | ✓ | `robust` / `robustness challenges` / `not checked`. About whether main results survive the alternative specifications/samples/decisions the report tested. |
| `outcome_robustness_quote`       | 171/191 | Verbatim span from the report supporting the `outcome_robustness` value. |
| `out_quote_robust_source`        | 171/191 | Same location vocabulary as the computational source column. |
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

`p. N` is the page index in the PDF file, not the printed page number. The 8
rows with no computational quote and the 20 with no robustness quote take their
level from the prior label sets and the Brodeur results sheet.

## Running the pipeline

```sh
# Required R packages
install.packages(c(
  "httr2", "rvest", "dplyr", "purrr", "readr", "stringr", "tibble",
  "tidyr", "stringdist", "jsonlite", "rlang", "pdftools"
))

# 1. Scrape the listing
Rscript scrape_i4replication.R

# 2. Verify OSF links + flag bad ones
Rscript check_osf_citations.R

# 3. Replace generic AER-Robustness links with paper-specific PDFs
Rscript update_aer_links.R

# 4. Resolve original-paper DOIs and build the pairs table
Rscript build_table.R

# 5. Join the public Brodeur "results" Google Sheet
Rscript add_outcomes.R

# 6. Classify with Sonnet 4.6 (requires ANTHROPIC_API_KEY)
export ANTHROPIC_API_KEY=...
Rscript classify_with_quotes.R   # falls back to classify_remaining.R helpers internally

# 7. Retry quote/category extraction for any row left NA in step 6
Rscript retry_quotes.R

# 8. Replace `ref_r` with PDF-extracted authors/title/year
Rscript extract_refs_from_pdfs.R

# 9. Locate every quote in the cached PDFs (offline)
Rscript locate_quotes.R

# 10. Write the pairs table from the coder output, then check it
Rscript apply_recode.R
Rscript check_recode.R

# 11. Export in the FLoRA entry-sheet layout
Rscript export_flora_sheet.R
```

Steps 9-11 rebuild the table from the coding stored in
`recode_outcomes/results/`. Redoing the coding itself means re-running the
coders over `recode_outcomes/chunks/*.json` against
`recode_outcomes/codebook.md` — six Claude Sonnet agents, one per chunk — and
the blind verification pass over `recode_outcomes/verify_chunks/*.json`, whose
input holds the quotes only, no prior labels.

`cache/` is checked in (including the ~180 MB of downloaded report PDFs) so re-running the pipeline is fully offline up to the LLM calls; the LLM responses themselves are also cached in `cache/llm_quoted.rds`, so the only network call needed for a full reproduction is fetching the original-paper Crossref metadata.

## Last run

191 reports across 16 pages of the i4replication listing (scraped 2026-05-08,
outcomes coded 2026-08-19). The live listing held 241 reports on 2026-08-20;
the 50 not covered here are in `recode_outcomes/listing_delta.csv`.

Computational reproducibility (`outcome_computational`):
- computationally reproducible: 114
- computational issues: 68
- technical failure: 4
- not checked: 5

Robustness (`outcome_robustness`):
- robust: 71
- robustness challenges: 101
- not checked: 19

Quote locations: 173 computational and 157 robustness quotes carry a PDF page;
9 and 7 come from an OSF project description; 1 and 7 could not be located in
the cached text; 7 rows carry an I4R-results-sheet label with no quote.

Coding reliability: a blind second pass, given the quotes alone with no prior
labels, agreed on 172/191 computational and 181/191 robustness values. All 28
disagreeing rows were adjudicated by hand; 7 values changed
(`recode_outcomes/adjudication.csv`). Most of the remaining disagreements are
rows with no quote, where the first pass could use the prior labels and the
blind pass could not.

Report links: the listing gave one row a link to a report about a different
paper (`https://osf.io/twmh9/` appears against two papers, and its report only
addresses Ciria et al. 2023). `recode_outcomes/report_link_overrides.csv`
carries the corrected `url_r` and `ref_r` for that row.

Report selection: nine rows carried quotes read from the wrong document, seven
of them an author response and one a report about another paper.
`recode_outcomes/quote_overrides.csv` holds the
quotes re-extracted from the correct report and `adjudication.csv` the levels
coded from them. The five projects that hold only the authors' response link to
the report on EconStor, fetched as `cache/pdfs/econstor_<row>.pdf`.

186 of the 191 rows were appended to the FLoRA entry sheet's *reproduction list*
tab on 2026-08-19 (rows 295-480). The other five are held back and listed with
the evidence in `recode_outcomes/flora_sheet_duplicates.csv`: four cover the
same report PDF as a row already in the tab, and one (10.1162/rest_a_01182) is
coded from the original authors' response rather than from a reproduction
report.

163 rows have a non-Brodeur `ref_r` extracted from the report PDF; the
remaining 28 keep the OSF citation (mostly Replication-Games reports
hosted under Brodeur's account with no authors named in the PDF itself).
