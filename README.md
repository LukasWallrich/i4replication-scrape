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
| `recode_categories.R`      | Recodes the coarse `outcome` / `robustness` columns into a more granular schema (`outcome_computation`, `outcome_robustness`) using each row's verbatim quote as evidence. Also surfaces uncertain rows for human review. |

## Outputs

| file                                  | description                                                                                                     |
|---------------------------------------|-----------------------------------------------------------------------------------------------------------------|
| `i4replication_reports.csv`           | Raw scrape (191 rows × 6 cols).                                                                                 |
| `i4replication_reports_checked.csv`   | Raw scrape + OSF-citation check + flagged link issues.                                                          |
| `aer_link_replacements.csv`           | Old → new URL mapping for the 14 AER-Robustness-Project rows.                                                  |
| **`i4replication_pairs.csv`**         | **The main output.** 191 rows × 11 cols (see schema below).                                                     |
| `i4replication_pairs_diagnostics.csv` | Per-row Crossref scores, sheet-match scores, and other diagnostics.                                             |

### `i4replication_pairs.csv` schema

| column              | filled? | description                                                                                                |
|---------------------|---------|------------------------------------------------------------------------------------------------------------|
| `ref_o`             | ✓       | APA reference of the original paper (Crossref `transform/text/x-bibliography`).                            |
| `doi_o`             | ✓       | DOI of the original paper.                                                                                 |
| `url_o`             | —       | Empty placeholder.                                                                                         |
| `study_o`           | —       | Empty placeholder.                                                                                         |
| `ref_r`             | ✓       | APA citation of the replication report. Authors / year / title extracted from the PDF title page (Sonnet 4.6); falls back to OSF's `/citation/apa/` endpoint when no PDF is available. |
| `doi_r`             | —       | Empty placeholder.                                                                                         |
| `outcome_computation`       | ✓ | `precise` / `minor deviations` / `major deviations` / `uninformative/technical failure` / `not checked`. About re-running the original code on the original data. |
| `outcome_computation_quote` | mostly | Verbatim contiguous span from the report PDF supporting the `outcome_computation` value. |
| `outcome_robustness`        | ✓ | `robust` / `minor challenges` / `major challenges` / `not checked`. About whether main results survive the alternative specifications/samples/decisions the report tested. |
| `outcome_robustness_quote`  | mostly | Verbatim contiguous span from the report PDF supporting the `outcome_robustness` value. |
| `url_r`             | ✓       | URL of the replication report (mostly OSF; some GitHub; AER rows replaced with paper-specific PDF guids).  |

`not checked` = the report doesn't address that dimension (e.g. a robustness-only commentary has no computational rerun; a systematic review has no robustness section). Quote columns can be NA when only the categorical value is supported by other parts of the report.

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
```

`cache/` is checked in (including the ~180 MB of downloaded report PDFs) so re-running the pipeline is fully offline up to the LLM calls; the LLM responses themselves are also cached in `cache/llm_quoted.rds`, so the only network call needed for a full reproduction is fetching the original-paper Crossref metadata.

## Last run

191 reports across 16 pages of the i4replication listing (2026-05-08).

Computational reproducibility (`outcome_computation`):
- precise: 122
- minor deviations: 44
- major deviations: 7
- uninformative/technical failure: 4
- not checked: 16 (4 placeholder/broken URLs; the rest are commentaries with no code-rerun)

Robustness (`outcome_robustness`):
- robust: 77
- minor challenges: 41
- major challenges: 56
- not checked: 19

163 rows have a non-Brodeur `ref_r` extracted from the report PDF; the
remaining 28 keep the OSF citation (mostly Replication-Games reports
hosted under Brodeur's account with no authors named in the PDF itself).
