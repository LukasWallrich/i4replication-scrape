# Coding rows from the report text

This is an addendum to `codebook.md`, for reports that carry no quote yet. Read
`codebook.md` first: it holds the level definitions, and they are unchanged
here. This file only describes the extra step of finding the quote.

## Input

One JSON array of rows. Each row gives `row`, `title` (the original paper),
`url_r` (the OSF project) and `text_file` — a path, relative to the repository
root, holding the full text of the I4R report. Pages are separated by
`[[page N]]` markers, where N is the page index in the PDF file, not the
printed page number.

## What to do per row

1. Read the whole report text file.
2. Find the passage that states what the **computational reproduction** found:
   whether reported and reproduced numbers could be compared, and whether they
   matched. Abstracts and conclusions usually carry it.
3. Find the passage that states what the **robustness** analysis found.
4. Copy each passage **verbatim** from the file into the quote field —
   character for character, including punctuation. Do not paraphrase, join
   fragments from different places, insert an ellipsis, or fix a typo. A quote
   that is not a contiguous span of the file will fail the verification step.
   Keep each quote between about 100 and 600 characters.
5. Record the `[[page N]]` marker the quote falls under.
6. Assign `outcome_computational` and `outcome_robustness` from `codebook.md`,
   reasoning from the quote you copied.

If the report says nothing about a dimension, leave that quote `null` and code
the dimension `not checked`. Do not stretch a quote about one dimension to
cover the other: a passage about alternative specifications is robustness
evidence, not computational evidence.

Watch for two document types that are not the report and should not be coded
from. If the file you are given is one of them, set both quotes to `null`, both
levels to `not checked`, and say so in the reason fields:

- the **original authors' response** to an I4R report, which reads far more
  favourably than the report;
- a report about a **different paper** than the `title` given for the row.

## Output

Write one JSON array to the output path you are given, one object per input row,
in input order:

```json
[
  {
    "row": 200,
    "outcome_computational": "computational issues",
    "computational_confidence": "high",
    "computational_reason": "quote states two of eleven coefficients differ from the published table",
    "computational_quote": "verbatim span copied from the text file",
    "computational_page": 4,
    "outcome_robustness": "robustness challenges",
    "robustness_confidence": "medium",
    "robustness_reason": "effect loses significance when the outlier year is dropped",
    "robustness_quote": "verbatim span copied from the text file",
    "robustness_page": 9
  }
]
```

`*_confidence` is one of `high` / `medium` / `low`. `*_reason` is at most 25
words. `*_page` is the `[[page N]]` number the quote sits under, or `null` when
there is no quote.
