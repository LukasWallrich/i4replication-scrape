# Codebook: i4replication report outcomes

Each row is one report by the Institute for Replication (I4R) on a published
paper. Reports usually have two parts: a **computational reproduction** (re-run
the original code on the original data and compare the numbers with the
published ones) and a **robustness** analysis (re-estimate the main results
under alternative specifications, samples, controls, or analytical choices).

Assign two values per row. The verbatim quote from the report is the ground
truth. The prior labels are context only — they come from earlier coding passes
and can be wrong.

## outcome_computational

The question is whether reported and reproduced numbers could be compared, and
whether they matched.

- **computationally reproducible** — the comparison was possible and every
  reproduced number was identical to the reported number.
- **computational issues** — the comparison was possible but there were
  deviations that were not accounted for, whatever their size or cause (a
  different estimation method, a different software version, a stochastic
  estimator, a coding error, a table that came out different). **Anything short
  of full agreement is `computational issues`**: 17 of 18 values matching is
  `computational issues`, not `computationally reproducible`. Rounding
  differences the report itself describes as such are the one exception and stay
  `computationally reproducible`.
- **technical failure** — data and code were available but no numbers could be
  generated from the materials, so no comparison was possible. An error in the
  original code that stops it from running belongs here, as does an unrunnable
  software environment or a package missing files that could not be supplied.
- **not checked** — the reproduction authors did not or could not test numerical
  reproducibility at all, for example because no data was available, or because
  the report is a robustness-only commentary or a review-style piece.

Deciding between `technical failure` and `computational issues`: ask whether the
report was able to put a reproduced number next to a reported number. If yes,
the row is `computationally reproducible` or `computational issues`. If the
materials never produced numbers to compare, it is `technical failure`.

## outcome_robustness

The bar for `robust` is high, and symmetrical with the computational one: any
lack of robustness the report shows counts as `robustness challenges`, unless
the report's own authors clearly describe the findings as robust.

- **robust** — either every alternative specification, sample and analytical
  choice the report tested left the main results standing, or the report's
  authors state plainly that the original findings are robust. An explicit
  verdict by the report ("the original results are highly robust") is decisive
  even when the report also notes an individual estimate that moved.
- **robustness challenges** — the report shows any main result failing to
  survive, and does not state an overall robust verdict. A single sign flip, one
  headline result losing significance, a share of checks that do not hold, a
  control variable that weakens the effect, or a subgroup where the effect
  disappears is enough. "Mostly robust", "largely consistent", "robust in 74% of
  checks" and similar hedges are `robustness challenges`, because they concede
  that part of the evidence did not hold.
- **not checked** — the report contains no robustness analysis, or nothing in
  the evidence speaks to robustness.

The deciding question is not how much survived, but whether anything failed and
whether the report's authors nonetheless call the findings robust.

## Conventions for recurring quote shapes

- **Reports that state a share of robustness checks that hold.** Any share below
  100% is `robustness challenges`, whether it is 92% or 17% — unless the report
  states an overall robust verdict alongside the share, in which case the
  verdict wins.
- **A quote that reports a successful re-run without saying the numbers were
  identical** is `computationally reproducible` only when it claims a match
  ("identical", "the same results", "reproduces all results"). A quote that
  names any concrete difference is `computational issues`.
- **A coding error found in the original package** is `computational issues`
  when the numbers could still be compared, and `technical failure` when it
  stopped the code from producing numbers.

## Deciding with thin evidence

- Quote empty / null: fall back to the prior labels and the sheet outcome. If
  none of them says anything about that dimension, use `not checked`.
- Quote present but ambiguous: pick the better-fitting level and set
  `confidence: "low"`.
- Never invent a level outside the two vocabularies above.

## Output

Return one JSON array, one object per input row, in input order:

```json
[
  {
    "row": 12,
    "outcome_computational": "computationally reproducible",
    "computational_confidence": "high",
    "computational_reason": "quote states all tables reproduced exactly",
    "outcome_robustness": "robustness challenges",
    "robustness_confidence": "medium",
    "robustness_reason": "main coefficient loses significance under clustered SEs"
  }
]
```

`*_confidence` is one of `high` / `medium` / `low`. `*_reason` is at most 25
words and refers to what the quote says.
