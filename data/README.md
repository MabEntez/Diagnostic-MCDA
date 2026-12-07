# Data

## `BETO_MCDA_consolidated.csv`

Group-level results of the BETO MCDA workshop (10 October 2024). The nine
groups are identified only as `G1` to `G9`. The file contains no personal or
organisational identifiers.

It is built from `../data-raw/` by `R/00_build_consolidated.R`; do not edit
it by hand.

| Row pattern | Meaning |
|---|---|
| `C<c>O<o>` | Value (0-100) that group *g* gave to option level *o* of criterion *c* |
| `RS - <code>` | Points (out of 20) that group *g* gave to that criterion |

Criterion codes: `C1`/`RS - C` Cost, `C2`/`RS - EoT` Ease of Testing,
`C3`/`RS - S/T` Speed/Timeliness, `C4`/`RS - P` Performance,
`C5`/`RS - DI` Data Interpretation, `C6`/`RS - G` Generality.

Notes on reading the file:

1. Options 1 and 5 were pre-filled at 0 and 100 on every answer sheet.
   Their values are fixed by design, so their means and zero-width
   intervals are not estimates.
2. The Speed/Timeliness options were printed from most to least desirable,
   the opposite of the other five criteria, so their order is reversed here
   to run from worst to best. Group 2 scored them in ascending order and is
   used as returned.
3. Group 6 did not use the anchors on Cost, Ease of Testing and Generality,
   so their scores for those three criteria are rescaled linearly onto
   0-100.
4. Within each criterion, option levels are numbered in ascending order of
   mean score, so the numbers differ from those the groups saw.
   `outputs/option_order_map.csv` maps them back to the answer sheet.

## `option_descriptions.csv`

The wording of the five option levels for each criterion, numbered from
worst to best as in Table 1 of the paper. Columns: `criterion`, `option`
(1-5), `description`. The app shows these descriptions when a user
describes their own diagnostic, and `R/03_build_presets.R` matches the
example diagnostics against them.

## `../data-raw/`

Raw workshop material:

- `Answersheet - Breakout 2.xlsx`: one tab per group, as returned.
- `BETO - MDCA Consolidated.xlsx`: the original hand-consolidated workbook,
  checked by `R/02_verify_consolidation.R`.

The partners' `Example Diagnostics` workbooks are not in this repository
because they carry contributor names and have not been cleared for
publication.
