# How to write `DerivedCohorts.csv`

Derived cohorts (study-specific target populations built from base cohorts) are
**declared, not coded**: the study package lists them in
`inst/settings/DerivedCohorts.csv`, and `UEHCoreAnalytics::createDerivedCohorts()`
compiles the CSV into SQL using the core templates (`derivedStage.sql`,
`derivedInsert.sql`). No SQL files are written in the study package.

## File location and columns

`inst/settings/DerivedCohorts.csv` in the **study** package, one row per derived
cohort, **in build order** (a row may anchor on an earlier derived row):

| column | required | meaning |
|---|---|---|
| `cohortId` | yes | `cohort_definition_id` of the derived cohort (unique, integer) |
| `cohortName` | yes | human-readable name |
| `anchorCohortId` | yes | base cohort id (from `CohortsToCreate.csv`) or an **earlier** derived `cohortId`; its subjects form the population, its start date is the reference for all windows, its end date is used when `end = anchor` |
| `start` | yes | how `cohort_start_date` is computed — see below |
| `end` | yes | `anchor` or `observationEnd` |
| `where` | no (may be empty) | filter conditions, combined with ` & ` |

## Grammar and separators

- `;` separates cohort ids inside a list: `1770;1771`
- `,` appears **only** inside a window pair: `-30,180`
- ` & ` separates `where` conditions; prefix a condition with `!` to negate
- keywords (`START`, `FIRST OF`, `IN`, `OUT`, `FIRST`, `anchor`, `observationEnd`) are case-insensitive
- **CSV quoting rule**: any field containing a comma must be quoted, e.g.
  `START(1769,-90,30)` and `"IN(2,0,36500)"` — write them as `"START(1769,-90,30)"`.

### `start` — index date

| form | meaning |
|---|---|
| `START(<id>)` | index = that cohort's start date |
| `START(<id>,lo,hi)` | as above, but only if the start falls within `[lo, hi]` days of the anchor start (else the subject is excluded) |
| `START(FIRST OF <id1>;<id2>;...)` | index = earliest start among the listed cohorts; **ties broken by list order** (first listed wins) |
| `START(FIRST OF <ids>,lo,hi)` | same, with the window filter applied |

### `end` — cohort end date

| value | meaning |
|---|---|
| `anchor` | the anchor cohort record's `cohort_end_date` |
| `observationEnd` | end of the observation period containing the anchor start |

### `where` — filter conditions

| primitive | meaning (window defaults to `defaultWindowDays`, see below) |
|---|---|
| `IN(<ids>[,lo,hi])` | subject has an entry among `ids` within `[lo, hi]` days of the anchor start |
| `OUT(<ids>[,lo,hi])` | subject has **no** entry among `ids` within the window |
| `FIRST(<id> OF <ids>)` | the first exposure among `ids` is `id` (list order = tie priority) |
| `YEAR(<lo,hi>)` | calendar year of the **anchor start date** is within `[lo, hi]` (e.g. `YEAR(2015,2019)`) |
| `AGE(<lo,hi>)` | age in years at the **anchor start date** is within `[lo, hi]` (e.g. `AGE(40,80)`); uses `person.year_of_birth` (YEAR(index) - year_of_birth; robust to NULL birth_datetime) |

Omitted `lo,hi` uses the `defaultWindowDays` argument of
`createDerivedCohorts()` (default `c(-30, 180)`).

## Example (PioneerBPA-style)

```csv
cohortId,cohortName,anchorCohortId,start,end,where
90100,Bone metastasis index,1768,"START(1769,-90,30)",anchor,
90200,Any bone-targeting agent (BPA),90100,START(FIRST OF 1770;1771),anchor,
90300,No bone-targeting agent (BPA),90100,"START(FIRST OF 1772;1773;1774,-30,180)",anchor,OUT(1770;1771) & IN(1772;1773;1774)
90210,BPA: Denosumab,90200,START(FIRST OF 1770;1771),anchor,FIRST(1771 OF 1770;1771)
90220,BPA: Zoledronic acid (ZA),90200,START(FIRST OF 1770;1771),anchor,FIRST(1770 OF 1770;1771)
90211,Denosumab + ADT only,90210,START(1771),anchor,IN(1772) & OUT(1773) & OUT(1774)
90212,Denosumab + ADT + ARPI,90210,START(1771),anchor,IN(1772) & IN(1773) & OUT(1774)
```

Base ids here: 1768 metastatic PCa, 1769 bone site, 1770 ZA, 1771 denosumab,
1772 ADT, 1773 ARPI, 1774 chemo. Note the chaining: 90200 anchors on the derived
90100, 90210 anchors on 90200 — hence row order matters.

## What the function does with it

`createDerivedCohorts(config, studyPackage, derivedCohortTable, ...)`:

1. Reads the CSV from the study package (`system.file("settings", ...)`), validates and
   compiles it (`compileDerivedCohortSpec()` — exported, pure, unit-testable).
2. Creates `derivedCohortTable` (via `CohortGenerator`, incremental) and, by default,
   deletes existing rows for the spec's ids first (idempotent re-runs).
3. For each row in order: rebuilds the staging tables and runs the compiled INSERT.
   The staging is two-level and fully aggregate/join based: `#derived_stage_raw`
   (per-entry rows of the referenced ids, base table UNION derived rows built so
   far) and `#derived_stage` (one row per subject: `c<id>_start`/`c<id>_end` pivot
   columns, plus one windowed column `w<k>` per distinct windowed rule —
   `MIN(CASE WHEN r.cohort_definition_id IN (...) AND r.cohort_start_date` within
   `[anchor_start+lo, anchor_start+hi]` — and `obs_end` for `end = observationEnd`).
   The compiled INSERT references only these staging columns, so the generated SQL
   contains **no correlated subqueries** (Redshift rejects correlated EXISTS /
   scalar subqueries with "This type of correlated subquery pattern is not
   supported yet").
4. With `appendToBase = TRUE`, appends the derived cohorts into `config$cohortTable`
   (idempotent; `cohort_end_date` reset to end of continuous observation) so that
   characterization / IR-TTE can run on base + derived cohorts from **one** table
   in a single call.

## Validation

The compiler stops with a row-numbered error for: unknown `anchorCohortId` or
cohort ids (not in `CohortsToCreate.csv` and not an earlier derived row),
malformed tokens, `lo > hi` windows, invalid `end` values, duplicate
`cohortId`s. Test the spec without a database via
`compileDerivedCohortSpec(read.csv(...), baseCohortIds)`.
