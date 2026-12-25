# Changelog

All notable changes to UEHCoreAnalytics are recorded here. The format follows
[Keep a Changelog](https://keepachangelog.com/en/1.1.0/); versions follow the
release tags (`v0.1`, ...).

## [Unreleased]

### Fixed

- `createDerivedCohorts()` on non-sqlite dialects (e.g. Redshift) failed with
  "Assertion on 'ageYears' failed: Must have formal arguments: birthYear": the
  non-sqlite branch still passed the old `function(birth, x)` helper. Dialect
  helpers are now centralized in `.dateHelpers(dbms)` (unit-tested), and all
  dialects use `ageYears = (birthYear, x) -> YEAR(x) - birthYear`.
- Age calculation now uses `person.year_of_birth` (`YEAR(index) - year_of_birth`,
  identical to `DATEDIFF(year, birth, index)`) instead of `person.birth_datetime`
  in `runIncidenceRates()`/`runTimeToEvent()` ageGroup stratification and in the
  derived-cohort `AGE(lo,hi)` token. CDMs with NULL `birth_datetime` (e.g.
  MarketScan) previously produced all-NULL ages, i.e. a single empty `ageGroup`
  stratum row with `stratumValue = NA`.
- Stratified IR/TTE no longer emit empty rows for NA stratum levels.

### Changed

- `runTimeToEvent()` and `runIncidenceRates()` with `stratifyBy` now return the
  overall (unstratified) analysis **in addition to** the per-stratum results,
  in the same call: overall rows carry `stratum = NA`. Previously
  stratification replaced the overall analysis.

### Added

- Derived-cohort DSL: new `where` tokens `YEAR(lo,hi)` (calendar year of the
  anchor cohort start within `[lo, hi]`) and `AGE(lo,hi)` (age in years at the
  anchor start within `[lo, hi]`, based on `person.birth_datetime`). Both
  compile to scalar expressions over staging columns - no correlated
  subqueries, so they stay Redshift-safe. Dialect-specific date helpers
  (`YEAR`/`DATEDIFF(year, ...)` on SQL Server, `strftime` on sqlite epoch
  dates) follow the existing `dateAddDay` pattern. The staging template
  `derivedStage.sql` optionally joins `person` to provide `s.birth`.

## [0.1.0] - 2026-12-09

Initial release (tag `v0.1`). Library-only core package for OHDSI/OMOP study
packages: `createCoreConfig()`/`validateCoreConfig()`, cohort generation from
`CohortsToCreate.csv`, derived cohorts from `DerivedCohorts.csv`
(Redshift-safe compiled SQL), baseline characterization via
`runCharacterizationAnalyses()` (single `executeDiagnostics()` call, optional
PhenotypeLibrary overlap covariates), `runIncidenceRates()`,
`runTimeToEvent()` (KM + Aalen-Johansen), `runTimeDistributionAnalysis()`,
`runComparativeEffectiveness()` (CohortMethod PS + Cox), small-cell
suppression, and shared SqlRender SQL templates.
