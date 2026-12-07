# UEHCoreAnalytics

Central, maintained repository of reusable analytical functions for OHDSI stack
(OMOP CDM) research-question packages.

**This package is a library only.** It contains no study-specific data, settings,
cohort definitions, or orchestration, and cannot run a study by itself. Study
packages import these functions, supply their own settings
(`inst/settings/*.csv`) and cohort definitions (`inst/cohorts/`,
`inst/sql/`), and drive execution from their own `execute()` entry point, with
site-specific variables (connection, schemas, output folder) in `codeToRun.R`.

## What it provides

- A shared **config object** (`createCoreConfig()` / `validateCoreConfig()`)
  bundling connection details, schemas, cohort table, database id, output
  folder, and minimum cell count.
- **Connection helpers** for safe connect/disconnect around any DB call.
- **Cohort generation** on top of `CohortGenerator`, taking the study's cohort
  definition set as an argument.
- **Baseline characterization** via `CohortDiagnostics` /
  `FeatureExtraction`, including optional **phenotype overlap covariates**
  (`runCharacterizationAnalyses(..., overlapCohortPackage = "PhenotypeLibrary")`):
  PhenotypeLibrary cohorts are instantiated into the cohort table and added as
  cohort-based binary covariates (analysis id 973), so baseline characteristics
  describe overlap with phenotypes — without characterizing the phenotype
  cohorts themselves. Declare the phenotype ids in the study's
  `inst/settings/PhenotypeCohorts.csv`.
- **Incidence rate and time-to-event analysis** (Kaplan-Meier 3-year
  cumulative incidence, Poisson incidence rates with 95% CI, episodic vs
  chronic outcomes), driven by a caller-supplied settings data frame.
- **Comparative effectiveness** (target vs comparator) via `CohortMethod`:
  LASSO propensity score, comparability decision (sample size / equipoise /
  AUC), PS matching or IPTW, per-outcome Cox models — driven by the study
  package's `CohortMethodSettings.csv` (see
  [the doc](inst/doc/ComparativeEffectiveness.md)).
- **Shared SqlRender SQL templates** in `inst/sql/<dialect>/` (loaded with
  `SqlRender::loadRenderTranslateSql(packageName = "UEHCoreAnalytics")`).
- A common **result model**: canonical column names, `databaseId` stamping,
  small-cell suppression, and CSV export helpers.

## Documentation

- [How to write `DerivedCohorts.csv`](inst/doc/DerivedCohorts.md) — declaring
  derived cohorts in a study package's settings CSV (no study-side SQL).
- [How to write `CohortMethodSettings.csv`](inst/doc/ComparativeEffectiveness.md) —
  comparative-effectiveness settings for `runComparativeEffectiveness()`.

## Dependency rule

One-way only: `StudyPackage -> UEHCoreAnalytics -> Hades/DatabaseConnector`.
The core never imports a study package; deleting any study must leave the core
and all other studies unaffected. Study packages pin a version range, e.g.
`UEHCoreAnalytics (>= 1.0.0, < 2.0.0)`.
