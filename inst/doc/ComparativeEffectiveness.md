# How to write `CohortMethodSettings.csv` for `runComparativeEffectiveness()`

`UEHCoreAnalytics::runComparativeEffectiveness(config, studyPackage, ...)` runs a
target-vs-comparator comparative-effectiveness analysis with the OHDSI
`CohortMethod` framework (generalized from `PioneerBPA::runCohortMethodAnalysis`):

1. baseline covariates via `FeatureExtraction` (exposure concepts excluded),
2. LASSO propensity score via `Cyclops` (`CohortMethod::createPs`),
3. comparability decision (arm sizes, empirical equipoise, PS AUC) + PS plot,
4. PS matching (`psMethod = "matching"`) or stabilized IPTW (`"weighting"`),
5. per-outcome Cox proportional-hazards models.

The core package ships **no** settings — the study package owns
`inst/settings/CohortMethodSettings.csv`.

## File format

Two columns, `parameter,value`. Repeat a parameter on several rows, in order,
to set a vector (e.g. `outcomeIds`). Booleans are `TRUE`/`FALSE`, numbers are
plain numerals, everything else is a string.

## Parameters

| parameter | meaning | core default |
|---|---|---|
| `targetId` | `cohort_definition_id` of the target arm in the cohort table | **required** (or pass as function arg) |
| `comparatorId` | `cohort_definition_id` of the comparator arm | **required** (or pass as function arg) |
| `outcomeIds` | restrict to these outcome cohort ids (repeated rows) | all outcomes in `IRsettings.csv` |
| `psMethod` | `matching` or `weighting` | `matching` |
| `riskWindowStart` / `riskWindowEnd` | time-at-risk window in days from cohort start | `1` / `1095` |
| `minDaysAtRisk` | minimum days at risk | `1` |
| `minCohortSize` | minimum subjects per arm (comparability guard) | `100` |
| `minOutcomeEvents` | minimum events per arm to fit an outcome model | `10` |
| `equipoiseBound` | min fraction of subjects with preference score in [0.3, 0.7] | `0.25` |
| `aucBound` | max PS-model AUC (higher = arms nearly separable) | `0.80` |
| `correlationThreshold` | flag covariate pairs with abs correlation >= this | `0.9` |
| `maxCorrelationCovariates` | cap on the correlation screen (larger sets are skipped) | `5000` |
| `forceIfNotComparable` | fit outcome models even when the decision is negative | `TRUE` |
| `excludedConceptsFile` | single-column (no header) concept-id CSV in `inst/settings/` to exclude from covariates + descendants | `conceptsToExclude.csv` |
| `washoutPeriod` | washout in days at extraction | `365` |
| `firstExposureOnly` | keep only first exposure per subject | `TRUE` |
| `restrictToCommonPeriod` | restrict to the common observation period | `TRUE` |
| `removeDuplicateSubjects` | `keep first` / `keep all` / `remove all` | `keep first` |
| `caliper` | PS caliper for matching | `0.2` |
| `caliperScale` | caliper scale | `standardized logit` |
| `maxRatio` | max matched pairs per target subject | `1` |

`targetId`, `comparatorId`, and `outcomeIds` can also be passed directly as
arguments of `runComparativeEffectiveness()` (codeToRun level, database-specific);
function arguments override the CSV.

## Outcomes and chronic flag

Outcomes come from the **same** `inst/settings/IRsettings.csv` used by
`runIncidenceRates()` / `runTimeToEvent()` (`target_id,target_name,outcome_id,outcome_name,episodic,chronic`).
Each distinct `outcome_id` is analysed once; `chronic == 1` removes subjects
with the outcome before the index date (incident analysis).

## Example

```csv
parameter,value
targetId,90210
comparatorId,90220
psMethod,matching
riskWindowStart,1
riskWindowEnd,1095
minCohortSize,100
minOutcomeEvents,10
forceIfNotComparable,TRUE
excludedConceptsFile,conceptsToExclude.csv
washoutPeriod,365
firstExposureOnly,TRUE
restrictToCommonPeriod,TRUE
caliper,0.2
maxRatio,1
```

`inst/settings/conceptsToExclude.csv` (single column, no header) should list the
RxNorm **ingredient** concept ids of the two exposure drugs; descendants are
excluded automatically. If the file is missing, a warning is logged and the
exposure may leak into the propensity model (the comparability decision will
typically flag AUC near 1).

## Outputs (under `config$outputFolder/comparativeEffectiveness/`)

- `comparabilityDecision.csv` — comparable TRUE/FALSE + reason
- `psModelMetrics.csv` — arm sizes, PS AUC, empirical equipoise
- `ps_<targetId>_vs_<comparatorId>.png` — PS distributions
- `redundantCovariates.csv`, `correlatedCovariatePairs.csv` — covariate screens
- `covariateBalance.csv`, `covariateBalance_<outcomeId>.png` — balance per outcome
- `outcomeModelResults.csv` — HR (95% CI) per outcome, small event cells
  suppressed per `config$minCellCount`
