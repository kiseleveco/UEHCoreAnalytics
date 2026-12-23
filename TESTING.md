# UEHCoreAnalytics — verification report (synthetic OMOP CDM)

Date: 2026-12-23 08:40:14 CET
R 4.4.1 | DatabaseConnector 7.1.0 | SqlRender 1.19.4 | CohortGenerator 1.1.0 | CohortDiagnostics 3.4.2 | FeatureExtraction 3.14.0

Verification ran against a **synthetic OMOP CDM built in SQLite** (200 persons, 4 base cohorts,
1 derived cohort, Charlson/comorbidity/death fixtures), with a minimal `TestStudyPkg` study
package installed into a temp library. All exported analytical functions were executed end to
end and cross-checked against independent manual computations.

## Result: 11/11 checks passed

| check | result | detail |
|---|---|---|
| generateStudyCohorts | PASS | counts: 1:120 2:50 3:10 4:60 |
| createDerivedCohorts | PASS | derived n=38 (manual 38), appended n=38; missing=0  |
| runIncidenceRates (episodic+chronic vs manual) | PASS | episodic n=120 ev=43 py=414.89 (manual n=120 ev=43 py=414.89); chronic n=108 ev=38 (manual n=108 ev=38) |
| runIncidenceRates stratified (sex/age/charlson/comorbidity) | PASS | strata table: ageGroupx18,charlsonx6,sexx6,TestComorbidityx6; sex: 3 levels, n sums to 120; ageGroup: 7 levels, n sums to 120; charlson: 3 levels, n sums to 120; TestComorbidity: 3 levels, n sums to 120 |
| runTimeToEvent KM 3yr vs manual survfit | PASS | function surv_3yr=0.683333 manual=0.683333 |
| runTimeToEvent Aalen-Johansen (competing death) | PASS | AJ CIF_3yr=0.3167, curve monotone, max CIF=0.3167 |
| runTimeToEvent stratified + rdata output (overall + strata in one call) | PASS | sex strata rows=4 values=Female/Male/Female/Male; overall rows=1 surv_3yr=0.6833; RData exists=TRUE |
| runTimeDistributionAnalysis bins + plot | PASS | 40 occupied bins match manual; png=TRUE |
| runCharacterizationAnalyses (temporal characterization) | PASS | export files: cohort_count.csv, cohort.csv, database.csv, executionTimes.csv, log.txt, metadata.csv, Results_SynthDB.zip, temporal_analysis_ref.csv, temporal_covariate_ref.csv, temporal_covariate_value_dist.csv, temporal_covariate_value.csv, temporal_time_ref.csv |
| runComparativeEffectiveness (CohortMethod PS + Cox) | PASS | target=62 comparator=58 AUC=0.500 equipoise=1.000 comparable=TRUE; HR rows=1.25 (0.65-2.45) |
| runCharacterizationAnalyses with phenotype overlap covariates | PASS | overlap covariates (analysis 973): 1; characterized cohorts: 1,2 (phenotype 500 not among them: TRUE) |

## Coverage

- `createCoreConfig` / `validateCoreConfig` — validation incl. error paths (see unit checks).
- `generateStudyCohorts` — cohort instantiation via CohortGenerator on the synthetic CDM.
- `createDerivedCohorts` — CSV-spec derived cohort + append to base table (count matches manual SQL).
- `runIncidenceRates` — episodic vs chronic IR vs manual per-subject computation; stratified
  (sex, ageGroup 10y, Charlson 0/1/2/3+, prior comorbidity) strata sum to the unstratified n.
- `runTimeToEvent` — KM 3-year estimate matches manual `survival::survfit`; Aalen-Johansen CIF with
  death as competing risk is monotone and within [0,1]; stratified run + `.RData` output.
- `runTimeDistributionAnalysis` — 10-day bins (central [-5,5)) match manual day differences; PNG plot written.
- `runCharacterizationAnalyses` — single `executeDiagnostics` call over base+derived cohorts.

## Not covered here

- SQL Server dialect execution (templates are `sql_server`; sqlite translation verified via SqlRender).
- `compileDerivedCohortSpec` edge cases are covered by the testthat suite in `tests/testthat/`.
