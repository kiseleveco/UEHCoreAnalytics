-- Per-subject Charlson comorbidity index for one target cohort, computed as in
-- FeatureExtraction v3.2.0 (Romano adaptation): for every patient the weights
-- of the distinct Charlson categories whose condition_era starts on or before
-- the cohort index date are summed; no lower observation window; a patient
-- with no qualifying condition_era receives 0 downstream (coalesced in R).
-- Requires charlsonSetup.sql to have been executed on the same connection.
--
-- Parameters (SqlRender):
--   @cohort_database_schema  schema containing the cohort table
--   @cdm_database_schema     schema containing the OMOP CDM (condition_era)
--   @cohort_table            cohort table name
--   @target_id               cohort_definition_id of the target cohort

SELECT temp.subject_id AS subject_id, SUM(temp.weight) AS charlson_score
FROM (
  SELECT DISTINCT charlson_scoring.diag_category_id,
    charlson_scoring.weight,
    cohort.subject_id AS subject_id
  FROM @cohort_database_schema.@cohort_table cohort
  INNER JOIN @cdm_database_schema.condition_era condition_era
    ON cohort.subject_id = condition_era.person_id
  INNER JOIN #charlson_concepts charlson_concepts
    ON condition_era.condition_concept_id = charlson_concepts.concept_id
  INNER JOIN #charlson_scoring charlson_scoring
    ON charlson_concepts.diag_category_id = charlson_scoring.diag_category_id
  WHERE condition_era.condition_era_start_date <= cohort.cohort_start_date
    AND cohort.cohort_definition_id = @target_id
) temp
GROUP BY temp.subject_id;
