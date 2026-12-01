-- Subjects of the target cohort with at least one entry into a comorbidity
-- cohort strictly BEFORE the target cohort index date (prior comorbidity,
-- present/absent stratification).
--
-- Parameters (SqlRender):
--   @cohort_database_schema  schema containing the cohort table
--   @cohort_table            cohort table name
--   @target_id               cohort_definition_id of the target cohort
--   @comorbidity_id          cohort_definition_id of the comorbidity cohort

SELECT DISTINCT t.subject_id
FROM @cohort_database_schema.@cohort_table t
INNER JOIN @cohort_database_schema.@cohort_table c
  ON  c.subject_id           = t.subject_id
  AND c.cohort_definition_id = @comorbidity_id
  AND c.cohort_start_date    < t.cohort_start_date
WHERE t.cohort_definition_id = @target_id;
