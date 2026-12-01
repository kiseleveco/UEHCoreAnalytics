-- Day difference between the first target-cohort episode and the first
-- outcome-cohort episode per subject (outcome date minus target date),
-- aggregated to counts. Self-contained (no temp tables).
--
-- Parameters (SqlRender):
--   @cohort_database_schema  schema containing the cohort table
--   @cohort_table            cohort table (base and appended derived cohorts)
--   @target_id               cohort_definition_id of the target cohort
--   @outcome_id              cohort_definition_id of the outcome cohort

SELECT
  DATEDIFF(day, a.target_start_date, o.outcome_start_date) AS day_diff,
  COUNT(*)                                                 AS n_persons
FROM (
  SELECT subject_id, cohort_start_date AS target_start_date
  FROM (
    SELECT subject_id, cohort_start_date,
           ROW_NUMBER() OVER (PARTITION BY subject_id
                              ORDER BY cohort_start_date, cohort_end_date DESC) AS rn
    FROM @cohort_database_schema.@cohort_table
    WHERE cohort_definition_id = @target_id
  ) x
  WHERE rn = 1
) a
INNER JOIN (
  SELECT subject_id, cohort_start_date AS outcome_start_date
  FROM (
    SELECT subject_id, cohort_start_date,
           ROW_NUMBER() OVER (PARTITION BY subject_id
                              ORDER BY cohort_start_date, cohort_end_date DESC) AS rn
    FROM @cohort_database_schema.@cohort_table
    WHERE cohort_definition_id = @outcome_id
  ) y
  WHERE rn = 1
) o
  ON o.subject_id = a.subject_id
GROUP BY DATEDIFF(day, a.target_start_date, o.outcome_start_date)
ORDER BY day_diff;
