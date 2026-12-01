-- Staging pivot for derived-cohort creation: one row per subject with the
-- earliest cohort start (c<id>_start) and latest cohort end (c<id>_end) per
-- referenced cohort id, drawn from the base cohort table UNION the
-- already-built derived cohorts. Rebuilt before each derived-cohort INSERT so
-- that an anchor may reference an earlier derived cohort.
--
-- Parameters (SqlRender):
--   @cohort_database_schema  schema containing the cohort tables
--   @cohort_table            base cohort table
--   @derived_cohort_table    derived cohort table (already-built derived cohorts)
--   select_list (param)        per-id column list built in R, e.g.
--                            MIN(CASE WHEN c.cohort_definition_id = 1768 THEN c.cohort_start_date END) AS c1768_start,
--                            MAX(CASE WHEN c.cohort_definition_id = 1768 THEN c.cohort_end_date END) AS c1768_end

DROP TABLE IF EXISTS #derived_stage;

SELECT
  c.subject_id,
  @select_list
INTO #derived_stage
FROM (
  SELECT subject_id, cohort_definition_id, cohort_start_date, cohort_end_date
  FROM @cohort_database_schema.@cohort_table
  UNION ALL
  SELECT subject_id, cohort_definition_id, cohort_start_date, cohort_end_date
  FROM @cohort_database_schema.@derived_cohort_table
) c
GROUP BY c.subject_id;
