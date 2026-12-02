-- Insert one derived cohort into the derived cohort table.
-- The expressions are compiled in R from the study's DerivedCohorts.csv by
-- compileDerivedCohortSpec() and reference staging columns c<id>_start /
-- c<id>_end of #derived_stage.
--
-- Parameters (SqlRender; do NOT repeat these token names in comments - SqlRender
-- renders @tokens even inside comments):
--   cohort_database_schema, cdm_database_schema, derived_cohort_table,
--   cohort_id, start_expr, end_expr, where_expr. The compiled expressions
--   reference only staging columns of #derived_stage (alias s): s.c<id>_start,
--   s.c<id>_end, s.w<k>, s.obs_end - no correlated subqueries.

INSERT INTO @cohort_database_schema.@derived_cohort_table
  (cohort_definition_id, subject_id, cohort_start_date, cohort_end_date)
SELECT
  @cohort_id,
  s.subject_id,
  @start_expr,
  @end_expr
FROM #derived_stage s
WHERE @where_expr;
