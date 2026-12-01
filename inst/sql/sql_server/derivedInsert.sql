-- Insert one derived cohort into the derived cohort table.
-- The expressions are compiled in R from the study's DerivedCohorts.csv by
-- compileDerivedCohortSpec() and reference staging columns c<id>_start /
-- c<id>_end of #derived_stage.
--
-- Parameters (SqlRender):
--   @cohort_database_schema  schema containing the cohort tables
--   @cdm_database_schema     schema containing the OMOP CDM (observation_period)
--   @derived_cohort_table    derived cohort table to insert into
--   @cohort_id               cohort_definition_id of the derived cohort
--   @start_expr              SQL expression for cohort_start_date
--   @end_expr                SQL expression for cohort_end_date
--   @where_expr              SQL boolean expression (always starts with the
--                            anchor condition s.c<anchor>_start IS NOT NULL;
--                            compiled expressions reference the staging alias s)

INSERT INTO @cohort_database_schema.@derived_cohort_table
  (cohort_definition_id, subject_id, cohort_start_date, cohort_end_date)
SELECT
  @cohort_id,
  s.subject_id,
  @start_expr,
  @end_expr
FROM #derived_stage s
WHERE @where_expr;
