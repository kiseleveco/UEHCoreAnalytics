-- All distinct cohort_definition_id values present in a cohort table.
--
-- Parameters (SqlRender):
--   @cohort_database_schema  schema containing the cohort table
--   @cohort_table            cohort table name

SELECT DISTINCT cohort_definition_id
FROM @cohort_database_schema.@cohort_table
ORDER BY cohort_definition_id;
