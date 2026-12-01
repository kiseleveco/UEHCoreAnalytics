-- Idempotency helper for derived-cohort creation: remove any existing rows for
-- the derived cohort ids before re-populating them.
--
-- Parameters (SqlRender):
--   @cohort_database_schema  schema containing the derived cohort table
--   @derived_cohort_table    derived cohort table
--   @cohort_ids              comma-separated cohort_definition_id list (built in R)

DELETE FROM @cohort_database_schema.@derived_cohort_table
WHERE cohort_definition_id IN (@cohort_ids);
