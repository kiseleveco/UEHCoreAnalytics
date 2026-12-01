-- Per-subject incidence-rate detail for CHRONIC (new-onset) outcomes.
-- Same time-at-risk and event counting as getIRDataChronic.sql (prevalent
-- cases excluded; at most one event per person), but returns one row per
-- subject (for stratified aggregation in R) instead of a single aggregated row.
--
-- Parameters (SqlRender):
--   @cohort_database_schema  schema containing the cohort table
--   @cdm_database_schema     schema containing the OMOP CDM (observation_period, person)
--   @cohort_table            cohort table name
--   @target_id               cohort_definition_id of the target (exposure) cohort
--   @outcome_id              cohort_definition_id of the outcome cohort
--   @person_join             optional JOIN on person, joined on x.subject_id;
--                            default "" (no join)
--   stratum_select (param)   optional extra SELECT columns (must end with a comma
--                            when non-empty); default ""

SELECT
  @stratum_select
  x.subject_id,
  x.index_date,
  x.tar_days,
  x.n_events
FROM (
    SELECT
        t.subject_id,
        t.cohort_start_date AS index_date,
        CASE WHEN o.outcome_date IS NOT NULL THEN 1 ELSE 0 END AS n_events,
        DATEDIFF(day, t.cohort_start_date,
            COALESCE(o.outcome_date,
                CASE WHEN op.observation_period_end_date < t.cohort_end_date
                     THEN op.observation_period_end_date
                     ELSE t.cohort_end_date END))                      AS tar_days
    FROM @cohort_database_schema.@cohort_table t
    INNER JOIN @cdm_database_schema.observation_period op
        ON  t.subject_id                     = op.person_id
        AND op.observation_period_start_date <= t.cohort_start_date
        AND op.observation_period_end_date   >= t.cohort_start_date
    LEFT JOIN (
        SELECT subject_id, MIN(cohort_start_date) AS outcome_date
        FROM   @cohort_database_schema.@cohort_table
        WHERE  cohort_definition_id = @outcome_id
        GROUP BY subject_id
    ) o ON  t.subject_id        = o.subject_id
        AND o.outcome_date     >= t.cohort_start_date
        AND o.outcome_date     <=
              CASE WHEN op.observation_period_end_date < t.cohort_end_date
                   THEN op.observation_period_end_date
                   ELSE t.cohort_end_date END
    WHERE t.cohort_definition_id = @target_id
      AND NOT EXISTS (
          SELECT 1
          FROM   @cohort_database_schema.@cohort_table pre
          WHERE  pre.subject_id           = t.subject_id
            AND  pre.cohort_definition_id = @outcome_id
            AND  pre.cohort_start_date    < t.cohort_start_date
      )
) x
@person_join
;
