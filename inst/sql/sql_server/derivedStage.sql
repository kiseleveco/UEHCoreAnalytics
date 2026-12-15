-- Staging for derived-cohort creation, built per derived cohort row. Fully
-- aggregate/join based: NO correlated subqueries (Redshift rejects those
-- patterns). Two levels:
--   #derived_stage_raw : per-entry rows of the referenced cohort ids, drawn
--                        from the base cohort table UNION the already-built
--                        derived cohorts (anchors may chain onto earlier rows).
--   #derived_stage     : one row per subject; pivot columns c<id>_start /
--                        c<id>_end (earliest start / latest end per cohort id),
--                        optional windowed columns w<k> (earliest entry among a
--                        token's ids within [anchor_start+lo, anchor_start+hi])
--                        and optional obs_end (end of the observation period
--                        containing the anchor start).
--
-- Parameters (SqlRender; do NOT repeat these token names in comments - SqlRender
-- renders @tokens even inside comments):
--   cohort_database_schema, cohort_table, derived_cohort_table, stage_ids,
--   pivot_list, select_list, window_list, obs_join, obs_end_col,
--   birth_join, birth_col, group_list

DROP TABLE IF EXISTS #derived_stage_raw;

SELECT c.subject_id, c.cohort_definition_id, c.cohort_start_date, c.cohort_end_date
INTO #derived_stage_raw
FROM (
  SELECT subject_id, cohort_definition_id, cohort_start_date, cohort_end_date
  FROM @cohort_database_schema.@cohort_table
  UNION ALL
  SELECT subject_id, cohort_definition_id, cohort_start_date, cohort_end_date
  FROM @cohort_database_schema.@derived_cohort_table
) c
WHERE c.cohort_definition_id IN (@stage_ids);

DROP TABLE IF EXISTS #derived_stage;

SELECT
  p.subject_id
  @select_list
  @window_list
  @obs_end_col
  @birth_col
INTO #derived_stage
FROM (
  SELECT
    r0.subject_id
    @pivot_list
  FROM #derived_stage_raw r0
  GROUP BY r0.subject_id
) p
@obs_join
@birth_join
LEFT JOIN #derived_stage_raw r ON r.subject_id = p.subject_id
GROUP BY @group_list;
