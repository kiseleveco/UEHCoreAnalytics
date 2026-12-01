-- Creates and populates the session temp tables #charlson_scoring and
-- #charlson_concepts used by getCharlsonScores.sql.
-- The 17 categories and weights are the "Romano adaptation" exactly as in
-- FeatureExtraction v3.2.0 inst/sql/sql_server/CharlsonIndex.sql: a category
-- contributes its weight once if the patient has any condition_era
-- (descendant of the ancestor concept) starting on or before the index date.
-- Run once per connection (executeSql) before getCharlsonScores.sql.
--
-- Parameters (SqlRender):
--   @cdm_database_schema     schema containing the OMOP CDM (concept_ancestor)

IF OBJECT_ID('tempdb..#charlson_scoring', 'U') IS NOT NULL DROP TABLE #charlson_scoring;
CREATE TABLE #charlson_scoring (diag_category_id INT, diag_category_name VARCHAR(255), weight INT);

INSERT INTO #charlson_scoring (diag_category_id, diag_category_name, weight) VALUES
  (1,  'Myocardial infarction', 1),
  (2,  'Congestive heart failure', 1),
  (3,  'Peripheral vascular disease', 1),
  (4,  'Cerebrovascular disease', 1),
  (5,  'Dementia', 1),
  (6,  'Chronic pulmonary disease', 1),
  (7,  'Rheumatologic disease', 1),
  (8,  'Peptic ulcer disease', 1),
  (9,  'Mild liver disease', 1),
  (10, 'Diabetes (mild to moderate)', 1),
  (11, 'Diabetes with chronic complications', 2),
  (12, 'Hemoplegia or paralegia', 2),
  (13, 'Renal disease', 2),
  (14, 'Any malignancy', 2),
  (15, 'Moderate to severe liver disease', 3),
  (16, 'Metastatic solid tumor', 6),
  (17, 'AIDS', 6);

IF OBJECT_ID('tempdb..#charlson_concepts', 'U') IS NOT NULL DROP TABLE #charlson_concepts;
CREATE TABLE #charlson_concepts (diag_category_id INT, concept_id INT);

INSERT INTO #charlson_concepts (diag_category_id, concept_id)
SELECT 1 AS diag_category_id, descendant_concept_id FROM @cdm_database_schema.concept_ancestor WHERE ancestor_concept_id IN (4329847)
UNION ALL SELECT 2, descendant_concept_id FROM @cdm_database_schema.concept_ancestor WHERE ancestor_concept_id IN (316139)
UNION ALL SELECT 3, descendant_concept_id FROM @cdm_database_schema.concept_ancestor WHERE ancestor_concept_id IN (321052)
UNION ALL SELECT 4, descendant_concept_id FROM @cdm_database_schema.concept_ancestor WHERE ancestor_concept_id IN (381591, 434056)
UNION ALL SELECT 5, descendant_concept_id FROM @cdm_database_schema.concept_ancestor WHERE ancestor_concept_id IN (4182210)
UNION ALL SELECT 6, descendant_concept_id FROM @cdm_database_schema.concept_ancestor WHERE ancestor_concept_id IN (4063381)
UNION ALL SELECT 7, descendant_concept_id FROM @cdm_database_schema.concept_ancestor WHERE ancestor_concept_id IN (257628, 134442, 80800, 80809, 256197, 255348)
UNION ALL SELECT 8, descendant_concept_id FROM @cdm_database_schema.concept_ancestor WHERE ancestor_concept_id IN (4247120)
UNION ALL SELECT 9, descendant_concept_id FROM @cdm_database_schema.concept_ancestor WHERE ancestor_concept_id IN (4064161, 4212540)
UNION ALL SELECT 10, descendant_concept_id FROM @cdm_database_schema.concept_ancestor WHERE ancestor_concept_id IN (201820)
UNION ALL SELECT 11, descendant_concept_id FROM @cdm_database_schema.concept_ancestor WHERE ancestor_concept_id IN (443767, 442793)
UNION ALL SELECT 12, descendant_concept_id FROM @cdm_database_schema.concept_ancestor WHERE ancestor_concept_id IN (192606, 374022)
UNION ALL SELECT 13, descendant_concept_id FROM @cdm_database_schema.concept_ancestor WHERE ancestor_concept_id IN (4030518)
UNION ALL SELECT 14, descendant_concept_id FROM @cdm_database_schema.concept_ancestor WHERE ancestor_concept_id IN (443392)
UNION ALL SELECT 15, descendant_concept_id FROM @cdm_database_schema.concept_ancestor WHERE ancestor_concept_id IN (4245975, 4029488, 192680, 24966)
UNION ALL SELECT 16, descendant_concept_id FROM @cdm_database_schema.concept_ancestor WHERE ancestor_concept_id IN (432851)
UNION ALL SELECT 17, descendant_concept_id FROM @cdm_database_schema.concept_ancestor WHERE ancestor_concept_id IN (439727);
