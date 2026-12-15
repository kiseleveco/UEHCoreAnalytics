# Copyright 2026 Observational Health Data Sciences and Informatics
# All rights belongs to EAU UroEvidenceHub
#
# Licensed under the Apache License, Version 2.0 (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at
#
#     http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing, software
# distributed under the License is distributed on an "AS IS" BASIS,
# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and
# limitations under the License.

# Shared fixture: a small synthetic OMOP CDM in SQLite + a minimal TestStudyPkg
# study package, both installed/built once per test session.
#
# Returns a list with: cdmFile, workDir, libDir, config, outFolder.

.ep <- function(s) as.numeric(as.Date(s)) * 86400          # date string -> epoch seconds
.fromEp <- function(x) as.Date(as.numeric(x) / 86400, origin = "1970-01-01")

buildSyntheticCdm <- function(seed = 42) {
  if (exists(".syntheticCdm", envir = .GlobalEnv)) {
    return(get(".syntheticCdm", envir = .GlobalEnv))
  }
  suppressWarnings(suppressMessages({
    library(DatabaseConnector)
    library(RSQLite)
  }))
  set.seed(seed)
  workDir <- tempfile("ueh_test_")
  dir.create(workDir, recursive = TRUE)

  # --- CDM -------------------------------------------------------------------
  cdmFile <- file.path(workDir, "synthetic_cdm.sqlite")
  con <- dbConnect(SQLite(), cdmFile)
  ddl <- c(
    "CREATE TABLE person (person_id INTEGER PRIMARY KEY, gender_concept_id INTEGER, year_of_birth INTEGER, month_of_birth INTEGER, day_of_birth INTEGER, birth_datetime TEXT, race_concept_id INTEGER DEFAULT 0, ethnicity_concept_id INTEGER DEFAULT 0, location_id INTEGER, provider_id INTEGER, care_site_id INTEGER, person_source_value TEXT, gender_source_value TEXT, gender_source_concept_id INTEGER DEFAULT 0, race_source_value TEXT, race_source_concept_id INTEGER DEFAULT 0, ethnicity_source_value TEXT, ethnicity_source_concept_id INTEGER DEFAULT 0)",
    "CREATE TABLE observation_period (observation_period_id INTEGER PRIMARY KEY, person_id INTEGER, observation_period_start_date TEXT, observation_period_end_date TEXT, period_type_concept_id INTEGER DEFAULT 0)",
    "CREATE TABLE condition_occurrence (condition_occurrence_id INTEGER PRIMARY KEY, person_id INTEGER, condition_concept_id INTEGER, condition_start_date TEXT, condition_end_date TEXT, condition_type_concept_id INTEGER DEFAULT 0, condition_status_concept_id INTEGER DEFAULT 0, stop_reason TEXT, provider_id INTEGER, visit_occurrence_id INTEGER, visit_detail_id INTEGER, condition_source_value TEXT, condition_source_concept_id INTEGER DEFAULT 0, condition_status_source_value TEXT)",
    "CREATE TABLE condition_era (condition_era_id INTEGER PRIMARY KEY, person_id INTEGER, condition_concept_id INTEGER, condition_era_start_date TEXT, condition_era_end_date TEXT, condition_occurrence_count INTEGER)",
    "CREATE TABLE drug_exposure (drug_exposure_id INTEGER PRIMARY KEY, person_id INTEGER, drug_concept_id INTEGER, drug_exposure_start_date TEXT, drug_exposure_end_date TEXT, drug_type_concept_id INTEGER DEFAULT 0, quantity REAL, provider_id INTEGER, visit_occurrence_id INTEGER, drug_source_concept_id INTEGER DEFAULT 0, drug_source_value TEXT)",
    "CREATE TABLE drug_era (drug_era_id INTEGER PRIMARY KEY, person_id INTEGER, drug_concept_id INTEGER, drug_era_start_date TEXT, drug_era_end_date TEXT, drug_exposure_count INTEGER, gap_days INTEGER)",
    "CREATE TABLE procedure_occurrence (procedure_occurrence_id INTEGER PRIMARY KEY, person_id INTEGER, procedure_concept_id INTEGER, procedure_date TEXT, procedure_type_concept_id INTEGER DEFAULT 0, provider_id INTEGER, visit_occurrence_id INTEGER, procedure_source_concept_id INTEGER DEFAULT 0)",
    "CREATE TABLE measurement (measurement_id INTEGER PRIMARY KEY, person_id INTEGER, measurement_concept_id INTEGER, measurement_date TEXT, measurement_datetime TEXT, measurement_type_concept_id INTEGER DEFAULT 0, operator_concept_id INTEGER DEFAULT 0, value_as_number REAL, value_as_concept_id INTEGER DEFAULT 0, unit_concept_id INTEGER DEFAULT 0, range_low REAL, range_high REAL, provider_id INTEGER, visit_occurrence_id INTEGER, visit_detail_id INTEGER, measurement_source_value TEXT, measurement_source_concept_id INTEGER DEFAULT 0, unit_source_value TEXT, value_source_value TEXT)",
    "CREATE TABLE device_exposure (device_exposure_id INTEGER PRIMARY KEY, person_id INTEGER, device_concept_id INTEGER, device_exposure_start_date TEXT, device_exposure_end_date TEXT, device_type_concept_id INTEGER DEFAULT 0, provider_id INTEGER, visit_occurrence_id INTEGER)",
    "CREATE TABLE observation (observation_id INTEGER PRIMARY KEY, person_id INTEGER, observation_concept_id INTEGER, observation_date TEXT, observation_type_concept_id INTEGER DEFAULT 0, value_as_number REAL, value_as_string TEXT, value_as_concept_id INTEGER DEFAULT 0, provider_id INTEGER, visit_occurrence_id INTEGER)",
    "CREATE TABLE visit_occurrence (visit_occurrence_id INTEGER PRIMARY KEY, person_id INTEGER, visit_concept_id INTEGER, visit_start_date TEXT, visit_end_date TEXT, visit_type_concept_id INTEGER DEFAULT 0, care_site_id INTEGER, provider_id INTEGER)",
    "CREATE TABLE death (person_id INTEGER PRIMARY KEY, death_date TEXT, death_type_concept_id INTEGER DEFAULT 0, cause_concept_id INTEGER DEFAULT 0)",
    "CREATE TABLE concept (concept_id INTEGER PRIMARY KEY, concept_name TEXT, domain_id TEXT, vocabulary_id TEXT, concept_class_id TEXT, standard_concept TEXT, concept_code TEXT, valid_start_date TEXT, valid_end_date TEXT, invalid_reason TEXT)",
    "CREATE TABLE concept_ancestor (ancestor_concept_id INTEGER, descendant_concept_id INTEGER, min_levels_of_separation INTEGER, max_levels_of_separation INTEGER)",
    "CREATE TABLE concept_relationship (concept_id_1 INTEGER, concept_id_2 INTEGER, relationship_id TEXT, valid_start_date TEXT, valid_end_date TEXT, invalid_reason TEXT)",
    "CREATE TABLE vocabulary (vocabulary_id TEXT PRIMARY KEY, vocabulary_name TEXT, vocabulary_version TEXT)",
    "CREATE TABLE domain (domain_id TEXT PRIMARY KEY, domain_name TEXT, domain_concept_id INTEGER)",
    "CREATE TABLE concept_class (concept_class_id TEXT PRIMARY KEY, concept_class_name TEXT, concept_class_concept_id INTEGER)",
    "CREATE TABLE relationship (relationship_id TEXT PRIMARY KEY, relationship_name TEXT, is_hierarchical TEXT, defines_ancestry TEXT, reverse_relationship_id TEXT, relationship_concept_id INTEGER)",
    "CREATE TABLE location (location_id INTEGER PRIMARY KEY, address_1 TEXT, city TEXT, state TEXT, zip TEXT, county TEXT, location_source_value TEXT)",
    "CREATE TABLE care_site (care_site_id INTEGER PRIMARY KEY, care_site_name TEXT, place_of_service_concept_id INTEGER DEFAULT 0, location_id INTEGER, care_site_source_value TEXT)",
    "CREATE TABLE provider (provider_id INTEGER PRIMARY KEY, provider_name TEXT, specialty_concept_id INTEGER DEFAULT 0, care_site_id INTEGER, year_of_birth INTEGER, gender_concept_id INTEGER DEFAULT 0)"
  )
  for (s in ddl) dbExecute(con, s)

  concepts <- data.frame(
    concept_id = c(900001:900004, 4329847, 8507, 8532, 0),
    concept_name = c("MI descendant", "Target disease", "Outcome event", "Comorbidity",
                     "Charlson MI ancestor", "Male", "Female", "None"),
    domain_id = c("Condition", "Condition", "Condition", "Condition", "Condition", "Gender", "Gender", "Gender"),
    vocabulary_id = "Test", concept_class_id = "Test", standard_concept = "S",
    concept_code = as.character(c(900001:900004, 4329847, 8507, 8532, 0)),
    valid_start_date = "2010-01-01", valid_end_date = "2030-12-31", invalid_reason = NA_character_,
    stringsAsFactors = FALSE
  )
  dbWriteTable(con, "concept", concepts, append = TRUE)
  dbWriteTable(con, "concept_ancestor",
               data.frame(ancestor_concept_id = 4329847, descendant_concept_id = 900001,
                          min_levels_of_separation = 1, max_levels_of_separation = 1), append = TRUE)
  dbExecute(con, "INSERT INTO vocabulary VALUES ('Test','Test','1')")
  dbExecute(con, "INSERT INTO domain VALUES ('Condition','Condition',900001)")
  dbExecute(con, "INSERT INTO domain VALUES ('Gender','Gender',8507)")
  dbExecute(con, "INSERT INTO concept_class VALUES ('Test','Test',900001)")

  nPerson <- 200
  persons <- data.frame(
    person_id = 1:nPerson,
    gender_concept_id = ifelse(runif(nPerson) < 0.5, 8507, 8532),
    year_of_birth = sample(1940:1990, nPerson, replace = TRUE),
    month_of_birth = sample(1:12, nPerson, replace = TRUE),
    day_of_birth = sample(1:28, nPerson, replace = TRUE),
    birth_datetime = NA_real_
  )
  persons$birth_datetime <- .ep(sprintf("%04d-%02d-%02d", persons$year_of_birth, persons$month_of_birth, persons$day_of_birth))
  dbWriteTable(con, "person", persons, append = TRUE)

  dbWriteTable(con, "observation_period", data.frame(
    observation_period_id = 1:nPerson, person_id = 1:nPerson,
    observation_period_start_date = .ep("2010-01-01"),
    observation_period_end_date = ifelse(sample(c(TRUE, FALSE), nPerson, replace = TRUE), .ep("2013-12-31"), .ep("2015-12-31")),
    period_type_concept_id = 0
  ), append = TRUE)

  diseasePersons <- sample(1:nPerson, 120)
  diseaseDates <- .ep(sprintf("2011-%02d-%02d", sample(1:12, 120, replace = TRUE), sample(1:28, 120, replace = TRUE)))
  dbWriteTable(con, "condition_occurrence",
               data.frame(condition_occurrence_id = seq_along(diseasePersons), person_id = diseasePersons,
                          condition_concept_id = 900002, condition_start_date = diseaseDates,
                          condition_end_date = diseaseDates), append = TRUE)

  outcomePersons <- sample(diseasePersons, 50)
  outcomeDates <- ifelse(runif(50) < 0.3,
                         .ep(sprintf("2010-%02d-%02d", sample(1:12, 50, replace = TRUE), sample(1:28, 50, replace = TRUE))),
                         .ep(sprintf("2012-%02d-%02d", sample(1:12, 50, replace = TRUE), sample(1:28, 50, replace = TRUE))))
  ocId <- 1000L
  for (i in seq_along(outcomePersons)) {
    dbExecute(con, sprintf("INSERT INTO condition_occurrence VALUES (%d, %d, 900003, %s, %s, 0, 0, NULL, NULL, NULL, NULL, NULL, 0, NULL)",
                           ocId + i, outcomePersons[i], outcomeDates[i], outcomeDates[i]))
    if (i %% 10 == 0) {
      dbExecute(con, sprintf("INSERT INTO condition_occurrence VALUES (%d, %d, 900003, %s, %s, 0, 0, NULL, NULL, NULL, NULL, NULL, 0, NULL)",
                             3000L + i, outcomePersons[i], .ep("2013-06-15"), .ep("2013-06-15")))
    }
  }

  deathPersons <- sample(diseasePersons, 10)
  dbWriteTable(con, "death", data.frame(
    person_id = deathPersons,
    death_date = .ep(sprintf("2013-%02d-%02d", sample(1:12, 10, replace = TRUE), sample(1:28, 10, replace = TRUE))),
    death_type_concept_id = 0, cause_concept_id = 0), append = TRUE)

  comorbPersons <- sample(diseasePersons, 60)
  dbWriteTable(con, "condition_occurrence",
               data.frame(condition_occurrence_id = 2000L + seq_along(comorbPersons), person_id = comorbPersons,
                          condition_concept_id = 900004,
                          condition_start_date = .ep(sprintf("2010-%02d-%02d", sample(1:12, 60, replace = TRUE), sample(1:28, 60, replace = TRUE))),
                          condition_end_date = NA_real_), append = TRUE)
  # fix end dates (same as start)
  dbExecute(con, "UPDATE condition_occurrence SET condition_end_date = condition_start_date WHERE condition_concept_id = 900004")

  miPersons <- sample(diseasePersons, 40)
  dbWriteTable(con, "condition_era",
               data.frame(condition_era_id = seq_along(miPersons), person_id = miPersons,
                          condition_concept_id = 900001,
                          condition_era_start_date = .ep(sprintf("2010-%02d-%02d", sample(1:12, 40, replace = TRUE), sample(1:28, 40, replace = TRUE))),
                          condition_era_end_date = NA_real_, condition_occurrence_count = 1), append = TRUE)
  dbExecute(con, "UPDATE condition_era SET condition_era_end_date = condition_era_start_date")
  dbDisconnect(con)

  # --- minimal study package ---------------------------------------------------
  pkgDir <- file.path(workDir, "TestStudyPkg")
  dir.create(file.path(pkgDir, "R"), recursive = TRUE)
  dir.create(file.path(pkgDir, "inst/settings"), recursive = TRUE)
  dir.create(file.path(pkgDir, "inst/cohorts"), recursive = TRUE)
  dir.create(file.path(pkgDir, "inst/sql/sql_server"), recursive = TRUE)
  writeLines(c("Package: TestStudyPkg", "Type: Package", "Title: Test Study", "Version: 0.1.0",
               "Authors@R: person('Test', 'Author', email='t@t.t', role=c('aut','cre'))",
               "Description: Synthetic test study package.", "Encoding: UTF-8", "License: MIT"),
             file.path(pkgDir, "DESCRIPTION"))
  writeLines("export(dummy)", file.path(pkgDir, "NAMESPACE"))
  writeLines("dummy <- function() 1", file.path(pkgDir, "R/dummy.R"))
  writeLines(c("cohort_name,cohortId,atlasId",
               "Target disease,1,1", "Outcome event,2,2", "Death,3,3", "Test comorbidity,4,4"),
             file.path(pkgDir, "inst/settings/CohortsToCreate.csv"))
  writeLines(c("target_id,target_name,outcome_id,outcome_name,episodic,chronic",
               "1,Target disease,2,Outcome event,1,0",
               "1,Target disease,2,Outcome event,0,1",
               "1,Target disease,3,Death,1,0"),
             file.path(pkgDir, "inst/settings/IRsettings.csv"))
  writeLines(c("cohortId,comorbidity_name", "4,TestComorbidity"),
             file.path(pkgDir, "inst/settings/Comorbidities.csv"))
  writeLines(c("cohortId,cohortName,anchorCohortId,start,end,where",
               '90001,Target with outcome,1,START(2),anchor,"IN(2,0,36500)"'),
             file.path(pkgDir, "inst/settings/DerivedCohorts.csv"))
  writeLines(c("target_id,target_name,outcome_id,outcome_name",
               "1,Target disease,2,Outcome event"),
             file.path(pkgDir, "inst/settings/TimeDistributionSettings.csv"))
  writeLines(c("parameter,value",
               "targetId,9001", "comparatorId,9002", "outcomeIds,2",
               "psMethod,matching", "riskWindowStart,1", "riskWindowEnd,1095",
               "minCohortSize,10", "minOutcomeEvents,1", "forceIfNotComparable,TRUE",
               "restrictToCommonPeriod,FALSE", "firstExposureOnly,FALSE", "washoutPeriod,0",
               "caliper,0.5", "maxRatio,1"),
             file.path(pkgDir, "inst/settings/CohortMethodSettings.csv"))
  writeLines("900004", file.path(pkgDir, "inst/settings/conceptsToExclude.csv"))
  writeLines(c("cohortId,cohortName", "500,Fake phenotype"),
             file.path(pkgDir, "inst/settings/PhenotypeCohorts.csv"))
  writeLines(c("cohortId,cohortName,anchorCohortId,start,end,where",
               '91001,Age 40-80 at index,1,START(1),anchor,"AGE(40,80)"',
               '91002,Index year 2011,1,START(1),anchor,"YEAR(2011,2011)"',
               '91003,Age 40-80 and year 2011,1,START(1),anchor,"AGE(40,80) & YEAR(2011,2011)"'),
             file.path(pkgDir, "inst/settings/DerivedCohortsAge.csv"))

  # --- fake phenotype package exporting getPlCohortDefinitionSet -------------
  plDir <- file.path(workDir, "FakePhenoPkg")
  dir.create(file.path(plDir, "R"), recursive = TRUE)
  writeLines(c("Package: FakePhenoPkg", "Type: Package", "Title: Fake Phenotypes", "Version: 0.1.0",
               "Authors@R: person('Test', 'Author', email='t@t.t', role=c('aut','cre'))",
               "Description: Fake phenotype library for tests.", "Encoding: UTF-8", "License: MIT"),
             file.path(plDir, "DESCRIPTION"))
  writeLines("export(getPlCohortDefinitionSet)", file.path(plDir, "NAMESPACE"))
  writeLines(paste0(
    "getPlCohortDefinitionSet <- function(cohortIds) {\n",
    "  sql <- paste(\n",
    "    'DELETE FROM @target_database_schema.@target_cohort_table WHERE cohort_definition_id = @target_cohort_id;',\n",
    "    'INSERT INTO @target_database_schema.@target_cohort_table (cohort_definition_id, subject_id, cohort_start_date, cohort_end_date)',\n",
    "    'SELECT @target_cohort_id, co.person_id, MIN(co.condition_start_date), MIN(co.condition_start_date)',\n",
    "    'FROM @cdm_database_schema.condition_occurrence co',\n",
    "    'WHERE co.condition_concept_id = 900004 GROUP BY co.person_id;',\n",
    "    sep = '\\n')\n",
    "  data.frame(cohortId = as.integer(cohortIds),\n",
    "             cohortName = paste0('Phenotype ', cohortIds),\n",
    "             json = '{}', sql = sql, stringsAsFactors = FALSE)\n",
    "}"
  ), file.path(plDir, "R/pl.R"))
  for (id in 1:4) writeLines("{}", file.path(pkgDir, sprintf("inst/cohorts/%d.json", id)))

  cohortSql <- list(
    "1" = "DELETE FROM @target_database_schema.@target_cohort_table WHERE cohort_definition_id = @target_cohort_id;
INSERT INTO @target_database_schema.@target_cohort_table (cohort_definition_id, subject_id, cohort_start_date, cohort_end_date)
SELECT @target_cohort_id, co.person_id, MIN(co.condition_start_date), MAX(op.observation_period_end_date)
FROM @cdm_database_schema.condition_occurrence co
JOIN @cdm_database_schema.observation_period op ON op.person_id = co.person_id
WHERE co.condition_concept_id = 900002
GROUP BY co.person_id;",
    "2" = "DELETE FROM @target_database_schema.@target_cohort_table WHERE cohort_definition_id = @target_cohort_id;
INSERT INTO @target_database_schema.@target_cohort_table (cohort_definition_id, subject_id, cohort_start_date, cohort_end_date)
SELECT @target_cohort_id, co.person_id, co.condition_start_date, co.condition_start_date
FROM @cdm_database_schema.condition_occurrence co
WHERE co.condition_concept_id = 900003;",
    "3" = "DELETE FROM @target_database_schema.@target_cohort_table WHERE cohort_definition_id = @target_cohort_id;
INSERT INTO @target_database_schema.@target_cohort_table (cohort_definition_id, subject_id, cohort_start_date, cohort_end_date)
SELECT @target_cohort_id, d.person_id, d.death_date, d.death_date
FROM @cdm_database_schema.death d;",
    "4" = "DELETE FROM @target_database_schema.@target_cohort_table WHERE cohort_definition_id = @target_cohort_id;
INSERT INTO @target_database_schema.@target_cohort_table (cohort_definition_id, subject_id, cohort_start_date, cohort_end_date)
SELECT @target_cohort_id, co.person_id, MIN(co.condition_start_date), MIN(co.condition_start_date)
FROM @cdm_database_schema.condition_occurrence co
WHERE co.condition_concept_id = 900004
GROUP BY co.person_id;"
  )
  for (id in names(cohortSql)) writeLines(cohortSql[[id]], file.path(pkgDir, sprintf("inst/sql/sql_server/%s.sql", id)))

  # --- install both packages into a temp library -------------------------------
  libDir <- file.path(workDir, "lib")
  dir.create(libDir)
  pkgRoot <- normalizePath("..", mustWork = FALSE)
  if (!file.exists(file.path(pkgRoot, "DESCRIPTION"))) pkgRoot <- getwd()
  system2("R", c("CMD", "INSTALL", "--library", shQuote(libDir), shQuote(pkgRoot)), stdout = FALSE, stderr = FALSE)
  system2("R", c("CMD", "INSTALL", "--library", shQuote(libDir), shQuote(pkgDir)), stdout = FALSE, stderr = FALSE)
  system2("R", c("CMD", "INSTALL", "--library", shQuote(libDir), shQuote(plDir)), stdout = FALSE, stderr = FALSE)
  .libPaths(c(libDir, .libPaths()))
  suppressWarnings(suppressMessages({
    library(UEHCoreAnalytics)
    library(TestStudyPkg)
  }))

  outFolder <- file.path(workDir, "output")
  config <- createCoreConfig(
    connectionDetails = createConnectionDetails(dbms = "sqlite", server = cdmFile),
    cdmDatabaseSchema = "main",
    cohortDatabaseSchema = "main",
    cohortTable = "cohort",
    databaseId = "SynthDB",
    outputFolder = outFolder,
    minCellCount = 5
  )

  synth <- list(cdmFile = cdmFile, workDir = workDir, libDir = libDir,
                pkgRoot = pkgRoot, config = config, outFolder = outFolder)
  assign(".syntheticCdm", synth, envir = .GlobalEnv)
  synth
}
