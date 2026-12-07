# Copyright 2026 Observational Health Data Sciences and Informatics
# All rights belongs to EAU UroEvidenceHub
#
# Licensed under the Apache License, Version 2.0 (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at
#
#     http://www.apache.org/licenses/LICENSE-2.0

test_that("overlap cohorts from a phenotype package become covariates, not characterized cohorts", {
  skip_if_not_installed("RSQLite")
  synth <- buildSyntheticCdm()
  con <- DBI::dbConnect(RSQLite::SQLite(), synth$cdmFile)
  on.exit(DBI::dbDisconnect(con))
  if (!DBI::dbExistsTable(con, "cohort")) {
    generateStudyCohorts(synth$config, studyPackage = "TestStudyPkg", incremental = FALSE)
    createDerivedCohorts(synth$config, studyPackage = "TestStudyPkg",
                         derivedCohortTable = "cohort_derived", appendToBase = TRUE)
  }

  expect_no_error(
    runCharacterizationAnalyses(synth$config, studyPackage = "TestStudyPkg",
                                cohortIds = c(1L, 2L),
                                overlapCohortPackage = "FakePhenoPkg",
                                exportSubFolder = "charOverlap",
                                runBreakdownIndexEvents = FALSE, runInclusionStatistics = FALSE,
                                runIncludedSourceConcepts = FALSE, runOrphanConcepts = FALSE,
                                runVisitContext = FALSE, runIncidenceRate = FALSE,
                                runTimeSeries = FALSE)
  )
  ovDir <- file.path(synth$outFolder, "charOverlap")
  # phenotype cohort 500 was instantiated into the cohort table
  n500 <- DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM cohort WHERE cohort_definition_id = 500")$n
  expect_gt(n500, 0)
  # ... but it is NOT part of the characterized cohorts
  cc <- read.csv(file.path(ovDir, "cohort.csv"))
  idCol <- intersect(c("cohortDefinitionId", "cohort_definition_id", "cohort_id"), names(cc))
  expect_length(idCol, 1)
  expect_setequal(cc[[idCol[1]]], c(1, 2))
  # ... instead it appears as a cohort-based binary covariate (analysis 973)
  refFile <- file.path(ovDir, "temporal_covariate_ref.csv")
  expect_true(file.exists(refFile))
  ref <- read.csv(refFile)
  aidCol <- intersect(c("analysisId", "analysis_id"), names(ref))
  expect_length(aidCol, 1)
  expect_true(any(ref[[aidCol[1]]] == 973))
  nameCol <- intersect(c("covariateName", "covariate_name"), names(ref))
  expect_length(nameCol, 1)
  expect_true(any(grepl("500", ref[[nameCol[1]]][ref[[aidCol[1]]] == 973])))
})

test_that("overlap cohort id collisions and missing package are rejected", {
  skip_if_not_installed("RSQLite")
  synth <- buildSyntheticCdm()
  con <- DBI::dbConnect(RSQLite::SQLite(), synth$cdmFile)
  on.exit(DBI::dbDisconnect(con))
  if (!DBI::dbExistsTable(con, "cohort")) {
    generateStudyCohorts(synth$config, studyPackage = "TestStudyPkg", incremental = FALSE)
  }
  # id 1 collides with a base cohort id from CohortsToCreate.csv
  expect_error(
    runCharacterizationAnalyses(synth$config, studyPackage = "TestStudyPkg",
                                cohortIds = 1L,
                                overlapCohortPackage = "FakePhenoPkg",
                                overlapCohortIds = 1L),
    "collide"
  )
  # package not installed
  expect_error(
    runCharacterizationAnalyses(synth$config, studyPackage = "TestStudyPkg",
                                cohortIds = 1L,
                                overlapCohortPackage = "NoSuchPkg123",
                                overlapCohortIds = 500L),
    "not installed"
  )
})
