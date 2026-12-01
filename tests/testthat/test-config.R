# Copyright 2026 Observational Health Data Sciences and Informatics
# All rights belongs to EAU UroEvidenceHub
#
# Licensed under the Apache License, Version 2.0 (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at
#
#     http://www.apache.org/licenses/LICENSE-2.0

test_that("createCoreConfig builds a valid config", {
  cfg <- createCoreConfig(
    connectionDetails = list(dbms = "sqlserver", server = "db"),
    cdmDatabaseSchema = "cdm.dbo",
    cohortDatabaseSchema = "res.dbo",
    cohortTable = "cohort",
    databaseId = "MarketScan",
    outputFolder = tempdir()
  )
  expect_s3_class(cfg, "uehCoreConfig")
  expect_equal(cfg$vocabularyDatabaseSchema, "cdm.dbo") # defaults to CDM schema
  expect_equal(cfg$minCellCount, 5)
  expect_true(validateCoreConfig(cfg))
})

test_that("validateCoreConfig rejects bad input with clear errors", {
  cd <- list(dbms = "sqlserver")
  base <- list(connectionDetails = cd, cdmDatabaseSchema = "cdm.dbo",
               vocabularyDatabaseSchema = "cdm.dbo", cohortDatabaseSchema = "res.dbo",
               cohortTable = "cohort", databaseId = "DB", outputFolder = tempdir(),
               minCellCount = 5)
  # databaseId with a space
  bad <- base; bad$databaseId <- "has space"
  expect_error(validateCoreConfig(bad), "databaseId")
  # missing field
  expect_error(validateCoreConfig(list(databaseId = "x")), "must.include|required")
  # minCellCount must be a positive integer
  bad2 <- base; bad2$minCellCount <- 0
  expect_error(validateCoreConfig(bad2), "minCellCount")
  # connectionDetails without dbms
  bad3 <- base; bad3$connectionDetails <- list(server = "db")
  expect_error(validateCoreConfig(bad3), "dbms")
  # empty schema
  bad4 <- base; bad4$cohortTable <- ""
  expect_error(validateCoreConfig(bad4), "cohortTable")
})
