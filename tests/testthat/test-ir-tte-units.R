# Copyright 2026 Observational Health Data Sciences and Informatics
# All rights belongs to EAU UroEvidenceHub
#
# Licensed under the Apache License, Version 2.0 (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at
#
#     http://www.apache.org/licenses/LICENSE-2.0

test_that("IR plan parsing: chronic/episodic flags and id filtering", {
  f <- tempfile(fileext = ".csv")
  writeLines(c("target_id,target_name,outcome_id,outcome_name,episodic,chronic",
               "1780,PCa,1802,Death,0,1", "1780,PCa,1803,Retention,1,0", "90100,BM,1813,Hosp,1,0"), f)
  p <- UEHCoreAnalytics:::.readIRPlan(f, targetCohortIds = 1780)
  expect_equal(nrow(p), 2)
  expect_identical(p$is_chronic, c(TRUE, FALSE))
  expect_error(UEHCoreAnalytics:::.readIRPlan(f, outcomeCohortIds = 99999), "No target/outcome pairs")
})

test_that("IR row: Poisson CI and small-cell suppression", {
  r <- UEHCoreAnalytics:::.irRow(1, 2, "Out", "episodic", 100, 10, 50, 5, "DB", "T")
  expect_equal(r$incidenceRatePer1000Py, 200)
  expect_false(is.na(r$ci95Lb))
  expect_lt(r$ci95Lb, r$incidenceRatePer1000Py)
  expect_gt(r$ci95Ub, r$incidenceRatePer1000Py)
  rs <- UEHCoreAnalytics:::.irRow(1, 2, "Out", "chronic", 100, 3, 50, 5, "DB", "T",
                                 stratum = "sex", stratumValue = "Male")
  expect_true(is.na(rs$nEvents))
  expect_equal(rs$stratum, "sex")
})

test_that("suppressSmallCells applies the OHDSI -minCellCount convention", {
  df <- data.frame(n = c(0, 1, 4, 5, 100))
  s <- suppressSmallCells(df, "n", 5)
  expect_identical(s$n, c(0, -5, -5, 5, 100))
})

test_that("KM table and 3-year estimate", {
  tte <- data.frame(timeToEvent = c(100, 200, 400, 1095, 2000), event = c(1L, 1L, 0L, 1L, 0L))
  km <- UEHCoreAnalytics:::.kmTable(tte)
  expect_equal(sum(km$n_event), 3)
  est <- UEHCoreAnalytics:::.kmAt(km, 1095)
  expect_false(is.na(est$surv))
  expect_lte(est$surv, 1)
})

test_that("Aalen-Johansen CIF matches a hand-computed example", {
  # times 1..5, status 1,2,0,1,2 -> CIF_1 ends at 0.5, S(any event) ends at 0
  cif <- UEHCoreAnalytics:::.ajCif(c(1, 2, 3, 4, 5), c(1L, 2L, 0L, 1L, 2L), failCode = 1)
  expect_equal(nrow(cif), 4)
  expect_equal(cif$cif[4], 0.5)
  expect_equal(cif$n_risk[1], 5)
  expect_equal(cif$n_competing[2], 1)
  expect_lt(cif$surv_any_event[4], 1e-12)
})

test_that("competing-risk merge: outcome wins ties, death can censor the outcome", {
  outDf <- data.frame(subjectId = c(1, 2, 3), timeToEvent = c(10, 5, 8), event = c(1L, 0L, 1L))
  deaDf <- data.frame(subjectId = c(1, 2, 3), timeToEvent = c(20, 3, 4), event = c(1L, 1L, 1L))
  m <- UEHCoreAnalytics:::.mergeCompeting(outDf, deaDf)
  expect_identical(m$status, c(1L, 2L, 2L))
  expect_identical(m$time, c(10, 3, 4))
  # subject without a death record censors normally
  m2 <- UEHCoreAnalytics:::.mergeCompeting(outDf, deaDf[1, ])
  expect_equal(m2$status[2], 0)
})

test_that("stratum label helpers", {
  expect_identical(UEHCoreAnalytics:::.sexLabel(c(8507, 8532, 0)), c("Male", "Female", "Other"))
  expect_identical(as.character(UEHCoreAnalytics:::.ageGroup(c(0, 9, 10, 95, 100))),
                   c("0-9", "0-9", "10-19", "90-99", "100+"))
  expect_identical(as.character(UEHCoreAnalytics:::.ageGroup(c(17, 18, 70), breaks = c(0, 18, 65))),
                   c("0-17", "18-64", "65+"))
  expect_identical(as.character(UEHCoreAnalytics:::.charlsonGroup(c(0, 1, 2, 3, 7))),
                   c("0", "1", "2", "3+", "3+"))
})

test_that("day-difference binning: central bin [-5,5), half-open, empty bins filled", {
  b <- UEHCoreAnalytics:::.binDayDifference(c(-12, -5, -4, 4, 5, 14, 100), binWidth = 10)
  expect_equal(b$binLabel[b$binIndex == 0], "[-5, 5)")
  expect_equal(b$binLabel[b$binIndex == 1], "[5, 15)")
  expect_equal(b$binLabel[b$binIndex == -1], "[-15, -5)")
  expect_equal(b$nPersons[b$binIndex == 0], 3)
  expect_equal(b$nPersons[b$binIndex == 1], 2)
  expect_equal(nrow(b), 12) # empty bins between -1 and 10 filled
  expect_equal(nrow(UEHCoreAnalytics:::.binDayDifference(numeric(0))), 0)
  bw <- UEHCoreAnalytics:::.binDayDifference(c(0, 0, 3), nPersons = c(2, 5, 1))
  expect_equal(bw$nPersons[bw$binIndex == 0], 8)
})

test_that("stratum SQL fragments: person join baked with schema, s.-qualified columns", {
  s <- UEHCoreAnalytics:::.buildStratumSelect(
    "t", needSubjectId = TRUE, stratifyBy = c("sex", "ageGroup"),
    cdmDatabaseSchema = "cdm.dbo", indexExpr = "t.cohort_start_date",
    ageYears = UEHCoreAnalytics:::.ageYearsExpr("sqlserver"))
  expect_match(s$personJoin, "INNER JOIN cdm.dbo.person p ON p.person_id = t.subject_id")
  expect_match(s$stratumSelect, "t.subject_id AS subject_id")
  expect_match(s$stratumSelect, "p.gender_concept_id AS sex_raw")
  expect_match(s$stratumSelect, "DATEDIFF\\(year, p.birth_datetime, t.cohort_start_date\\) AS age_raw")
  s0 <- UEHCoreAnalytics:::.buildStratumSelect(
    "t", needSubjectId = FALSE, stratifyBy = character(0),
    cdmDatabaseSchema = "cdm.dbo", indexExpr = "t.cohort_start_date",
    ageYears = UEHCoreAnalytics:::.ageYearsExpr("sqlserver"))
  expect_equal(s0$personJoin, "")
  expect_equal(s0$stratumSelect, "")
})
