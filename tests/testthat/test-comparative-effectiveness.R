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

test_that(".readCmSettings parses the two-column CSV over core defaults", {
  f <- tempfile(fileext = ".csv")
  writeLines(c("parameter,value",
               "targetId,101", "comparatorId,202", "psMethod,weighting",
               "riskWindowEnd,365", "forceIfNotComparable,FALSE",
               "outcomeIds,5", "outcomeIds,6"),
             f)
  s <- UEHCoreAnalytics:::.readCmSettings(f)
  expect_identical(s$targetId, 101)
  expect_identical(s$comparatorId, 202)
  expect_identical(s$psMethod, "weighting")
  expect_identical(s$riskWindowEnd, 365)
  expect_false(s$forceIfNotComparable)
  expect_identical(s$outcomeIds, c(5, 6))
  expect_identical(s$riskWindowStart, 1)      # default kept
  expect_identical(s$minCohortSize, 100)      # default kept
})

test_that(".readCmSettings: missing file + argument overrides, and validation", {
  # no file -> defaults, ids must come from arguments
  expect_error(UEHCoreAnalytics:::.readCmSettings(NULL),
               "targetId and comparatorId must be set")
  s <- UEHCoreAnalytics:::.readCmSettings(NULL, targetId = 1L, comparatorId = 2L)
  expect_identical(s$targetId, 1L)
  expect_identical(s$psMethod, "matching")
  # function args override the CSV
  f <- tempfile(fileext = ".csv")
  writeLines(c("parameter,value", "targetId,101", "comparatorId,202"), f)
  s <- UEHCoreAnalytics:::.readCmSettings(f, targetId = 9L)
  expect_identical(s$targetId, 9L)
  expect_identical(s$comparatorId, 202)
  # identical arms rejected
  expect_error(UEHCoreAnalytics:::.readCmSettings(f, targetId = 202),
               "must differ")
  # unknown parameter rejected
  f2 <- tempfile(fileext = ".csv")
  writeLines(c("parameter,value", "targetId,1", "comparatorId,2", "bogus,3"), f2)
  expect_error(UEHCoreAnalytics:::.readCmSettings(f2), "Unknown CohortMethod parameter")
  # bad psMethod rejected
  f3 <- tempfile(fileext = ".csv")
  writeLines(c("parameter,value", "targetId,1", "comparatorId,2", "psMethod,magic"), f3)
  expect_error(UEHCoreAnalytics:::.readCmSettings(f3), "psMethod")
})

test_that(".assessComparability decision branches", {
  a <- UEHCoreAnalytics:::.assessComparability
  expect_false(a(0.7, 0.5, nTarget = 10, nComparator = 500, minCohortSize = 100)$comparable)
  expect_match(a(0.7, 0.5, 10, 500, minCohortSize = 100)$reason, "sample size")
  expect_false(a(0.7, 0.1, 500, 500)$comparable)
  expect_match(a(0.7, 0.1, 500, 500)$reason, "equipoise")
  expect_false(a(0.95, 0.5, 500, 500)$comparable)
  expect_match(a(0.95, 0.5, 500, 500)$reason, "AUC")
  ok <- a(0.7, 0.5, 500, 500)
  expect_true(ok$comparable)
  # NA metrics do not veto
  expect_true(a(NA_real_, NA_real_, 500, 500)$comparable)
})

test_that(".flagCorrelatedPairs flags |cor| >= threshold, skips zero-variance", {
  m <- matrix(c(1, 2, 3, 4,
                2, 4, 6, 8,     # perfectly correlated with col 1
                5, 5, 5, 5),    # zero variance -> skipped
              nrow = 4, byrow = FALSE)
  colnames(m) <- c("10", "11", "12")
  pairs <- UEHCoreAnalytics:::.flagCorrelatedPairs(m, threshold = 0.9)
  expect_equal(nrow(pairs), 1)
  expect_setequal(pairs$covariateId1, 10)
  expect_setequal(pairs$covariateId2, 11)
  expect_equal(pairs$correlation, 1)
  expect_equal(nrow(UEHCoreAnalytics:::.flagCorrelatedPairs(m[, 3, drop = FALSE])), 0)
  expect_equal(nrow(UEHCoreAnalytics:::.flagCorrelatedPairs(NULL)), 0)
})

test_that(".buildCovariateMatrix builds a dense matrix and respects the cap", {
  long <- data.frame(
    rowId         = c(1, 1, 2, 2, 3),
    covariateId   = c(10, 11, 10, 11, 10),
    covariateValue = c(1, 0, 0, 1, 1)
  )
  m <- UEHCoreAnalytics:::.buildCovariateMatrix(long)
  expect_equal(dim(m), c(3, 2))
  expect_equal(colnames(m), c("10", "11"))
  expect_equal(unname(m[1, "10"]), 1)
  expect_equal(unname(m[2, "11"]), 1)
  expect_equal(unname(m[3, "11"]), 0)
  expect_null(UEHCoreAnalytics:::.buildCovariateMatrix(long, maxCols = 1))
  expect_null(UEHCoreAnalytics:::.buildCovariateMatrix(long[0, ]))
})

test_that("runComparativeEffectiveness runs end to end on the synthetic CDM", {
  skip_if_not_installed("RSQLite")
  synth <- buildSyntheticCdm()
  con <- DBI::dbConnect(RSQLite::SQLite(), synth$cdmFile)
  on.exit(DBI::dbDisconnect(con))
  if (!DBI::dbExistsTable(con, "cohort")) {
    generateStudyCohorts(synth$config, studyPackage = "TestStudyPkg", incremental = FALSE)
  }
  # two exposure arms (9001/9002) carved out of cohort 1, split by subject parity
  if (DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM cohort WHERE cohort_definition_id IN (9001, 9002)")$n == 0) {
    DBI::dbExecute(con, "INSERT INTO cohort SELECT 9001, subject_id, cohort_start_date, cohort_end_date FROM cohort WHERE cohort_definition_id = 1 AND subject_id % 2 = 1")
    DBI::dbExecute(con, "INSERT INTO cohort SELECT 9002, subject_id, cohort_start_date, cohort_end_date FROM cohort WHERE cohort_definition_id = 1 AND subject_id % 2 = 0")
  }

  expect_no_error(
    runComparativeEffectiveness(synth$config, studyPackage = "TestStudyPkg")
  )
  cmDir <- file.path(synth$outFolder, "comparativeEffectiveness")
  expect_true(dir.exists(cmDir))
  decision <- read.csv(file.path(cmDir, "comparabilityDecision.csv"))
  expect_setequal(names(decision), c("databaseId", "targetId", "comparatorId", "comparable", "reason"))
  expect_equal(decision$targetId, 9001)
  expect_equal(decision$comparatorId, 9002)
  expect_true(file.exists(file.path(cmDir, "psModelMetrics.csv")))
  metrics <- read.csv(file.path(cmDir, "psModelMetrics.csv"))
  expect_gt(metrics$nTarget, 0)
  expect_gt(metrics$nComparator, 0)
  expect_true(file.exists(file.path(cmDir, "ps_9001_vs_9002.png")))
  # forceIfNotComparable = TRUE in the fixture settings, so outcome models are attempted
  resultsFile <- file.path(cmDir, "outcomeModelResults.csv")
  if (file.exists(resultsFile)) {
    res <- read.csv(resultsFile)
    expect_true(all(c("hazardRatio", "ci95Lb", "ci95Ub", "eventsTarget", "eventsComparator") %in% names(res)))
    expect_true(all(res$outcomeId == 2))
  }
})
