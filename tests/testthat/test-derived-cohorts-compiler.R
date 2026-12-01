# Copyright 2026 Observational Health Data Sciences and Informatics
# All rights belongs to EAU UroEvidenceHub
#
# Licensed under the Apache License, Version 2.0 (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at
#
#     http://www.apache.org/licenses/LICENSE-2.0

.bpaSpec <- function() {
  data.frame(
    cohortId = c(90100, 90200, 90210, 90211, 90300),
    cohortName = c("Bone met index", "Any BPA", "Denosumab", "Deno+ADT only", "No BPA"),
    anchorCohortId = c(1768, 90100, 90200, 90210, 90100),
    start = c("START(1769,-90,30)", "START(FIRST OF 1770;1771)", "START(FIRST OF 1770;1771)",
              "START(1771)", "START(FIRST OF 1772;1773;1774,-30,180)"),
    end = rep("anchor", 5),
    where = c("", "", "FIRST(1771 OF 1770;1771)", "IN(1772) & OUT(1773) & OUT(1774)",
              "OUT(1770;1771) & IN(1772;1773;1774)"),
    stringsAsFactors = FALSE
  )
}
.baseIds <- c(1768L, 1769L, 1770L, 1771L, 1772L, 1773L, 1774L)

test_that("BPA example spec compiles to the expected SQL fragments", {
  c <- compileDerivedCohortSpec(.bpaSpec(), .baseIds)
  expect_equal(nrow(c), 5)
  # START with window -> scalar subquery against cohort tables, s.-qualified
  expect_match(c$startExpr[1], "SELECT MIN\\(u.cohort_start_date\\)")
  expect_match(c$startExpr[1], "cohort_definition_id = 1769")
  # FIRST OF: tie priority by list order (1770 = ZA first)
  expect_match(c$startExpr[2],
               "s.c1770_start <= s.c1771_start.*THEN s.c1770_start", perl = TRUE)
  # FIRST(1771 OF 1770;1771)
  expect_match(c$whereExpr[3], "= s.c1771_start")
  # IN with default window -> EXISTS + DATEADD around anchor start; OUT -> NOT EXISTS
  expect_match(c$whereExpr[4], "EXISTS \\(SELECT 1 FROM sch.cohort c")
  expect_match(c$whereExpr[4], "DATEADD\\(day, -30, s.c90210_start\\)")
  expect_match(c$whereExpr[4], "NOT EXISTS")
  # anchor condition first, s.-qualified; end = anchor
  expect_match(c$whereExpr[1], "^s.c1768_start IS NOT NULL")
  expect_equal(c$endExpr[1], "s.c1768_end")
})

test_that("compiler rejects invalid specs with row-numbered errors", {
  expect_error(compileDerivedCohortSpec(transform(.bpaSpec(), anchorCohortId = c(9999, 90100, 90200, 90210, 90100)), .baseIds),
               "anchorCohortId 9999")
  expect_error(compileDerivedCohortSpec(transform(.bpaSpec(), where = c("", "", "BOGUS(1)", "", "")), .baseIds),
               "invalid where token")
  expect_error(compileDerivedCohortSpec(transform(.bpaSpec(), start = c("START(1769,30,-90)", rep("START(1771)", 4))), .baseIds),
               "lo \\(30\\) > hi")
  expect_error(compileDerivedCohortSpec(transform(.bpaSpec(), end = c("anchor", rep("nope", 4))), .baseIds),
               "invalid end rule")
  expect_error(compileDerivedCohortSpec(transform(.bpaSpec(), where = c("", "", "IN(99999)", "", "")), .baseIds),
               "unknown cohort id")
})

test_that("sqlite dateAddDay uses epoch arithmetic (no function names SqlRender rewrites)", {
  c <- compileDerivedCohortSpec(.bpaSpec()[1, , drop = FALSE], .baseIds,
                                cohortDatabaseSchema = "main", cohortTable = "cohort",
                                derivedCohortTable = "cohort_derived",
                                dateAddDay = function(n, x) sprintf("(%s + %s)", x, format(as.numeric(n) * 86400, scientific = FALSE)))
  expect_match(c$startExpr[1], "s.c1768_start \\+ -7776000")
  expect_match(c$startExpr[1], "s.c1768_start \\+ 2592000")
})

test_that("observationEnd compiles to an observation_period subquery", {
  c <- compileDerivedCohortSpec(transform(.bpaSpec()[1, , drop = FALSE], end = "observationEnd"),
                                .baseIds, cdmDatabaseSchema = "cdm.dbo")
  expect_match(c$endExpr[1], "cdm.dbo.observation_period")
  expect_match(c$endExpr[1], "s.subject_id")
})
