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
  # START with window -> windowed staging column w1; window def is an aggregate
  # over the raw alias r, relative to the anchor start column p.c1768_start
  expect_equal(c$startExpr[1], "s.w1")
  expect_match(c$winCols[[1]][1], "r.cohort_definition_id IN \\(1769\\)")
  expect_match(c$winCols[[1]][1], "DATEADD\\(day, -90, p.c1768_start\\)")
  expect_match(c$winCols[[1]][1], "DATEADD\\(day, 30, p.c1768_start\\)")
  expect_match(c$whereExpr[1], "^s.c1768_start IS NOT NULL AND s.w1 IS NOT NULL$")
  # FIRST OF without window: tie priority by list order (1770 first)
  expect_match(c$startExpr[2],
               "s.c1770_start <= s.c1771_start.*THEN s.c1770_start", perl = TRUE)
  expect_equal(c$whereExpr[2], "s.c90100_start IS NOT NULL")
  # FIRST(1771 OF 1770;1771)
  expect_match(c$whereExpr[3], "= s.c1771_start")
  # IN/OUT with default window -> windowed columns, IS NOT NULL / IS NULL
  expect_match(c$whereExpr[4], "s.w1 IS NOT NULL AND s.w2 IS NULL AND s.w3 IS NULL")
  expect_match(c$winCols[[4]][1], "IN \\(1772\\)")
  expect_match(c$winCols[[4]][1], "DATEADD\\(day, -30, p.c90210_start\\)")
  # START(FIRST OF ...;window) -> per-id windowed cols + CASE, then IS NOT NULL
  expect_match(c$startExpr[5], "^CASE .*s.w1.*s.w2.*s.w3.*END$")
  expect_match(c$whereExpr[5], "s.w4 IS NULL")   # OUT(1770;1771)
  expect_match(c$whereExpr[5], "s.w5 IS NOT NULL") # IN(1772;1773;1774)
  # anchor condition first, s.-qualified; end = anchor
  expect_equal(c$endExpr[1], "s.c1768_end")
  expect_false(any(c$needsObsEnd))
})

test_that("compiled expressions contain NO correlated subqueries (Redshift-safe)", {
  c <- compileDerivedCohortSpec(.bpaSpec(), .baseIds)
  allExpr <- c(c$startExpr, c$endExpr, c$whereExpr, unlist(c$winCols))
  expect_false(any(grepl("EXISTS\\s*\\(", allExpr)))
  expect_false(any(grepl("\\(\\s*SELECT", allExpr)))
  # every expression references only staging columns of #derived_stage (alias s.)
  refs <- regmatches(allExpr, gregexpr("s\\.[A-Za-z0-9_]+", allExpr))
  expect_true(all(vapply(refs, function(x) all(grepl("^s\\.(c\\d+_(start|end)|w\\d+|obs_end|subject_id)$", x)), logical(1))))
})

test_that("FIRST OF with duplicated ids collapses to a single id", {
  sp <- .bpaSpec()[1, , drop = FALSE]
  sp$start <- "START(FIRST OF 1769;1769,-90,30)"
  c <- compileDerivedCohortSpec(sp, .baseIds)
  expect_equal(c$startExpr[1], "s.w1")  # single windowed col, no self-comparison CASE
  expect_match(c$whereExpr[1], "s.w1 IS NOT NULL")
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
  expect_match(c$winCols[[1]][1], "p.c1768_start \\+ -7776000")
  expect_match(c$winCols[[1]][1], "p.c1768_start \\+ 2592000")
})

test_that("observationEnd compiles to the s.obs_end staging column (no subquery)", {
  c <- compileDerivedCohortSpec(transform(.bpaSpec()[1, , drop = FALSE], end = "observationEnd"),
                                .baseIds, cdmDatabaseSchema = "cdm.dbo")
  expect_equal(c$endExpr[1], "s.obs_end")
  expect_true(c$needsObsEnd[1])
  expect_false(any(grepl("SELECT", c$endExpr)))
})

test_that("YEAR and AGE where tokens compile to scalar staging expressions", {
  sp <- .bpaSpec()[1, , drop = FALSE]
  sp$where <- "YEAR(2015,2019) & AGE(40,80) & !AGE(0,17)"
  c <- compileDerivedCohortSpec(sp, .baseIds)
  w <- c$whereExpr[1]
  expect_match(w, "\\(YEAR\\(s.c1768_start\\)\\) >= 2015 AND \\(YEAR\\(s.c1768_start\\)\\) <= 2019")
  expect_match(w, "YEAR\\(s.c1768_start\\) - s.birth_year\\)\\) >= 40")
  expect_match(w, "NOT \\(.*YEAR\\(s.c1768_start\\) - s.birth_year.*0.*17", perl = TRUE)
  expect_true(c$needsBirth[1])
  # no subqueries introduced
  expect_false(any(grepl("\\(\\s*SELECT|EXISTS\\s*\\(", w)))
  # rows without AGE do not need the birth column
  c2 <- compileDerivedCohortSpec(.bpaSpec(), .baseIds)
  expect_false(any(c2$needsBirth))
  # invalid bounds rejected
  sp$where <- "AGE(80,40)"
  expect_error(compileDerivedCohortSpec(sp, .baseIds), "lo \\(80\\) > hi")
  sp$where <- "YEAR(2015)"
  expect_error(compileDerivedCohortSpec(sp, .baseIds), "two integer bounds")
})

test_that("non-sqlite date helpers use YEAR(index) - year_of_birth (birthYear formal)", {
  h <- UEHCoreAnalytics:::.dateHelpers("redshift")
  expect_equal(names(formals(h$ageYears)), c("birthYear", "x"))
  expect_equal(h$ageYears("s.birth_year", "s.c1_start"), "(YEAR(s.c1_start) - s.birth_year)")
  expect_equal(h$dateYear("s.c1_start"), "YEAR(s.c1_start)")
  expect_equal(h$dateAddDay(-90, "s.c1_start"), "DATEADD(day, -90, s.c1_start)")
  # and the helper output passes the compiler's assertion on any dialect
  c <- compileDerivedCohortSpec(transform(.bpaSpec()[1, , drop = FALSE], where = "AGE(40,80)"),
                                .baseIds, ageYears = h$ageYears, dateYear = h$dateYear)
  expect_match(c$whereExpr[1], "YEAR\\(s.c1768_start\\) - s.birth_year")
})

test_that("sqlite dialect dateYear/ageYears use strftime on epoch seconds", {
  sp <- .bpaSpec()[1, , drop = FALSE]
  sp$where <- "AGE(40,80)"
  c <- compileDerivedCohortSpec(sp, .baseIds,
                                dateYear = function(x) sprintf("CAST(strftime('%%Y', %s, 'unixepoch') AS INTEGER)", x),
                                ageYears = function(birthYear, x) paste0(
                                  "CAST(strftime('%Y', ", x, ", 'unixepoch') AS INTEGER) - ", birthYear))
  expect_match(c$whereExpr[1], "strftime")
  expect_match(c$whereExpr[1], "s.birth_year")
})
