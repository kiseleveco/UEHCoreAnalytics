# Copyright 2026 Observational Health Data Sciences and Informatics
# All rights belongs to EAU UroEvidenceHub
#
# Licensed under the Apache License, Version 2.0 (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at
#
#     http://www.apache.org/licenses/LICENSE-2.0

test_that("core defaults build a valid FeatureExtraction settings object", {
  defs <- getDefaultCharacterizationSettings()
  expect_type(defs, "list")
  expect_true(defs$useDemographicsGender)
  expect_false(defs$useHfrs)
  expect_length(defs$temporalStartDays, 9)
  expect_length(defs$temporalEndDays, 9)
  s <- do.call(FeatureExtraction::createTemporalCovariateSettings, defs)
  expect_equal(length(s$temporalStartDays), 9)
})

test_that("override CSV parses types and vector order, merged over defaults", {
  f <- tempfile(fileext = ".csv")
  writeLines(c("parameter,value",
               "useHfrs,TRUE",
               "temporalStartDays,-365",
               "temporalStartDays,0",
               "includedCovariateConceptIds,902729",
               "includedCovariateConceptIds,1378382"), f)
  ov <- UEHCoreAnalytics:::.readSettingsFile(f)
  expect_true(ov$useHfrs)
  expect_identical(ov$temporalStartDays, c(-365, 0))
  expect_identical(ov$includedCovariateConceptIds, c(902729, 1378382))

  merged <- utils::modifyList(getDefaultCharacterizationSettings(), ov)
  expect_identical(merged$temporalStartDays, c(-365, 0))
  expect_true(merged$useDemographicsGender) # untouched default survives
  s <- do.call(FeatureExtraction::createTemporalCovariateSettings, merged)
  expect_equal(length(s$temporalStartDays), 2)
})

test_that("unknown parameter names are rejected", {
  f <- tempfile(fileext = ".csv")
  writeLines(c("parameter,value", "useNonsense,TRUE"), f)
  expect_error(UEHCoreAnalytics:::.readSettingsFile(f), "Unknown characterization parameter")
})

test_that("missing settings file in study package falls back to core defaults", {
  expect_identical(loadCharacterizationSettings("NoSuchStudyPkg"),
                   getDefaultCharacterizationSettings())
})

test_that("cohort id splitting: NULL = all, subset splits pools, exclusions apply", {
  base <- c(1L, 2L, 3L); der <- c(90L, 91L)
  s <- UEHCoreAnalytics:::.splitCohortIds(NULL, base, der, excludeCohortIds = 2L)
  expect_identical(s$base, c(1L, 3L))
  expect_identical(s$derived, der)
  s2 <- UEHCoreAnalytics:::.splitCohortIds(c(1L, 90L, 999L), base, der)
  expect_identical(s2$base, 1L)
  expect_identical(s2$derived, 90L)
})
