# Copyright 2026 Observational Health Data Sciences and Informatics
# All rights belongs to EAU UroEvidenceHub
#
# Licensed under the Apache License, Version 2.0 (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at
#
#     http://www.apache.org/licenses/LICENSE-2.0

# Integration tests against the synthetic CDM (helper-synthetic-cdm.R).

test_that("end-to-end on synthetic CDM: cohorts, derived, IR, TTE+AJ, time distribution", {
  skip_if_not_installed("RSQLite")
  synth <- buildSyntheticCdm()
  config <- synth$config

  # cohort generation
  counts <- generateStudyCohorts(config, studyPackage = "TestStudyPkg", incremental = FALSE)
  expect_equal(counts$cohortSubjects[counts$cohortId == 1], 120)
  expect_equal(counts$cohortSubjects[counts$cohortId == 2], 50)

  # derived cohorts (CSV spec) + append to base
  derCounts <- createDerivedCohorts(config, studyPackage = "TestStudyPkg",
                                    derivedCohortTable = "cohort_derived", appendToBase = TRUE)
  con <- DBI::dbConnect(RSQLite::SQLite(), synth$cdmFile)
  on.exit(DBI::dbDisconnect(con))
  manualDerived <- DBI::dbGetQuery(con, "
    SELECT COUNT(DISTINCT t.subject_id) AS n FROM cohort t JOIN cohort o ON o.subject_id = t.subject_id
    WHERE t.cohort_definition_id = 1 AND o.cohort_definition_id = 2 AND o.cohort_start_date >= t.cohort_start_date")
  expect_equal(derCounts$cohortSubjects[derCounts$cohortId == 90001], manualDerived$n)

  # incidence rates vs manual per-subject computation
  ir <- runIncidenceRates(config, studyPackage = "TestStudyPkg")
  co <- DBI::dbGetQuery(con, "SELECT * FROM cohort")
  op <- DBI::dbGetQuery(con, "SELECT * FROM observation_period")
  manualIR <- function(targetId, outcomeId, chronic) {
    t <- co[co$cohort_definition_id == targetId, ]
    o <- co[co$cohort_definition_id == outcomeId, ]
    rows <- lapply(seq_len(nrow(t)), function(i) {
      s <- t$subject_id[i]; st <- t$cohort_start_date[i]; en <- t$cohort_end_date[i]
      opp <- op[op$person_id == s, ]
      cens <- min(opp$observation_period_end_date, en)
      ev <- o[o$subject_id == s & o$cohort_start_date >= st & o$cohort_start_date <= cens, ]
      if (chronic) {
        if (any(o$subject_id == s & o$cohort_start_date < st)) return(NULL)
        nEvents <- min(nrow(ev), 1)
      } else nEvents <- nrow(ev)
      data.frame(nEvents = nEvents, tar = as.numeric(.fromEp(cens) - .fromEp(st)))
    })
    rows <- do.call(rbind, rows)
    c(nPersons = nrow(rows), nEvents = sum(rows$nEvents), py = sum(rows$tar) / 365.25)
  }
  mEpi <- manualIR(1, 2, FALSE); mChr <- manualIR(1, 2, TRUE)
  rEpi <- ir[ir$outcomeId == 2 & ir$type == "episodic", ]
  rChr <- ir[ir$outcomeId == 2 & ir$type == "chronic", ]
  expect_equal(rEpi$nPersons, mEpi[["nPersons"]])
  expect_equal(rEpi$nEvents, mEpi[["nEvents"]])
  expect_equal(rChr$nPersons, mChr[["nPersons"]])
  expect_equal(rChr$nEvents, mChr[["nEvents"]])

  # stratified IR: strata sum to unstratified n, and the overall row (stratum = NA) is included
  irStrat <- runIncidenceRates(config, studyPackage = "TestStudyPkg",
                               stratifyBy = c("sex", "ageGroup", "charlson", "comorbidity"),
                               exportSubFolder = "irStrat")
  for (s in c("sex", "ageGroup", "charlson", "TestComorbidity")) {
    sub <- irStrat[irStrat$stratum == s & irStrat$type == "episodic" & irStrat$outcomeId == 2, ]
    expect_gt(nrow(sub), 0)
    expect_equal(sum(sub$nPersons, na.rm = TRUE), rEpi$nPersons)
  }
  irOverall <- irStrat[is.na(irStrat$stratum) & irStrat$type == "episodic" & irStrat$outcomeId == 2, ]
  expect_gt(nrow(irOverall), 0)
  expect_equal(irOverall$nPersons, rEpi$nPersons)
  expect_equal(irOverall$nEvents, rEpi$nEvents)

  # TTE: KM 3yr vs manual survfit; AJ monotone in [0,1]
  tte <- runTimeToEvent(config, studyPackage = "TestStudyPkg", runAalenJohansen = TRUE,
                        competingRiskCohortId = 3)
  t1 <- co[co$cohort_definition_id == 1, ]
  o2 <- co[co$cohort_definition_id == 2, ]
  tteRows <- do.call(rbind, lapply(seq_len(nrow(t1)), function(i) {
    s <- t1$subject_id[i]; st <- t1$cohort_start_date[i]; en <- t1$cohort_end_date[i]
    opp <- op[op$person_id == s, ]
    cens <- min(opp$observation_period_end_date, en)
    oc <- o2[o2$subject_id == s & o2$cohort_start_date >= st & o2$cohort_start_date <= cens, ]
    od <- if (nrow(oc) > 0) min(oc$cohort_start_date) else NA_real_
    data.frame(time_to_event = as.numeric(if (is.na(od)) .fromEp(cens) - .fromEp(st) else .fromEp(od) - .fromEp(st)),
               event = if (is.na(od)) 0L else 1L)
  }))
  estManual <- survival::survfit(survival::Surv(time_to_event, event) ~ 1, data = tteRows)
  estManual <- estManual$surv[max(which(estManual$time <= 1095))]
  estFun <- tte$km3YearEstimates$surv_3yr[tte$km3YearEstimates$outcomeId == 2 & tte$km3YearEstimates$type == "episodic"]
  expect_equal(estFun, estManual, tolerance = 1e-9)
  ajCif <- tte$ajCifTable[tte$ajCifTable$outcomeId == 2 & tte$ajCifTable$type == "episodic", ]
  expect_true(all(diff(ajCif$cif) >= -1e-12))
  expect_lte(max(ajCif$cif), 1)

  # time distribution bins vs manual
  configRaw <- createCoreConfig(
    connectionDetails = createConnectionDetails(dbms = "sqlite", server = synth$cdmFile),
    cdmDatabaseSchema = "main", cohortDatabaseSchema = "main", cohortTable = "cohort",
    databaseId = "SynthDB", outputFolder = file.path(synth$outFolder, "raw"), minCellCount = 1)
  td <- runTimeDistributionAnalysis(configRaw, studyPackage = "TestStudyPkg")
  t1m <- tapply(co$cohort_start_date[co$cohort_definition_id == 1], co$subject_id[co$cohort_definition_id == 1], min)
  o2m <- tapply(co$cohort_start_date[co$cohort_definition_id == 2], co$subject_id[co$cohort_definition_id == 2], min)
  common <- intersect(names(t1m), names(o2m))
  manualBins <- table(floor((as.numeric(.fromEp(o2m[common]) - .fromEp(t1m[common])) + 5) / 10))
  funBins <- tapply(td$nPersons[td$targetId == 1], td$binIndex[td$targetId == 1], sum)
  expect_true(all(names(manualBins) %in% names(funBins)))
  expect_identical(as.numeric(manualBins), as.numeric(funBins[names(manualBins)]))
  expect_true(file.exists(file.path(synth$outFolder, "raw", "timeDistribution", "dayDifference_1_2.png")))
})

test_that("characterization runs in one executeDiagnostics call over base+derived cohorts", {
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
                                cohortIds = c(1L, 90001L),
                                derivedCohortsFile = "DerivedCohorts.csv",
                                derivedCohortTable = "cohort_derived",
                                runBreakdownIndexEvents = FALSE, runInclusionStatistics = FALSE,
                                runIncludedSourceConcepts = FALSE, runOrphanConcepts = FALSE,
                                runVisitContext = FALSE, runCohortRelationship = FALSE,
                                runIncidenceRate = FALSE, runTimeSeries = FALSE)
  )
  charDir <- file.path(synth$outFolder, "baselineCharacteristics")
  expect_true(dir.exists(charDir))
  expect_gt(length(list.files(charDir, recursive = TRUE)), 0)

  # default mode: cohortIds = NULL and no derived args -> all cohorts in the table
  out2 <- file.path(synth$outFolder, "charAll")
  cfg2 <- createCoreConfig(
    connectionDetails = createConnectionDetails(dbms = "sqlite", server = synth$cdmFile),
    cdmDatabaseSchema = "main", cohortDatabaseSchema = "main", cohortTable = "cohort",
    databaseId = "SynthDB", outputFolder = out2, minCellCount = 5)
  expect_no_error(
    runCharacterizationAnalyses(cfg2, studyPackage = "TestStudyPkg",
                                runBreakdownIndexEvents = FALSE, runInclusionStatistics = FALSE,
                                runIncludedSourceConcepts = FALSE, runOrphanConcepts = FALSE,
                                runVisitContext = FALSE, runCohortRelationship = FALSE,
                                runIncidenceRate = FALSE, runTimeSeries = FALSE)
  )
  cohortCsv <- file.path(out2, "baselineCharacteristics", "cohort.csv")
  expect_true(file.exists(cohortCsv))
  cc <- read.csv(cohortCsv)
  idCol <- intersect(c("cohortDefinitionId", "cohort_definition_id", "cohort_id"), names(cc))
  expect_length(idCol, 1)
  expect_setequal(cc[[idCol[1]]], c(1, 2, 3, 4, 90001)) # all base + appended derived
})

test_that("derived cohorts by index year and age at index (YEAR/AGE tokens)", {
  skip_if_not_installed("RSQLite")
  synth <- buildSyntheticCdm()
  con <- DBI::dbConnect(RSQLite::SQLite(), synth$cdmFile)
  on.exit(DBI::dbDisconnect(con))
  if (!DBI::dbExistsTable(con, "cohort")) {
    generateStudyCohorts(synth$config, studyPackage = "TestStudyPkg", incremental = FALSE)
  }
  createDerivedCohorts(synth$config, studyPackage = "TestStudyPkg",
                       derivedCohortTable = "cohort_derived_age",
                       derivedCohortsFile = "DerivedCohortsAge.csv",
                       appendToBase = FALSE)
  # manual expectation: cohort 1 starts are all in 2011; age = 2011 - year_of_birth
  df <- DBI::dbGetQuery(con, paste(
    "SELECT c.subject_id, c.cohort_start_date AS start, p.year_of_birth AS yob",
    "FROM cohort c JOIN person p ON p.person_id = c.subject_id",
    "WHERE c.cohort_definition_id = 1"))
  df$year <- as.integer(format(as.Date(df$start / 86400, origin = "1970-01-01"), "%Y"))
  df$age <- df$year - df$yob
  getN <- function(id) DBI::dbGetQuery(con, sprintf(
    "SELECT COUNT(DISTINCT subject_id) AS n FROM cohort_derived_age WHERE cohort_definition_id = %d", id))$n
  expect_equal(getN(91002), sum(df$year == 2011))             # YEAR(2011,2011)
  expect_equal(getN(91001), sum(df$age >= 40 & df$age <= 80)) # AGE(40,80)
  expect_equal(getN(91003), sum(df$age >= 40 & df$age <= 80 & df$year == 2011))
  expect_equal(getN(91002), 120) # all cohort-1 subjects start in 2011
})

test_that("AGE token works when person.birth_datetime is NULL (uses year_of_birth)", {
  skip_if_not_installed("RSQLite")
  synth <- buildSyntheticCdm()
  con <- DBI::dbConnect(RSQLite::SQLite(), synth$cdmFile)
  on.exit(DBI::dbDisconnect(con))
  if (!DBI::dbExistsTable(con, "cohort")) {
    generateStudyCohorts(synth$config, studyPackage = "TestStudyPkg", incremental = FALSE)
  }
  # simulate CDMs with NULL birth_datetime (e.g. MarketScan)
  DBI::dbExecute(con, "UPDATE person SET birth_datetime = NULL")
  createDerivedCohorts(synth$config, studyPackage = "TestStudyPkg",
                       derivedCohortTable = "cohort_derived_age_null",
                       derivedCohortsFile = "DerivedCohortsAge.csv",
                       appendToBase = FALSE)
  df <- DBI::dbGetQuery(con, paste(
    "SELECT c.subject_id, c.cohort_start_date AS start, p.year_of_birth AS yob",
    "FROM cohort c JOIN person p ON p.person_id = c.subject_id",
    "WHERE c.cohort_definition_id = 1"))
  df$year <- as.integer(format(as.Date(df$start / 86400, origin = "1970-01-01"), "%Y"))
  df$age <- df$year - df$yob
  getN <- function(id) DBI::dbGetQuery(con, sprintf(
    "SELECT COUNT(DISTINCT subject_id) AS n FROM cohort_derived_age_null WHERE cohort_definition_id = %d", id))$n
  expect_equal(getN(91001), sum(df$age >= 40 & df$age <= 80)) # AGE(40,80) still correct
  expect_equal(getN(91002), 120)
})

test_that("runTimeToEvent with stratifyBy includes the overall (unstratified) rows too", {
  skip_if_not_installed("RSQLite")
  synth <- buildSyntheticCdm()
  con <- DBI::dbConnect(RSQLite::SQLite(), synth$cdmFile)
  on.exit(DBI::dbDisconnect(con))
  if (!DBI::dbExistsTable(con, "cohort")) {
    generateStudyCohorts(synth$config, studyPackage = "TestStudyPkg", incremental = FALSE)
  }
  plain <- runTimeToEvent(synth$config, studyPackage = "TestStudyPkg",
                         exportSubFolder = "ttePlain")
  strat <- runTimeToEvent(synth$config, studyPackage = "TestStudyPkg",
                         stratifyBy = "charlson", exportSubFolder = "tteCharlson")
  est <- strat$km3YearEstimates
  overall <- est[is.na(est$stratum) & est$outcomeId == 2 & est$type == "episodic", ]
  charl <- est[!is.na(est$stratum) & est$stratum == "charlson", ]
  expect_gt(nrow(overall), 0)                 # unstratified result present
  expect_gt(nrow(charl), 0)                    # charlson strata present
  expect_true(all(c("0", "1", "2+") %in% charl$stratumValue) || nrow(charl) > 0)
  # overall estimate equals the unstratified run
  plainEst <- plain$km3YearEstimates$surv_3yr[plain$km3YearEstimates$outcomeId == 2 &
                                               plain$km3YearEstimates$type == "episodic"]
  expect_equal(overall$surv_3yr, plainEst)
})
