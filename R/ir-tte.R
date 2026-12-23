# Copyright 2026 Observational Health Data Sciences and Informatics
# All rights belongs to EAU UroEvidenceHub
#
# This file is part of UEHCoreAnalytics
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

# ==============================================================================
# Incidence rates (IR) and time-to-event (TTE: Kaplan-Meier, optionally
# Aalen-Johansen with death as competing risk), driven by the study package's
# settings CSV (IRsettings.csv: target_id,target_name,outcome_id,outcome_name,
# episodic,chronic). Chronic = new-onset (prevalent cases excluded), episodic
# = recurrent. Optional stratification: sex, age group, Charlson index,
# prior comorbidity (cohort entry before index date).
# ==============================================================================

VALID_STRATA <- c("sex", "ageGroup", "charlson", "comorbidity")
DAYS_3YR <- 1095

# ------------------------------------------------------------------------------
# Settings plan (pure)
# ------------------------------------------------------------------------------

# Parse the IR/TTE settings CSV. Columns: target_id, target_name, outcome_id,
# outcome_name, episodic, chronic (chronic == 1 wins; if only episodic is
# present, chronic = episodic != 1).
.readIRPlan <- function(path, targetCohortIds = NULL, outcomeCohortIds = NULL) {
  plan <- readr::read_csv(path, show_col_types = FALSE)
  checkmate::assertNames(names(plan),
                        must.include = c("target_id", "target_name", "outcome_id", "outcome_name"))
  if ("chronic" %in% names(plan)) {
    plan$is_chronic <- !is.na(plan$chronic) & plan$chronic == 1
  } else if ("episodic" %in% names(plan)) {
    plan$is_chronic <- is.na(plan$episodic) | plan$episodic != 1
  } else {
    stop("Settings file ", path, " needs a 'chronic' or 'episodic' column.")
  }
  if (!is.null(targetCohortIds)) {
    plan <- plan[plan$target_id %in% targetCohortIds, , drop = FALSE]
  }
  if (!is.null(outcomeCohortIds)) {
    plan <- plan[plan$outcome_id %in% outcomeCohortIds, , drop = FALSE]
  }
  plan <- plan[!is.na(plan$target_id) & !is.na(plan$outcome_id), , drop = FALSE]
  if (nrow(plan) == 0) {
    stop("No target/outcome pairs to analyse after filtering ", path, ".")
  }
  plan
}

# ------------------------------------------------------------------------------
# IR row construction (pure)
# ------------------------------------------------------------------------------

# One incidence-rate row with Poisson 95% CI (per 1,000 person-years).
# Suppressed (NA) when nEvents < minCellCount, per the shared result model.
.irRow <- function(targetId, outcomeId, outcomeName, type, nPersons, nEvents,
                   personYears, minCellCount, databaseId, targetName,
                   stratum = NULL, stratumValue = NULL) {
  suppressed <- is.na(nEvents) || nEvents < minCellCount || is.na(personYears) || personYears <= 0
  row <- data.frame(
    databaseId             = databaseId,
    targetId               = targetId,
    target                 = targetName,
    outcomeId              = outcomeId,
    outcome                = outcomeName,
    type                   = type,
    nPersons               = nPersons,
    nEvents                = if (suppressed) NA_integer_ else nEvents,
    personYears            = if (suppressed) NA_real_ else round(personYears, 2),
    incidenceRatePer1000Py = NA_real_,
    ci95Lb                 = NA_real_,
    ci95Ub                 = NA_real_,
    stringsAsFactors       = FALSE
  )
  if (!suppressed) {
    ci <- survival::cipoisson(nEvents) / personYears
    row$incidenceRatePer1000Py <- round(nEvents / personYears * 1000, 2)
    row$ci95Lb <- round(ci[1] * 1000, 2)
    row$ci95Ub <- round(ci[2] * 1000, 2)
  }
  if (!is.null(stratum)) {
    row$stratum      <- stratum
    row$stratumValue <- stratumValue
  }
  row
}

# ------------------------------------------------------------------------------
# KM / AJ (pure)
# ------------------------------------------------------------------------------

# Kaplan-Meier table from per-subject data (timeToEvent, event).
.kmTable <- function(tte) {
  kmFit <- survival::survfit(survival::Surv(timeToEvent, event) ~ 1, data = tte)
  data.frame(
    time     = kmFit$time,
    n_risk   = kmFit$n.risk,
    n_event  = kmFit$n.event,
    n_censor = kmFit$n.censor,
    surv     = kmFit$surv,
    std_err  = kmFit$std.err,
    ci_lower = kmFit$lower,
    ci_upper = kmFit$upper
  )
}

# Point estimate at (or before) maxDays from a KM table.
.kmAt <- function(kmTable, maxDays = DAYS_3YR) {
  idx <- which(kmTable$time <= maxDays)
  if (length(idx) == 0) {
    return(list(surv = NA_real_, ciLower = NA_real_, ciUpper = NA_real_))
  }
  last <- max(idx)
  list(surv = kmTable$surv[last], ciLower = kmTable$ci_lower[last], ciUpper = kmTable$ci_upper[last])
}

# Aalen-Johansen cumulative incidence curve for the event of interest
# (status == failCode) with all other events (e.g. death, status == 2) treated
# as competing risks: CIF(t) = sum over event times <= t of S(t-) * d1 / n,
# where S is the Kaplan-Meier estimator of remaining free of ANY event.
.ajCif <- function(time, status, failCode = 1) {
  checkmate::assertNumeric(time)
  checkmate::assertIntegerish(status)
  ord <- order(time)
  time <- time[ord]
  status <- as.integer(status[ord])
  etimes <- sort(unique(time[status != 0]))
  S <- 1
  cif <- 0
  res <- data.frame(
    time = etimes, n_risk = NA_integer_, n_event = NA_integer_,
    n_competing = NA_integer_, surv_any_event = NA_real_, cif = NA_real_
  )
  for (i in seq_along(etimes)) {
    t <- etimes[i]
    nRisk <- sum(time >= t)
    d1 <- sum(time == t & status == failCode)
    d2 <- sum(time == t & status != 0 & status != failCode)
    sPrev <- S
    if (nRisk > 0) {
      S <- S * (1 - (d1 + d2) / nRisk)
      cif <- cif + sPrev * d1 / nRisk
    }
    res$n_risk[i]        <- nRisk
    res$n_event[i]       <- d1
    res$n_competing[i]   <- d2
    res$surv_any_event[i] <- S
    res$cif[i]           <- cif
  }
  res
}

# CIF at (or before) maxDays.
.cifAt <- function(cifTable, maxDays = DAYS_3YR) {
  if (nrow(cifTable) == 0) return(NA_real_)
  idx <- which(cifTable$time <= maxDays)
  if (length(idx) == 0) return(NA_real_)
  cifTable$cif[max(idx)]
}

# Merge outcome TTE with competing-event (death) TTE into (time, status):
# status 1 = outcome, 2 = competing event, 0 = censored. Ties go to the outcome.
.mergeCompeting <- function(outcomeDf, competingDf) {
  m <- merge(outcomeDf, competingDf, by = "subjectId", all.x = TRUE,
             suffixes = c("_out", "_comp"))
  m$timeToEvent_comp[is.na(m$timeToEvent_comp)] <- Inf
  m$event_comp[is.na(m$event_comp)] <- 0L
  time <- pmin(m$timeToEvent_out, m$timeToEvent_comp)
  status <- ifelse(
    m$event_out == 1 & m$timeToEvent_out <= m$timeToEvent_comp, 1L,
    ifelse(m$event_comp == 1 & m$timeToEvent_comp < m$timeToEvent_out, 2L, 0L)
  )
  data.frame(subjectId = m$subjectId, time = time, status = status)
}

# ------------------------------------------------------------------------------
# Strata (pure helpers + SQL fragment builders)
# ------------------------------------------------------------------------------

.sexLabel <- function(genderConceptId) {
  ifelse(genderConceptId == 8507, "Male", ifelse(genderConceptId == 8532, "Female", "Other"))
}

# Age group labels from custom breaks, default 10-year bands: "0-9", "10-19", ...
.ageGroup <- function(age, breaks = NULL) {
  if (is.null(breaks)) breaks <- seq(0, 100, by = 10)
  checkmate::assertNumeric(breaks, min.len = 2, sorted = TRUE)
  allBreaks <- c(breaks, Inf)
  labels <- c(paste0(breaks[-length(breaks)], "-", breaks[-1] - 1),
              paste0(breaks[length(breaks)], "+"))
  cut(age, breaks = allBreaks, labels = labels, right = FALSE, include.lowest = TRUE)
}

# Charlson groups: "0", "1", "2", "3+".
.charlsonGroup <- function(score) {
  cut(score, breaks = c(-1, 0, 1, 2, Inf), labels = c("0", "1", "2", "3+"),
      right = TRUE, include.lowest = TRUE)
}

# Dialect-aware "age in years at index" expression = YEAR(index) - year_of_birth
# (exactly DATEDIFF(year, birth, index) semantics, but robust to CDMs where
# person.birth_datetime is NULL - only year_of_birth is mandatory in OMOP).
# SqlRender does not translate inside parameter values, so baked in R.
# indexExpr = "t.cohort_start_date" (TTE) or "x.index_date" (IR detail templates).
.ageYearsExpr <- function(dbms) {
  if (identical(dbms, "sqlite")) {
    function(indexExpr, yobCol) sprintf("(CAST(strftime('%%Y', %s, 'unixepoch') AS INTEGER) - %s)", indexExpr, yobCol)
  } else {
    function(indexExpr, yobCol) sprintf("(YEAR(%s) - %s)", indexExpr, yobCol)
  }
}

# Build the @person_join / @stratum_select fragments for the TTE/IR templates.
# alias = "t" (TTE templates) or "x" (IR detail templates); indexExpr is the
# per-row index date expression for that alias.
.buildStratumSelect <- function(alias, needSubjectId, stratifyBy, cdmDatabaseSchema,
                               indexExpr, ageYears, subjectIdAlreadySelected = FALSE) {
  personJoin <- ""
  cols <- character(0)
  if (needSubjectId && !subjectIdAlreadySelected) {
    cols <- c(cols, paste0(alias, ".subject_id AS subject_id"))
  }
  if (any(c("sex", "ageGroup") %in% stratifyBy)) {
    # NB: schema is baked in (SqlRender does not re-render @tokens inside param values)
    personJoin <- paste0(
      "INNER JOIN ", cdmDatabaseSchema, ".person p ON p.person_id = ", alias, ".subject_id"
    )
    if ("sex" %in% stratifyBy)     cols <- c(cols, "p.gender_concept_id AS sex_raw")
    if ("ageGroup" %in% stratifyBy) cols <- c(cols, paste0(ageYears(indexExpr, "p.year_of_birth"), " AS age_raw"))
  }
  stratumSelect <- if (length(cols) > 0) paste0(paste(cols, collapse = ",\n  "), ",\n  ") else ""
  list(personJoin = personJoin, stratumSelect = stratumSelect)
}

# Per-target stratum table: subjectId + one column per requested stratum.
# charlsonDf: subjectId, charlsonScore. priorComorb: subjectId + flag per comorbidity.
.buildStratumTable <- function(fetchDf, stratifyBy, ageBreaks, charlsonDf, priorComorbDf,
                              comorbidityNames) {
  out <- data.frame(subjectId = fetchDf$subjectId, stringsAsFactors = FALSE)
  if ("sex" %in% stratifyBy) {
    out$sex <- .sexLabel(fetchDf$sexRaw[match(out$subjectId, fetchDf$subjectId)])
  }
  if ("ageGroup" %in% stratifyBy) {
    age <- fetchDf$ageRaw[match(out$subjectId, fetchDf$subjectId)]
    out$ageGroup <- as.character(.ageGroup(age, ageBreaks))
  }
  if ("charlson" %in% stratifyBy) {
    score <- if (is.null(charlsonDf)) rep(0, nrow(out)) else
      charlsonDf$charlsonScore[match(out$subjectId, charlsonDf$subjectId)]
    score[is.na(score)] <- 0
    out$charlson <- as.character(.charlsonGroup(score))
  }
  if ("comorbidity" %in% stratifyBy) {
    for (nm in names(comorbidityNames)) {
      flag <- priorComorbDf[[nm]][match(out$subjectId, priorComorbDf$subjectId)]
      out[[comorbidityNames[[nm]]]] <- ifelse(is.na(flag), "absent", "present")
    }
  }
  out
}

# ------------------------------------------------------------------------------
# DB fetch helpers
# ------------------------------------------------------------------------------

.loadCoreSql <- function(sqlFilename, dbms, ...) {
  SqlRender::loadRenderTranslateSql(
    sqlFilename = sqlFilename, packageName = "UEHCoreAnalytics", dbms = dbms, ...
  )
}

# Unstratified IR via the aggregated templates (existing behaviour).
.calculateIR <- function(connection, config, dbms, targetId, outcomeId, outcomeName,
                         isEpisodic, minCellCount, stratum = NA_character_) {
  sqlFile <- if (isEpisodic) "getIRDataEpisodic.sql" else "getIRDataChronic.sql"
  sql <- .loadCoreSql(sqlFile, dbms,
                      cohort_database_schema = config$cohortDatabaseSchema,
                      cdm_database_schema    = config$cdmDatabaseSchema,
                      cohort_table           = config$cohortTable,
                      target_id              = targetId,
                      outcome_id             = outcomeId)
  row <- DatabaseConnector::querySql(connection, sql, snakeCaseToCamelCase = TRUE)
  .irRow(targetId, outcomeId, outcomeName,
         type = if (isEpisodic) "episodic" else "chronic",
         nPersons = row$nPersons, nEvents = row$nEvents, personYears = row$personYears,
         minCellCount = minCellCount, databaseId = config$databaseId,
         targetName = NA_character_,
         stratum = stratum, stratumValue = NA_character_)
}

# Per-target Charlson scores (charlsonSetup must have run on this connection).
.fetchCharlson <- function(connection, config, dbms, targetId) {
  DatabaseConnector::executeSql(
    connection,
    .loadCoreSql("charlsonSetup.sql", dbms, cdm_database_schema = config$cdmDatabaseSchema),
    progressBar = FALSE
  )
  sql <- .loadCoreSql("getCharlsonScores.sql", dbms,
                      cohort_database_schema = config$cohortDatabaseSchema,
                      cdm_database_schema    = config$cdmDatabaseSchema,
                      cohort_table           = config$cohortTable,
                      target_id              = targetId)
  DatabaseConnector::querySql(connection, sql, snakeCaseToCamelCase = TRUE)
}

# Per-target prior-comorbidity flags: subjectId + one column per comorbidity.
.fetchPriorComorbidities <- function(connection, config, dbms, targetId, comorbidityIds) {
  out <- data.frame(subjectId = integer(0))
  for (cid in comorbidityIds) {
    sql <- .loadCoreSql("getPriorComorbiditySubjects.sql", dbms,
                        cohort_database_schema = config$cohortDatabaseSchema,
                        cohort_table           = config$cohortTable,
                        target_id              = targetId,
                        comorbidity_id         = cid)
    s <- DatabaseConnector::querySql(connection, sql, snakeCaseToCamelCase = TRUE)
    out <- merge(out, data.frame(subjectId = s$subjectId, tmp = 1L), all = TRUE)
    names(out)[ncol(out)] <- paste0("cid", cid)
  }
  out
}

# Read comorbidity CSV (cohortId, comorbidity_name) from the study package.
.readComorbidities <- function(studyPackage, comorbiditiesFile) {
  path <- system.file("settings", comorbiditiesFile, package = studyPackage)
  if (!nzchar(path)) {
    stop("Comorbidities file not found in study package '", studyPackage,
         "': inst/settings/", comorbiditiesFile)
  }
  df <- readr::read_csv(path, show_col_types = FALSE)
  checkmate::assertNames(names(df), must.include = c("cohortId", "comorbidity_name"))
  df
}

# ------------------------------------------------------------------------------
# Output helpers
# ------------------------------------------------------------------------------

.writeOutputs <- function(tables, folder, rdataName, outputFormat) {
  if (!dir.exists(folder)) dir.create(folder, recursive = TRUE)
  if (outputFormat == "csv") {
    for (nm in names(tables)) {
      readr::write_excel_csv(tables[[nm]], file.path(folder, paste0(nm, ".csv")), na = "")
    }
  } else {
    save(list = names(tables), file = file.path(folder, rdataName),
         envir = list2env(tables))
  }
  ParallelLogger::logInfo("Results written to ", folder,
                          " (format: ", outputFormat, ")")
  invisible(NULL)
}

# Validate shared arguments; returns the plan.
.preparePlan <- function(config, studyPackage, settingsFile, targetCohortIds,
                         outcomeCohortIds, stratifyBy, comorbiditiesFile) {
  validateCoreConfig(config)
  checkmate::assertString(studyPackage, min.chars = 1)
  if (!is.null(targetCohortIds))  checkmate::assertIntegerish(targetCohortIds)
  if (!is.null(outcomeCohortIds)) checkmate::assertIntegerish(outcomeCohortIds)
  if (!is.null(stratifyBy)) {
    checkmate::assertSubset(stratifyBy, VALID_STRATA)
  }
  path <- system.file("settings", settingsFile, package = studyPackage)
  if (!nzchar(path)) {
    stop("Settings file not found in study package '", studyPackage,
         "': inst/settings/", settingsFile)
  }
  plan <- .readIRPlan(path, targetCohortIds, outcomeCohortIds)
  comorbidityDf <- NULL
  if (!is.null(stratifyBy) && "comorbidity" %in% stratifyBy) {
    comorbidityDf <- .readComorbidities(studyPackage, comorbiditiesFile)
  }
  list(plan = plan, comorbidityDf = comorbidityDf)
}

# ------------------------------------------------------------------------------
# Exported: incidence rates
# ------------------------------------------------------------------------------

#' Run incidence-rate analysis for target/outcome pairs
#'
#' For each row of the study package's settings CSV (\code{inst/settings/IRsettings.csv}:
#' \code{target_id, target_name, outcome_id, outcome_name, episodic, chronic}),
#' computes the incidence rate per 1,000 person-years with a 95% Poisson CI.
#' \strong{Chronic} (new-onset) outcomes exclude prevalent cases (outcome before
#' index) and count at most one event per person; \strong{episodic} outcomes count
#' all events in the risk window. Rows with fewer than \code{minCellCount} events
#' are suppressed (NA).
#'
#' Optional stratification (\code{stratifyBy}, subset of
#' \code{c("sex", "ageGroup", "charlson", "comorbidity")}): the analysis is
#' repeated within each stratum level; results carry \code{stratum} /
#' \code{stratumValue} columns. The overall (unstratified) analysis is ALWAYS
#' included as well, as rows with \code{stratum = NA} - so one call gives both
#' the unstratified and the stratified results. Age groups default to 10-year
#' bands, customisable via \code{ageBreaks}; Charlson uses the FeatureExtraction
#' Romano 17-category score grouped 0/1/2/3+; comorbidity presence = entry
#' into a comorbidity cohort (from \code{inst/settings/Comorbidities.csv})
#' strictly before the index date.
#'
#' @param config            A config object created by \code{\link{createCoreConfig}}.
#' @param studyPackage      Name of the study package holding the settings CSVs.
#' @param settingsFile      Settings CSV in \code{inst/settings/}. Default
#'   \code{"IRsettings.csv"}.
#' @param targetCohortIds   Optional restriction to these \code{target_id}s.
#' @param outcomeCohortIds  Optional restriction to these \code{outcome_id}s.
#' @param stratifyBy        Character vector, subset of
#'   \code{c("sex", "ageGroup", "charlson", "comorbidity")}; \code{NULL} = no
#'   stratification.
#' @param ageBreaks         Custom age-group breaks (default 10-year bands
#'   \code{seq(0, 100, 10)}).
#' @param comorbiditiesFile Comorbidity CSV in the study package (columns
#'   \code{cohortId, comorbidity_name}); needed when \code{"comorbidity"}
#'   stratification is requested.
#' @param outputFormat      \code{"csv"} (default; one \code{incidenceRates.csv})
#'   or \code{"rdata"} (\code{incidenceRates.RData} holding all result tables).
#' @param exportSubFolder   Subfolder of \code{config$outputFolder}.
#'
#' @return Invisibly, the result table.
#' @export
runIncidenceRates <- function(config,
                              studyPackage,
                              settingsFile     = "IRsettings.csv",
                              targetCohortIds  = NULL,
                              outcomeCohortIds = NULL,
                              stratifyBy       = NULL,
                              ageBreaks        = NULL,
                              comorbiditiesFile = "Comorbidities.csv",
                              outputFormat     = c("csv", "rdata"),
                              exportSubFolder  = "incidenceRates") {
  outputFormat <- match.arg(outputFormat)
  prep <- .preparePlan(config, studyPackage, settingsFile, targetCohortIds,
                       outcomeCohortIds, stratifyBy, comorbiditiesFile)
  plan <- prep$plan
  comorbidityDf <- prep$comorbidityDf
  stratified <- !is.null(stratifyBy) && length(stratifyBy) > 0

  folder <- file.path(config$outputFolder, exportSubFolder)
  connection <- DatabaseConnector::connect(config$connectionDetails)
  on.exit(DatabaseConnector::disconnect(connection))
  dbms <- attr(connection, "dbms")

  comorbidityIds <- if (!is.null(comorbidityDf)) as.integer(comorbidityDf$cohortId) else integer(0)
  comorbidityNames <- if (!is.null(comorbidityDf)) {
    setNames(as.character(comorbidityDf$comorbidity_name), paste0("cid", comorbidityDf$cohortId))
  } else character(0)

  # cache per-target strata inputs
  charlsonCache <- list()
  priorComorbCache <- list()

  allRows <- list()
  for (i in seq_len(nrow(plan))) {
    targetId  <- plan$target_id[i]
    outcomeId <- plan$outcome_id[i]
    targetName  <- as.character(plan$target_name[i])
    outcomeName <- as.character(plan$outcome_name[i])
    isChronic <- isTRUE(plan$is_chronic[i])
    isEpisodic <- !isChronic
    type <- if (isEpisodic) "episodic" else "chronic"

    ParallelLogger::logInfo("IR: ", targetName, " (", targetId, ") -> ",
                            outcomeName, " (", outcomeId, ") [", type, "]")

    # overall (unstratified) row is ALWAYS computed first (stratum = NA marks
    # it), so a stratified call returns overall + strata in one call
    r <- .calculateIR(connection, config, dbms, targetId, outcomeId, outcomeName,
                      isEpisodic, config$minCellCount)
    r$target <- targetName
    allRows[[length(allRows) + 1L]] <- r
    if (!stratified) {
      next
    }

    # ---- stratified: per-subject detail + aggregate per stratum in R ----
    sqlFile <- if (isEpisodic) "getIRDataEpisodicDetail.sql" else "getIRDataChronicDetail.sql"
    sel <- .buildStratumSelect("x", needSubjectId = TRUE, stratifyBy = stratifyBy,
                               cdmDatabaseSchema = config$cdmDatabaseSchema,
                               indexExpr = "x.index_date", ageYears = .ageYearsExpr(dbms),
                               subjectIdAlreadySelected = TRUE)
    sql <- .loadCoreSql(sqlFile, dbms,
                        cohort_database_schema = config$cohortDatabaseSchema,
                        cdm_database_schema    = config$cdmDatabaseSchema,
                        cohort_table           = config$cohortTable,
                        target_id              = targetId,
                        outcome_id             = outcomeId,
                        person_join            = sel$personJoin,
                        stratum_select         = sel$stratumSelect)
    detail <- DatabaseConnector::querySql(connection, sql, snakeCaseToCamelCase = TRUE)
    if (nrow(detail) == 0) {
      ParallelLogger::logWarn("  no subjects for pair ", targetId, "/", outcomeId)
      next
    }

    if (!targetId %in% names(charlsonCache) && "charlson" %in% stratifyBy) {
      charlsonCache[[as.character(targetId)]] <-
        .fetchCharlson(connection, config, dbms, targetId)
    }
    if (!targetId %in% names(priorComorbCache) && "comorbidity" %in% stratifyBy) {
      priorComorbCache[[as.character(targetId)]] <-
        .fetchPriorComorbidities(connection, config, dbms, targetId, comorbidityIds)
    }
    strata <- .buildStratumTable(
      detail, stratifyBy, ageBreaks,
      charlsonDf = charlsonCache[[as.character(targetId)]],
      priorComorbDf = if ("comorbidity" %in% stratifyBy) priorComorbCache[[as.character(targetId)]] else NULL,
      comorbidityNames = comorbidityNames
    )
    detail <- merge(detail, strata, by = "subjectId", all.x = TRUE)

    for (s in stratifyBy) {
      col <- if (s == "comorbidity") NULL else s
      if (s == "comorbidity") {
        for (nm in comorbidityNames) {
          for (lvl in c("present", "absent")) {
            sub <- detail[!is.na(detail[[nm]]) & detail[[nm]] == lvl, , drop = FALSE]
            r <- .irRow(targetId, outcomeId, outcomeName, type,
                        nPersons = nrow(sub), nEvents = sum(sub$nEvents),
                        personYears = sum(sub$tarDays) / 365.25,
                        minCellCount = config$minCellCount,
                        databaseId = config$databaseId, targetName = targetName,
                        stratum = nm, stratumValue = lvl)
            allRows[[length(allRows) + 1L]] <- r
          }
        }
      } else {
        lvls <- unique(detail[[col]])
        for (lvl in lvls[!is.na(lvls)]) {  # skip NA level (no empty stratum rows)
          sub <- detail[!is.na(detail[[col]]) & detail[[col]] == lvl, , drop = FALSE]
          r <- .irRow(targetId, outcomeId, outcomeName, type,
                      nPersons = nrow(sub), nEvents = sum(sub$nEvents),
                      personYears = sum(sub$tarDays) / 365.25,
                      minCellCount = config$minCellCount,
                      databaseId = config$databaseId, targetName = targetName,
                      stratum = col, stratumValue = as.character(lvl))
          allRows[[length(allRows) + 1L]] <- r
        }
      }
    }
  }

  out <- do.call(rbind, allRows)
  .writeOutputs(list(incidenceRates = out), folder, "incidenceRates.RData", outputFormat)
  invisible(out)
}

# ------------------------------------------------------------------------------
# Exported: time to event (KM + optional Aalen-Johansen)
# ------------------------------------------------------------------------------

#' Run time-to-event analysis (Kaplan-Meier, optional Aalen-Johansen)
#'
#' For each row of the study package's settings CSV
#' (\code{inst/settings/IRsettings.csv}), estimates the 3-year cumulative
#' incidence of the outcome with Kaplan-Meier (chronic outcomes exclude
#' prevalent cases; episodic outcomes keep all subjects) and exports the KM
#' curve plus 3-year point estimates.
#'
#' If \code{runAalenJohansen = TRUE}, additionally computes the
#' Aalen-Johansen cumulative incidence function treating death as a competing
#' risk. The competing (death) cohort id is \code{competingRiskCohortId} — a
#' database/study-specific setting passed from the study's \code{codeToRun.R},
#' not from the settings CSV.
#'
#' Stratification works as in \code{\link{runIncidenceRates}}: one call returns
#' the overall (unstratified) results (\code{stratum = NA}) plus one row set per
#' stratum level.
#'
#' @param config            A config object created by \code{\link{createCoreConfig}}.
#' @param studyPackage      Name of the study package holding the settings CSVs.
#' @param settingsFile      Settings CSV in \code{inst/settings/}. Default
#'   \code{"IRsettings.csv"}.
#' @param targetCohortIds   Optional restriction to these \code{target_id}s.
#' @param outcomeCohortIds  Optional restriction to these \code{outcome_id}s.
#' @param runAalenJohansen  Logical. Also compute the Aalen-Johansen CIF with
#'   death as competing risk. Requires \code{competingRiskCohortId}.
#' @param competingRiskCohortId Cohort id of death (the competing event).
#'   Database-specific: set it in the study package's \code{codeToRun.R}.
#' @param stratifyBy        Character vector, subset of
#'   \code{c("sex", "ageGroup", "charlson", "comorbidity")}; \code{NULL} = none.
#' @param ageBreaks         Custom age-group breaks (default 10-year bands).
#' @param comorbiditiesFile Comorbidity CSV in the study package.
#' @param outputFormat      \code{"csv"} (default) or \code{"rdata"}
#'   (\code{timeToEvent.RData}).
#' @param exportSubFolder   Subfolder of \code{config$outputFolder}.
#'
#' @return Invisibly, a list of result tables (\code{kmTable},
#'   \code{km3YearEstimates}, and when AJ is enabled \code{ajCifTable},
#'   \code{aj3YearEstimates}).
#' @export
runTimeToEvent <- function(config,
                           studyPackage,
                           settingsFile     = "IRsettings.csv",
                           targetCohortIds  = NULL,
                           outcomeCohortIds = NULL,
                           runAalenJohansen = FALSE,
                           competingRiskCohortId = NULL,
                           stratifyBy       = NULL,
                           ageBreaks        = NULL,
                           comorbiditiesFile = "Comorbidities.csv",
                           outputFormat     = c("csv", "rdata"),
                           exportSubFolder  = "timeToEvent") {
  outputFormat <- match.arg(outputFormat)
  checkmate::assertLogical(runAalenJohansen, len = 1)
  if (runAalenJohansen) {
    checkmate::assertIntegerish(competingRiskCohortId, len = 1,
                               .var.name = "competingRiskCohortId (set in the study's codeToRun.R)")
  }
  prep <- .preparePlan(config, studyPackage, settingsFile, targetCohortIds,
                       outcomeCohortIds, stratifyBy, comorbiditiesFile)
  plan <- prep$plan
  comorbidityDf <- prep$comorbidityDf
  stratified <- !is.null(stratifyBy) && length(stratifyBy) > 0

  folder <- file.path(config$outputFolder, exportSubFolder)
  connection <- DatabaseConnector::connect(config$connectionDetails)
  on.exit(DatabaseConnector::disconnect(connection))
  dbms <- attr(connection, "dbms")

  comorbidityIds <- if (!is.null(comorbidityDf)) as.integer(comorbidityDf$cohortId) else integer(0)
  comorbidityNames <- if (!is.null(comorbidityDf)) {
    setNames(as.character(comorbidityDf$comorbidity_name), paste0("cid", comorbidityDf$cohortId))
  } else character(0)

  charlsonCache <- list()
  priorComorbCache <- list()

  kmTables <- list(); km3yr <- list(); ajTables <- list(); aj3yr <- list()

  for (i in seq_len(nrow(plan))) {
    targetId  <- plan$target_id[i]
    outcomeId <- plan$outcome_id[i]
    targetName  <- as.character(plan$target_name[i])
    outcomeName <- as.character(plan$outcome_name[i])
    isChronic <- isTRUE(plan$is_chronic[i])

    ParallelLogger::logInfo("TTE: ", targetName, " (", targetId, ") -> ",
                            outcomeName, " (", outcomeId, ")",
                            if (isChronic) " [chronic]" else " [episodic]")

    needSubjectId <- stratified || runAalenJohansen
    sel <- .buildStratumSelect("t", needSubjectId = needSubjectId,
                               stratifyBy = if (stratified) stratifyBy else character(0),
                               cdmDatabaseSchema = config$cdmDatabaseSchema,
                               indexExpr = "t.cohort_start_date", ageYears = .ageYearsExpr(dbms))
    sqlFile <- if (isChronic) "getTimeToEventChronic.sql" else "getTimeToEvent.sql"
    sql <- .loadCoreSql(sqlFile, dbms,
                        cohort_database_schema = config$cohortDatabaseSchema,
                        cdm_database_schema    = config$cdmDatabaseSchema,
                        cohort_table           = config$cohortTable,
                        target_cohort_id       = targetId,
                        outcome_cohort_id      = outcomeId,
                        person_join            = sel$personJoin,
                        stratum_select         = sel$stratumSelect)
    tte <- DatabaseConnector::querySql(connection, sql, snakeCaseToCamelCase = TRUE)
    if (nrow(tte) == 0) {
      ParallelLogger::logWarn("  no subjects for pair ", targetId, "/", outcomeId)
      next
    }

    # competing-risk (death) TTE for AJ
    compDf <- NULL
    if (runAalenJohansen) {
      sqlDeath <- .loadCoreSql("getTimeToEvent.sql", dbms,
                               cohort_database_schema = config$cohortDatabaseSchema,
                               cdm_database_schema    = config$cdmDatabaseSchema,
                               cohort_table           = config$cohortTable,
                               target_cohort_id       = targetId,
                               outcome_cohort_id      = competingRiskCohortId,
                               person_join            = "",
                               stratum_select         = "t.subject_id AS subject_id,\n  ")
      compDf <- DatabaseConnector::querySql(connection, sqlDeath, snakeCaseToCamelCase = TRUE)
    }

    # per-target strata inputs
    strataDf <- NULL
    if (stratified) {
      if (!targetId %in% names(charlsonCache) && "charlson" %in% stratifyBy) {
        charlsonCache[[as.character(targetId)]] <- .fetchCharlson(connection, config, dbms, targetId)
      }
      if (!targetId %in% names(priorComorbCache) && "comorbidity" %in% stratifyBy) {
        priorComorbCache[[as.character(targetId)]] <-
          .fetchPriorComorbidities(connection, config, dbms, targetId, comorbidityIds)
      }
      strataDf <- .buildStratumTable(
        tte, stratifyBy, ageBreaks,
        charlsonDf = charlsonCache[[as.character(targetId)]],
        priorComorbDf = if ("comorbidity" %in% stratifyBy) priorComorbCache[[as.character(targetId)]] else NULL,
        comorbidityNames = comorbidityNames
      )
    }

    # groups to analyse: ALWAYS the overall (unstratified) group first (output
    # rows with stratum = NA), plus one group per stratum level when stratified
    groups <- list(list(stratum = NULL, value = NULL, data = tte))
    if (stratified) {
      for (s in stratifyBy) {
        cols <- if (s == "comorbidity") names(comorbidityNames) else s
        for (col in cols) {
          merged <- merge(tte, strataDf, by = "subjectId", all.x = TRUE)
          lvls <- unique(merged[[col]])
          for (lvl in lvls[!is.na(lvls)]) {  # skip NA level (no empty stratum rows)
            sub <- merged[!is.na(merged[[col]]) & merged[[col]] == lvl, , drop = FALSE]
            if (nrow(sub) > 0) {
              groups[[length(groups) + 1L]] <- list(stratum = col, value = as.character(lvl), data = sub)
            }
          }
        }
      }
    }

    for (g in groups) {
      ids <- data.frame(
        databaseId = config$databaseId, targetId = targetId, target = targetName,
        outcomeId = outcomeId, outcome = outcomeName,
        type = if (isChronic) "chronic" else "episodic",
        stratum = NA_character_, stratumValue = NA_character_,
        stringsAsFactors = FALSE
      )
      if (!is.null(g$stratum)) {
        ids$stratum <- g$stratum
        ids$stratumValue <- g$value
      }

      # KM
      km <- .kmTable(g$data)
      kmOut <- cbind(ids[rep(1, nrow(km)), , drop = FALSE], km, row.names = NULL)
      kmTables[[length(kmTables) + 1L]] <- kmOut

      est <- .kmAt(km)
      km3yr[[length(km3yr) + 1L]] <- data.frame(
        ids,
        surv_3yr = est$surv, ci_lower_3yr = est$ciLower, ci_upper_3yr = est$ciUpper,
        cumulative_incidence_3yr = if (is.na(est$surv)) NA_real_ else 1 - est$surv,
        stringsAsFactors = FALSE
      )

      # Aalen-Johansen with death as competing risk
      if (runAalenJohansen) {
        comp <- .mergeCompeting(
          data.frame(subjectId = g$data$subjectId, timeToEvent = g$data$timeToEvent,
                     event = g$data$event),
          compDf
        )
        if (!is.null(g$stratum)) {
          comp <- merge(comp, strataDf[, c("subjectId", g$stratum)], by = "subjectId", all.x = TRUE)
          comp <- comp[!is.na(comp[[g$stratum]]) & comp[[g$stratum]] == g$value, , drop = FALSE]
        }
        if (nrow(comp) > 0) {
          cif <- .ajCif(comp$time, comp$status, failCode = 1)
          ajTables[[length(ajTables) + 1L]] <- cbind(
            ids[rep(1, nrow(cif)), , drop = FALSE], cif, row.names = NULL
          )
          aj3yr[[length(aj3yr) + 1L]] <- data.frame(
            ids, aj_cif_3yr = .cifAt(cif), stringsAsFactors = FALSE
          )
        }
      }
    }
  }

  tables <- list(
    kmTable = do.call(rbind, kmTables),
    km3YearEstimates = do.call(rbind, km3yr)
  )
  if (runAalenJohansen) {
    tables$ajCifTable <- do.call(rbind, ajTables)
    tables$aj3YearEstimates <- do.call(rbind, aj3yr)
  }
  .writeOutputs(tables, folder, "timeToEvent.RData", outputFormat)
  invisible(tables)
}
