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

# ------------------------------------------------------------------------------
# Default characterization settings (core-owned defaults)
# ------------------------------------------------------------------------------

#' Default temporal covariate settings for baseline characterization
#'
#' Returns the core package's default arguments for
#' \code{FeatureExtraction::createTemporalCovariateSettings()}, as a named
#' list: every \code{use*} flag plus the default \code{temporalStartDays} /
#' \code{temporalEndDays} windows. Study packages override individual entries
#' through their own settings CSV (see \code{\link{loadCharacterizationSettings}});
#' dump this list to a two-column \code{parameter,value} CSV to create such a
#' file.
#'
#' @return A named list suitable for \code{do.call(FeatureExtraction::createTemporalCovariateSettings, ...)}.
#' @export
getDefaultCharacterizationSettings <- function() {
  list(
    useDemographicsGender               = TRUE,
    useDemographicsAge                  = TRUE,
    useDemographicsAgeGroup             = TRUE,
    useDemographicsRace                 = TRUE,
    useDemographicsEthnicity            = TRUE,
    useDemographicsIndexYear            = TRUE,
    useDemographicsPriorObservationTime = TRUE,
    useDemographicsPostObservationTime  = TRUE,
    useDemographicsTimeInCohort         = TRUE,
    useConditionOccurrence              = TRUE,
    useConditionOccurrencePrimaryInpatient = TRUE,
    useProcedureOccurrence              = TRUE,
    useDrugEraStart                     = TRUE,
    useMeasurement                      = TRUE,
    useMeasurementValue                 = TRUE,
    useMeasurementRangeGroup            = TRUE,
    useMeasurementValueAsConcept        = TRUE,
    useConditionEraStart                = TRUE,
    useConditionEraOverlap              = TRUE,
    useConditionEraGroupStart           = FALSE, # https://github.com/OHDSI/FeatureExtraction/issues/144
    useConditionEraGroupOverlap         = TRUE,
    useDrugExposure                     = FALSE, # too many concept IDs
    useDrugEraOverlap                   = FALSE,
    useDrugEraGroupStart                = FALSE, # https://github.com/OHDSI/FeatureExtraction/issues/144
    useDrugEraGroupOverlap              = TRUE,
    useObservation                      = TRUE,
    useVisitConceptCount                = TRUE,
    useVisitCount                       = TRUE,
    useDeviceExposure                   = TRUE,
    useCharlsonIndex                    = TRUE,
    useDcsi                             = TRUE,
    useChads2                           = TRUE,
    useChads2Vasc                       = TRUE,
    useHfrs                             = FALSE,
    temporalStartDays                   = c(-30, -30, -30, -30, -30, -30, 180, 365, 1095),
    temporalEndDays                     = c(30, 90, 180, 365, 1095, 1825, 365, 1095, 1825)
  )
}

# ------------------------------------------------------------------------------
# Settings file parsing (study-owned overrides)
# ------------------------------------------------------------------------------

# Parse one settings value: "TRUE"/"FALSE" -> logical, numeric string -> numeric,
# anything else -> character.
.parseSettingsValue <- function(x) {
  if (toupper(x) %in% c("TRUE", "FALSE")) {
    return(toupper(x) == "TRUE")
  }
  if (grepl("^-?\\d+(\\.\\d+)?$", x)) {
    return(as.numeric(x))
  }
  x
}

# Read a two-column (parameter,value) CSV into a named list. Repeated parameter
# rows are collected into a vector in row order (for temporalStartDays,
# temporalEndDays, includedCovariateConceptIds, ...).
.readSettingsFile <- function(path) {
  df <- readr::read_csv(path, show_col_types = FALSE)
  checkmate::assertNames(names(df), must.include = c("parameter", "value"))

  validParams <- names(formals(FeatureExtraction::createTemporalCovariateSettings))
  invalid <- setdiff(df$parameter, validParams)
  if (length(invalid) > 0) {
    stop(
      "Unknown characterization parameter(s) in ", path, ": ",
      paste(invalid, collapse = ", "),
      ". Valid parameters are the arguments of FeatureExtraction::createTemporalCovariateSettings(); ",
      "see getDefaultCharacterizationSettings()."
    )
  }

  out <- list()
  for (p in unique(df$parameter)) {
    vals <- lapply(df$value[df$parameter == p], .parseSettingsValue)
    out[[p]] <- if (length(vals) == 1) vals[[1]] else unlist(vals)
  }
  out
}

#' Load characterization settings: core defaults overridden by the study package
#'
#' Reads \code{inst/settings/<settingsFile>} from the \emph{study} package. The
#' CSV has two columns, \code{parameter} and \code{value}; each row overrides
#' one argument of \code{FeatureExtraction::createTemporalCovariateSettings()}
#' (see \code{\link{getDefaultCharacterizationSettings}} for the defaults).
#' Repeat a parameter on several rows, in order, to set a vector (e.g.
#' \code{temporalStartDays}). If the file does not exist in the study package,
#' the core defaults are returned unchanged.
#'
#' @param studyPackage  Name of the study package holding \code{inst/settings/}.
#' @param settingsFile  Name of the CSV inside \code{inst/settings/}. Default
#'   \code{"CharacterizationSettings.csv"}.
#'
#' @return A named list of arguments for
#'   \code{FeatureExtraction::createTemporalCovariateSettings()}.
#' @export
loadCharacterizationSettings <- function(studyPackage,
                                         settingsFile = "CharacterizationSettings.csv") {
  checkmate::assertString(studyPackage, min.chars = 1)
  defaults <- getDefaultCharacterizationSettings()

  path <- system.file("settings", settingsFile, package = studyPackage)
  if (!nzchar(path)) {
    ParallelLogger::logInfo(
      "No ", settingsFile, " in package '", studyPackage,
      "' - using core default characterization settings."
    )
    return(defaults)
  }

  overrides <- .readSettingsFile(path)
  ParallelLogger::logInfo(
    "Loaded ", length(overrides), " characterization setting override(s) from ",
    studyPackage, ": ", paste(names(overrides), collapse = ", ")
  )
  utils::modifyList(defaults, overrides)
}

# ------------------------------------------------------------------------------
# Cohort definition sets from the study package
# ------------------------------------------------------------------------------

# Read the study's CohortsToCreate.csv (cohort_name is renamed to cohortName).
.readCohortsToCreate <- function(studyPackage, cohortsToCreateFile) {
  pathToCsv <- system.file("settings", cohortsToCreateFile, package = studyPackage)
  if (!nzchar(pathToCsv)) {
    stop("CohortsToCreate file not found in study package '", studyPackage,
         "': inst/settings/", cohortsToCreateFile)
  }
  ctc <- readr::read_csv(pathToCsv, show_col_types = FALSE)
  dplyr::rename(ctc, cohortName = dplyr::any_of("cohort_name"))
}

# Read the study's derived-cohorts CSV (columns cohortId, cohortName, ...).
.readDerivedCohorts <- function(studyPackage, derivedCohortsFile) {
  path <- system.file("settings", derivedCohortsFile, package = studyPackage)
  if (!nzchar(path)) {
    stop("Derived cohorts file not found in study package '", studyPackage,
         "': inst/settings/", derivedCohortsFile)
  }
  df <- readr::read_csv(path, show_col_types = FALSE)
  checkmate::assertNames(names(df), must.include = c("cohortId", "cohortName"))
  df
}

# Split the requested cohort ids into base / derived pools, then drop excluded
# ids. cohortIds = NULL -> all ids from both pools. Pure helper (unit-testable).
.splitCohortIds <- function(cohortIds, baseIds, derivedIds, excludeCohortIds = NULL) {
  if (is.null(cohortIds)) {
    selected <- list(base = baseIds, derived = derivedIds)
  } else {
    unknown <- setdiff(cohortIds, c(baseIds, derivedIds))
    if (length(unknown) > 0) {
      ParallelLogger::logWarn(
        "cohortIds not found in CohortsToCreate.csv or the derived cohorts file ",
        "and will be skipped: ", paste(unknown, collapse = ", ")
      )
    }
    selected <- list(base = intersect(cohortIds, baseIds),
                     derived = intersect(cohortIds, derivedIds))
  }
  if (!is.null(excludeCohortIds)) {
    selected$base    <- setdiff(selected$base, excludeCohortIds)
    selected$derived <- setdiff(selected$derived, excludeCohortIds)
  }
  selected
}

# Base cohorts: real Circe JSON + SQL from the study package's inst/.
.buildBaseCohortDefinitionSet <- function(ctc, ids, studyPackage) {
  jsonFolder <- system.file("cohorts",           package = studyPackage)
  sqlFolder  <- system.file("sql", "sql_server", package = studyPackage)
  rows <- ctc[ctc$cohortId %in% ids, , drop = FALSE]

  do.call(rbind, lapply(seq_len(nrow(rows)), function(i) {
    data.frame(
      cohortId   = rows$cohortId[i],
      cohortName = rows$cohortName[i],
      json       = paste(readLines(file.path(jsonFolder, paste0(rows$cohortId[i], ".json")), warn = FALSE), collapse = "\n"),
      sql        = paste(readLines(file.path(sqlFolder,  paste0(rows$cohortId[i], ".sql")),  warn = FALSE), collapse = "\n"),
      stringsAsFactors = FALSE
    )
  }))
}

# Derived cohorts: pre-built in a database table, so json/sql are placeholders.
.buildDerivedCohortDefinitionSet <- function(derivedCohorts, ids) {
  rows <- derivedCohorts[derivedCohorts$cohortId %in% ids, , drop = FALSE]
  data.frame(
    cohortId   = as.double(rows$cohortId),
    cohortName = rows$cohortName,
    json       = "{}",
    sql        = "SELECT 1;",
    stringsAsFactors = FALSE
  )
}

# Placeholder definition set for cohort ids that exist in the cohort table but
# have no Circe JSON/SQL in the study package (e.g. appended derived cohorts).
.buildPlaceholderCohortDefinitionSet <- function(ids) {
  data.frame(
    cohortId   = as.double(ids),
    cohortName = as.character(ids),
    json       = "{}",
    sql        = "SELECT 1;",
    stringsAsFactors = FALSE
  )
}

# All distinct cohort_definition_id values present in config$cohortTable.
.listCohortIdsInTable <- function(config) {
  connection <- DatabaseConnector::connect(config$connectionDetails)
  on.exit(DatabaseConnector::disconnect(connection))
  sql <- SqlRender::loadRenderTranslateSql(
    sqlFilename            = "listCohortIds.sql",
    packageName            = "UEHCoreAnalytics",
    dbms                   = attr(connection, "dbms"),
    cohort_database_schema = config$cohortDatabaseSchema,
    cohort_table           = config$cohortTable
  )
  res <- DatabaseConnector::querySql(connection, sql, snakeCaseToCamelCase = TRUE)
  as.integer(res$cohortDefinitionId)
}

# Append the derived cohorts from derivedCohortTable into the base cohort
# table (config$cohortTable) using the core's appendDerivedToCohortTable.sql
# template. Idempotent (existing copies are deleted first); cohort_end_date is
# reset to the end of continuous observation.
.appendDerivedCohortsToBase <- function(config, derivedCohortTable) {
  connection <- DatabaseConnector::connect(config$connectionDetails)
  on.exit(DatabaseConnector::disconnect(connection))

  sql <- SqlRender::loadRenderTranslateSql(
    sqlFilename            = "appendDerivedToCohortTable.sql",
    packageName            = "UEHCoreAnalytics",
    dbms                   = attr(connection, "dbms"),
    cohort_database_schema = config$cohortDatabaseSchema,
    cdm_database_schema    = config$cdmDatabaseSchema,
    cohort_table           = config$cohortTable,
    cohortTableNew         = derivedCohortTable
  )
  DatabaseConnector::executeSql(connection, sql)
  ParallelLogger::logInfo(
    "Appended derived cohorts from '", derivedCohortTable, "' into '",
    config$cohortTable, "' (cohort_end_date = end of continuous observation)."
  )
  invisible(NULL)
}

# Single executeDiagnostics() call for one combined cohort definition set.
.runDiagnostics <- function(config,
                           cohortDefinitionSet,
                           exportFolder,
                           temporalCovariateSettings,
                           runTemporalCohortCharacterization,
                           runBreakdownIndexEvents,
                           runInclusionStatistics,
                           runIncludedSourceConcepts,
                           runVisitContext,
                           runCohortRelationship,
                           runIncidenceRate,
                           runOrphanConcepts,
                           runTimeSeries) {
  if (!dir.exists(exportFolder)) {
    dir.create(exportFolder, recursive = TRUE)
  }

  ParallelLogger::logInfo(
    "Running baseline characterization for ", nrow(cohortDefinitionSet),
    " cohort(s) in table '", config$cohortTable, "': ",
    paste(cohortDefinitionSet$cohortId, collapse = ", ")
  )

  CohortDiagnostics::executeDiagnostics(
    cohortDefinitionSet               = cohortDefinitionSet,
    exportFolder                      = exportFolder,
    databaseId                        = config$databaseId,
    connectionDetails                 = config$connectionDetails,
    cdmDatabaseSchema                 = config$cdmDatabaseSchema,
    cohortDatabaseSchema              = config$cohortDatabaseSchema,
    cohortTable                       = config$cohortTable,
    cohortTableNames                  = CohortGenerator::getCohortTableNames(cohortTable = config$cohortTable),
    vocabularyDatabaseSchema          = config$vocabularyDatabaseSchema,
    temporalCovariateSettings         = temporalCovariateSettings,
    runTemporalCohortCharacterization = runTemporalCohortCharacterization,
    runBreakdownIndexEvents           = runBreakdownIndexEvents,
    runInclusionStatistics            = runInclusionStatistics,
    runIncludedSourceConcepts         = runIncludedSourceConcepts,
    runVisitContext                   = runVisitContext,
    runCohortRelationship             = runCohortRelationship,
    runIncidenceRate                  = runIncidenceRate,
    runOrphanConcepts                 = runOrphanConcepts,
    runTimeSeries                     = runTimeSeries,
    minCellCount                      = config$minCellCount
  )

  ParallelLogger::logInfo(
    "Baseline characterization complete. Results written to ", exportFolder,
    ". Load with CohortDiagnostics::launchDiagnosticsExplorer()."
  )
  invisible(NULL)
}

# ------------------------------------------------------------------------------
# Main function
# ------------------------------------------------------------------------------

#' Run characterization analyses for all study cohorts in one diagnostics call
#'
#' Runs a SINGLE \code{CohortDiagnostics::executeDiagnostics()} call covering
#' the selected base cohorts (from the study's \code{CohortsToCreate.csv}) AND
#' derived cohorts (from the study's \code{DerivedCohorts.csv}), using temporal
#' covariate settings built from the core defaults
#' (\code{\link{getDefaultCharacterizationSettings}}) overridden by the study
#' package's settings CSV (\code{inst/settings/CharacterizationSettings.csv},
#' loaded with \code{\link{loadCharacterizationSettings}}).
#'
#' Because \code{executeDiagnostics()} reads one cohort table, derived cohorts
#' are first appended from \code{derivedCohortTable} into
#' \code{config$cohortTable} (core template \code{appendDerivedToCohortTable.sql},
#' idempotent; \code{cohort_end_date} is reset to the end of continuous
#' observation) when \code{appendDerivedCohorts = TRUE}. Base cohorts enter the
#' definition set with their real Circe JSON/SQL; derived cohorts enter with
#' placeholder JSON/SQL. Since the concept-based diagnostics need real JSON,
#' \code{runBreakdownIndexEvents}, \code{runInclusionStatistics},
#' \code{runIncludedSourceConcepts} and \code{runOrphanConcepts} are forced to
#' \code{FALSE} for the whole call whenever derived cohorts are included.
#'
#' Results are exported to \code{<outputFolder>/<exportSubFolder>} and can be
#' viewed with \code{CohortDiagnostics::launchDiagnosticsExplorer()}.
#'
#' @param config            A config object created by \code{\link{createCoreConfig}}.
#' @param studyPackage      Name of the study package whose \code{inst/} holds
#'   \code{CohortsToCreate.csv}, \code{inst/cohorts/}, \code{inst/sql/}, and
#'   the settings CSVs.
#' @param cohortIds         Integer vector of \code{cohortId}s to characterize;
#'   ids are matched against both the base and the derived pools.
#'   \code{NULL} (default): if \code{derivedCohortsFile} is not provided, ALL
#'   \code{cohort_definition_id}s present in \code{config$cohortTable} are
#'   characterized (ids from \code{CohortsToCreate.csv} with real Circe JSON,
#'   others with placeholders); otherwise all cohorts from both CSVs.
#' @param excludeCohortIds  Integer vector of \code{cohortId}s to EXCLUDE from
#'   characterization (e.g. cohorts for which baseline characteristics are not
#'   needed). Applied after \code{cohortIds}; \code{NULL} (default) excludes
#'   nothing.
#' @param settingsFile      Name of the characterization settings CSV inside
#'   \code{inst/settings/} of the study package. If absent, core defaults are
#'   used.
#' @param cohortsToCreateFile Name of the base-cohort settings CSV in the study
#'   package. Default \code{"CohortsToCreate.csv"}.
#' @param derivedCohortsFile Name of the derived-cohort CSV in the study
#'   package (columns \code{cohortId}, \code{cohortName}). \code{NULL} (default)
#'   characterizes base cohorts only.
#' @param derivedCohortTable Name of the database table holding the pre-built
#'   derived cohorts. Required when \code{derivedCohortsFile} is set.
#' @param appendDerivedCohorts Logical. If \code{TRUE} (default) and derived
#'   cohorts are included, append them into \code{config$cohortTable} before
#'   the diagnostics call (required for the single-call design).
#' @param overlapCohortPackage Package exporting \code{getPlCohortDefinitionSet}
#'   whose cohorts should be used as \strong{overlap covariates} in the
#'   characterization (e.g. \code{"PhenotypeLibrary"} for OHDSI PhenotypeLibrary
#'   phenotypes). \code{NULL} (default) disables this. The overlap cohorts are
#'   instantiated into \code{config$cohortTable} and added as cohort-based
#'   binary covariates (analysis id 973) to the temporal covariate settings -
#'   they are NOT added to the characterized cohort definition set, so no
#'   baseline characterization is run on them.
#' @param overlapCohortsFile CSV in the study package's \code{inst/settings/}
#'   listing the overlap cohort ids (columns \code{cohortId}, \code{cohortName}).
#'   Default \code{"PhenotypeCohorts.csv"}. Ignored when \code{overlapCohortIds}
#'   is given.
#' @param overlapCohortIds Optional integer vector of overlap cohort ids
#'   (codeToRun level); overrides \code{overlapCohortsFile}.
#' @param generateOverlapCohorts Logical. If \code{TRUE} (default),
#'   (re)generate the overlap cohorts into \code{config$cohortTable} with
#'   \pkg{CohortGenerator} before the diagnostics call. Set \code{FALSE} to
#'   reuse rows already present.
#' @param exportSubFolder   Subfolder of \code{config$outputFolder} where the
#'   diagnostics results are written. Default \code{"baselineCharacteristics"}.
#' @param runTemporalCohortCharacterization,runBreakdownIndexEvents,runInclusionStatistics,runIncludedSourceConcepts,runVisitContext,runCohortRelationship,runIncidenceRate,runOrphanConcepts,runTimeSeries
#'   Logical switches for the \pkg{CohortDiagnostics} modules, passed through
#'   to \code{executeDiagnostics}. If derived cohorts are included,
#'   \code{runBreakdownIndexEvents}, \code{runInclusionStatistics},
#'   \code{runIncludedSourceConcepts} and \code{runOrphanConcepts} are forced
#'   to \code{FALSE}.
#'
#' @return Invisibly \code{NULL}; called for its side effects (results exported
#'   under \code{config$outputFolder}).
#' @export
runCharacterizationAnalyses <- function(config,
                                        studyPackage,
                                        cohortIds           = NULL,
                                        excludeCohortIds    = NULL,
                                        settingsFile        = "CharacterizationSettings.csv",
                                        cohortsToCreateFile = "CohortsToCreate.csv",
                                        derivedCohortsFile  = NULL,
                                        derivedCohortTable  = NULL,
                                        appendDerivedCohorts = TRUE,
                                        overlapCohortPackage = NULL,
                                        overlapCohortsFile  = "PhenotypeCohorts.csv",
                                        overlapCohortIds    = NULL,
                                        generateOverlapCohorts = TRUE,
                                        exportSubFolder     = "baselineCharacteristics",
                                        runTemporalCohortCharacterization = TRUE,
                                        runBreakdownIndexEvents           = TRUE,
                                        runInclusionStatistics            = TRUE,
                                        runIncludedSourceConcepts         = TRUE,
                                        runVisitContext                   = TRUE,
                                        runCohortRelationship             = TRUE,
                                        runIncidenceRate                  = FALSE,
                                        runOrphanConcepts                 = FALSE,
                                        runTimeSeries                     = FALSE) {

  validateCoreConfig(config)
  checkmate::assertString(studyPackage, min.chars = 1)
  if (!is.null(cohortIds)) {
    checkmate::assertIntegerish(cohortIds)
  }
  if (!is.null(excludeCohortIds)) {
    checkmate::assertIntegerish(excludeCohortIds)
  }
  checkmate::assertLogical(appendDerivedCohorts, len = 1)
  if (!is.null(derivedCohortsFile)) {
    checkmate::assertString(derivedCohortsFile, min.chars = 1)
    checkmate::assertString(derivedCohortTable, min.chars = 1,
                           .var.name = "derivedCohortTable (required when derivedCohortsFile is set)")
  }

  # --------------------------------------------------------------------------
  # Cohort pools. Default (cohortIds = NULL and no derivedCohortsFile): ALL
  # cohort_definition_ids present in config$cohortTable — ids listed in
  # CohortsToCreate.csv get their real Circe JSON/SQL, any other id in the
  # table (e.g. appended derived cohorts) enters with placeholders.
  # --------------------------------------------------------------------------
  ctc <- .readCohortsToCreate(studyPackage, cohortsToCreateFile)
  basePool <- ctc$cohortId

  derivedPool <- integer(0)
  derivedCohorts <- NULL
  if (!is.null(derivedCohortsFile)) {
    derivedCohorts <- .readDerivedCohorts(studyPackage, derivedCohortsFile)
    derivedPool <- derivedCohorts$cohortId
  }

  if (is.null(cohortIds) && is.null(derivedCohortsFile)) {
    tableIds <- .listCohortIdsInTable(config)
    ParallelLogger::logInfo(
      length(tableIds), " cohort(s) found in table '", config$cohortTable, "'."
    )
    sel <- list(base = intersect(tableIds, basePool),
                derived = setdiff(tableIds, basePool))
    if (!is.null(excludeCohortIds)) {
      sel$base    <- setdiff(sel$base, excludeCohortIds)
      sel$derived <- setdiff(sel$derived, excludeCohortIds)
    }
  } else {
    sel <- .splitCohortIds(cohortIds, basePool, derivedPool, excludeCohortIds)
  }
  if (length(sel$base) == 0 && length(sel$derived) == 0) {
    stop("No cohorts selected: none of the requested cohortIds were found in ",
         cohortsToCreateFile,
         if (!is.null(derivedCohortsFile)) paste0(" or ", derivedCohortsFile) else "",
         " of package '", studyPackage, "', and the cohort table is empty.")
  }

  # --------------------------------------------------------------------------
  # Single combined cohort definition set: base (real JSON/SQL) + derived
  # (placeholders). One executeDiagnostics() call reads one cohort table, so
  # derived cohorts from derivedCohortTable must be appended into
  # config$cohortTable first.
  # --------------------------------------------------------------------------
  hasDerived <- length(sel$derived) > 0
  if (hasDerived && !is.null(derivedCohortsFile) && appendDerivedCohorts) {
    .appendDerivedCohortsToBase(config, derivedCohortTable)
  }

  cohortDefinitionSet <- .buildBaseCohortDefinitionSet(ctc, sel$base, studyPackage)
  if (hasDerived) {
    placeholderSet <- if (!is.null(derivedCohorts)) {
      .buildDerivedCohortDefinitionSet(derivedCohorts, sel$derived)
    } else {
      .buildPlaceholderCohortDefinitionSet(sel$derived)
    }
    cohortDefinitionSet <- rbind(cohortDefinitionSet, placeholderSet)
    if (runBreakdownIndexEvents || runInclusionStatistics ||
        runIncludedSourceConcepts || runOrphanConcepts) {
      ParallelLogger::logWarn(
        "Concept-based diagnostics (runBreakdownIndexEvents, runInclusionStatistics, ",
        "runIncludedSourceConcepts, runOrphanConcepts) are forced to FALSE: they require ",
        "real Circe JSON, but ", length(sel$derived), " cohort(s) have no Circe JSON",
        if (!is.null(derivedCohortTable)) paste0(" (pre-built in table '", derivedCohortTable, "')") else "",
        "."
      )
      runBreakdownIndexEvents   <- FALSE
      runInclusionStatistics    <- FALSE
      runIncludedSourceConcepts <- FALSE
      runOrphanConcepts         <- FALSE
    }
  }

  # --------------------------------------------------------------------------
  # Temporal covariate settings: core defaults + study overrides
  # --------------------------------------------------------------------------
  covariateArgs <- loadCharacterizationSettings(studyPackage, settingsFile)
  temporalCovariateSettings <- do.call(
    FeatureExtraction::createTemporalCovariateSettings,
    covariateArgs
  )

  # --------------------------------------------------------------------------
  # Optional overlap cohorts (e.g. PhenotypeLibrary phenotypes): instantiate
  # them into the cohort table and add them as cohort-based binary covariates
  # (analysis id 973) - they are NOT part of the characterized definition set.
  # --------------------------------------------------------------------------
  if (!is.null(overlapCohortPackage)) {
    checkmate::assertString(overlapCohortPackage, min.chars = 1)
    checkmate::assertString(overlapCohortsFile, min.chars = 1)
    checkmate::assertLogical(generateOverlapCohorts, len = 1)
    if (!is.null(overlapCohortIds)) checkmate::assertIntegerish(overlapCohortIds)

    if (is.null(overlapCohortIds)) {
      phenPath <- system.file("settings", overlapCohortsFile, package = studyPackage)
      if (!nzchar(phenPath)) {
        stop("Overlap cohorts file not found in study package '", studyPackage,
             "': inst/settings/", overlapCohortsFile,
             " (or pass overlapCohortIds directly).")
      }
      phenDf <- readr::read_csv(phenPath, show_col_types = FALSE)
      checkmate::assertNames(names(phenDf), must.include = "cohortId")
      overlapCohortIds <- as.integer(phenDf$cohortId)
    }
    if (length(overlapCohortIds) == 0) {
      stop("No overlap cohort ids selected (empty ", overlapCohortsFile,
           " / overlapCohortIds).")
    }
    collision <- intersect(overlapCohortIds, c(basePool, derivedPool))
    if (length(collision) > 0) {
      stop("Overlap cohort id(s) collide with study cohort ids: ",
           paste(collision, collapse = ", "),
           ". Use ids that do not collide with ", cohortsToCreateFile,
           if (!is.null(derivedCohortsFile)) paste0(" or ", derivedCohortsFile) else "", ".")
    }
    if (!requireNamespace(overlapCohortPackage, quietly = TRUE)) {
      stop("Package '", overlapCohortPackage, "' is not installed; it must provide ",
           "getPlCohortDefinitionSet() (e.g. remotes::install_github('OHDSI/PhenotypeLibrary')).")
    }
    getPlSet <- utils::getFromNamespace("getPlCohortDefinitionSet", overlapCohortPackage)
    overlapSet <- getPlSet(cohortIds = overlapCohortIds)
    missing <- setdiff(overlapCohortIds, overlapSet$cohortId)
    if (length(missing) > 0) {
      stop("Overlap cohort id(s) not found in package '", overlapCohortPackage,
           "': ", paste(missing, collapse = ", "))
    }

    if (generateOverlapCohorts) {
      cohortTableNames <- CohortGenerator::getCohortTableNames(cohortTable = config$cohortTable)
      CohortGenerator::createCohortTables(
        connectionDetails    = config$connectionDetails,
        cohortTableNames     = cohortTableNames,
        cohortDatabaseSchema = config$cohortDatabaseSchema,
        incremental          = TRUE
      )
      ParallelLogger::logInfo(
        "Generating ", nrow(overlapSet), " overlap cohort(s) from package '",
        overlapCohortPackage, "' into table '", config$cohortTable, "'"
      )
      CohortGenerator::generateCohortSet(
        connectionDetails    = config$connectionDetails,
        cdmDatabaseSchema    = config$cdmDatabaseSchema,
        cohortDatabaseSchema = config$cohortDatabaseSchema,
        cohortTableNames     = cohortTableNames,
        cohortDefinitionSet  = overlapSet,
        incremental          = TRUE
      )
    }

    overlapFeSettings <- FeatureExtraction::createCohortBasedTemporalCovariateSettings(
      analysisId                   = 973L,
      covariateCohortDatabaseSchema = config$cohortDatabaseSchema,
      covariateCohortTable         = config$cohortTable,
      covariateCohorts             = overlapSet[, c("cohortId", "cohortName"), drop = FALSE],
      valueType                    = "binary",
      temporalStartDays            = covariateArgs$temporalStartDays,
      temporalEndDays              = covariateArgs$temporalEndDays
    )
    # NB: wrap in list() - c() would strip the "covariateSettings" class and
    # CohortDiagnostics' class assertion would fail with NA
    temporalCovariateSettings <- list(temporalCovariateSettings, overlapFeSettings)
    ParallelLogger::logInfo(
      "Added ", nrow(overlapSet), " overlap cohort(s) as cohort-based binary ",
      "covariates (analysis id 973); they are not characterized themselves."
    )
  }

  # --------------------------------------------------------------------------
  # ONE executeDiagnostics() call for all selected cohorts
  # --------------------------------------------------------------------------
  .runDiagnostics(
    config                            = config,
    cohortDefinitionSet               = cohortDefinitionSet,
    exportFolder                      = file.path(config$outputFolder, exportSubFolder),
    temporalCovariateSettings         = temporalCovariateSettings,
    runTemporalCohortCharacterization = runTemporalCohortCharacterization,
    runBreakdownIndexEvents           = runBreakdownIndexEvents,
    runInclusionStatistics            = runInclusionStatistics,
    runIncludedSourceConcepts         = runIncludedSourceConcepts,
    runVisitContext                   = runVisitContext,
    runCohortRelationship             = runCohortRelationship,
    runIncidenceRate                  = runIncidenceRate,
    runOrphanConcepts                 = runOrphanConcepts,
    runTimeSeries                     = runTimeSeries
  )

  invisible(NULL)
}
