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

#' Generate study cohorts from the study package's settings
#'
#' Instantiates all cohorts of a study on the OMOP CDM using
#' \pkg{CohortGenerator}. The cohort definition set is read from the
#' \emph{study} package (not from this package): the settings CSV
#' (default \code{inst/settings/CohortsToCreate.csv}), the Circe JSON files
#' (\code{inst/cohorts/}), and the rendered SQL (\code{inst/sql/sql_server/})
#' all live in the study package's \code{inst/} folder, located via
#' \code{system.file(..., package = studyPackage)}.
#'
#' When \code{includeCohortStats = TRUE} the cohort SQL is rebuilt from the
#' Circe JSON expressions with
#' \code{CirceR::buildCohortQuery(..., generateStats = TRUE)} so that inclusion
#' rule statistics are populated during generation, and the statistics are
#' exported to \code{<outputFolder>/cohortStatistics/} as CSV files compatible
#' with \pkg{CohortDiagnostics}.
#'
#' @param config                  A config object created by
#'   \code{\link{createCoreConfig}}.
#' @param studyPackage            Name of the study package whose \code{inst/}
#'   folder holds the cohort settings, JSON, and SQL.
#' @param settingsFileName        Name of the cohort settings CSV inside
#'   \code{inst/settings/} of the study package. Default
#'   \code{"CohortsToCreate.csv"}.
#' @param jsonFolder              Folder with cohort JSON files. Defaults to
#'   \code{inst/cohorts/} of the study package.
#' @param sqlFolder               Folder with cohort SQL files (one per cohort
#'   id, dialect-specific subfolder already resolved). Defaults to
#'   \code{inst/sql/sql_server/} of the study package.
#' @param cohortFileNameFormat    Format string for cohort file names, passed
#'   to \code{CohortGenerator::getCohortDefinitionSet}. Default \code{"%s"}.
#' @param cohortFileNameValue     Settings column(s) used to build cohort file
#'   names. Default \code{"cohortId"}.
#' @param incremental             Logical. If \code{TRUE},
#'   \code{CohortGenerator::generateCohortSet} skips cohorts whose SQL checksum
#'   has not changed since the last run, and existing cohort tables are kept.
#' @param includeCohortStats      Logical. If \code{TRUE}, regenerate cohort SQL
#'   with \code{generateStats = TRUE} and export the inclusion-rule statistics
#'   tables. Requires \pkg{CirceR}.
#'
#' @return Invisibly, the cohort counts data frame (also written to
#'   \code{<outputFolder>/CohortCounts.csv}).
#' @export
generateStudyCohorts <- function(config,
                                 studyPackage,
                                 settingsFileName       = "CohortsToCreate.csv",
                                 jsonFolder             = NULL,
                                 sqlFolder              = NULL,
                                 cohortFileNameFormat   = "%s",
                                 cohortFileNameValue    = c("cohortId"),
                                 incremental            = FALSE,
                                 includeCohortStats     = FALSE) {

  validateCoreConfig(config)
  checkmate::assertString(studyPackage, min.chars = 1)

  # Resolve the study package's inst/ folders (study data stays in the study)
  settingsFile <- system.file("settings", settingsFileName, package = studyPackage)
  if (!nzchar(settingsFile)) {
    stop("Settings file not found in study package '", studyPackage,
         "': inst/settings/", settingsFileName)
  }
  if (is.null(jsonFolder)) {
    jsonFolder <- system.file("cohorts", package = studyPackage)
  }
  if (is.null(sqlFolder)) {
    sqlFolder <- system.file("sql", "sql_server", package = studyPackage)
  }
  checkmate::assertDirectoryExists(jsonFolder)
  checkmate::assertDirectoryExists(sqlFolder)

  if (!dir.exists(config$outputFolder)) {
    dir.create(config$outputFolder, recursive = TRUE)
  }

  # --------------------------------------------------------------------------
  # 1. Load cohort definition set from the study package
  # --------------------------------------------------------------------------
  ParallelLogger::logInfo("Loading cohort definition set from package ", studyPackage)

  cohortDefinitionSet <- CohortGenerator::getCohortDefinitionSet(
    settingsFileName     = settingsFile,
    jsonFolder           = jsonFolder,
    sqlFolder            = sqlFolder,
    cohortFileNameFormat = cohortFileNameFormat,
    cohortFileNameValue  = cohortFileNameValue
  )

  if (nrow(cohortDefinitionSet) == 0) {
    stop(
      "No cohorts found. Verify inst/settings/", settingsFileName,
      ", inst/cohorts/, and inst/sql/sql_server/ in package '", studyPackage, "' are populated."
    )
  }

  ParallelLogger::logInfo(nrow(cohortDefinitionSet), " cohort(s) found in definition set.")

  # --------------------------------------------------------------------------
  # 2. Optionally rebuild SQL with inclusion rule statistics
  #    CirceR::buildCohortQuery with generateStats = TRUE injects the
  #    additional INSERT statements that populate the four stats tables
  #    (cohort_inclusion, cohort_inclusion_result,
  #     cohort_summary_stats, cohort_censor_stats).
  # --------------------------------------------------------------------------
  if (includeCohortStats) {
    if (!requireNamespace("CirceR", quietly = TRUE)) {
      stop("includeCohortStats = TRUE requires the CirceR package.")
    }
    ParallelLogger::logInfo(
      "Rebuilding cohort SQL with generateStats = TRUE (inclusion rule statistics)"
    )
    for (i in seq_len(nrow(cohortDefinitionSet))) {
      cohortExpression <- CirceR::cohortExpressionFromJson(
        cohortDefinitionSet$json[i]
      )
      cohortDefinitionSet$sql[i] <- CirceR::buildCohortQuery(
        cohortExpression,
        options = CirceR::createGenerateOptions(generateStats = TRUE)
      )
    }
  }

  # --------------------------------------------------------------------------
  # 3. Resolve cohort table names
  # --------------------------------------------------------------------------
  cohortTableNames <- CohortGenerator::getCohortTableNames(cohortTable = config$cohortTable)

  # --------------------------------------------------------------------------
  # 4. Create cohort tables on the database
  # --------------------------------------------------------------------------
  ParallelLogger::logInfo("Creating cohort tables")
  CohortGenerator::createCohortTables(
    connectionDetails    = config$connectionDetails,
    cohortTableNames     = cohortTableNames,
    cohortDatabaseSchema = config$cohortDatabaseSchema,
    incremental          = incremental
  )

  # --------------------------------------------------------------------------
  # 5. Generate cohorts
  # --------------------------------------------------------------------------
  ParallelLogger::logInfo("Generating cohorts")
  CohortGenerator::generateCohortSet(
    connectionDetails    = config$connectionDetails,
    cdmDatabaseSchema    = config$cdmDatabaseSchema,
    cohortDatabaseSchema = config$cohortDatabaseSchema,
    cohortTableNames     = cohortTableNames,
    cohortDefinitionSet  = cohortDefinitionSet,
    incremental          = incremental
  )

  # --------------------------------------------------------------------------
  # 6. Cohort counts
  # --------------------------------------------------------------------------
  counts <- CohortGenerator::getCohortCounts(
    connectionDetails    = config$connectionDetails,
    cohortDatabaseSchema = config$cohortDatabaseSchema,
    cohortTable          = cohortTableNames$cohortTable
  )

  readr::write_excel_csv(counts, file.path(config$outputFolder, "CohortCounts.csv"), na = "")
  ParallelLogger::logInfo("Cohort counts written to CohortCounts.csv")

  # --------------------------------------------------------------------------
  # 7. Export cohort statistics (inclusion rule statistics)
  # --------------------------------------------------------------------------
  if (includeCohortStats) {
    statsFolder <- file.path(config$outputFolder, "cohortStatistics")
    if (!dir.exists(statsFolder)) {
      dir.create(statsFolder, recursive = TRUE)
    }

    ParallelLogger::logInfo("Inserting inclusion rule names")
    CohortGenerator::insertInclusionRuleNames(
      connectionDetails    = config$connectionDetails,
      cohortDefinitionSet  = cohortDefinitionSet,
      cohortDatabaseSchema = config$cohortDatabaseSchema,
      cohortInclusionTable = cohortTableNames$cohortInclusionTable
    )

    ParallelLogger::logInfo("Exporting cohort statistics to cohortStatistics/")
    CohortGenerator::exportCohortStatsTables(
      connectionDetails      = config$connectionDetails,
      cohortDatabaseSchema   = config$cohortDatabaseSchema,
      cohortTableNames       = cohortTableNames,
      cohortStatisticsFolder = statsFolder
    )

    ParallelLogger::logInfo(
      "Cohort statistics (inclusion rule stats) written to ", statsFolder
    )
  }

  invisible(counts)
}
