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

#' Create a core configuration object for a study run
#'
#' Bundles everything the \pkg{UEHCoreAnalytics} functions need into a single
#' validated object of class \code{"uehCoreConfig"}. Study packages build this
#' once in \code{codeToRun.R} (site-specific variables only) and pass it to
#' every core analytical function.
#'
#' The config carries no study-specific content: cohort definitions, analysis
#' settings (IR settings, derived cohorts, cohort IDs) are supplied separately
#' by the study package as arguments to the analytical functions.
#'
#' @param connectionDetails        DatabaseConnector connection details object,
#'   as created by \code{DatabaseConnector::createConnectionDetails()}.
#' @param cdmDatabaseSchema        Schema containing the OMOP CDM tables
#'   (read-only). For SQL Server this includes database and schema, e.g.
#'   \code{"cdm_data.dbo"}.
#' @param vocabularyDatabaseSchema Schema containing the vocabulary tables.
#'   Defaults to \code{cdmDatabaseSchema}.
#' @param cohortDatabaseSchema     Schema where cohort and result tables are
#'   written (needs read / write / delete).
#' @param cohortTable              Base name of the cohort table.
#' @param databaseId               Short site identifier used to label all
#'   result rows. Must not contain whitespace.
#' @param outputFolder             Path where result files are written. Created
#'   by the analytical functions if it does not exist; not created here.
#' @param minCellCount             Minimum cell count for suppression of small
#'   cells in exported results. Default \code{5}.
#'
#' @return A validated list of class \code{"uehCoreConfig"}.
#' @export
createCoreConfig <- function(connectionDetails,
                             cdmDatabaseSchema,
                             vocabularyDatabaseSchema = cdmDatabaseSchema,
                             cohortDatabaseSchema,
                             cohortTable,
                             databaseId,
                             outputFolder,
                             minCellCount = 5) {

  config <- list(
    connectionDetails        = connectionDetails,
    cdmDatabaseSchema        = cdmDatabaseSchema,
    vocabularyDatabaseSchema = vocabularyDatabaseSchema,
    cohortDatabaseSchema     = cohortDatabaseSchema,
    cohortTable              = cohortTable,
    databaseId               = databaseId,
    outputFolder             = outputFolder,
    minCellCount             = minCellCount
  )

  validateCoreConfig(config)

  structure(config, class = "uehCoreConfig")
}

#' Validate a core configuration object
#'
#' Checks that \code{config} is a list with all required fields of the right
#' type. Called by \code{\link{createCoreConfig}}; exported so study packages
#' can re-validate a config after modifying it (e.g. after changing the output
#' folder for a re-run).
#'
#' @param config A list, typically of class \code{"uehCoreConfig"}.
#'
#' @return Invisibly \code{TRUE} if valid; throws a \pkg{checkmate} assertion
#'   error otherwise.
#' @export
validateCoreConfig <- function(config) {

  requiredNames <- c(
    "connectionDetails",
    "cdmDatabaseSchema",
    "vocabularyDatabaseSchema",
    "cohortDatabaseSchema",
    "cohortTable",
    "databaseId",
    "outputFolder",
    "minCellCount"
  )

  checkmate::assertList(config, names = "unique")
  checkmate::assertNames(names(config), must.include = requiredNames)

  # connectionDetails as returned by DatabaseConnector::createConnectionDetails()
  checkmate::assertList(config$connectionDetails, names = "unique")
  checkmate::assertNames(names(config$connectionDetails), must.include = "dbms")

  checkmate::assertString(config$cdmDatabaseSchema, min.chars = 1)
  checkmate::assertString(config$vocabularyDatabaseSchema, min.chars = 1)
  checkmate::assertString(config$cohortDatabaseSchema, min.chars = 1)
  checkmate::assertString(config$cohortTable, min.chars = 1)
  checkmate::assertString(config$outputFolder, min.chars = 1)

  # databaseId labels result rows and is used in file/folder naming: no spaces
  checkmate::assertString(config$databaseId, pattern = "^[^[:space:]]+$")

  checkmate::assertInt(config$minCellCount, lower = 1L)

  invisible(TRUE)
}
