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
# Binning (pure helper)
# ------------------------------------------------------------------------------

# Half-open bins [lower, upper) of binWidth days with the central bin centred
# on 0: for binWidth = 10 the central bin is [-5, 5), then [5, 15), [-15, -5),
# and so on. Empty bins between the smallest and largest occupied bin are
# returned with nPersons = 0.
.binDayDifference <- function(dayDifference,
                              nPersons = rep(1, length(dayDifference)),
                              binWidth = 10) {
  checkmate::assertNumeric(dayDifference)
  checkmate::assertNumeric(nPersons, len = length(dayDifference))
  checkmate::assertNumber(binWidth, lower = 1)
  centerHalfWidth <- binWidth / 2

  empty <- data.frame(
    binIndex = integer(), binLower = numeric(), binUpper = numeric(),
    binLabel = character(), nPersons = numeric(), stringsAsFactors = FALSE
  )
  if (length(dayDifference) == 0) {
    return(empty)
  }

  binIndex <- floor((dayDifference + centerHalfWidth) / binWidth)
  counts <- tapply(nPersons, binIndex, sum)
  allIndex <- seq(min(binIndex), max(binIndex))
  n <- as.numeric(counts[as.character(allIndex)])
  n[is.na(n)] <- 0
  lower <- allIndex * binWidth - centerHalfWidth
  upper <- lower + binWidth

  data.frame(
    binIndex = as.integer(allIndex),
    binLower = lower,
    binUpper = upper,
    binLabel = sprintf("[%g, %g)", lower, upper),
    nPersons = n,
    stringsAsFactors = FALSE
  )
}

# ------------------------------------------------------------------------------
# Plot (ggplot2 if installed, base graphics otherwise)
# ------------------------------------------------------------------------------

.plotDayDistribution <- function(binTable, title, path) {
  if (requireNamespace("ggplot2", quietly = TRUE)) {
    p <- ggplot2::ggplot(binTable, ggplot2::aes(x = binLabel, y = nPersons)) +
      ggplot2::geom_col() +
      ggplot2::labs(title = title, x = "day difference bin (outcome date - target date, days)",
                    y = "n persons") +
      ggplot2::theme_minimal() +
      ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
    ggplot2::ggsave(path, p, width = 8, height = 5, dpi = 150)
  } else {
    grDevices::png(path, width = 1200, height = 750, res = 150)
    on.exit(grDevices::dev.off(), add = TRUE)
    graphics::barplot(binTable$nPersons, names.arg = binTable$binLabel,
                      main = title, xlab = "day difference bin (days)",
                      ylab = "n persons", las = 2)
  }
  invisible(path)
}

# ------------------------------------------------------------------------------
# Main function
# ------------------------------------------------------------------------------

#' Time distribution of outcome dates relative to target index dates
#'
#' For each target/outcome pair listed in the study package's settings CSV
#' (\code{inst/settings/TimeDistributionSettings.csv}, columns
#' \code{target_id, target_name, outcome_id, outcome_name}), computes the
#' distribution of \code{outcome_date - target_date} in days over subjects
#' present in both cohorts (first episode of each), binned into half-open bins
#' of \code{binWidth} days with the central bin \code{[-binWidth/2,
#' binWidth/2)} — for the default width of 10 that is \code{[-5, 5)}.
#'
#' Outputs, written to \code{<outputFolder>/<exportSubFolder>/}:
#' \itemize{
#'   \item \code{timeDistributionBins.csv} — one row per target/outcome/bin
#'     with \code{databaseId}, ids and names, \code{binIndex}, \code{binLower},
#'     \code{binUpper}, \code{binLabel}, \code{nPersons} (small cells suppressed
#'     via \code{\link{suppressSmallCells}});
#'   \item one PNG plot per pair,
#'     \code{dayDifference_<targetId>_<outcomeId>.png}.
#' }
#'
#' @param config            A config object created by \code{\link{createCoreConfig}}.
#' @param studyPackage      Name of the study package holding the settings CSV.
#' @param settingsFile      Name of the CSV inside \code{inst/settings/}.
#'   Default \code{"TimeDistributionSettings.csv"}.
#' @param targetCohortIds   Optional integer vector restricting to these
#'   \code{target_id}s. \code{NULL} (default) uses all rows of the CSV.
#' @param outcomeCohortIds  Optional integer vector restricting to these
#'   \code{outcome_id}s. \code{NULL} (default) uses all rows of the CSV.
#' @param binWidth          Bin width in days. Default 10 (central bin
#'   \code{[-5, 5)}).
#' @param exportSubFolder   Subfolder of \code{config$outputFolder} for the
#'   outputs. Default \code{"timeDistribution"}.
#'
#' @return Invisibly, the censored bin table (also written to CSV).
#' @export
runTimeDistributionAnalysis <- function(config,
                                        studyPackage,
                                        settingsFile     = "TimeDistributionSettings.csv",
                                        targetCohortIds  = NULL,
                                        outcomeCohortIds = NULL,
                                        binWidth         = 10,
                                        exportSubFolder  = "timeDistribution") {

  validateCoreConfig(config)
  checkmate::assertString(studyPackage, min.chars = 1)
  checkmate::assertNumber(binWidth, lower = 1)
  if (!is.null(targetCohortIds))  checkmate::assertIntegerish(targetCohortIds)
  if (!is.null(outcomeCohortIds)) checkmate::assertIntegerish(outcomeCohortIds)

  # --------------------------------------------------------------------------
  # Analysis plan from the study package's settings CSV
  # --------------------------------------------------------------------------
  settingsPath <- system.file("settings", settingsFile, package = studyPackage)
  if (!nzchar(settingsPath)) {
    stop("Settings file not found in study package '", studyPackage,
         "': inst/settings/", settingsFile)
  }
  plan <- readr::read_csv(settingsPath, show_col_types = FALSE)
  checkmate::assertNames(names(plan),
                        must.include = c("target_id", "target_name", "outcome_id", "outcome_name"))

  if (!is.null(targetCohortIds)) {
    plan <- plan[plan$target_id %in% targetCohortIds, , drop = FALSE]
  }
  if (!is.null(outcomeCohortIds)) {
    plan <- plan[plan$outcome_id %in% outcomeCohortIds, , drop = FALSE]
  }
  plan <- plan[!is.na(plan$target_id) & !is.na(plan$outcome_id), , drop = FALSE]
  if (nrow(plan) == 0) {
    stop("No target/outcome pairs to analyse after filtering ", settingsFile, ".")
  }

  analysisFolder <- file.path(config$outputFolder, exportSubFolder)
  if (!dir.exists(analysisFolder)) {
    dir.create(analysisFolder, recursive = TRUE)
  }

  # --------------------------------------------------------------------------
  # Per-pair query + binning + plot
  # --------------------------------------------------------------------------
  connection <- DatabaseConnector::connect(config$connectionDetails)
  on.exit(DatabaseConnector::disconnect(connection))
  dbms <- attr(connection, "dbms")

  allBins <- list()
  for (i in seq_len(nrow(plan))) {
    targetId  <- plan$target_id[i]
    outcomeId <- plan$outcome_id[i]
    targetName  <- as.character(plan$target_name[i])
    outcomeName <- as.character(plan$outcome_name[i])

    ParallelLogger::logInfo(
      "Time distribution: ", targetName, " (", targetId, ") -> ",
      outcomeName, " (", outcomeId, ")"
    )

    sql <- SqlRender::loadRenderTranslateSql(
      sqlFilename            = "getDayDifference.sql",
      packageName            = "UEHCoreAnalytics",
      dbms                   = dbms,
      cohort_database_schema = config$cohortDatabaseSchema,
      cohort_table           = config$cohortTable,
      target_id              = targetId,
      outcome_id             = outcomeId
    )
    distribution <- DatabaseConnector::querySql(connection, sql, snakeCaseToCamelCase = TRUE)

    binTable <- .binDayDifference(
      dayDifference = distribution$dayDiff,
      nPersons      = distribution$nPersons,
      binWidth      = binWidth
    )
    binTable <- data.frame(
      databaseId   = config$databaseId,
      targetId     = targetId,
      target       = targetName,
      outcomeId    = outcomeId,
      outcome      = outcomeName,
      binTable,
      stringsAsFactors = FALSE
    )
    allBins[[i]] <- binTable

    if (nrow(binTable) > 0) {
      plotPath <- file.path(
        analysisFolder,
        sprintf("dayDifference_%s_%s.png", targetId, outcomeId)
      )
      .plotDayDistribution(
        binTable,
        title = sprintf("%s: %s - %s (database: %s)",
                        config$databaseId, targetName, outcomeName, config$databaseId),
        path = plotPath
      )
      ParallelLogger::logInfo("  plot written to ", plotPath)
    } else {
      ParallelLogger::logWarn("  no overlapping subjects for pair ", targetId, "/", outcomeId)
    }
  }

  # --------------------------------------------------------------------------
  # Export aggregated table (small cells suppressed)
  # --------------------------------------------------------------------------
  bins <- do.call(rbind, allBins)
  bins <- suppressSmallCells(bins, "nPersons", config$minCellCount)
  readr::write_excel_csv(bins, file.path(analysisFolder, "timeDistributionBins.csv"), na = "")
  ParallelLogger::logInfo("Time distribution table written to ",
                          file.path(analysisFolder, "timeDistributionBins.csv"))

  invisible(bins)
}
