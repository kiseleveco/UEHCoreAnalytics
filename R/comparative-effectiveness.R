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
# Comparative effectiveness (target vs comparator) via the OHDSI CohortMethod
# framework. Generalized from PioneerBPA::runCohortMethodAnalysis: all
# study-specific inputs (arms, outcomes, PS method, risk window, concept
# exclusions) come from the study package's inst/settings CSVs; only
# database-specific overrides are passed as function arguments.
# ------------------------------------------------------------------------------

# Valid parameters of CohortMethodSettings.csv (two-column parameter,value).
CM_VALID_PARAMS <- c(
  "targetId", "comparatorId", "outcomeIds",
  "psMethod", "riskWindowStart", "riskWindowEnd", "minDaysAtRisk",
  "minCohortSize", "minOutcomeEvents",
  "equipoiseBound", "aucBound", "correlationThreshold", "maxCorrelationCovariates",
  "forceIfNotComparable",
  "excludedConceptsFile",
  "washoutPeriod", "firstExposureOnly", "restrictToCommonPeriod", "removeDuplicateSubjects",
  "caliper", "caliperScale", "maxRatio"
)

# Core defaults for CohortMethodSettings.csv. The study package's CSV overrides
# any of these; targetId / comparatorId may also be passed as function args.
.getCmDefaults <- function() {
  list(
    targetId                  = NULL,
    comparatorId              = NULL,
    outcomeIds                = NULL,
    psMethod                  = "matching",
    riskWindowStart           = 1,
    riskWindowEnd             = 1095,
    minDaysAtRisk             = 1,
    minCohortSize             = 100,
    minOutcomeEvents          = 10,
    equipoiseBound            = 0.25,
    aucBound                  = 0.80,
    correlationThreshold      = 0.9,
    maxCorrelationCovariates  = 5000,
    forceIfNotComparable      = TRUE,
    excludedConceptsFile      = "conceptsToExclude.csv",
    washoutPeriod             = 365,
    firstExposureOnly         = TRUE,
    restrictToCommonPeriod    = TRUE,
    removeDuplicateSubjects   = "keep first",
    caliper                   = 0.2,
    caliperScale              = "standardized logit",
    maxRatio                  = 1
  )
}

# Read the study package's CohortMethodSettings.csv (two-column parameter,value;
# repeated rows collect into a vector) over the core defaults. Pure w.r.t. the
# database; unit-testable with a temp file.
.readCmSettings <- function(path, targetId = NULL, comparatorId = NULL, outcomeIds = NULL) {
  settings <- .getCmDefaults()
  if (!is.null(path) && nzchar(path) && file.exists(path)) {
    df <- readr::read_csv(path, show_col_types = FALSE)
    checkmate::assertNames(names(df), must.include = c("parameter", "value"))
    invalid <- setdiff(df$parameter, CM_VALID_PARAMS)
    if (length(invalid) > 0) {
      stop(
        "Unknown CohortMethod parameter(s) in ", path, ": ",
        paste(invalid, collapse = ", "), ". Valid parameters: ",
        paste(CM_VALID_PARAMS, collapse = ", "), "."
      )
    }
    for (p in unique(df$parameter)) {
      vals <- lapply(as.character(df$value[df$parameter == p]), .parseSettingsValue)
      settings[[p]] <- if (length(vals) == 1) vals[[1]] else unlist(vals)
    }
  } else {
    ParallelLogger::logInfo(
      "No CohortMethod settings file", if (!is.null(path)) paste0(" (", path, ")"),
      " - using core defaults; targetId/comparatorId must be passed as arguments."
    )
  }
  # Function arguments (codeToRun level) override the CSV.
  if (!is.null(targetId))     settings$targetId     <- targetId
  if (!is.null(comparatorId)) settings$comparatorId <- comparatorId
  if (!is.null(outcomeIds))   settings$outcomeIds   <- outcomeIds

  checkmate::assertChoice(settings$psMethod, c("matching", "weighting"))
  checkmate::assertIntegerish(settings$targetId, len = 1, null.ok = TRUE)
  checkmate::assertIntegerish(settings$comparatorId, len = 1, null.ok = TRUE)
  if (is.null(settings$targetId) || is.null(settings$comparatorId)) {
    stop("targetId and comparatorId must be set, either in CohortMethodSettings.csv ",
         "of the study package or as arguments of runComparativeEffectiveness().")
  }
  if (settings$targetId == settings$comparatorId) {
    stop("targetId and comparatorId must differ.")
  }
  settings
}

# Read the single-column (no header) concept-id exclusion file from the study
# package. Missing file -> empty set + warning (the exposure then leaks into
# the propensity model and the comparability decision will say so).
.readExcludedConcepts <- function(studyPackage, excludedConceptsFile) {
  path <- system.file("settings", excludedConceptsFile, package = studyPackage)
  if (!nzchar(path)) {
    ParallelLogger::logWarn(
      "Concept exclusion file inst/settings/", excludedConceptsFile,
      " not found in study package '", studyPackage,
      "': no covariate concept ids will be excluded. Supply the exposure ",
      "ingredient concept ids (and their descendants are excluded automatically), ",
      "otherwise the exposure leaks into the propensity model and invalidates it."
    )
    return(numeric(0))
  }
  ids <- readr::read_csv(path, col_names = FALSE, show_col_types = FALSE)[[1]]
  as.numeric(ids[!is.na(ids)])
}

# Decide whether the target vs comparator comparison is supportable from the
# propensity-score model. Returns list(comparable, reason).
#   - Both arms must have >= minCohortSize subjects (positivity of sample size).
#   - Empirical equipoise (fraction of subjects with preference score in
#     [0.3, 0.7]) must be >= equipoiseBound: enough overlap to compare.
#   - The PS-model AUC must not be extreme (<= aucBound): a near-perfect model
#     means the arms are almost separable, i.e. little overlap.
# Pure and unit-testable.
.assessComparability <- function(auc,
                                 equipoise,
                                 nTarget,
                                 nComparator,
                                 minCohortSize   = 100,
                                 equipoiseBound  = 0.25,
                                 aucBound        = 0.80) {
  if (nTarget < minCohortSize || nComparator < minCohortSize) {
    return(list(
      comparable = FALSE,
      reason = sprintf(
        "Insufficient sample size (target = %d, comparator = %d; minimum = %d per arm).",
        nTarget, nComparator, minCohortSize
      )
    ))
  }
  if (!is.na(equipoise) && equipoise < equipoiseBound) {
    return(list(
      comparable = FALSE,
      reason = sprintf(
        "Insufficient overlap: empirical equipoise %.3f < %.2f (few patients with comparable treatment probability).",
        equipoise, equipoiseBound
      )
    ))
  }
  if (!is.na(auc) && auc > aucBound) {
    return(list(
      comparable = FALSE,
      reason = sprintf(
        "Poor overlap: propensity-model AUC %.3f > %.2f (arms are nearly separable).",
        auc, aucBound
      )
    ))
  }
  list(
    comparable = TRUE,
    reason = sprintf(
      "Adequate sample size and overlap (target = %d, comparator = %d, AUC = %.3f, equipoise = %.3f).",
      nTarget, nComparator, ifelse(is.na(auc), NA_real_, auc),
      ifelse(is.na(equipoise), NA_real_, equipoise)
    )
  )
}

# Flag pairs of columns in a (dense) covariate matrix whose absolute Pearson
# correlation is >= threshold. Returns a data frame of flagged pairs. Pure and
# unit-testable; zero-variance columns are skipped.
.flagCorrelatedPairs <- function(covariateMatrix, threshold = 0.9) {
  empty <- data.frame(
    covariateId1 = numeric(0), covariateId2 = numeric(0),
    correlation  = numeric(0), stringsAsFactors = FALSE
  )
  if (is.null(covariateMatrix) || ncol(covariateMatrix) < 2) {
    return(empty)
  }
  sds <- apply(covariateMatrix, 2, stats::sd)
  keep <- which(is.finite(sds) & sds > 0)
  if (length(keep) < 2) {
    return(empty)
  }
  cm <- stats::cor(covariateMatrix[, keep, drop = FALSE])
  ids <- as.numeric(colnames(covariateMatrix)[keep])
  out <- empty
  for (i in seq_len(ncol(cm) - 1)) {
    for (j in (i + 1):ncol(cm)) {
      if (!is.na(cm[i, j]) && abs(cm[i, j]) >= threshold) {
        out <- rbind(out, data.frame(
          covariateId1 = ids[i], covariateId2 = ids[j],
          correlation  = cm[i, j], stringsAsFactors = FALSE
        ))
      }
    }
  }
  out
}

# Build a dense subject x covariate matrix from a CohortMethodData covariates
# table (long format), capped at maxCols columns (largest variance first).
# Returns NULL when the cap is exceeded.
.buildCovariateMatrix <- function(covariatesLong, maxCols = 5000) {
  if (is.null(covariatesLong) || nrow(covariatesLong) == 0) {
    return(NULL)
  }
  covIds <- sort(unique(covariatesLong$covariateId))
  if (length(covIds) > maxCols) {
    ParallelLogger::logInfo(
      "Correlation screen skipped: ", length(covIds), " covariates > cap ", maxCols, "."
    )
    return(NULL)
  }
  m <- matrix(0, nrow = length(unique(covariatesLong$rowId)), ncol = length(covIds))
  rows <- match(covariatesLong$rowId, unique(covariatesLong$rowId))
  cols <- match(covariatesLong$covariateId, covIds)
  m[cbind(rows, cols)] <- covariatesLong$covariateValue
  colnames(m) <- as.character(covIds)
  m
}

#' Run comparative effectiveness (target vs comparator cohort) analysis
#'
#' Generalized comparative-effectiveness analysis following the OHDSI
#' \pkg{CohortMethod} framework (generalized from
#' \code{PioneerBPA::runCohortMethodAnalysis}):
#' \enumerate{
#'   \item Baseline covariates are extracted with \pkg{FeatureExtraction},
#'     excluding the exposure concept ids listed in the study package's
#'     \code{inst/settings/<excludedConceptsFile>} (single column, no header)
#'     together with their descendants, so the treatment definition cannot leak
#'     into the propensity model.
#'   \item Propensity scores are estimated with a regularized (LASSO) logistic
#'     regression fit by \pkg{Cyclops} (\code{CohortMethod::createPs}).
#'   \item Subjects are matched on the propensity score (\code{psMethod =
#'     "matching"}) or weighted by the inverse probability of treatment
#'     (\code{"weighting"}).
#'   \item Each outcome is analysed with a Cox proportional-hazards model
#'     (stratified on the matched sets, or IPTW-weighted).
#' }
#'
#' Before any outcome model is fit, the function writes a \strong{propensity
#' score plot} and a \strong{comparability decision}: the comparison proceeds
#' only when the two arms are of sufficient size and have adequate overlap
#' (empirical equipoise and a non-extreme model AUC). When overlap is
#' inadequate the decision and plot are still written, but the outcome models
#' are skipped unless \code{forceIfNotComparable = TRUE}.
#'
#' Redundant covariates (perfectly correlated within the covariate set) are
#' written to \code{redundantCovariates.csv}; highly correlated covariate
#' \emph{pairs} (>= \code{correlationThreshold}) to
#' \code{correlatedCovariatePairs.csv}. When a covariate is highly correlated
#' with \emph{treatment} - typically part of the exposure definition -
#' \code{createPs} stops and names it; that failure is caught and logged with
#' guidance to add the offending concept ids to the exclusion file, rather
#' than crashing the pipeline.
#'
#' The outcome set and the chronic (incident, prior-outcome removed) flag are
#' read from the study package's \code{inst/settings/IRsettings.csv} (same file
#' as \code{\link{runIncidenceRates}}); \code{outcomeIds} restricts it.
#' Only aggregated results are written to disk; event counts below
#' \code{config$minCellCount} are suppressed with
#' \code{\link{suppressSmallCells}}.
#'
#' All analysis parameters live in the study package's
#' \code{inst/settings/CohortMethodSettings.csv} (two columns
#' \code{parameter,value}; repeat a parameter on several rows for a vector).
#' Valid parameters (core defaults in parentheses): \code{targetId},
#' \code{comparatorId} (required), \code{outcomeIds} (all outcomes of
#' \code{irSettingsFile}), \code{psMethod} (\code{"matching"}|\code{"weighting"}),
#' \code{riskWindowStart} (1), \code{riskWindowEnd} (1095), \code{minDaysAtRisk}
#' (1), \code{minCohortSize} (100), \code{minOutcomeEvents} (10),
#' \code{equipoiseBound} (0.25), \code{aucBound} (0.80),
#' \code{correlationThreshold} (0.9), \code{maxCorrelationCovariates} (5000),
#' \code{forceIfNotComparable} (TRUE), \code{excludedConceptsFile}
#' (\code{"conceptsToExclude.csv"}), \code{washoutPeriod} (365),
#' \code{firstExposureOnly} (TRUE), \code{restrictToCommonPeriod} (TRUE),
#' \code{removeDuplicateSubjects} (\code{"keep first"}), \code{caliper} (0.2),
#' \code{caliperScale} (\code{"standardized logit"}), \code{maxRatio} (1).
#'
#' @param config            A config object created by
#'   \code{\link{createCoreConfig}}.
#' @param studyPackage      Name of the study package whose \code{inst/settings/}
#'   holds \code{CohortMethodSettings.csv}, \code{IRsettings.csv}, and the
#'   concept-exclusion file. Both exposure arms and all outcome cohorts must
#'   already exist in \code{config$cohortTable}.
#' @param settingsFile      CohortMethod settings CSV inside
#'   \code{inst/settings/} of the study package. Default
#'   \code{"CohortMethodSettings.csv"}. If the file does not exist, core
#'   defaults are used and \code{targetId}/\code{comparatorId} must be passed
#'   as arguments.
#' @param irSettingsFile    IR/TTE settings CSV (outcomes + chronic flag) inside
#'   \code{inst/settings/}. Default \code{"IRsettings.csv"}.
#' @param targetId          \code{cohort_definition_id} of the target arm.
#'   Overrides \code{targetId} in \code{settingsFile} (codeToRun-level,
#'   database-specific).
#' @param comparatorId      \code{cohort_definition_id} of the comparator arm.
#'   Overrides \code{comparatorId} in \code{settingsFile}.
#' @param outcomeIds        Optional integer vector of outcome cohort ids.
#'   Overrides \code{outcomeIds} in \code{settingsFile}; \code{NULL} uses every
#'   outcome in \code{irSettingsFile}.
#' @param exportSubFolder   Subfolder of \code{config$outputFolder} where the
#'   results are written. Default \code{"comparativeEffectiveness"}.
#'
#' @return Invisibly \code{NULL}; called for its side effects (results exported
#'   under \code{config$outputFolder/exportSubFolder}:
#'   \code{comparabilityDecision.csv}, \code{psModelMetrics.csv},
#'   \code{ps_<target>_vs_<comparator>.png}, \code{redundantCovariates.csv},
#'   \code{correlatedCovariatePairs.csv}, \code{covariateBalance.csv},
#'   \code{covariateBalance_<outcomeId>.png}, \code{outcomeModelResults.csv}).
#' @export
runComparativeEffectiveness <- function(config,
                                        studyPackage,
                                        settingsFile    = "CohortMethodSettings.csv",
                                        irSettingsFile  = "IRsettings.csv",
                                        targetId        = NULL,
                                        comparatorId    = NULL,
                                        outcomeIds      = NULL,
                                        exportSubFolder = "comparativeEffectiveness") {
  validateCoreConfig(config)
  checkmate::assertString(studyPackage, min.chars = 1)

  settingsPath <- system.file("settings", settingsFile, package = studyPackage)
  if (!nzchar(settingsPath)) settingsPath <- NULL
  settings <- .readCmSettings(settingsPath, targetId, comparatorId, outcomeIds)

  targetId     <- as.integer(settings$targetId)
  comparatorId <- as.integer(settings$comparatorId)
  psMethod     <- settings$psMethod

  cmFolder <- file.path(config$outputFolder, exportSubFolder)
  if (!dir.exists(cmFolder)) {
    dir.create(cmFolder, recursive = TRUE)
  }

  writeDecision <- function(comparable, reason) {
    decision <- data.frame(
      databaseId   = config$databaseId,
      targetId     = targetId,
      comparatorId = comparatorId,
      comparable   = comparable,
      reason       = reason,
      stringsAsFactors = FALSE
    )
    readr::write_excel_csv(
      decision, file.path(cmFolder, "comparabilityDecision.csv"), na = ""
    )
    decision
  }

  excludedCovariateConceptIds <- .readExcludedConcepts(studyPackage, settings$excludedConceptsFile)
  if (length(excludedCovariateConceptIds) == 0) {
    ParallelLogger::logWarn(
      "No excluded covariate concept ids: the exposure ingredient concepts ",
      "(and descendants) should be excluded, otherwise the exposure leaks into ",
      "the propensity model and the AUC will approach 1."
    )
  }

  # --------------------------------------------------------------------------
  # Outcomes and chronic flag from the IR settings CSV (shared with runIncidenceRates)
  # --------------------------------------------------------------------------
  irPath <- system.file("settings", irSettingsFile, package = studyPackage)
  if (!nzchar(irPath)) {
    stop("IR settings file not found in study package '", studyPackage,
         "': inst/settings/", irSettingsFile)
  }
  plan <- .readIRPlan(irPath, targetCohortIds = NULL, outcomeCohortIds = settings$outcomeIds)
  outcomeRef <- unique(plan[, c("outcome_id", "outcome_name", "is_chronic"), drop = FALSE])
  outcomeRef <- outcomeRef[!is.na(outcomeRef$outcome_id), , drop = FALSE]
  outcomeRef <- outcomeRef[!duplicated(outcomeRef$outcome_id), , drop = FALSE]
  if (nrow(outcomeRef) == 0) {
    ParallelLogger::logWarn("No outcomes to analyse after filtering ", irSettingsFile, ".")
    return(invisible(writeDecision(FALSE, "No outcomes selected.")))
  }
  allOutcomeIds <- as.numeric(outcomeRef$outcome_id)

  # --------------------------------------------------------------------------
  # 1. Extract CohortMethod data (baseline covariates; exposure concepts
  #    excluded so the treatment cannot leak into the propensity model)
  # --------------------------------------------------------------------------
  ParallelLogger::logInfo(
    "Comparative effectiveness: target ", targetId, " vs comparator ",
    comparatorId, " (", psMethod, "); ", nrow(outcomeRef), " outcome(s)."
  )

  covariateSettings <- FeatureExtraction::createDefaultCovariateSettings(
    excludedCovariateConceptIds = excludedCovariateConceptIds,
    addDescendantsToExclude     = TRUE
  )

  cohortMethodData <- CohortMethod::getDbCohortMethodData(
    connectionDetails      = config$connectionDetails,
    cdmDatabaseSchema      = config$cdmDatabaseSchema,
    tempEmulationSchema    = getOption("sqlRenderTempEmulationSchema"),
    targetId               = targetId,
    comparatorId           = comparatorId,
    outcomeIds             = allOutcomeIds,
    exposureDatabaseSchema = config$cohortDatabaseSchema,
    exposureTable          = config$cohortTable,
    outcomeDatabaseSchema  = config$cohortDatabaseSchema,
    outcomeTable           = config$cohortTable,
    getDbCohortMethodDataArgs = CohortMethod::createGetDbCohortMethodDataArgs(
      restrictToCommonPeriod  = settings$restrictToCommonPeriod,
      firstExposureOnly       = settings$firstExposureOnly,
      removeDuplicateSubjects = settings$removeDuplicateSubjects,
      washoutPeriod           = settings$washoutPeriod,
      covariateSettings       = covariateSettings
    )
  )
  on.exit(Andromeda::close(cohortMethodData), add = TRUE)

  # --------------------------------------------------------------------------
  # 2. Sample-size guard
  # --------------------------------------------------------------------------
  cohorts <- dplyr::collect(cohortMethodData$cohorts)
  nTarget     <- sum(cohorts$treatment == 1)
  nComparator <- sum(cohorts$treatment == 0)
  ParallelLogger::logInfo(
    "Extracted ", nTarget, " target and ", nComparator, " comparator subjects."
  )
  if (nTarget < settings$minCohortSize || nComparator < settings$minCohortSize) {
    reason <- sprintf(
      "Insufficient sample size (target = %d, comparator = %d; minimum = %d per arm). Comparison not run.",
      nTarget, nComparator, settings$minCohortSize
    )
    ParallelLogger::logWarn(reason)
    return(invisible(writeDecision(FALSE, reason)))
  }

  # --------------------------------------------------------------------------
  # 3. Redundant / correlated covariate screen (clear, actionable logging)
  # --------------------------------------------------------------------------
  covariateRef <- dplyr::collect(cohortMethodData$covariateRef)
  nameFor <- function(id) {
    nm <- covariateRef$covariateName[match(id, covariateRef$covariateId)]
    ifelse(is.na(nm), as.character(id), nm)
  }

  tidied <- tryCatch(
    FeatureExtraction::tidyCovariateData(cohortMethodData),
    error = function(e) {
      ParallelLogger::logWarn(
        "tidyCovariateData failed (", conditionMessage(e),
        "); continuing without the redundancy screen."
      )
      NULL
    }
  )
  redundantIds <- if (!is.null(tidied)) {
    attr(tidied, "metaData")$deletedRedundantCovariateIds
  } else NULL

  if (length(redundantIds) > 0) {
    redundantDf <- data.frame(
      covariateId   = redundantIds,
      covariateName = nameFor(redundantIds),
      reason        = "redundant/aliased (perfectly correlated within the covariate set)",
      stringsAsFactors = FALSE
    )
    readr::write_excel_csv(
      redundantDf, file.path(cmFolder, "redundantCovariates.csv"), na = ""
    )
    # Perfectly correlated WITH EACH OTHER: removed automatically by CohortMethod
    # during propensity fitting - no user action needed (unlike covariates
    # correlated with TREATMENT, handled at the createPs step below).
    ParallelLogger::logInfo(
      length(redundantIds), " redundant covariate(s) detected (perfectly ",
      "correlated within the covariate set). Removed automatically during ",
      "propensity-model fitting; listed in redundantCovariates.csv for ",
      "reference - no action required."
    )
  } else {
    ParallelLogger::logInfo("No redundant covariates detected.")
  }

  # Highly correlated covariate PAIRS (screen capped at maxCorrelationCovariates).
  corrPairs <- tryCatch(
    {
      covLong <- dplyr::collect(cohortMethodData$covariates)
      .flagCorrelatedPairs(
        .buildCovariateMatrix(covLong, maxCols = settings$maxCorrelationCovariates),
        threshold = settings$correlationThreshold
      )
    },
    error = function(e) {
      ParallelLogger::logWarn("Correlation screen failed: ", conditionMessage(e))
      NULL
    }
  )
  if (!is.null(corrPairs) && nrow(corrPairs) > 0) {
    corrPairs$covariateName1 <- nameFor(corrPairs$covariateId1)
    corrPairs$covariateName2 <- nameFor(corrPairs$covariateId2)
    readr::write_excel_csv(
      corrPairs, file.path(cmFolder, "correlatedCovariatePairs.csv"), na = ""
    )
    ParallelLogger::logInfo(
      nrow(corrPairs), " covariate pair(s) with |correlation| >= ",
      settings$correlationThreshold, " written to correlatedCovariatePairs.csv."
    )
  }

  # --------------------------------------------------------------------------
  # 4. Propensity score (LASSO logistic regression via Cyclops)
  # --------------------------------------------------------------------------
  psPopulation <- tryCatch(
    {
      pop <- CohortMethod::createStudyPopulation(
        cohortMethodData = cohortMethodData,
        population       = NULL,
        outcomeId        = NULL,
        createStudyPopulationArgs = CohortMethod::createCreateStudyPopulationArgs(
          removeSubjectsWithPriorOutcome = FALSE
        )
      )
      # createPs runs CohortMethod's high-correlation check (on by default): it
      # stops and names any covariate almost perfectly correlated with the
      # treatment. That error is caught below and logged with guidance.
      CohortMethod::createPs(
        cohortMethodData = cohortMethodData,
        population       = pop
      )
    },
    error = function(e) {
      ParallelLogger::logError(
        "Failed to fit the propensity model: ", conditionMessage(e), ". ",
        "When the message reports covariates highly correlated with TREATMENT, ",
        "they are usually part of the exposure definition - most often the ",
        "exposure's administration procedure. Add the offending covariates' ",
        "concept ids (named in the message above) to '", settings$excludedConceptsFile,
        "' in the study package and re-run."
      )
      NULL
    }
  )
  if (is.null(psPopulation)) {
    return(invisible(writeDecision(FALSE, "Propensity model failed to fit (see log).")))
  }

  # --------------------------------------------------------------------------
  # 5. Propensity score plot + comparability decision
  # --------------------------------------------------------------------------
  psPlotFile <- file.path(
    cmFolder, sprintf("ps_%s_vs_%s.png", targetId, comparatorId)
  )
  tryCatch(
    CohortMethod::plotPs(
      data            = psPopulation,
      targetLabel     = paste("Target", targetId),
      comparatorLabel = paste("Comparator", comparatorId),
      fileName        = psPlotFile
    ),
    error = function(e) ParallelLogger::logWarn("plotPs failed: ", conditionMessage(e))
  )

  auc <- tryCatch(CohortMethod::computePsAuc(psPopulation),
                  error = function(e) NA_real_)
  auc <- as.numeric(auc)[1]
  # Empirical equipoise: fraction of subjects with a preference score in
  # [0.3, 0.7], computed from the preference score column directly.
  equipoise <- tryCatch(
    {
      pref <- psPopulation$preferenceScore
      if (is.null(pref)) pref <- CohortMethod::computePreferenceScore(psPopulation)$preferenceScore
      mean(pref >= 0.3 & pref <= 0.7, na.rm = TRUE)
    },
    error = function(e) NA_real_
  )

  metrics <- data.frame(
    databaseId   = config$databaseId,
    targetId     = targetId,
    comparatorId = comparatorId,
    nTarget      = nTarget,
    nComparator  = nComparator,
    psAuc        = round(auc, 4),
    equipoise    = round(as.numeric(equipoise), 4),
    stringsAsFactors = FALSE
  )
  readr::write_excel_csv(metrics, file.path(cmFolder, "psModelMetrics.csv"), na = "")

  assessment <- .assessComparability(
    auc = auc, equipoise = as.numeric(equipoise),
    nTarget = nTarget, nComparator = nComparator,
    minCohortSize = settings$minCohortSize,
    equipoiseBound = settings$equipoiseBound,
    aucBound = settings$aucBound
  )
  writeDecision(assessment$comparable, assessment$reason)
  if (assessment$comparable) {
    ParallelLogger::logInfo("Comparability decision: SUPPORTED. ", assessment$reason)
  } else {
    ParallelLogger::logWarn("Comparability decision: NOT ADVISABLE. ", assessment$reason)
    if (!isTRUE(settings$forceIfNotComparable)) {
      ParallelLogger::logWarn(
        "Skipping outcome models (set forceIfNotComparable = TRUE to override). ",
        "Propensity plot and metrics have been written to ", cmFolder
      )
      return(invisible(NULL))
    }
  }

  # --------------------------------------------------------------------------
  # 6. Per-outcome Cox models (matching -> stratified Cox, IPTW -> weighted Cox)
  # --------------------------------------------------------------------------
  balanceList <- list()
  resultList  <- list()

  for (i in seq_len(nrow(outcomeRef))) {
    outcomeId   <- as.numeric(outcomeRef$outcome_id[i])
    outcomeName <- as.character(outcomeRef$outcome_name[i])
    isChronic   <- isTRUE(outcomeRef$is_chronic[i])

    ParallelLogger::logInfo(
      "  Outcome: ", outcomeName, " (", outcomeId, "; ",
      if (isChronic) "chronic, prior-outcome removed" else "episodic", ")"
    )

    studyPop <- CohortMethod::createStudyPopulation(
      cohortMethodData = cohortMethodData,
      population       = psPopulation,
      outcomeId        = outcomeId,
      createStudyPopulationArgs = CohortMethod::createCreateStudyPopulationArgs(
        removeSubjectsWithPriorOutcome = isChronic,
        minDaysAtRisk   = settings$minDaysAtRisk,
        riskWindowStart = settings$riskWindowStart,
        startAnchor     = "cohort start",
        riskWindowEnd   = settings$riskWindowEnd,
        endAnchor       = "cohort start"
      )
    )

    # Adjust (match or weight)
    adjPop <- tryCatch(
      if (psMethod == "matching") {
        CohortMethod::matchOnPs(
          population    = studyPop,
          matchOnPsArgs = CohortMethod::createMatchOnPsArgs(
            caliper      = settings$caliper,
            caliperScale = settings$caliperScale,
            maxRatio     = settings$maxRatio
          )
        )
      } else {
        studyPop  # IPTW uses the PS directly in fitOutcomeModel
      },
      error = function(e) {
        ParallelLogger::logWarn("    Adjustment failed: ", conditionMessage(e))
        NULL
      }
    )
    if (is.null(adjPop) || nrow(adjPop) == 0) next

    # Event counts (per arm) and small-cell suppression
    nEventsTarget     <- sum(adjPop$outcomeCount > 0 & adjPop$treatment == 1)
    nEventsComparator <- sum(adjPop$outcomeCount > 0 & adjPop$treatment == 0)
    if (nEventsTarget < settings$minOutcomeEvents || nEventsComparator < settings$minOutcomeEvents) {
      ParallelLogger::logWarn(
        "    Too few events (target = ", nEventsTarget, ", comparator = ",
        nEventsComparator, "; minimum = ", settings$minOutcomeEvents, "). Outcome skipped."
      )
      next
    }

    # Covariate balance (before/after adjustment)
    balance <- tryCatch(
      CohortMethod::computeCovariateBalance(population = adjPop, cohortMethodData = cohortMethodData),
      error = function(e) {
        ParallelLogger::logWarn("    computeCovariateBalance failed: ", conditionMessage(e))
        NULL
      }
    )
    if (!is.null(balance)) {
      tryCatch(
        CohortMethod::plotCovariateBalanceScatterPlot(
          balance  = balance,
          fileName = file.path(cmFolder, sprintf("covariateBalance_%s.png", outcomeId))
        ),
        error = function(e) ParallelLogger::logWarn("    balance plot failed: ", conditionMessage(e))
      )
      afterCol <- balance$afterMatchingStdDiff
      maxSdmAfter <- if (is.null(afterCol) || all(is.na(afterCol))) {
        NA_real_
      } else {
        max(abs(afterCol), na.rm = TRUE)
      }
      balance$outcomeId  <- outcomeId
      balance$databaseId <- config$databaseId
      balanceList[[length(balanceList) + 1L]] <- balance
    } else {
      maxSdmAfter <- NA_real_
    }

    # Cox proportional-hazards outcome model
    om <- tryCatch(
      CohortMethod::fitOutcomeModel(
        population       = adjPop,
        cohortMethodData = cohortMethodData,
        fitOutcomeModelArgs = CohortMethod::createFitOutcomeModelArgs(
          modelType          = "cox",
          stratified         = (psMethod == "matching"),
          inversePtWeighting = (psMethod == "weighting")
        )
      ),
      error = function(e) {
        ParallelLogger::logWarn("    fitOutcomeModel failed: ", conditionMessage(e))
        NULL
      }
    )
    if (is.null(om)) next

    est <- om$outcomeModelTreatmentEstimate
    if (is.null(est) || is.null(est$logRr) || !is.numeric(est$logRr) || is.na(est$logRr)) {
      ParallelLogger::logWarn("    outcome model produced no treatment estimate for outcome ",
                             outcomeId, " (empty arm or zero events?) - skipping")
      next
    }
    resultList[[length(resultList) + 1L]] <- data.frame(
      databaseId        = config$databaseId,
      targetId          = targetId,
      comparatorId      = comparatorId,
      outcomeId         = outcomeId,
      outcomeName       = outcomeName,
      psMethod          = psMethod,
      nTarget           = sum(adjPop$treatment == 1),
      nComparator       = sum(adjPop$treatment == 0),
      eventsTarget      = nEventsTarget,
      eventsComparator  = nEventsComparator,
      hazardRatio       = round(exp(est$logRr), 3),
      ci95Lb            = round(exp(est$logLb95), 3),
      ci95Ub            = round(exp(est$logUb95), 3),
      logRr             = est$logRr,
      seLogRr           = est$seLogRr,
      maxAbsStdDiffAfter = round(maxSdmAfter, 3),
      stringsAsFactors  = FALSE
    )
  }

  # --------------------------------------------------------------------------
  # 7. Export aggregated results (small event cells suppressed)
  # --------------------------------------------------------------------------
  if (length(resultList) > 0) {
    results <- suppressSmallCells(
      do.call(rbind, resultList),
      countColumns = c("eventsTarget", "eventsComparator"),
      minCellCount = config$minCellCount
    )
    readr::write_excel_csv(results, file.path(cmFolder, "outcomeModelResults.csv"), na = "")
    ParallelLogger::logInfo("Outcome model results written to outcomeModelResults.csv")
  } else {
    ParallelLogger::logWarn("No outcome models produced (see log for reasons).")
  }
  if (length(balanceList) > 0) {
    balances <- do.call(rbind, balanceList)
    readr::write_excel_csv(balances, file.path(cmFolder, "covariateBalance.csv"), na = "")
  }

  ParallelLogger::logInfo("Comparative effectiveness analysis complete. Results in ", cmFolder)
  invisible(NULL)
}
