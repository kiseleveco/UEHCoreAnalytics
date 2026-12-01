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

#' Suppress small cell counts in a result table (OHDSI convention)
#'
#' Part of the shared result model: non-zero counts below
#' \code{minCellCount} are replaced by \code{-minCellCount} so that small
#' cells cannot be back-calculated but remain distinguishable from true zeros.
#'
#' @param data         A data frame of aggregated results.
#' @param countColumns Character vector of count column names to censor.
#' @param minCellCount Minimum cell count. Counts \code{> 0} and
#'   \code{< minCellCount} become \code{-minCellCount}. Default 5.
#'
#' @return The data frame with censored count columns.
#' @export
suppressSmallCells <- function(data, countColumns, minCellCount = 5) {
  checkmate::assertDataFrame(data)
  checkmate::assertCharacter(countColumns)
  checkmate::assertInt(minCellCount, lower = 1L)
  if (nrow(data) == 0 || minCellCount <= 1) {
    return(data)
  }
  for (column in countColumns) {
    checkmate::assertNames(names(data), must.include = column)
    small <- !is.na(data[[column]]) & data[[column]] > 0 & data[[column]] < minCellCount
    data[[column]][small] <- -minCellCount
  }
  data
}
