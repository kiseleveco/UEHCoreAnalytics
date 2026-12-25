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
# Derived cohorts declared in the study package's inst/settings/DerivedCohorts.csv
#
# CSV columns: cohortId, cohortName, anchorCohortId, start, end, where
# Grammar (separators: ';' inside id lists, ',' only inside window pairs,
# ' & ' between where conditions, '!' negation):
#   start: START(<id>[,lo,hi]) | START(FIRST OF <id1>;<id2>;...[,lo,hi])
#   end:   anchor | observationEnd
#   where: IN(<ids>[,lo,hi]) & OUT(<ids>[,lo,hi]) & FIRST(<id> OF <ids>)
#          & YEAR(<lo,hi>) & AGE(<lo,hi>)
# Omitted lo,hi default to defaultWindowDays. FIRST list order = tie priority.
# YEAR = calendar year of the anchor start; AGE = age in years at the anchor
# start (pulls person.year_of_birth into the staging table as birth_year).
# Row order = build order; anchorCohortId may reference an earlier derived row.
#
# Compiled expressions reference the staging alias "s" (see derivedInsert.sql)
# and bake in schema/table names and the dialect-specific date-add function,
# because SqlRender does not re-render or re-translate parameter values.
# ==============================================================================

# ------------------------------------------------------------------------------
# Small parsing helpers (pure)
# ------------------------------------------------------------------------------

# "1770;1771" -> c(1770L, 1771L); validates integers.
.parseIdList <- function(x) {
  x <- trimws(x)
  if (!nzchar(x)) stop("Empty cohort id list.")
  parts <- trimws(strsplit(x, ";", fixed = TRUE)[[1]])
  if (!all(grepl("^-?\\d+$", parts))) {
    stop("Invalid cohort id list '", x, "': ids must be integers separated by ';'.")
  }
  as.integer(parts)
}

# Window parts c("-30","180") or default -> c(lo, hi) numeric; validates lo <= hi.
.parseWindowParts <- function(parts, defaultWindowDays) {
  if (length(parts) == 0) {
    win <- defaultWindowDays
  } else if (length(parts) == 2 && all(grepl("^-?\\d+$", parts))) {
    win <- as.numeric(parts)
  } else {
    stop("Invalid window '", paste(parts, collapse = ","),
         "': expected two integers 'lo,hi'.")
  }
  if (win[1] > win[2]) stop("Invalid window: lo (", win[1], ") > hi (", win[2], ").")
  win
}

# Staging column reference, qualified with the staging alias "s".
.stagingCol <- function(id, what = "start") paste0("s.c", id, "_", what)

# CASE expression: earliest of the given staging start COLUMNS (already
# s.-qualified), ties broken by list order (earlier column wins).
.firstOfCaseExpr <- function(cols) {
  n <- length(cols)
  whens <- character(0)
  for (k in seq_len(n)) {
    ands <- paste0("(", cols[k], " IS NOT NULL)")
    for (j in seq_len(n)) {
      if (j == k) next
      op <- if (j < k) "<" else "<="  # j < k: j wins ties -> k must be strictly smaller
      ands <- c(ands, paste0("(", cols[j], " IS NULL OR ", cols[k], " ", op, " ", cols[j], ")"))
    }
    whens <- c(whens, paste0("WHEN ", paste(ands, collapse = " AND "), " THEN ", cols[k]))
  }
  paste0("CASE ", paste(whens, collapse = " "), " ELSE NULL END")
}

# ------------------------------------------------------------------------------
# Windowed staging columns (Redshift-safe replacement for correlated
# subqueries). Every windowed check - "any entry among `ids` within
# [anchor_start + lo, anchor_start + hi]" - becomes ONE aggregate column in
# the staging table (#derived_stage), computed in derivedStage.sql where p is
# the per-subject pivot alias and r the raw per-entry alias:
#   MIN(CASE WHEN r.cohort_definition_id IN (<ids>)
#            AND r.cohort_start_date >= <anchor+lo> AND r.cohort_start_date <= <anchor+hi>
#            THEN r.cohort_start_date END) AS w<k>
# The compiled INSERT then references only s.w<k> / s.c<id>_* columns, so no
# correlated EXISTS / scalar subquery ever reaches the database (Redshift
# rejects those patterns).
# `st` is a per-row state environment: st$winCols maps a dedup key -> column
# name, st$winDefs maps column name -> full "MIN(CASE ...) AS w<k>" definition.
# ------------------------------------------------------------------------------
.winCol <- function(st, ids, win, anchorId, ctx) {
  key <- paste(paste(sort(ids), collapse = ";"), win[1], win[2], sep = "|")
  if (!is.null(st$winCols[[key]])) {
    return(st$winCols[[key]])
  }
  name <- paste0("w", length(st$winCols) + 1L)
  anchorStart <- paste0("p.c", anchorId, "_start")
  idList <- paste(ids, collapse = ",")
  st$winCols[[key]] <- name
  st$winDefs[[name]] <- paste0(
    "MIN(CASE WHEN r.cohort_definition_id IN (", idList, ") ",
    "AND r.cohort_start_date >= ", ctx$dateAddDay(win[1], anchorStart), " ",
    "AND r.cohort_start_date <= ", ctx$dateAddDay(win[2], anchorStart), " ",
    "THEN r.cohort_start_date END) AS ", name
  )
  name
}

# Fresh per-row compiler state.
.newCompileState <- function() {
  st <- new.env(parent = emptyenv())
  st$winCols <- list()
  st$winDefs <- list()
  st$needsObsEnd <- FALSE
  st$needsBirth <- FALSE
  st
}

# ------------------------------------------------------------------------------
# start / end / where compilers
# ------------------------------------------------------------------------------

# Compile the start column into a scalar expression over staging columns only
# (no subqueries). Returns list(expr, where, refIds); windowed rules register
# window columns in `st`.
.compileStart <- function(startStr, anchorId, validIds, defaultWindowDays, rowN, ctx, st) {
  m <- regmatches(startStr, regexec("^START\\((.*)\\)$", trimws(startStr), ignore.case = TRUE))[[1]]
  if (length(m) == 0) {
    stop("Row ", rowN, ": invalid start rule '", startStr,
         "'. Expected START(<id>[,lo,hi]) or START(FIRST OF <ids>[,lo,hi]).")
  }
  inner <- m[2]
  isFirstOf <- grepl("^FIRST OF ", inner, ignore.case = TRUE)
  body <- if (isFirstOf) sub("^FIRST OF ", "", inner, ignore.case = TRUE) else inner

  args <- trimws(strsplit(body, ",", fixed = TRUE)[[1]])
  ids <- .parseIdList(args[1])
  win <- if (length(args) > 1) .parseWindowParts(args[-1], defaultWindowDays) else NULL

  unknown <- setdiff(ids, validIds)
  if (length(unknown) > 0) {
    stop("Row ", rowN, ": start rule references unknown cohort id(s): ",
         paste(unknown, collapse = ", "),
         " (must be a base cohort id from CohortsToCreate.csv or an earlier derived cohortId).")
  }

  if (isFirstOf) {
    ids <- ids[!duplicated(ids)]  # "FIRST OF 1769;1769" == "FIRST OF 1769"
    if (length(ids) == 1) isFirstOf <- FALSE
  }
  if (!isFirstOf && length(ids) != 1) {
    stop("Row ", rowN, ": START(<id>...) takes exactly one cohort id.")
  }

  if (isFirstOf) {
    if (!is.null(win)) {
      # windowed per-id earliest start, then earliest among them
      cols <- paste0("s.", vapply(ids, function(id) .winCol(st, id, win, anchorId, ctx), character(1)))
    } else {
      cols <- .stagingCol(ids, "start")
    }
    expr <- .firstOfCaseExpr(cols)
    where <- if (!is.null(win)) paste0("(", expr, ") IS NOT NULL") else character(0)
  } else {
    if (is.null(win)) {
      expr <- .stagingCol(ids, "start")
      where <- character(0)
    } else {
      nm <- .winCol(st, ids, win, anchorId, ctx)
      expr <- paste0("s.", nm)
      where <- paste0("s.", nm, " IS NOT NULL")
    }
  }
  list(expr = expr, where = where, refIds = ids)
}

# Compile the end column: "anchor" -> anchor cohort end (staging column);
# "observationEnd" -> the s.obs_end staging column (registered in `st`; joined
# to observation_period in derivedStage.sql, again without a subquery).
.compileEnd <- function(endStr, anchorId, rowN, st) {
  endStr <- trimws(endStr)
  if (identical(tolower(endStr), "anchor")) {
    return(.stagingCol(anchorId, "end"))
  }
  if (identical(tolower(endStr), "observationend")) {
    st$needsObsEnd <- TRUE
    return("s.obs_end")
  }
  stop("Row ", rowN, ": invalid end rule '", endStr, "'. Expected 'anchor' or 'observationEnd'.")
}

# Compile the where column into SQL predicates over staging columns only
# (without the anchor condition, which the caller prepends).
.compileWhere <- function(whereStr, anchorId, validIds, defaultWindowDays, rowN, ctx, st) {
  if (is.na(whereStr) || !nzchar(trimws(whereStr))) {
    return(list(parts = character(0), refIds = integer(0)))
  }
  tokens <- trimws(strsplit(whereStr, "&", fixed = TRUE)[[1]])
  parts <- character(0)
  refIds <- integer(0)
  for (tok in tokens) {
    neg <- grepl("^!", tok)
    if (neg) tok <- trimws(sub("^!", "", tok))
    m <- regmatches(tok, regexec("^(IN|OUT|FIRST|YEAR|AGE)\\((.*)\\)$", tok, ignore.case = TRUE))[[1]]
    if (length(m) == 0) {
      stop("Row ", rowN, ": invalid where token '", tok,
           "'. Expected IN(<ids>[,lo,hi]), OUT(<ids>[,lo,hi]), FIRST(<id> OF <ids>), ",
           "YEAR(<lo,hi>) or AGE(<lo,hi>).")
    }
    fn <- toupper(m[2])
    inner <- m[3]
    if (fn == "OUT") neg <- !neg

    if (fn %in% c("YEAR", "AGE")) {
      # YEAR(lo,hi): calendar year of the anchor start in [lo,hi].
      # AGE(lo,hi): age in years at the anchor start in [lo,hi] (needs the
      # person year_of_birth in the staging table -> s.birth_year).
      args <- trimws(strsplit(inner, ",", fixed = TRUE)[[1]])
      if (length(args) != 2 || !all(grepl("^-?\\d+$", args))) {
        stop("Row ", rowN, ": invalid ", fn, " token '", tok,
             "': expected ", fn, "(<lo,hi>) with two integer bounds.")
      }
      bounds <- as.numeric(args)
      if (bounds[1] > bounds[2]) {
        stop("Row ", rowN, ": invalid ", fn, " window: lo (", bounds[1], ") > hi (", bounds[2], ").")
      }
      anchorStart <- .stagingCol(anchorId, "start")
      expr <- if (fn == "YEAR") {
        ctx$dateYear(anchorStart)
      } else {
        st$needsBirth <- TRUE
        ctx$ageYears("s.birth_year", anchorStart)  # age = YEAR(index) - year_of_birth
      }
      pred <- paste0("(", expr, ") >= ", bounds[1], " AND (", expr, ") <= ", bounds[2])
      parts <- c(parts, if (neg) paste0("NOT (", pred, ")") else pred)
      next
    }

    if (fn %in% c("IN", "OUT")) {
      args <- trimws(strsplit(inner, ",", fixed = TRUE)[[1]])
      ids <- .parseIdList(args[1])
      win <- if (length(args) > 1) .parseWindowParts(args[-1], defaultWindowDays) else defaultWindowDays
      unknown <- setdiff(ids, validIds)
      if (length(unknown) > 0) {
        stop("Row ", rowN, ": where token '", tok, "' references unknown cohort id(s): ",
             paste(unknown, collapse = ", "))
      }
      nm <- .winCol(st, ids, win, anchorId, ctx)
      parts <- c(parts, paste0("s.", nm, if (neg) " IS NULL" else " IS NOT NULL"))
      refIds <- c(refIds, ids)
    } else { # FIRST
      mm <- regmatches(inner, regexec("^(.*) OF (.*)$", inner, ignore.case = TRUE))[[1]]
      if (length(mm) == 0) {
        stop("Row ", rowN, ": invalid FIRST token '", tok, "'. Expected FIRST(<id> OF <id1>;<id2>;...).")
      }
      targetIds <- .parseIdList(mm[2])
      ids <- .parseIdList(mm[3])
      if (length(targetIds) != 1) stop("Row ", rowN, ": FIRST takes exactly one target id.")
      if (length(ids) < 2) stop("Row ", rowN, ": FIRST OF needs at least two cohort ids.")
      unknown <- setdiff(c(targetIds, ids), validIds)
      if (length(unknown) > 0) {
        stop("Row ", rowN, ": FIRST token references unknown cohort id(s): ",
             paste(unknown, collapse = ", "))
      }
      caseExpr <- .firstOfCaseExpr(.stagingCol(ids, "start"))
      pred <- paste0("(", caseExpr, ") IS NOT NULL AND (", caseExpr, ") = ",
                     .stagingCol(targetIds, "start"))
      parts <- c(parts, if (neg) paste0("NOT (", pred, ")") else pred)
      refIds <- c(refIds, targetIds, ids)
    }
  }
  list(parts = parts, refIds = unique(refIds))
}

# ------------------------------------------------------------------------------
# Exported compiler
# ------------------------------------------------------------------------------

#' Compile a derived-cohort specification into SQL expressions
#'
#' Pure function (no database access): parses the study's
#' \code{DerivedCohorts.csv} grammar and compiles each row into SQL fragments
#' used by \code{\link{createDerivedCohorts}}. Exported so the compilation can
#' be unit-tested and inspected without a database.
#'
#' @param spec              Data frame with columns \code{cohortId},
#'   \code{cohortName}, \code{anchorCohortId}, \code{start}, \code{end},
#'   \code{where} (see \code{createDerivedCohorts} for the grammar). Rows are
#'   processed in order; an anchor may reference an earlier derived row.
#' @param baseCohortIds     Integer vector of base cohort ids (from the study's
#'   \code{CohortsToCreate.csv}).
#' @param defaultWindowDays Default \code{c(lo, hi)} window (days, relative to
#'   the anchor cohort start) applied when a rule omits the window. Default
#'   \code{c(-30, 180)}.
#' @param cdmDatabaseSchema CDM schema baked into the \code{observationEnd}
#'   expression.
#' @param cohortDatabaseSchema,cohortTable,derivedCohortTable Names baked into
#'   the compiled expressions (SqlRender does not re-render parameter values).
#' @param dateAddDay        Function \code{(n, x)} producing "x + n days" in the
#'   target dialect. Default is SQL Server \code{DATEADD}; the caller passes a
#'   dialect-specific one.
#' @param dateYear          Function \code{(x)} producing the calendar year of a
#'   date as an integer (default SQL Server \code{YEAR}). Used by
#'   \code{YEAR(lo,hi)} where tokens.
#' @param ageYears          Function \code{(birthYear, x)} producing age in years
#'   as \code{YEAR(x) - birthYear} (default SQL Server
#'   \code{YEAR(x) - birthYear}; identical to \code{DATEDIFF(year, birth, x)}
#'   but robust to CDMs where \code{person.birth_datetime} is NULL - the stage
#'   carries \code{person.year_of_birth} as \code{s.birth_year}). Used by
#'   \code{AGE(lo,hi)} where tokens.
#'
#' @return A data frame with one row per derived cohort and columns
#'   \code{cohortId}, \code{cohortName}, \code{anchorCohortId},
#'   \code{startExpr}, \code{endExpr}, \code{whereExpr},
#'   \code{needsObsEnd} (logical), \code{refIds} (list column of all cohort
#'   ids referenced by the row), \code{winCols} (list column of windowed
#'   staging-column definitions, see below). All expressions reference only
#'   staging columns of \code{#derived_stage} (\code{s.c<id>_start},
#'   \code{s.c<id>_end}, \code{s.w<k>}, \code{s.obs_end}), so the generated SQL
#'   contains NO correlated subqueries (Redshift-safe).
#' @export
compileDerivedCohortSpec <- function(spec,
                                     baseCohortIds,
                                     defaultWindowDays = c(-30, 180),
                                     cdmDatabaseSchema = "@cdm_database_schema",
                                     cohortDatabaseSchema = "sch",
                                     cohortTable = "cohort",
                                     derivedCohortTable = "cohort_derived",
                                     dateAddDay = function(n, x) sprintf("DATEADD(day, %d, %s)", n, x),
                                     dateYear  = function(x) sprintf("YEAR(%s)", x),
                                     ageYears  = function(birthYear, x) sprintf("(YEAR(%s) - %s)", x, birthYear)) {
  checkmate::assertDataFrame(spec)
  required <- c("cohortId", "cohortName", "anchorCohortId", "start", "end", "where")
  checkmate::assertNames(names(spec), must.include = required)
  checkmate::assertIntegerish(spec$cohortId, unique = TRUE)
  checkmate::assertIntegerish(spec$anchorCohortId)
  checkmate::assertIntegerish(baseCohortIds)
  checkmate::assertNumeric(defaultWindowDays, len = 2)
  checkmate::assertFunction(dateAddDay, args = c("n", "x"))
  checkmate::assertFunction(dateYear, args = "x")
  checkmate::assertFunction(ageYears, args = c("birthYear", "x"))
  if (defaultWindowDays[1] > defaultWindowDays[2]) {
    stop("defaultWindowDays: lo (", defaultWindowDays[1], ") > hi (", defaultWindowDays[2], ").")
  }

  ctx <- list(cohortDatabaseSchema = cohortDatabaseSchema,
              cohortTable = cohortTable,
              derivedCohortTable = derivedCohortTable,
              dateAddDay = dateAddDay,
              dateYear = dateYear,
              ageYears = ageYears)

  baseIds <- as.integer(baseCohortIds)
  derivedSeen <- integer(0)
  rows <- vector("list", nrow(spec))

  for (i in seq_len(nrow(spec))) {
    cid    <- as.integer(spec$cohortId[i])
    anchor <- as.integer(spec$anchorCohortId[i])
    validIds <- c(baseIds, derivedSeen)

    if (!(anchor %in% validIds)) {
      stop("Row ", i, " (cohortId ", cid, "): anchorCohortId ", anchor,
           " is neither a base cohort id nor an earlier derived cohortId.")
    }

    st <- .newCompileState()
    start <- .compileStart(spec$start[i], anchor, validIds, defaultWindowDays, i, ctx, st)
    endExpr <- .compileEnd(spec$end[i], anchor, i, st)
    where <- .compileWhere(spec$where[i], anchor, validIds, defaultWindowDays, i, ctx, st)

    whereExpr <- paste(
      unique(c(paste0(.stagingCol(anchor, "start"), " IS NOT NULL"), start$where, where$parts)),
      collapse = " AND "
    )

    rows[[i]] <- data.frame(
      cohortId       = cid,
      cohortName     = as.character(spec$cohortName[i]),
      anchorCohortId = anchor,
      startExpr      = start$expr,
      endExpr        = endExpr,
      whereExpr      = whereExpr,
      needsObsEnd    = st$needsObsEnd,
      needsBirth     = st$needsBirth,
      stringsAsFactors = FALSE
    )
    rows[[i]]$refIds  <- list(unique(c(anchor, start$refIds, where$refIds)))
    rows[[i]]$winCols <- list(unlist(st$winDefs, use.names = FALSE))
    derivedSeen <- c(derivedSeen, cid)
  }

  do.call(rbind, rows)
}

# Dialect-specific date helpers for createDerivedCohorts. Pure (unit-testable).
# ageYears uses year_of_birth (YEAR(index) - year_of_birth), robust to CDMs with
# NULL person.birth_datetime; identical to DATEDIFF(year, birth, index).
.dateHelpers <- function(dbms) {
  if (identical(dbms, "sqlite")) {
    list(
      dateAddDay = function(n, x) sprintf("(%s + %s)", x, format(as.numeric(n) * 86400, scientific = FALSE, trim = TRUE)),
      dateYear   = function(x) sprintf("CAST(strftime('%%Y', %s, 'unixepoch') AS INTEGER)", x),
      ageYears   = function(birthYear, x) paste0(
        "CAST(strftime('%Y', ", x, ", 'unixepoch') AS INTEGER) - ", birthYear
      )
    )
  } else {
    list(
      dateAddDay = function(n, x) sprintf("DATEADD(day, %d, %s)", as.integer(n), x),
      dateYear   = function(x) sprintf("YEAR(%s)", x),
      ageYears   = function(birthYear, x) sprintf("(YEAR(%s) - %s)", x, birthYear)
    )
  }
}

# ------------------------------------------------------------------------------
# Main function
# ------------------------------------------------------------------------------

#' Create derived cohorts declared in the study package's settings CSV
#'
#' Builds derived cohorts on the OMOP CDM without any study-side SQL: the
#' study declares each derived cohort in
#' \code{inst/settings/DerivedCohorts.csv} (columns \code{cohortId},
#' \code{cohortName}, \code{anchorCohortId}, \code{start}, \code{end},
#' \code{where}); this function compiles the spec with
#' \code{\link{compileDerivedCohortSpec}} and executes the core SQL templates
#' (\code{derivedStage.sql}, \code{derivedInsert.sql}) to fill
#' \code{derivedCohortTable}.
#'
#' Grammar (separators: \code{;} inside id lists, \code{,} only inside window
#' pairs, \code{ & } between where conditions, \code{!} negation; quote CSV
#' fields that contain commas):
#' \itemize{
#'   \item \code{start}: \code{START(<id>[,lo,hi])} (index = first entry of that
#'     cohort within the window of the anchor start) or
#'     \code{START(FIRST OF <id1>;<id2>;...[,lo,hi])} (earliest start wins;
#'     ties broken by list order).
#'   \item \code{end}: \code{anchor} or \code{observationEnd}.
#'   \item \code{where}: \code{IN(<ids>[,lo,hi])} (any entry among ids within
#'     the window of the anchor start), \code{OUT(...)} (none), \code{FIRST(<id>
#'     OF <ids>)} (first exposure among ids is id), \code{YEAR(<lo,hi>)}
#'     (calendar year of the anchor start within [lo, hi]), \code{AGE(<lo,hi>)}
#'     (age in years at the anchor start within [lo, hi]; uses
#'     \code{person.year_of_birth} via YEAR(anchor start) - year_of_birth), combined with \code{ & }.
#' }
#' Omitted \code{lo,hi} default to \code{defaultWindowDays}. Row order is the
#' build order; \code{anchorCohortId} may reference an earlier derived row.
#'
#' @param config              A config object created by \code{\link{createCoreConfig}}.
#' @param studyPackage        Name of the study package holding
#'   \code{inst/settings/} CSVs and \code{inst/} cohort resources.
#' @param derivedCohortTable  Name of the derived cohort table to create/fill.
#' @param derivedCohortsFile  Name of the derived-cohort CSV inside
#'   \code{inst/settings/} of the study package. Default
#'   \code{"DerivedCohorts.csv"}.
#' @param cohortsToCreateFile Name of the base-cohort CSV in the study package.
#'   Default \code{"CohortsToCreate.csv"}.
#' @param defaultWindowDays   Default \code{c(lo, hi)} window (days, relative to
#'   the anchor cohort start) for rules that omit the window. Default
#'   \code{c(-30, 180)}.
#' @param appendToBase        Logical. If \code{TRUE}, append the derived cohorts
#'   into \code{config$cohortTable} afterwards (core template
#'   \code{appendDerivedToCohortTable.sql}, idempotent), so a single
#'   \code{executeDiagnostics()} / IR-TTE call can use base + derived cohorts.
#' @param deleteExisting      Logical. If \code{TRUE} (default), delete existing
#'   rows for the spec's cohort ids from \code{derivedCohortTable} first
#'   (idempotent re-runs).
#'
#' @return Invisibly, the cohort counts of \code{derivedCohortTable}.
#' @export
createDerivedCohorts <- function(config,
                                 studyPackage,
                                 derivedCohortTable,
                                 derivedCohortsFile  = "DerivedCohorts.csv",
                                 cohortsToCreateFile = "CohortsToCreate.csv",
                                 defaultWindowDays   = c(-30, 180),
                                 appendToBase        = FALSE,
                                 deleteExisting      = TRUE) {

  validateCoreConfig(config)
  checkmate::assertString(studyPackage, min.chars = 1)
  checkmate::assertString(derivedCohortTable, min.chars = 1)
  checkmate::assertLogical(appendToBase, len = 1)
  checkmate::assertLogical(deleteExisting, len = 1)

  # --------------------------------------------------------------------------
  # 1. Read + compile the spec from the study package
  # --------------------------------------------------------------------------
  specPath <- system.file("settings", derivedCohortsFile, package = studyPackage)
  if (!nzchar(specPath)) {
    stop("Derived cohorts file not found in study package '", studyPackage,
         "': inst/settings/", derivedCohortsFile)
  }
  spec <- readr::read_csv(specPath, show_col_types = FALSE)
  ctc <- .readCohortsToCreate(studyPackage, cohortsToCreateFile)

  connection <- DatabaseConnector::connect(config$connectionDetails)
  on.exit(DatabaseConnector::disconnect(connection))
  dbms <- attr(connection, "dbms")

  # dialect-specific date helpers (baked into compiled expressions; sqlite dates
  # are epoch seconds in the test CDM, so plain arithmetic/strftime avoids any
  # function name being rewritten by SqlRender translation)
  helpers <- .dateHelpers(dbms)
  dateAddDay <- helpers$dateAddDay
  dateYear   <- helpers$dateYear
  ageYears   <- helpers$ageYears

  compiled <- compileDerivedCohortSpec(
    spec                 = spec,
    baseCohortIds        = ctc$cohortId,
    defaultWindowDays    = defaultWindowDays,
    cdmDatabaseSchema    = config$cdmDatabaseSchema,
    cohortDatabaseSchema = config$cohortDatabaseSchema,
    cohortTable          = config$cohortTable,
    derivedCohortTable   = derivedCohortTable,
    dateAddDay           = dateAddDay,
    dateYear             = dateYear,
    ageYears             = ageYears
  )
  ParallelLogger::logInfo(
    "Compiled ", nrow(compiled), " derived cohort(s) from ", studyPackage, "/",
    derivedCohortsFile
  )

  # --------------------------------------------------------------------------
  # 2. Derived table
  # --------------------------------------------------------------------------
  cohortTableNames <- CohortGenerator::getCohortTableNames(cohortTable = derivedCohortTable)
  CohortGenerator::createCohortTables(
    connectionDetails    = config$connectionDetails,
    cohortTableNames     = cohortTableNames,
    cohortDatabaseSchema = config$cohortDatabaseSchema,
    incremental          = TRUE
  )

  if (deleteExisting) {
    sql <- SqlRender::loadRenderTranslateSql(
      sqlFilename            = "deleteDerivedRows.sql",
      packageName            = "UEHCoreAnalytics",
      dbms                   = dbms,
      cohort_database_schema = config$cohortDatabaseSchema,
      derived_cohort_table   = derivedCohortTable,
      cohort_ids             = paste(compiled$cohortId, collapse = ",")
    )
    DatabaseConnector::executeSql(connection, sql)
  }

  # --------------------------------------------------------------------------
  # 3. Build each derived cohort, in spec row order. The staging pivot is
  #    rebuilt before each INSERT with all base ids referenced anywhere plus
  #    the derived ids built so far (anchors may chain onto earlier rows).
  # --------------------------------------------------------------------------
  allRefIds <- unique(unlist(compiled$refIds))
  baseRefIds <- intersect(allRefIds, ctc$cohortId)
  if (length(baseRefIds) == 0) {
    stop("No base cohort ids referenced by the spec; check anchorCohortId/start/where in ",
         derivedCohortsFile)
  }

  derivedIdsSoFar <- integer(0)
  for (i in seq_len(nrow(compiled))) {
    stageIds <- c(baseRefIds, derivedIdsSoFar)
    anchorId <- compiled$anchorCohortId[i]

    # Pivot columns (inner level, raw alias r0) and their outer/group-by
    # references (pivot alias p).
    pivotCols <- as.vector(rbind(
      paste0("c", stageIds, "_start"), paste0("c", stageIds, "_end")
    ))
    pivotList <- paste0(
      ",\n    ",
      paste(vapply(stageIds, function(id) paste0(
        "MIN(CASE WHEN r0.cohort_definition_id = ", id,
        " THEN r0.cohort_start_date END) AS c", id, "_start, ",
        "MAX(CASE WHEN r0.cohort_definition_id = ", id,
        " THEN r0.cohort_end_date END) AS c", id, "_end"
      ), FUN.VALUE = character(1)), collapse = ",\n    ")
    )
    selectList <- paste0(",\n  ", paste(paste0("p.", pivotCols), collapse = ",\n  "))
    groupList  <- paste(c("p.subject_id", paste0("p.", pivotCols)), collapse = ", ")

    # Windowed aggregate columns for this row (empty when no windowed rule).
    winCols <- compiled$winCols[[i]]
    windowList <- if (length(winCols) > 0) {
      paste0(",\n  ", paste(winCols, collapse = ",\n  "))
    } else ""

    # observation_period join for end = "observationEnd" (schema baked in R:
    # SqlRender does not re-render parameter values).
    needsObsEnd <- isTRUE(compiled$needsObsEnd[i])
    obsJoin <- if (needsObsEnd) {
      paste0(
        "\nLEFT JOIN ", config$cdmDatabaseSchema, ".observation_period op ",
        "ON op.person_id = p.subject_id ",
        "AND op.observation_period_start_date <= p.c", anchorId, "_start ",
        "AND op.observation_period_end_date >= p.c", anchorId, "_start"
      )
    } else ""
    obsEndCol <- if (needsObsEnd) ",\n  MAX(op.observation_period_end_date) AS obs_end" else ""

    # person birth date for AGE(...) tokens (schema baked in R: SqlRender does
    # not re-render parameter values)
    needsBirth <- isTRUE(compiled$needsBirth[i])
    birthJoin <- if (needsBirth) {
      paste0("\nLEFT JOIN ", config$cdmDatabaseSchema, ".person per ON per.person_id = p.subject_id")
    } else ""
    birthCol <- if (needsBirth) ",\n  MIN(per.year_of_birth) AS birth_year" else ""

    stageSql <- SqlRender::loadRenderTranslateSql(
      sqlFilename            = "derivedStage.sql",
      packageName            = "UEHCoreAnalytics",
      dbms                   = dbms,
      cohort_database_schema = config$cohortDatabaseSchema,
      cohort_table           = config$cohortTable,
      derived_cohort_table   = derivedCohortTable,
      stage_ids              = paste(stageIds, collapse = ","),
      pivot_list             = pivotList,
      select_list            = selectList,
      window_list            = windowList,
      obs_join               = obsJoin,
      obs_end_col            = obsEndCol,
      birth_join             = birthJoin,
      birth_col              = birthCol,
      group_list             = groupList
    )
    DatabaseConnector::executeSql(connection, stageSql)

    insertSql <- SqlRender::loadRenderTranslateSql(
      sqlFilename            = "derivedInsert.sql",
      packageName            = "UEHCoreAnalytics",
      dbms                   = dbms,
      cohort_database_schema = config$cohortDatabaseSchema,
      cdm_database_schema    = config$cdmDatabaseSchema,
      derived_cohort_table   = derivedCohortTable,
      cohort_id              = compiled$cohortId[i],
      start_expr             = compiled$startExpr[i],
      end_expr               = compiled$endExpr[i],
      where_expr             = compiled$whereExpr[i]
    )
    tryCatch(
      DatabaseConnector::executeSql(connection, insertSql),
      error = function(e) stop("Failed to build derived cohort ", compiled$cohortId[i],
                               " (", compiled$cohortName[i], "): ", conditionMessage(e))
    )
    ParallelLogger::logInfo(
      "Built derived cohort ", compiled$cohortId[i], " (", compiled$cohortName[i], ")"
    )
    derivedIdsSoFar <- c(derivedIdsSoFar, compiled$cohortId[i])
  }

  # --------------------------------------------------------------------------
  # 4. Optionally append into the base cohort table (single-table analyses)
  # --------------------------------------------------------------------------
  if (appendToBase) {
    .appendDerivedCohortsToBase(config, derivedCohortTable)
  }

  counts <- CohortGenerator::getCohortCounts(
    connectionDetails    = config$connectionDetails,
    cohortDatabaseSchema = config$cohortDatabaseSchema,
    cohortTable          = cohortTableNames$cohortTable
  )
  invisible(counts)
}
