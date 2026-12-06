# Module: Profiling Engine
# Data profiling functions for table stats, column stats, distributions, and concept analysis.

.dsomopToolsEnabled <- function() {
  value <- getOption("dsomop.tools.enabled",
                     getOption("default.dsomop.tools.enabled", TRUE))
  .dsomopParsePseudonymBoolean(value, "dsomop.tools.enabled")
}

.dsomopRequireCommunityTool <- function() {
  if (!.dsomopToolsEnabled()) {
    stop("The OHDSI community tools (Achilles, OHDSI results, the analysis ",
         "catalog and the query library) are disabled on this server. The ",
         "data custodian can enable them again with the dsomop.tools.enabled ",
         "option.", call. = FALSE)
  }
  invisible(TRUE)
}

#' Resolve the concept column a profiler scopes its concept_id filter on
#'
#' By default a concept scope (\code{concept_id}) restricts to the table's
#' DOMAIN concept column (e.g. \code{measurement_concept_id}). Supplying
#' \code{concept_col} lets the caller scope by another concept column on the
#' same table instead - \code{unit_concept_id}, a \code{*_type_concept_id}, or
#' \code{value_as_concept_id} - which enables unit-aware value distributions and
#' value-by-type profiling. This is the single authoritative chokepoint for
#' concept scoping: every profiler that turns \code{concept_col} into a WHERE
#' filter resolves it here, so the override is gated fail-closed and CANNOT be
#' used to filter on a forbidden column.
#'
#' An explicit override must be a genuine, releasable concept column:
#' \itemize{
#'   \item it must EXIST on this table (so it cannot reach another table);
#'   \item it must NOT be blocked (\code{is_blocked}) - this rejects source
#'     values and source-system concept IDs (which must be treated as if they
#'     do not exist) and all other PII, closing the
#'     source-value filter leak;
#'   \item it must be a concept column (name ends in \code{_concept_id}) that is
#'     not a source concept - this additionally rejects identifier / person-key
#'     columns (\code{person_id}, \code{*_occurrence_id}, foreign keys), which
#'     are not concepts and must never be used as a scope filter.
#' }
#' Standard admission and discharge concepts on registered Visit tables are
#' attributes, including the source-named admission field in CDM 5.3.
#' Anything else stops with a generic error. Returns NULL only when NO override
#' is given and the table has no default domain concept column.
#'
#' @param bp Blueprint
#' @param table Character; lower-cased table name
#' @param concept_col Character or NULL; explicit concept column override
#' @return Character column name, or NULL if neither default nor override resolves
#' @keywords internal
.resolveConceptScopeColumn <- function(bp, table, concept_col = NULL) {
  if (is.null(concept_col)) {
    return(.getDomainConceptColumn(bp, table))
  }
  concept_col <- tolower(.validateIdentifier(concept_col, "concept column"))
  cols <- bp$columns[[table]]
  if (is.null(cols) || !concept_col %in% cols$column_name) {
    stop("Concept column '", concept_col, "' not found in '", table, "'.",
         call. = FALSE)
  }
  crow <- cols[cols$column_name == concept_col, , drop = FALSE]
  # A blocked source value, source-system concept or other PII is never a valid
  # scope filter; reviewed standard Visit attributes have their own CDM role.
  if (isTRUE(crow$is_blocked[1])) {
    stop("Concept column '", concept_col, "' is not a valid scope column.",
         call. = FALSE)
  }
  # Fail-closed: only true concept columns may scope, and never source concepts.
  # This also rejects identifier / person-key columns (they are non_concept).
  if (!grepl("_concept_id$", concept_col) ||
      identical(crow$concept_role[1], "source_concept")) {
    stop("Concept column '", concept_col, "' is not a valid scope column.",
         call. = FALSE)
  }
  concept_col
}

#' Validate a column before a profiler can emit information about its values
#'
#' This is the common release-policy gate for column statistics, value counts,
#' numeric distributions and cross-tab axes.  Blueprint `is_blocked` alone is
#' not sufficient: OMOP primary/foreign keys such as `person_id` and
#' `visit_occurrence_id` are intentionally usable inside server-side joins
#' and therefore are not marked blocked, but their raw values must never become
#' profiler output.  Standard concept foreign keys remain valid categorical
#' dimensions; numeric profilers reject them because their integer storage does
#' not make concept codes continuous measures.
#'
#' @param bp Schema blueprint.
#' @param table Character; lower-case table name.
#' @param column Character; lower-case column name.
#' @param require_numeric Logical; require a genuine numeric measure.
#' @param allow_identifiers Logical; allow identifiers for operations that never
#'   emit their values (currently missingness rates only).
#' @param categorical Logical; refuse Date/datetime columns as category axes.
#' @return List with the blueprint row, numeric, concept and date flags.
#' @keywords internal
.profilerColumnInfo <- function(bp, table, column, require_numeric = FALSE,
                                allow_identifiers = FALSE, categorical = FALSE) {
  col_df <- bp$columns[[table]]
  if (is.null(col_df) || !column %in% col_df$column_name) {
    stop("Column '", column, "' not found in '", table, "'.", call. = FALSE)
  }
  crow <- col_df[col_df$column_name == column, , drop = FALSE][1, , drop = FALSE]

  blocked <- isTRUE(crow$is_blocked[1]) || isTRUE(crow$is_sensitive[1]) ||
    .detectSensitiveColumns(column, table)
  if (blocked) {
    stop("Column '", column,
         "' is blocked (sensitive) and cannot be profiled.", call. = FALSE)
  }

  # Prefer the vendored OHDSI field metadata.  It precisely distinguishes a
  # clinical concept FK (safe as a categorical code) from row/entity keys.  For
  # introspection-only extension tables, fall back to conservative name rules.
  spec_row <- NULL
  if (!is.null(bp$spec_version)) {
    spec <- tryCatch(.loadCdmSpec(bp$spec_version), error = function(e) NULL)
    if (!is.null(spec) && !is.null(spec$field_level)) {
      fields <- spec$field_level
      spec_row <- fields[
        tolower(fields$cdmTableName) == table &
          tolower(fields$cdmFieldName) == column,
        , drop = FALSE
      ]
    }
  }

  yes <- function(x) {
    length(x) > 0L && !is.na(x[1]) &&
      tolower(trimws(as.character(x[1]))) %in% c("yes", "y", "true", "1")
  }
  is_identifier <- column %in% .identifierColumns()
  if (!is.null(spec_row) && nrow(spec_row) > 0L) {
    is_pk <- yes(spec_row$isPrimaryKey)
    is_fk <- yes(spec_row$isForeignKey)
    fk_table <- toupper(trimws(as.character(spec_row$fkTableName[1] %||% "")))
    # CONCEPT foreign keys are clinical categorical codes, not entity keys.
    is_identifier <- is_identifier || is_pk ||
      (is_fk && !identical(fk_table, "CONCEPT"))
  } else {
    is_identifier <- is_identifier ||
      (grepl("(^id$|_(id|key|identifier)$)", column) &&
         !grepl("_concept_id$", column))
  }
  if (is_identifier && !isTRUE(allow_identifiers)) {
    stop("Identifier column '", column,
         "' is not permitted for profiling.", call. = FALSE)
  }

  types <- tolower(trimws(as.character(c(
    crow$cdm_datatype[1] %||% "", crow$db_datatype[1] %||% ""
  ))))
  types <- types[!is.na(types) & nzchar(types)]
  numeric_type <- any(grepl(
    "(^|\\b)(tinyint|smallint|mediumint|integer|int[0-9]*|bigint|hugeint|utinyint|usmallint|uinteger|ubigint|uhugeint|decimal|numeric|bignumeric|number|real|float[0-9]*|double|double precision|binary_float|binary_double|money|smallmoney)(\\b|\\s*\\()",
    types
  ))
  is_concept <- grepl("_concept_id$", column) ||
    (!is.na(crow$concept_role[1]) &&
       !identical(crow$concept_role[1], "non_concept"))
  is_date <- isTRUE(crow$is_date[1L]) || any(grepl("date|time", types))
  if (isTRUE(categorical) && is_date) .omopDateRelease(as.Date(character()))
  is_numeric_measure <- numeric_type && !is_concept && !is_date

  if (isTRUE(require_numeric) && !is_numeric_measure) {
    stop("Column '", column,
         "' is not a numeric measure and cannot be used by numeric profilers.",
         call. = FALSE)
  }

  list(row = crow, is_numeric_measure = is_numeric_measure, is_concept = is_concept, is_date = is_date)
}

#' Require a reviewed population unit before profiling a table
#'
#' Clinical and results tables may only be profiled when they expose the reviewed
#' direct `person_id` route used by the disclosure gates below. Do not infer
#' event-domain joins here: an unreviewed join can change the population unit and
#' a missing join would fall back to unsafe record counts. A small explicit set
#' of public OMOP Vocabulary/source-metadata tables remains record-based.
#'
#' @keywords internal
.profilerHasReviewedPersonScope <- function(bp, table, cohort_table = NULL) {
  columns <- bp$columns[[table]]$column_name %||% character(0)
  has_person <- "person_id" %in% columns
  if (has_person) return(TRUE)

  if (!is.null(cohort_table)) {
    stop("Profiling cohort scope cannot be applied to table '", table,
         "': no reviewed path to person_id is available.", call. = FALSE)
  }

  table_row <- bp$tables[bp$tables$table_name == table, , drop = FALSE]
  category <- if (nrow(table_row) == 1L) {
    tolower(table_row$schema_category[[1L]])
  } else {
    ""
  }
  if (length(category) != 1L || is.na(category)) category <- ""
  public_vocabulary <- c(
    "concept", "concept_ancestor", "concept_class", "concept_relationship",
    "concept_synonym", "domain", "drug_strength", "relationship",
    "vocabulary"
  )
  public_metadata <- c("cdm_source", "metadata")
  is_public <- (category == "vocabulary" && table %in% public_vocabulary) ||
    (category == "cdm" && table %in% public_metadata)
  if (!is_public) {
    stop("Profiling table '", table,
         "' requires a reviewed path to person_id; none is available.",
         call. = FALSE)
  }

  FALSE
}

#' Fail-closed distinct-person gate for a scoped numeric-distribution query
#'
#' The numeric-distribution profilers (range / quantiles / histogram / safe
#' cutpoints) summarise the VALUE distribution of a (possibly concept- or
#' cohort-scoped) relation. Gating those summaries on the RECORD count is not
#' enough: one individual can contribute many records (e.g. a single patient
#' with 20 lab measurements of the same concept), so a record count can clear
#' \code{nfilter_subset}/\code{nfilter_tab} while only one or two PEOPLE are
#' described - and p05/p95/quantiles/bin-edges then sit at that handful of
#' individuals' values (min/max). This mirrors the distinct-person gate already
#' enforced in \code{\link{.profileColumnStats}} / \code{\link{.profileValueCounts}}:
#' for a person-bearing table it counts \code{DISTINCT person_id} over EXACTLY
#' the same scoped relation (\code{from_clause} + \code{where_sql}) the statistic
#' describes and calls \code{\link{.assertMinPersons}} (which stops below the
#' threshold). Person-less tables (no \code{person_id}) have nothing to count, so
#' they fall through unchanged.
#'
#' @param handle CDM handle.
#' @param from_clause Character; the FROM clause (incl. any cohort INNER JOIN).
#' @param where_sql Character; the leading-space WHERE clause (may be "").
#' @param tbl_cols Character vector; the table's column names.
#' @return TRUE invisibly; stops (fail-closed) when the scoped distinct-person
#'   count is below \code{nfilter_subset}.
#' @keywords internal
.assertNumericDistPersons <- function(handle, from_clause, where_sql, tbl_cols) {
  if (!"person_id" %in% tbl_cols) return(invisible(TRUE))
  sql <- paste0("SELECT COUNT(DISTINCT t.person_id) AS n FROM ",
                from_clause, where_sql)
  n_persons <- .executeQuery(handle, .renderSql(handle, sql))$n[1]
  .assertMinPersons(n_persons = n_persons)
}

#' Build a disclosure-safe numeric distribution relation
#'
#' Person-bearing longitudinal tables default to one mean value per person.
#' Record-level mode is accepted only when the scoped relation is already 1:1
#' by person; otherwise it would let repeated records from a few people dominate
#' quantiles and histogram cells. Person-less reference tables remain
#' record-based because there is no individual contribution to protect.
#'
#' @keywords internal
.numericDistributionSql <- function(handle, from_clause, where_sql, value_col,
                                    tbl_cols, unit = "person") {
  unit <- match.arg(unit, c("person", "record"))
  has_person <- "person_id" %in% tbl_cols
  if (!has_person) {
    return(paste0("SELECT CAST(t.", value_col, " AS REAL) AS value FROM ",
                  from_clause, where_sql))
  }

  if (identical(unit, "record")) {
    multiplicity_sql <- paste0(
      "SELECT MAX(per_person.n) AS max_records FROM (",
      "SELECT t.person_id, COUNT(*) AS n FROM ", from_clause, where_sql,
      " GROUP BY t.person_id) AS per_person"
    )
    max_records <- .executeQuery(
      handle, .renderSql(handle, multiplicity_sql))$max_records[1]
    if (is.na(max_records) || max_records > 1L) {
      stop("unit='record' is not disclosure-safe when a person has multiple ",
           "scoped records; use unit='person'.", call. = FALSE)
    }
    return(paste0("SELECT CAST(t.", value_col, " AS REAL) AS value FROM ",
                  from_clause, where_sql))
  }

  paste0(
    "SELECT AVG(CAST(t.", value_col, " AS REAL)) AS value FROM ",
    from_clause, where_sql, " GROUP BY t.person_id"
  )
}

#' Get safe table-level statistics
#'
#' @param handle CDM handle
#' @param table Character; table name
#' @param stats Character vector; which stats to include
#' @return Named list with requested statistics
#' @keywords internal
.profileTableStats <- function(handle, table, stats = c("rows", "persons")) {
  table <- tolower(.validateIdentifier(table, "table"))
  bp <- .buildBlueprint(handle)

  tbl_row <- bp$tables[bp$tables$table_name == table & bp$tables$present_in_db, ,
                       drop = FALSE]
  if (nrow(tbl_row) == 0) {
    stop("Table '", table, "' not found.", call. = FALSE)
  }

  qualified <- tbl_row$qualified_name[1]
  col_df <- bp$columns[[table]]
  tbl_cols <- col_df$column_name
  result <- list()
  settings <- .omopDisclosureSettings()
  has_person <- .profilerHasReviewedPersonScope(bp, table)

  # Every statistic from a person-bearing table describes a population, even
  # when the requested output is only a row count or a date range. Gate that
  # population once on exact distinct persons so repeated longitudinal records
  # from one or two people cannot make any branch releasable.
  n_persons <- NULL
  person_gate_ok <- TRUE
  if (has_person) {
    person_sql <- paste0("SELECT COUNT(DISTINCT person_id) AS n FROM ",
                         qualified)
    n_persons <- .executeQuery(handle, person_sql)$n[1]
    person_gate_ok <- .omopNonzeroSupport(n_persons,
      max(settings$nfilter_subset, settings$nfilter_tab))
  }


  if ("rows" %in% stats) {
    sql <- paste0("SELECT COUNT(*) AS n FROM ", qualified)
    n_rows <- .executeQuery(handle, sql)$n[1]
    row_gate_ok <- .omopNonzeroSupport(n_rows,
      max(settings$nfilter_subset, settings$nfilter_tab)) &&
      (!has_person || (person_gate_ok && (n_rows == 0 || n_persons > 0)))
    if (row_gate_ok) {
      result$rows <- as.numeric(n_rows)
    }
  }

  if ("persons" %in% stats && has_person) {
    if (person_gate_ok) {
      result$persons <- as.numeric(n_persons)
    }
  }

  if ("date_range" %in% stats && (!has_person || person_gate_ok)) {
    date_col <- .getDateColumn(bp, table)
    if (!is.null(date_col)) {
      # Never publish MIN/MAX(month) directly: either endpoint may be supported
      # by one person. Reuse the whole-table period profiler and derive the public month
      # bounds only if every nonzero period meets both count and person
      # thresholds. A suppressed period table yields no date coverage.
      supported <- tryCatch(
        .profileDateCounts(handle, table, date_col = date_col,
                           granularity = "month"),
        error = function(e) NULL
      )
      if (!is.null(supported) && nrow(supported) > 0L) {
        periods <- sort(as.character(supported$period))
        result$date_range <- list(
          column = date_col,
          min_month = periods[1],
          max_month = periods[length(periods)]
        )
      }
    }
  }

  result
}

#' Get column-level statistics
#'
#' @param handle CDM handle
#' @param table Character; table name
#' @param column Character; column name
#' @param concept_id Integer or NULL; restrict to rows of this concept
#' @param cohort_table Character; cohort temp table name to scope the
#'   population (INNER JOIN on subject_id), or NULL.
#' @return Named list with column statistics
#' @keywords internal
.profileColumnStats <- function(handle, table, column, concept_id = NULL,
                                concept_col = NULL, cohort_table = NULL) {
  table <- tolower(.validateIdentifier(table, "table"))
  column <- tolower(.validateIdentifier(column, "column"))
  bp <- .buildBlueprint(handle)

  tbl_row <- bp$tables[bp$tables$table_name == table & bp$tables$present_in_db, ,
                       drop = FALSE]
  if (nrow(tbl_row) == 0) stop("Table '", table, "' not found.", call. = FALSE)

  col_df <- bp$columns[[table]]
  has_person <- .profilerHasReviewedPersonScope(
    bp, table, cohort_table = cohort_table
  )
  column_info <- .profilerColumnInfo(bp, table, column)

  qualified <- tbl_row$qualified_name[1]
  settings <- .omopDisclosureSettings()

  # FROM + optional cohort scope (INNER JOIN on subject_id, as in prevalence).
  # Everything is computed over this scoped relation so the distinct-person gate
  # below applies to exactly the population the statistics describe.
  from_clause <- paste0(qualified, " AS t")
  if (!is.null(cohort_table) && has_person) {
    cohort_table <- .validateIdentifier(cohort_table, "cohort_table")
    from_clause <- paste0(from_clause,
                          " INNER JOIN (SELECT DISTINCT subject_id FROM ",
                          cohort_table, ") AS coh",
                          " ON t.person_id = coh.subject_id")
  }

  # Optional concept scope: restrict every query to one concept of this table.
  # concept_col defaults to the domain concept but may override to scope by
  # unit_concept_id / *_type_concept_id / value_as_concept_id.
  concept_filter <- NULL
  if (!is.null(concept_id)) {
    ccol <- .resolveConceptScopeColumn(bp, table, concept_col)
    if (is.null(ccol)) {
      stop("Table '", table, "' has no concept column to scope by.",
           call. = FALSE)
    }
    concept_filter <- paste0("t.", ccol, " = ", as.integer(concept_id))
  }

  # For person-bearing tables the disclosure gate must count DISTINCT persons,
  # not records: one person can contribute many rows, so a record count can sail
  # past the threshold while only a handful of individuals are involved.
  sql <- paste0(
    "SELECT ",
    "COUNT(*) AS n_total, ",
    if (has_person) "COUNT(DISTINCT t.person_id) AS n_persons, " else "",
    "SUM(CASE WHEN t.", column, " IS NULL THEN 1 ELSE 0 END) AS n_missing, ",
    "COUNT(DISTINCT t.", column, ") AS n_distinct ",
    "FROM ", from_clause,
    if (!is.null(concept_filter)) paste0(" WHERE ", concept_filter) else ""
  )
  stats_result <- .executeQuery(handle, .renderSql(handle, sql))

  if (has_person) {
    person_support_sql <- paste0(
      "SELECT COUNT(*) AS n_persons, ",
      "SUM(CASE WHEN per_person.has_value = 0 THEN 1 ELSE 0 END) ",
      "AS n_missing_persons, ",
      "SUM(CASE WHEN per_person.has_value = 1 THEN 1 ELSE 0 END) ",
      "AS n_value_persons FROM (",
      "SELECT t.person_id, MAX(CASE WHEN t.", column,
      " IS NOT NULL THEN 1 ELSE 0 END) AS has_value FROM ", from_clause,
      if (!is.null(concept_filter)) paste0(" WHERE ", concept_filter) else "",
      " GROUP BY t.person_id) AS per_person"
    )
    person_support <- .executeQuery(
      handle, .renderSql(handle, person_support_sql))
  }

  result <- list(
    n_total = stats_result$n_total[1],
    n_missing = if (has_person) person_support$n_missing_persons[1]
                else stats_result$n_missing[1],
    n_distinct = if (isTRUE(column_info$is_date)) NA_real_ else stats_result$n_distinct[1]
  )
  if (has_person) result$n_persons <- stats_result$n_persons[1]
  if (isTRUE(column_info$is_numeric_measure)) { result$mean <- NA_real_; result$sd <- NA_real_ }

  # Gate on distinct persons for person-bearing tables (fail-closed), falling
  # back to the record count only for tables with no person_id (e.g. vocabulary).
  gate_n <- if (has_person) result$n_persons else result$n_total
  if (is.na(gate_n) || gate_n < settings$nfilter_subset) {
    stop("Disclosive: insufficient individuals.", call. = FALSE)
  }

  # Missingness can be differenced into rows with and without values. On
  # longitudinal tables, gate BOTH sides on distinct contributing persons;
  # record counts alone are not population support.
  if (has_person) {
    n_missing_persons <- person_support$n_missing_persons[1]
    n_value_persons <- person_support$n_value_persons[1]
    n_value_unit <- result$n_persons - result$n_missing
    missing_safe <- isTRUE(result$n_missing == 0) ||
      (!is.na(n_missing_persons) &&
         n_missing_persons >= settings$nfilter_tab)
    value_safe <- isTRUE(n_value_unit == 0) ||
      (!is.na(n_value_persons) && n_value_persons >= settings$nfilter_tab)
    relation <- .omopCountRelations(data.frame(n_persons = result$n_persons, n_missing = result$n_missing),
      .omopCoreCountContracts()$omopColumnStatsDS)
    if (!nrow(relation) || !missing_safe || !value_safe) return(lapply(result, function(x) NA_real_))
  } else if (!is.na(result$n_missing) && result$n_missing > 0 &&
             result$n_missing < settings$nfilter_tab) {
    return(lapply(result, function(x) NA_real_))
  }

  # Suppress n_distinct when it fails the high-cardinality gate (quasi-unique
  # columns enable re-identification). Reuse .assertSafeLevels non-fatally.
  if (!is.na(result$n_distinct)) {
    safe_distinct <- tryCatch({
      .assertSafeLevels(result$n_distinct, result$n_total)
      TRUE
    }, error = function(e) FALSE)
    if (!safe_distinct) result$n_distinct <- NA_real_
  }

  # Release supported totals exactly after all count and cardinality checks.
  result$n_total <- as.numeric(result$n_total)
  if (!is.na(result$n_missing)) {
    result$n_missing <- as.numeric(result$n_missing)
  }
  if (has_person) {
    result$n_persons <- as.numeric(result$n_persons)
  }

  # Numeric stats if applicable
  if (isTRUE(column_info$is_numeric_measure)) {
    # Disclosure-safe numeric summary: mean requires nfilter_subset DISTINCT
    # contributors with a value, while SD requires nfilter_tab contributors.
    # Both summarise one within-person mean per contributor, so repeated values
    # cannot dominate the result. Min/max remain forbidden because they identify
    # tail individuals.
    value_where <- paste0(" WHERE t.", column, " IS NOT NULL",
      if (!is.null(concept_filter)) paste0(" AND ", concept_filter) else "")
    value_distribution <- .numericDistributionSql(
      handle, from_clause, value_where, column, col_df$column_name,
      unit = "person"
    )
    num_sql <- paste0(
      "SELECT AVG(distribution_values.value) AS mean_val, ",
      "COUNT(*) AS n_val, ",
      "SUM(distribution_values.value * distribution_values.value) AS sumsq, ",
      "SUM(distribution_values.value) AS sumval FROM (", value_distribution,
      ") AS distribution_values"
    )
    num_stats <- tryCatch(.executeQuery(handle, .renderSql(handle, num_sql)),
                          error = function(e) NULL)
    result$mean <- NA_real_
    result$sd <- NA_real_
    if (!is.null(num_stats) && nrow(num_stats) > 0) {
      nfilter_tab <- settings$nfilter_tab %||% 3L
      n_val <- num_stats$n_val[1]
      n_value_people <- n_val
      if (!is.na(n_value_people) &&
          n_value_people >= settings$nfilter_subset) {
        result$mean <- num_stats$mean_val[1]
      }
      # Sample SD over the one-value-per-person relation.
      if (!is.na(n_value_people) && n_value_people >= nfilter_tab &&
          !is.na(n_val) && n_val > 1) {
        mu <- num_stats$sumval[1] / n_val
        var_num <- (num_stats$sumsq[1] - n_val * mu * mu) / (n_val - 1)
        # Guard tiny negative variance from floating-point cancellation.
        if (!is.na(var_num)) {
          result$sd <- sqrt(max(var_num, 0))
        }
      }
    }
  }

  result
}

#' Get cross-table domain coverage
#'
#' @param handle CDM handle
#' @return Data frame with table, n_persons, schema_category
#' @keywords internal
.profileDomainCoverage <- function(handle) {
  bp <- .buildBlueprint(handle)
  settings <- .omopDisclosureSettings()

  # Only clinical tables with person_id
  clinical <- bp$tables[bp$tables$present_in_db &
                          bp$tables$has_person_id &
                          bp$tables$schema_category == "CDM", , drop = FALSE]

  results <- data.frame(
    table_name = character(0),
    n_persons = numeric(0),
    suppressed = logical(0),
    stringsAsFactors = FALSE
  )

  for (i in seq_len(nrow(clinical))) {
    tbl_name <- clinical$table_name[i]
    qualified <- clinical$qualified_name[i]
    sql <- paste0("SELECT COUNT(DISTINCT person_id) AS n FROM ", qualified)
    n <- tryCatch(.executeQuery(handle, sql)$n[1], error = function(e) NA_real_)

    suppressed <- !.omopNonzeroSupport(n,
      max(settings$nfilter_subset, settings$nfilter_tab))
    results <- rbind(results, data.frame(
      table_name = tbl_name,
      # Release the exact supported person count.
      n_persons = if (suppressed) NA_real_ else as.numeric(n),
      suppressed = suppressed,
      stringsAsFactors = FALSE
    ))
  }

  if (any(results$suppressed) || anyNA(results$n_persons)) return(results[FALSE, , drop = FALSE])
  results <- .omopCountRelations(results, .omopCoreCountContracts()$omopDomainCoverageDS)
  .dropSuppressed(results)
}

#' Get missingness rates for columns
#'
#' @param handle CDM handle
#' @param table Character; table name
#' @param columns Character vector; columns to check (NULL = all)
#' @param cohort_table Character; cohort temp table name to scope the
#'   population (INNER JOIN on subject_id), or NULL.
#' @return Data frame with \code{column_name}, \code{missing_rate},
#'   \code{n_total} and \code{n_missing}. The counts are released like every
#'   other released count (persons for person-bearing tables, rows otherwise);
#'   \code{n_missing} is released exactly when \code{missing_rate} is, so a
#'   client can pool the rates as a ratio of sums.
#' @keywords internal
.profileMissingness <- function(handle, table, columns = NULL,
                                cohort_table = NULL) {
  table <- tolower(.validateIdentifier(table, "table"))
  bp <- .buildBlueprint(handle)

  tbl_row <- bp$tables[bp$tables$table_name == table & bp$tables$present_in_db, ,
                       drop = FALSE]
  if (nrow(tbl_row) == 0) stop("Table '", table, "' not found.", call. = FALSE)

  col_df <- bp$columns[[table]]
  tbl_cols <- col_df$column_name
  has_person <- .profilerHasReviewedPersonScope(
    bp, table, cohort_table = cohort_table
  )

  if (!is.null(columns)) {
    columns <- tolower(columns)
    columns <- intersect(columns, tbl_cols)
    for (column in columns) {
      .profilerColumnInfo(bp, table, column, allow_identifiers = TRUE)
    }
  } else {
    # Exclude blocked/free-text columns. Identifier missingness is safe because
    # this endpoint emits only a population-gated rate, never identifier values.
    safe <- !col_df$is_blocked & !col_df$is_sensitive &
      !vapply(col_df$column_name, .detectSensitiveColumns, logical(1), table = table)
    columns <- col_df$column_name[safe]
  }

  qualified <- tbl_row$qualified_name[1]
  settings <- .omopDisclosureSettings()

  # FROM + optional cohort scope (INNER JOIN on subject_id, as in prevalence).
  from_clause <- paste0(qualified, " AS t")
  if (!is.null(cohort_table) && has_person) {
    cohort_table <- .validateIdentifier(cohort_table, "cohort_table")
    from_clause <- paste0(from_clause,
                          " INNER JOIN (SELECT DISTINCT subject_id FROM ",
                          cohort_table, ") AS coh",
                          " ON t.person_id = coh.subject_id")
  }

  if (has_person) {
    persons_sql <- paste0("SELECT COUNT(DISTINCT t.person_id) AS n FROM ",
                          from_clause)
    gate_n <- .executeQuery(handle, .renderSql(handle, persons_sql))$n[1]
  } else {
    total_sql <- paste0("SELECT COUNT(*) AS n FROM ", from_clause)
    total <- .executeQuery(handle, .renderSql(handle, total_sql))$n[1]
    gate_n <- total
  }
  if (is.na(gate_n) || gate_n < settings$nfilter_subset) {
    stop("Disclosive: insufficient individuals.", call. = FALSE)
  }

  results <- data.frame(
    column_name = character(0),
    missing_rate = numeric(0),
    n_total = numeric(0),
    n_missing = numeric(0),
    stringsAsFactors = FALSE
  )

  for (col in columns) {
    if (has_person) {
      # One contribution per person: a person is missing only when NONE of
      # their scoped longitudinal records carries a value for this column.
      sql <- paste0(
        "SELECT COUNT(*) AS n_total, ",
        "SUM(CASE WHEN per_person.has_value = 0 THEN 1 ELSE 0 END) AS n_missing ",
        "FROM (SELECT t.person_id, MAX(CASE WHEN t.", col,
        " IS NOT NULL THEN 1 ELSE 0 END) AS has_value FROM ", from_clause,
        " GROUP BY t.person_id) AS per_person"
      )
      counts <- .executeQuery(handle, .renderSql(handle, sql))
      total_unit <- counts$n_total[1]
      n_missing <- counts$n_missing[1]
    } else {
      sql <- paste0(
        "SELECT COUNT(*) AS n_total, ",
        "SUM(CASE WHEN t.", col,
        " IS NULL THEN 1 ELSE 0 END) AS n_missing FROM ", from_clause)
      counts <- .executeQuery(handle, .renderSql(handle, sql))
      total_unit <- counts$n_total[1]
      n_missing <- counts$n_missing[1]
    }
    relation <- .omopCountRelations(data.frame(n_total = total_unit, n_missing = n_missing),
      .omopCoreCountContracts()$omopMissingnessDS)
    groups_safe <- nrow(relation) > 0L && .omopNonzeroSupport(n_missing, settings$nfilter_tab)
    if (!isTRUE(groups_safe)) return(results[FALSE, , drop = FALSE])
    total_released <- as.numeric(total_unit)
    missing_released <- as.numeric(n_missing)
    rate <- NA_real_
    if (groups_safe && total_released > 0 &&
        (n_missing == 0 || missing_released > 0)) {
      rate <- missing_released / total_released
    }
    # The released counts behind the rate, for pooling across servers. The total
    # is the gated population (at least nfilter.subset units), released as in
    # table statistics; the missing count is released only together with the
    # rate, i.e. when both the missing and the non-missing groups pass
    # nfilter.tab, and is released the same way.
    results <- rbind(results, data.frame(
      column_name = col,
      missing_rate = rate,
      n_total = total_released,
      n_missing = if (is.na(rate)) NA_real_ else missing_released,
      stringsAsFactors = FALSE
    ))
  }

  results
}

#' Get value counts for a column (with suppression)
#'
#' @param handle CDM handle
#' @param table Character; table name
#' @param column Character; column name
#' @param top_n Integer; number of top values to return
#' @param suppress_small Logical; suppress counts below nfilter.tab
#' @param concept_id Integer or NULL; restrict to rows of this concept
#' @param cohort_table Character; cohort temp table name to scope the
#'   population (INNER JOIN on subject_id), or NULL.
#' @return Data frame with value and count columns
#' @keywords internal
.profileValueCounts <- function(handle, table, column, top_n = 20,
                                 suppress_small = TRUE, concept_id = NULL,
                                 concept_col = NULL, cohort_table = NULL) {
  table <- tolower(.validateIdentifier(table, "table"))
  column <- tolower(.validateIdentifier(column, "column"))
  bp <- .buildBlueprint(handle)

  tbl_row <- bp$tables[bp$tables$table_name == table & bp$tables$present_in_db, ,
                       drop = FALSE]
  if (nrow(tbl_row) == 0) stop("Table '", table, "' not found.", call. = FALSE)

  col_df <- bp$columns[[table]]
  has_person <- .profilerHasReviewedPersonScope(
    bp, table, cohort_table = cohort_table
  )
  column_info <- .profilerColumnInfo(bp, table, column, categorical = TRUE)
  if (isTRUE(column_info$is_numeric_measure)) {
    stop("Column '", column, "' is continuous; use a protected numeric range, ",
         "histogram, quantile, or cutpoint profiler instead of value counts.",
         call. = FALSE)
  }

  qualified <- tbl_row$qualified_name[1]

  # FROM + optional cohort scope (INNER JOIN on subject_id, as in prevalence).
  .sqliteCategoryKind(handle, qualified, column)
  from_clause <- paste0(qualified, " AS t")
  if (!is.null(cohort_table) && has_person) {
    cohort_table <- .validateIdentifier(cohort_table, "cohort_table")
    from_clause <- paste0(from_clause,
                          " INNER JOIN (SELECT DISTINCT subject_id FROM ",
                          cohort_table, ") AS coh",
                          " ON t.person_id = coh.subject_id")
  }

  # Optional concept scope: restrict every query to one concept of this table.
  # concept_col defaults to the domain concept but may override to scope by
  # unit_concept_id / *_type_concept_id / value_as_concept_id.
  concept_filter <- NULL
  if (!is.null(concept_id)) {
    ccol <- .resolveConceptScopeColumn(bp, table, concept_col)
    if (is.null(ccol)) {
      stop("Table '", table, "' has no concept column to scope by.",
           call. = FALSE)
    }
    concept_filter <- paste0(" AND t.", ccol, " = ", as.integer(concept_id))
  }
  concept_clause <- concept_filter %||% ""

  # Distinct-person gate over the SCOPED population (fail-closed) for
  # person-bearing tables, so a too-small (e.g. tightly cohort-scoped) population
  # cannot leak its value distribution at all.
  if (has_person) {
    persons_sql <- paste0(
      "SELECT COUNT(DISTINCT t.person_id) AS n FROM ", from_clause,
      " WHERE t.", column, " IS NOT NULL", concept_clause)
    n_persons_scoped <- .executeQuery(handle, .renderSql(handle, persons_sql))$n[1]
    .assertMinPersons(n_persons = n_persons_scoped)
  }

  n_total_sql <- paste0("SELECT COUNT(*) AS n FROM ", from_clause,
                        " WHERE t.", column, " IS NOT NULL", concept_clause)
  n_total <- .executeQuery(handle, .renderSql(handle, n_total_sql))$n[1]

  # Concept columns are categorical codes: every released value passes the
  # distinct-person cell rule below and its counts are released; values below
  # nfilter.tab are dropped, not reported, so unreleased rare codes do not
  # refuse the frequent ones. Other admitted categorical columns (free codes)
  # keep the level gate on all their distinct values. Date columns are refused
  # before this query, independently of level density and cell support.
  if (!isTRUE(column_info$is_concept)) {
    n_levels_sql <- paste0(
      "SELECT COUNT(DISTINCT t.", column, ") AS n FROM ", from_clause,
      " WHERE t.", column, " IS NOT NULL", concept_clause
    )
    n_levels <- .executeQuery(handle, .renderSql(handle, n_levels_sql))$n[1]
    .assertSafeLevels(n_levels, n_total)
  }

  # For person-bearing tables, compute the number of DISTINCT persons behind
  # each value and suppress on THAT, not on the record count: a value backed by
  # many records but only one or two individuals is disclosive and must be
  # dropped. The record count (n) is retained as a separate column.
  effective_limit <- min(as.integer(top_n), 500L)
  value_expr <- if (isTRUE(column_info$is_concept) ||
                    identical(handle$target_dialect, "sqlite")) paste0("t.", column) else
    paste0("CAST(t.", column, " AS VARCHAR)")
  sql <- paste0(
    "SELECT ", value_expr, " AS value, ",
    "COUNT(*) AS n",
    if (has_person) ", COUNT(DISTINCT t.person_id) AS n_persons " else " ",
    "FROM ", from_clause, " ",
    "WHERE t.", column, " IS NOT NULL", concept_clause, " ",
    "GROUP BY t.", column
  )


  translated <- .renderSql(handle, sql)
  result <- .executeQuery(handle, translated, category_columns = "value")
  result <- .categorySupportGate(result, if (has_person) "n_persons" else "n")
  # Read concept identities in the driver's native type: a SQL text cast can
  # round a FLOAT to a different real concept ID. Keep raw levels internally
  # until suppression/ranking have selected the levels whose labels may leave.
  if (isTRUE(column_info$is_concept)) {
    result$.raw_value <- result$value
    result$value <- .conceptIdKey(result$value)
  }

  if (TRUE) {
    # Person-based suppression for person-bearing tables (fail-closed row-drop
    # on distinct persons); record-count suppression only for tables that have
    # no person_id to count.
    result <- .suppressSmallCounts(result,
                                   if (has_person) "n_persons" else "n")
  }
  result <- .omopCountTopN(
    result, support_cols = "n", top_n = effective_limit, key_cols = "value"
  )

  # All cells have passed the whole-table and distinct-person controls.
  if (nrow(result) > 0) {
    if ("n" %in% names(result)) {
      result$n <- as.numeric(result$n)
    }
    if ("n_persons" %in% names(result)) {
      result$n_persons <- as.numeric(result$n_persons)
    }
  }

  # Decorate categorical concept VALUES with human-readable names, so the row
  # values themselves are translated (e.g. 8532 -> "Female"), not just labelled
  # by column. Mirrors the prevalence path (.profileConceptPrevalence).
  if (nrow(result) > 0 && isTRUE(column_info$is_concept)) {
    ids <- suppressWarnings(as.integer(.conceptIdKey(result$value)))
    concepts <- tryCatch(.vocabLookupConcepts(handle, ids[!is.na(ids)]),
                         error = function(e) NULL)
    if (!is.null(concepts) && nrow(concepts) > 0) {
      cmap <- stats::setNames(concepts$concept_name,
                              .conceptIdKey(concepts$concept_id))
      result$concept_name <- unname(cmap[.conceptIdKey(result$value)])
      miss <- is.na(result$concept_name)
      result$concept_name[miss] <- paste0("concept_", result$value[miss])
    }
    if (anyDuplicated(result$value)) {
      result$concept_name <- .profileDistinctConceptLabels(
        result$concept_name %||% result$value, result$.raw_value)
    }
  }
  result$.raw_value <- NULL

  result
}

# --- Safe Numeric Cutpoints ---

#' Resolve a public, server-configured numeric grid
#'
#' Numeric boundaries must not be estimated from the protected data. Server
#' administrators configure public grids through `dsomop.safe_numeric_grids`
#' (or its `default.*` fallback). Each entry is a list with `table`, `column`,
#' optional `concept_id`/`concept_col`, finite `lower`/`upper`, strictly
#' increasing `breaks` spanning that range, and `clipping = "winsorize"`.
#' Multiple entries for one scope are allowed when they have different numbers
#' of bins. The requested `n_bins` must match one entry exactly.
#'
#' @param domain_concept_col The table's resolved domain concept column. A
#'   configured `concept_col = NULL` means this column, never a wildcard.
#' @keywords internal
.configuredSafeNumericGrid <- function(table, column, concept_id, concept_col,
                                       n_bins, domain_concept_col = NULL) {
  configs <- getOption(
    "dsomop.safe_numeric_grids",
    getOption("default.dsomop.safe_numeric_grids", list())
  )
  if (!is.list(configs) || length(configs) == 0L) {
    stop("Safe cutpoints are disabled for this scope: the server administrator ",
         "must configure a public numeric grid.", call. = FALSE)
  }
  if (all(c("table", "column", "breaks") %in% names(configs))) {
    configs <- list(configs)
  }

  normalize <- function(entry) {
    fail <- function() {
      stop("Invalid server option 'dsomop.safe_numeric_grids': each entry must ",
           "define one finite public grid and explicit winsorizing range.",
           call. = FALSE)
    }
    if (!is.list(entry) || is.null(names(entry)) || anyNA(names(entry)) ||
        any(!nzchar(names(entry))) || anyDuplicated(names(entry))) fail()
    allowed <- c("table", "column", "concept_id", "concept_col", "lower",
                 "upper", "breaks", "clipping")
    required <- c("table", "column", "lower", "upper", "breaks", "clipping")
    if (length(setdiff(names(entry), allowed)) > 0L ||
        !all(required %in% names(entry))) fail()

    entry_table <- tryCatch(
      tolower(.validateIdentifier(entry$table, "safe-grid table")),
      error = function(e) fail()
    )
    entry_column <- tryCatch(
      tolower(.validateIdentifier(entry$column, "safe-grid column")),
      error = function(e) fail()
    )
    entry_concept_col <- entry$concept_col %||% NULL
    if (!is.null(entry_concept_col)) {
      entry_concept_col <- tryCatch(
        tolower(.validateIdentifier(entry_concept_col,
                                    "safe-grid concept column")),
        error = function(e) fail()
      )
    }
    entry_concept_id <- entry$concept_id %||% NULL
    if (!is.null(entry_concept_id)) {
      concept_num <- suppressWarnings(as.numeric(entry_concept_id))
      concept_int <- suppressWarnings(as.integer(entry_concept_id))
      if (length(entry_concept_id) != 1L || length(concept_num) != 1L ||
          !is.finite(concept_num) || length(concept_int) != 1L ||
          is.na(concept_int) || concept_num != concept_int) fail()
      entry_concept_id <- concept_int
    }

    lower <- suppressWarnings(as.numeric(entry$lower))
    upper <- suppressWarnings(as.numeric(entry$upper))
    if (!is.numeric(entry$breaks) || length(lower) != 1L ||
        length(upper) != 1L || !is.finite(lower) || !is.finite(upper) ||
        lower >= upper) fail()
    breaks <- as.numeric(entry$breaks)
    if (length(breaks) < 3L || any(!is.finite(breaks)) ||
        any(diff(breaks) <= 0)) fail()
    near <- function(x, y) {
      abs(x - y) <= 1e-12 * max(1, abs(x), abs(y))
    }
    if (!near(breaks[1], lower) ||
        !near(breaks[length(breaks)], upper)) fail()
    if (!is.character(entry$clipping) || length(entry$clipping) != 1L ||
        !identical(tolower(entry$clipping), "winsorize")) fail()

    list(
      table = entry_table, column = entry_column,
      concept_id = entry_concept_id, concept_col = entry_concept_col,
      lower = lower, upper = upper, breaks = breaks,
      clipping = "winsorize", n_bins = length(breaks) - 1L
    )
  }

  normalized <- lapply(configs, normalize)
  same_nullable <- function(x, y) {
    if (is.null(x) && is.null(y)) return(TRUE)
    if (is.null(x) || is.null(y)) return(FALSE)
    identical(x, y)
  }
  matches <- vapply(normalized, function(entry) {
    entry_concept_col <- entry$concept_col
    if (!is.null(entry$concept_id) && is.null(entry_concept_col)) {
      entry_concept_col <- domain_concept_col
    }
    identical(entry$table, table) && identical(entry$column, column) &&
      identical(entry$n_bins, n_bins) &&
      same_nullable(entry$concept_id, concept_id) &&
      same_nullable(entry_concept_col, concept_col)
  }, logical(1))
  if (sum(matches) != 1L) {
    stop(if (any(matches)) {
      "Invalid server option 'dsomop.safe_numeric_grids': the requested scope is ambiguous."
    } else {
      "Safe cutpoints are disabled for this scope and n_bins: the server administrator must configure an exact public numeric grid."
    }, call. = FALSE)
  }
  normalized[[which(matches)]]
}

#' Remember a server-issued numeric-bin contract for this resource session
#'
#' Client-provided numeric edges are not self-authenticating. Keeping the
#' reviewed edges in the handle lets extraction validate that a later
#' `value_bin` really came from this server, for the same table/column/scope,
#' rather than trusting a forgeable client list.
#'
#' @param grid Public grid metadata retained for auditability.
#' @keywords internal
.rememberSafeNumericBins <- function(handle, scope, breaks, grid = NULL) {
  allowed_scope <- c("table", "column", "concept_id", "concept_col", "n_bins")
  if (!is.list(scope) || is.null(names(scope)) || anyNA(names(scope)) ||
      any(!nzchar(names(scope))) || anyDuplicated(names(scope)) ||
      length(setdiff(names(scope), allowed_scope)) > 0L ||
      !all(c("table", "column", "n_bins") %in% names(scope))) {
    stop("Invalid internal safe numeric-bin contract.", call. = FALSE)
  }
  n_bins_numeric <- suppressWarnings(as.numeric(scope$n_bins))
  n_bins <- suppressWarnings(as.integer(scope$n_bins))
  if (length(n_bins_numeric) != 1L || !is.finite(n_bins_numeric) ||
      length(n_bins) != 1L || is.na(n_bins) || n_bins_numeric != n_bins ||
      n_bins < 2L || n_bins > 100L ||
      !is.numeric(breaks) || length(breaks) != n_bins + 1L ||
      any(!is.finite(breaks)) || any(diff(breaks) <= 0)) {
    stop("Invalid internal safe numeric-bin contract.", call. = FALSE)
  }
  ttl <- suppressWarnings(as.numeric(
    getOption("dsomop.safe_bin_ttl_seconds", 900)
  ))
  if (length(ttl) != 1L || is.na(ttl) || !is.finite(ttl) || ttl <= 0) {
    stop("dsomop.safe_bin_ttl_seconds must be one positive finite number.",
         call. = FALSE)
  }
  now <- as.numeric(Sys.time())
  cache <- handle$safe_numeric_bins %||% list()
  if (length(cache) > 0L) {
    fresh <- vapply(cache, function(x) {
      is.list(x) && is.numeric(x$expires_at) && length(x$expires_at) == 1L &&
        is.finite(x$expires_at) && x$expires_at > now
    }, logical(1))
    cache <- cache[fresh]
  }
  entry <- c(scope, list(
    breaks = as.numeric(breaks),
    grid = grid,
    expires_at = now + ttl
  ))
  key <- paste0("bin_", paste0(format(openssl::rand_bytes(12L)), collapse = ""))
  cache[[key]] <- entry
  # Bound per-handle state even if an analyst requests many cutpoint variants.
  if (length(cache) > 128L) cache <- utils::tail(cache, 128L)
  handle$safe_numeric_bins <- cache
  invisible(scope)
}

#' Compute safe histogram bin edges for a numeric column
#'
#' Returns a public, server-configured grid over one mean value per person.
#' Contributions outside its declared range are winsorized to the nearest
#' endpoint. No edge is estimated from protected values. The complete grid is
#' released only when every bin contains at least \code{nfilter.tab} persons;
#' counts are released only after that exact internal gate.
#'
#' @section Server configuration:
#' `dsomop.safe_numeric_grids` must contain an exact entry for the requested
#' table, column, concept scope and number of bins. Its range and breaks must be
#' fixed from public clinical knowledge or governance policy before inspecting
#' the protected data. Configuring observed minima, maxima or quantiles as a
#' supposedly public grid would defeat this contract. Winsorization bounds each
#' person's contribution for bin support; it does not modify the source table.
#'
#' @param handle CDM handle
#' @param table Character; table name
#' @param column Character; numeric column name
#' @param concept_id Integer or NULL; concept filter
#' @param n_bins Integer; target number of bins (default 10)
#' @param concept_col Character or NULL; reviewed concept column used to scope
#'   `concept_id`. The table's domain concept column is used by default.
#' @return List with public breaks, released person counts, the session scope
#'   contract, and public grid/clipping metadata.
#' @keywords internal
.profileSafeCutpoints <- function(handle, table, column, concept_id = NULL,
                                   n_bins = 10L, concept_col = NULL) {
  table <- tolower(.validateIdentifier(table, "table"))
  column <- tolower(.validateIdentifier(column, "column"))
  bp <- .buildBlueprint(handle)
  settings <- .omopDisclosureSettings()

  tbl_row <- bp$tables[bp$tables$table_name == table & bp$tables$present_in_db, ,
                       drop = FALSE]
  if (nrow(tbl_row) == 0) stop("Table '", table, "' not found.", call. = FALSE)

  qualified <- tbl_row$qualified_name[1]
  col_df <- bp$columns[[table]]
  tbl_cols <- col_df$column_name
  has_person <- .profilerHasReviewedPersonScope(bp, table)

  .profilerColumnInfo(bp, table, column, require_numeric = TRUE)

  n_bins_numeric <- suppressWarnings(as.numeric(n_bins))
  n_bins_integer <- suppressWarnings(as.integer(n_bins))
  if (length(n_bins) != 1L || length(n_bins_numeric) != 1L ||
      !is.finite(n_bins_numeric) || length(n_bins_integer) != 1L ||
      is.na(n_bins_integer) || n_bins_numeric != n_bins_integer ||
      n_bins_integer < 2L || n_bins_integer > 100L) {
    stop("n_bins must be one integer between 2 and 100.", call. = FALSE)
  }
  n_bins <- n_bins_integer

  if (!has_person) {
    stop("Safe cutpoints require a person-bearing OMOP table.", call. = FALSE)
  }

  # Build WHERE clauses. concept_col defaults to the domain concept but may
  # override to scope by unit_concept_id / *_type_concept_id / value_as_concept_id.
  where_parts <- paste0("t.", column, " IS NOT NULL")
  scope_col <- NULL
  if (!is.null(concept_id)) {
    concept_num <- suppressWarnings(as.numeric(concept_id))
    concept_int <- suppressWarnings(as.integer(concept_id))
    if (length(concept_id) != 1L || length(concept_num) != 1L ||
        !is.finite(concept_num) || length(concept_int) != 1L ||
        is.na(concept_int) || concept_num != concept_int) {
      stop("concept_id must be one finite integer.", call. = FALSE)
    }
    concept_id <- concept_int
    scope_col <- .resolveConceptScopeColumn(bp, table, concept_col)
    if (is.null(scope_col)) {
      stop("Table '", table,
           "' has no reviewed concept column for concept_id scoping.",
           call. = FALSE)
    }
    where_parts <- c(where_parts,
                     paste0("t.", scope_col, " = ", concept_id))
  } else if (!is.null(concept_col)) {
    stop("concept_col requires concept_id.", call. = FALSE)
  }
  where_sql <- paste0(" WHERE ", paste(where_parts, collapse = " AND "))
  contract <- list(
    table = table,
    column = column,
    concept_id = concept_id,
    concept_col = scope_col,
    n_bins = n_bins
  )

  # Collapse longitudinal records before computing the distribution. This gives
  # every person exactly one contribution, so a patient with many measurements
  # cannot make a configured grid cell appear well supported by repetition.
  person_value_sql <- paste0(
    "SELECT t.person_id AS person_id, ",
    "AVG(CAST(t.", column, " AS REAL)) AS value ",
    "FROM ", qualified, " AS t", where_sql,
    " GROUP BY t.person_id"
  )
  count_sql <- paste0("SELECT COUNT(*) AS n FROM (", person_value_sql,
                      ") AS person_values")
  n_total <- .executeQuery(handle, .renderSql(handle, count_sql))$n[1]
  .assertMinPersons(n_persons = n_total)

  if (is.na(n_total) || n_total < as.integer(settings$nfilter_tab %||% 3L)) {
    stop("Disclosive: operation blocked - insufficient individuals for ",
         "a numeric distribution.", call. = FALSE)
  }

  # The released edges come exclusively from a configured public grid.
  grid <- .configuredSafeNumericGrid(
    table, column, concept_id, scope_col, n_bins,
    domain_concept_col = .getDomainConceptColumn(bp, table)
  )
  breaks <- grid$breaks
  lower_literal <- .quoteLiteral(grid$lower, handle)
  upper_literal <- .quoteLiteral(grid$upper, handle)
  clipped_value_sql <- paste0(
    "SELECT raw_values.person_id AS person_id, CASE ",
    "WHEN raw_values.value < ", lower_literal, " THEN ", lower_literal, " ",
    "WHEN raw_values.value > ", upper_literal, " THEN ", upper_literal, " ",
    "ELSE raw_values.value END AS value FROM (", person_value_sql,
    ") AS raw_values"
  )

  # Compute counts per bin
  n_result_bins <- length(breaks) - 1L
  counts <- numeric(n_result_bins)

  for (i in seq_len(n_result_bins)) {
    lo <- breaks[i]
    hi <- breaks[i + 1L]
    op <- if (i == n_result_bins) " <= " else " < "
    bin_sql <- paste0(
      "SELECT COUNT(*) AS n FROM (", clipped_value_sql, ") AS person_values",
      " WHERE person_values.value >= ", .quoteLiteral(lo, handle),
      " AND person_values.value", op, .quoteLiteral(hi, handle)
    )
    cnt <- tryCatch(.executeQuery(handle, .renderSql(handle, bin_sql))$n[1],
                    error = function(e) NA_real_)
    counts[i] <- as.numeric(cnt)
  }

  # Never merge or omit bins based on protected counts: that would make the
  # returned edge set itself data-dependent. Fail closed unless the complete
  # configured grid is supported.
  min_cell <- settings$nfilter_tab
  if (anyNA(counts) || sum(counts) != as.numeric(n_total) ||
      any(counts > 0 & counts < min_cell)) {
    stop("Disclosive: configured public numeric grid is not supported by ",
         "enough individuals in every bin.", call. = FALSE)
  }
  counts <- as.numeric(counts)

  grid_metadata <- list(
    lower = grid$lower, upper = grid$upper,
    clipping = grid$clipping, source = "server_configured_public_grid"
  )
  .rememberSafeNumericBins(handle, contract, breaks, grid = grid_metadata)
  list(breaks = breaks, counts = counts, contract = contract,
       grid = grid_metadata)
}

# --- Exploration Profiling ---


#' Aggregate concept prevalence for ONE clinical table (engine)
#'
#' Shared core used by single-table and global prevalence. It reads all concept
#' cells and applies whole-table support checks before the caller decorates,
#' ranks or paginates them. Counts remain exact, with concept identifiers as
#' stable tie breakers. The scoped distinct-person population is also checked.
#'
#' @keywords internal
.prevalenceOneTable <- function(handle, bp, table, concept_col, metric,
                                 limit, offset, cohort_table, window,
                                 gate = TRUE) {
  tbl_row <- bp$tables[bp$tables$table_name == table & bp$tables$present_in_db, ,
                       drop = FALSE]
  if (nrow(tbl_row) == 0) return(NULL)
  qualified <- tbl_row$qualified_name[1]
  col_df <- bp$columns[[table]]
  tbl_cols <- col_df$column_name
  has_person <- .profilerHasReviewedPersonScope(
    bp, table, cohort_table = cohort_table
  )

  if (is.null(concept_col)) {
    concept_col <- .getDomainConceptColumn(bp, table)
    if (is.null(concept_col)) return(NULL)
  }
  if (!concept_col %in% tbl_cols) return(NULL)

  # FROM / cohort join / window (same shape as the legacy single-table path).
  from_clause <- paste0(qualified, " AS t")
  if (!is.null(cohort_table) && has_person) {
    cohort_table <- .validateIdentifier(cohort_table, "cohort_table")
    from_clause <- paste0(from_clause,
                          " INNER JOIN (SELECT DISTINCT subject_id FROM ",
                          cohort_table, ") AS coh",
                          " ON t.person_id = coh.subject_id")
  }
  where_parts <- character(0)
  if (!is.null(window)) {
    if (!is.list(window)) {
      stop("window must be a list with optional start/end dates.", call. = FALSE)
    }
    window <- .validateAggregateDateBounds(window$start, window$end,
                                  "profiling window")
    date_col <- .getDateColumn(bp, table)
    if (!is.null(date_col)) {
      if (!is.null(window$start)) {
        where_parts <- c(where_parts,
                         paste0("t.", date_col, " >= ",
                                .quoteLiteral(window$start, handle)))
      }
      if (!is.null(window$end)) {
        where_parts <- c(where_parts,
                         paste0("t.", date_col, " <= ",
                                .quoteLiteral(window$end, handle)))
      }
    }
  }
  where_sql <- if (length(where_parts) > 0) {
    paste0(" WHERE ", paste(where_parts, collapse = " AND "))
  } else ""

  # Per-table population gate on the SCOPED population (fail-closed).
  if (gate && has_person) {
    pc_sql <- paste0("SELECT COUNT(DISTINCT t.person_id) AS n FROM ",
                     from_clause, where_sql)
    n_total_persons <- .executeQuery(handle, .renderSql(handle, pc_sql))$n[1]
    .assertMinPersons(n_persons = n_total_persons)
  }

  settings <- .omopDisclosureSettings()
  order_col <- if (metric == "persons") "n_persons" else "n_records"
  person_count_expr <- "COUNT(DISTINCT t.person_id)"
  record_count_expr <- "COUNT(*)"
  if (has_person) {
    select_expr <- paste0(
      "SELECT t.", concept_col, " AS concept_id, ",
      person_count_expr, " AS n_persons, ",
      record_count_expr, " AS n_records")
  } else {
    order_col <- "n_records"
    select_expr <- paste0(
      "SELECT t.", concept_col, " AS concept_id, ",
      record_count_expr, " AS n_records")
  }
  support_expr <- if (order_col == "n_persons") {
    person_count_expr
  } else {
    record_count_expr
  }
  released_support_expr <- support_expr
  having_sql <- ""

  sql <- paste0(
    select_expr,
    " FROM ", from_clause,
    where_sql,
    " GROUP BY t.", concept_col,
    having_sql,
    " ORDER BY ", released_support_expr, " DESC, ",
    "CASE WHEN t.", concept_col, " IS NULL THEN 1 ELSE 0 END ASC, ",
    "t.", concept_col, " ASC")


  translated <- .renderSql(handle, sql)
  result <- .executeQuery(handle, translated)
  result <- .categorySupportGate(result, if (has_person) "n_persons" else "n_records")
  if (nrow(result) == 0) return(NULL)
  if (!"n_persons" %in% names(result)) result$n_persons <- NA_real_
  result$source_table <- table
  result
}

#' Get top concepts in a table by person count or record count
#'
#' @param handle CDM handle
#' @param table Character; table name. Ignored when \code{global = TRUE}.
#' @param concept_col Character; concept column name (NULL = auto-detect)
#' @param metric Character; "persons" or "records"
#' @param top_n Integer; page size (number of top concepts to return)
#' @param cohort_table Character; cohort temp table name for filtering (NULL)
#' @param window List with start and end dates for filtering (NULL)
#' @param offset Integer; number of leading concepts to skip (pagination). The
#'   page is \code{[offset+1 .. offset+top_n]} of the descending-prevalence
#'   ranking; lift the legacy 500-row hard cap by walking pages.
#' @param global Logical; when TRUE, rank concepts across ALL clinical tables
#'   (every table with a domain concept column), person-gated per table and
#'   suppressed over the merged set, rather than a single table.
#' @return Data frame with concept_id, concept_name, n_persons, n_records (plus
#'   source_table when \code{global = TRUE}).
#' @keywords internal
.profileConceptPrevalence <- function(handle, table, concept_col = NULL,
                                       metric = "persons", top_n = 50L,
                                       cohort_table = NULL, window = NULL,
                                       offset = 0L, global = FALSE) {
  bp <- .buildBlueprint(handle)
  settings <- .omopDisclosureSettings()
  metric <- match.arg(metric, c("persons", "records"))
  effective_top_n <- min(as.integer(top_n), 500L)
  offset <- max(as.integer(offset %||% 0L), 0L)

  if (!is.null(cohort_table)) {
    cohort_table <- .validateIdentifier(cohort_table, "cohort_table")
  }

  # --- GLOBAL mode: rank across all clinical (person-bearing CDM) tables ------
  # Each table is gated and paged independently, then the union is re-ranked and
  # the requested page is taken. To make the global page correct we must pull
  # enough rows per table to cover offset+top_n of the merged ranking, so we read
  # the top (offset+top_n) of EACH table (still bounded), merge, re-rank, slice.
  if (isTRUE(global)) {
    clinical <- bp$tables[bp$tables$present_in_db & bp$tables$has_person_id &
                            bp$tables$schema_category == "CDM", , drop = FALSE]
    page_each <- min(offset + effective_top_n, 500L)
    parts <- list()
    for (tn in clinical$table_name) {
      cc <- .getDomainConceptColumn(bp, tn)
      if (is.null(cc)) next
      one <- tryCatch(
        .prevalenceOneTable(handle, bp, tn, cc, metric,
                            limit = page_each, offset = 0L,
                            cohort_table = cohort_table, window = window,
                            gate = TRUE),
        error = function(e) NULL)  # a too-small table is omitted, not fatal
      if (!is.null(one)) parts[[tn]] <- one
    }
    if (length(parts) == 0) {
      return(data.frame(concept_id = integer(0), concept_name = character(0),
                        n_persons = numeric(0), n_records = numeric(0),
                        source_table = character(0), stringsAsFactors = FALSE))
    }
    result <- do.call(rbind, parts)
    # Suppress small cells over the MERGED set (drops rows), then re-rank + page.
    result <- .suppressSmallCounts(result, c("n_persons", "n_records"))
    if (nrow(result) == 0) {
      return(data.frame(concept_id = integer(0), concept_name = character(0),
                        n_persons = numeric(0), n_records = numeric(0),
                        source_table = character(0), stringsAsFactors = FALSE))
    }
    ord_col <- if (metric == "persons") "n_persons" else "n_records"
    result <- .omopCountTopN(
      result, support_cols = ord_col,
      top_n = min(nrow(result), offset + effective_top_n),
      key_cols = c("source_table", "concept_id")
    )
    take <- seq_len(min(nrow(result), effective_top_n)) + offset
    take <- take[take <= nrow(result)]
    result <- result[take, , drop = FALSE]
    rownames(result) <- NULL
    return(.decoratePrevalence(handle, result, include_source = TRUE))
  }

  # --- Single-table mode -----------------------------------------------------
  table <- tolower(.validateIdentifier(table, "table"))
  tbl_row <- bp$tables[bp$tables$table_name == table & bp$tables$present_in_db, ,
                       drop = FALSE]
  if (nrow(tbl_row) == 0) stop("Table '", table, "' not found.", call. = FALSE)
  col_df <- bp$columns[[table]]
  tbl_cols <- col_df$column_name

  concept_col <- .resolveConceptScopeColumn(bp, table, concept_col)
  if (is.null(concept_col)) {
    stop("No releasable concept column found for table '", table,
         "'.", call. = FALSE)
  }

  result <- .prevalenceOneTable(handle, bp, table, concept_col, metric,
                                limit = effective_top_n, offset = offset,
                                cohort_table = cohort_table, window = window,
                                gate = TRUE)
  if (is.null(result) || nrow(result) == 0) {
    return(data.frame(concept_id = integer(0), concept_name = character(0),
                      n_persons = numeric(0), n_records = numeric(0),
                      stringsAsFactors = FALSE))
  }
  result$source_table <- NULL

  # Suppress small counts (drops rows)
  result <- .suppressSmallCounts(result, c("n_persons", "n_records"))

  .decoratePrevalence(handle, result, include_source = FALSE)
}

#' Decorate a prevalence aggregate with concept names + fix column order
#'
#' Shared tail of \code{\link{.profileConceptPrevalence}} for both single-table
#' and global modes: looks up human-readable concept names from the vocabulary
#' and returns the canonical column order. \code{include_source} keeps the
#' \code{source_table} column for global runs.
#'
#' @keywords internal
.decoratePrevalence <- function(handle, result, include_source = FALSE) {
  if (is.null(result) || nrow(result) == 0) {
    base <- data.frame(concept_id = integer(0), concept_name = character(0),
                       n_persons = numeric(0), n_records = numeric(0),
                       stringsAsFactors = FALSE)
    if (include_source) base$source_table <- character(0)
    return(base)
  }
  concept_ids <- result$concept_id[!is.na(result$concept_id)]
  if (length(concept_ids) > 0) {
    concepts <- tryCatch(
      .vocabLookupConcepts(handle, concept_ids),
      error = function(e) data.frame(concept_id = integer(0),
                                      concept_name = character(0),
                                      stringsAsFactors = FALSE)
    )
    if (nrow(concepts) > 0) {
      concept_map <- stats::setNames(concepts$concept_name,
                                      .conceptIdKey(concepts$concept_id))
      result$concept_name <- concept_map[.conceptIdKey(result$concept_id)]
      result$concept_name[is.na(result$concept_name)] <- ""
    } else {
      result$concept_name <- ""
    }
  } else {
    result$concept_name <- ""
  }

  # Global prevalence can legitimately repeat an ID in different tables.
  groups <- if (include_source) split(seq_len(nrow(result)), result$source_table) else
    list(seq_len(nrow(result)))
  for (rows in groups) {
    if (anyDuplicated(.conceptIdKey(result$concept_id[rows]))) {
      result$concept_name[rows] <- .profileDistinctConceptLabels(
        result$concept_name[rows], result$concept_id[rows])
    }
  }

  out_cols <- intersect(
    c("concept_id", "concept_name", "n_persons", "n_records",
      if (include_source) "source_table"),
    names(result))
  out <- result[, out_cols, drop = FALSE]
  rownames(out) <- NULL



  for (cc in intersect(c("n_persons", "n_records"), names(out))) {
    out[[cc]] <- as.numeric(out[[cc]])
  }
  out
}

#' Get a dsBase anonymised numeric range
#'
#' Uses rangeDS for a standalone range, or histogramDS1 for the first pass
#' of histogram pooling. Both use the dsBase methods and datashield.seed.
#'
#' @param handle CDM handle
#' @param table Character; table name
#' @param value_col Character; numeric column name
#' @param cohort_table Character; cohort temp table name (NULL)
#' @param window List with start/end dates (NULL)
#' @param concept_id Integer or NULL; optional concept scope.
#' @param concept_col Character or NULL; concept column for that scope.
#' @param unit Distribution unit. \code{"person"} (default) contributes one
#'   within-person mean; \code{"record"} is allowed only for a 1:1 relation.
#' @param histogram Use histogramDS1 rather than rangeDS.
#' @param method,k,noise The dsBase histogram method and options.
#' @return List with lower, upper and n_total
#' @keywords internal
.profileNumericRange <- function(handle, table, value_col,
                                  cohort_table = NULL, window = NULL,
                                  concept_id = NULL, concept_col = NULL,
                                  unit = "person", histogram = FALSE,
                                  method = "smallCellsRule", k = 3L, noise = 0.25) {
  table <- tolower(.validateIdentifier(table, "table"))
  value_col <- tolower(.validateIdentifier(value_col, "column"))
  bp <- .buildBlueprint(handle)

  tbl_row <- bp$tables[bp$tables$table_name == table & bp$tables$present_in_db, ,
                       drop = FALSE]
  if (nrow(tbl_row) == 0) stop("Table '", table, "' not found.", call. = FALSE)

  qualified <- tbl_row$qualified_name[1]
  col_df <- bp$columns[[table]]
  tbl_cols <- col_df$column_name
  has_person <- .profilerHasReviewedPersonScope(
    bp, table, cohort_table = cohort_table
  )

  .profilerColumnInfo(bp, table, value_col, require_numeric = TRUE)

  from_clause <- paste0(qualified, " AS t")
  where_parts <- paste0("t.", value_col, " IS NOT NULL")

  if (!is.null(cohort_table) && has_person) {
    cohort_table <- .validateIdentifier(cohort_table, "cohort_table")
    from_clause <- paste0(from_clause,
                          " INNER JOIN (SELECT DISTINCT subject_id FROM ",
                          cohort_table, ") AS coh",
                          " ON t.person_id = coh.subject_id")
  }

  if (!is.null(window)) {
    if (!is.list(window)) {
      stop("window must be a list with optional start/end dates.", call. = FALSE)
    }
    window <- .validateAggregateDateBounds(window$start, window$end,
                                  "profiling window")
    date_col <- .getDateColumn(bp, table)
    if (!is.null(date_col)) {
      if (!is.null(window$start)) {
        where_parts <- c(where_parts,
                         paste0("t.", date_col, " >= ",
                                .quoteLiteral(window$start, handle)))
      }
      if (!is.null(window$end)) {
        where_parts <- c(where_parts,
                         paste0("t.", date_col, " <= ",
                                .quoteLiteral(window$end, handle)))
      }
    }
  }

  # Optional concept scope: restrict to one concept of this table. concept_col
  # defaults to the domain concept but may override to scope by unit_concept_id /
  # *_type_concept_id / value_as_concept_id.
  if (!is.null(concept_id)) {
    ccol <- .resolveConceptScopeColumn(bp, table, concept_col)
    if (is.null(ccol)) {
      stop("Table '", table, "' has no concept column to scope by.",
           call. = FALSE)
    }
    where_parts <- c(where_parts,
                     paste0("t.", ccol, " = ", as.integer(concept_id)))
  }

  where_sql <- paste0(" WHERE ", paste(where_parts, collapse = " AND "))

  # Fail-closed distinct-person gate over the scoped relation: a value range is
  # disclosive when it describes < nfilter_subset PEOPLE, regardless of how many
  # records they contribute (one person with many measurements must not leak).
  .assertNumericDistPersons(handle, from_clause, where_sql, tbl_cols)

  distribution_sql <- .numericDistributionSql(
    handle, from_clause, where_sql, value_col, tbl_cols, unit = unit)
  values <- .executeQuery(handle, .renderSql(handle, distribution_sql))$value
  values <- values[is.finite(values)]
  method <- match.arg(method, c("smallCellsRule", "deterministic", "probabilistic"))
  if (!is.logical(histogram) || length(histogram) != 1L || is.na(histogram))
    stop("histogram must be TRUE or FALSE.", call. = FALSE)
  if (length(values) < max(.omopDisclosureSettings()$nfilter_tab, .omopDisclosureSettings()$nfilter_subset))
    return(list(lower = NA_real_, upper = NA_real_, n_total = NA_real_))
  bounds <- if (histogram) .omopDsBaseCall("histogramDS1", values,
    match(method, c("smallCellsRule", "deterministic", "probabilistic")), k, noise) else .omopDsBaseRange(values)
  list(lower = unname(bounds[1L]), upper = unname(bounds[2L]), n_total = length(values))
}

#' Compute a safe histogram with suppressed low-count bins
#'
#' @param handle CDM handle
#' @param table Character; table name
#' @param value_col Character; numeric column name
#' @param bins Integer; number of bins
#' @param cohort_table Character; cohort temp table name (NULL)
#' @param window List with start/end dates (NULL)
#' @param breaks Numeric vector; shared bin edges from two-pass pooling (NULL = compute locally)
#' @param unit Distribution unit. \code{"person"} (default) contributes one
#'   within-person mean; \code{"record"} is allowed only for a 1:1 relation.
#' @return Data frame with bin_start, bin_end, count, suppressed
#' @param method dsBase histogram method: smallCellsRule (default), deterministic,
#'   or probabilistic.
#' @param k Neighbour count for deterministic anonymisation (default 3).
#' @param noise Noise variance multiplier for probabilistic anonymisation (default 0.25).
#' @param shared_range Optional common lower/upper bounds from histogramDS1.
#' @keywords internal
.profileNumericHistogram <- function(handle, table, value_col,
                                      bins = 10L, cohort_table = NULL,
                                      window = NULL, breaks = NULL,
                                      concept_id = NULL, concept_col = NULL,
                                      unit = "person", method = "smallCellsRule", k = 3L, noise = 0.25, shared_range = NULL) {
  table <- tolower(.validateIdentifier(table, "table"))
  value_col <- tolower(.validateIdentifier(value_col, "column"))

  bins_numeric <- suppressWarnings(as.numeric(bins))
  bins_integer <- suppressWarnings(as.integer(bins))
  if (length(bins) != 1L || length(bins_numeric) != 1L ||
      !is.finite(bins_numeric) || length(bins_integer) != 1L ||
      is.na(bins_integer) || bins_numeric != bins_integer ||
      bins_integer < 1L) {
    stop("bins must be one integer greater than zero.", call. = FALSE)
  }
  bins <- bins_integer

  if (!is.null(breaks)) {
    raw_breaks <- unlist(breaks, use.names = FALSE)
    numeric_breaks <- suppressWarnings(as.numeric(raw_breaks))
    if (length(raw_breaks) < 2L ||
        length(numeric_breaks) != length(raw_breaks) ||
        any(!is.finite(numeric_breaks)) || any(diff(numeric_breaks) <= 0)) {
      stop("breaks must contain at least two finite, strictly increasing numeric ",
           "values.", call. = FALSE)
    }
    # From this point only validated numeric values reach SQL interpolation.
    breaks <- numeric_breaks
  }

  bp <- .buildBlueprint(handle)
  settings <- .omopDisclosureSettings()

  tbl_row <- bp$tables[bp$tables$table_name == table & bp$tables$present_in_db, ,
                       drop = FALSE]
  if (nrow(tbl_row) == 0) stop("Table '", table, "' not found.", call. = FALSE)

  qualified <- tbl_row$qualified_name[1]
  col_df <- bp$columns[[table]]
  tbl_cols <- col_df$column_name
  has_person <- .profilerHasReviewedPersonScope(
    bp, table, cohort_table = cohort_table
  )

  .profilerColumnInfo(bp, table, value_col, require_numeric = TRUE)

  # Build FROM / WHERE clauses
  from_clause <- paste0(qualified, " AS t")
  where_parts <- paste0("t.", value_col, " IS NOT NULL")

  if (!is.null(cohort_table) && has_person) {
    cohort_table <- .validateIdentifier(cohort_table, "cohort_table")
    from_clause <- paste0(from_clause,
                          " INNER JOIN (SELECT DISTINCT subject_id FROM ",
                          cohort_table, ") AS coh",
                          " ON t.person_id = coh.subject_id")
  }

  if (!is.null(window)) {
    if (!is.list(window)) {
      stop("window must be a list with optional start/end dates.", call. = FALSE)
    }
    window <- .validateAggregateDateBounds(window$start, window$end,
                                  "profiling window")
    date_col <- .getDateColumn(bp, table)
    if (!is.null(date_col)) {
      if (!is.null(window$start)) {
        where_parts <- c(where_parts,
                         paste0("t.", date_col, " >= ",
                                .quoteLiteral(window$start, handle)))
      }
      if (!is.null(window$end)) {
        where_parts <- c(where_parts,
                         paste0("t.", date_col, " <= ",
                                .quoteLiteral(window$end, handle)))
      }
    }
  }

  # Optional concept scope: restrict to one concept of this table. concept_col
  # defaults to the domain concept but may override to scope by unit_concept_id /
  # *_type_concept_id / value_as_concept_id.
  if (!is.null(concept_id)) {
    ccol <- .resolveConceptScopeColumn(bp, table, concept_col)
    if (is.null(ccol)) {
      stop("Table '", table, "' has no concept column to scope by.",
           call. = FALSE)
    }
    where_parts <- c(where_parts,
                     paste0("t.", ccol, " = ", as.integer(concept_id)))
  }

  where_sql <- paste0(" WHERE ", paste(where_parts, collapse = " AND "))

  # Fail-closed distinct-person gate over the scoped relation: a histogram (its
  # bin counts AND bin edges) is disclosive when it describes < nfilter_subset
  # PEOPLE, no matter how many records they contribute.
  .assertNumericDistPersons(handle, from_clause, where_sql, tbl_cols)

  distribution_sql <- .numericDistributionSql(
    handle, from_clause, where_sql, value_col, tbl_cols, unit = unit)
  values <- .executeQuery(handle, .renderSql(handle, distribution_sql))$value
  .omopDsBaseHistogram(values, bins = bins, breaks = breaks, method = method, k = k, noise = noise, shared_range = shared_range)
}

#' Compute quantiles at specified probabilities
#'
#' @param handle CDM handle
#' @param table Character; table name
#' @param value_col Character; numeric column name
#' @param probs Numeric vector; probabilities
#' @param cohort_table Character; cohort temp table name (NULL)
#' @param window List with start/end dates (NULL)
#' @param rounding Retained for call compatibility; dsBase quantiles are unrounded.
#' @param concept_id Integer or NULL; restrict to rows of this concept
#' @param unit Distribution unit. \code{"person"} (default) contributes one
#'   within-person mean; \code{"record"} is allowed only for a 1:1 relation.
#' @return Data frame with probability, value and released person count
#' @keywords internal
.profileNumericQuantiles <- function(handle, table, value_col,
                                      probs = c(0.05, 0.25, 0.5, 0.75, 0.95),
                                      cohort_table = NULL, window = NULL,
                                      rounding = 2L, concept_id = NULL,
                                      concept_col = NULL, unit = "person") {
  table <- tolower(.validateIdentifier(table, "table"))
  value_col <- tolower(.validateIdentifier(value_col, "column"))

  # Bound both tail reach and query multiplicity. Clamping malformed/extreme
  # requests would silently create duplicate queries and still reveal that an
  # extreme was requested; reject them fail-closed instead.
  probs_numeric <- suppressWarnings(as.numeric(probs))
  if (length(probs) < 1L || length(probs) > 7L ||
      length(probs_numeric) != length(probs) ||
      any(!is.finite(probs_numeric)) || any(probs_numeric < 0.05) ||
      any(probs_numeric > 0.95) || any(!probs_numeric %in% .omopDsBaseProbabilities()) || anyDuplicated(probs_numeric)) {
    stop("probs must use the fixed dsBase quantileMeanDS probabilities; between ",
         "0.05 and 0.95.", call. = FALSE)
  }
  probs <- probs_numeric
  bp <- .buildBlueprint(handle)
  settings <- .omopDisclosureSettings()

  tbl_row <- bp$tables[bp$tables$table_name == table & bp$tables$present_in_db, ,
                       drop = FALSE]
  if (nrow(tbl_row) == 0) stop("Table '", table, "' not found.", call. = FALSE)

  qualified <- tbl_row$qualified_name[1]
  col_df <- bp$columns[[table]]
  tbl_cols <- col_df$column_name
  has_person <- .profilerHasReviewedPersonScope(
    bp, table, cohort_table = cohort_table
  )

  .profilerColumnInfo(bp, table, value_col, require_numeric = TRUE)

  rounding_numeric <- suppressWarnings(as.numeric(rounding))
  rounding_integer <- suppressWarnings(as.integer(rounding))
  if (length(rounding) != 1L || length(rounding_numeric) != 1L ||
      !is.finite(rounding_numeric) || length(rounding_integer) != 1L ||
      is.na(rounding_integer) || rounding_numeric != rounding_integer ||
      rounding_integer < 0L || rounding_integer > 4L) {
    stop("rounding must be one integer between 0 and 4.", call. = FALSE)
  }
  rounding <- rounding_integer

  # Build FROM / WHERE clauses
  from_clause <- paste0(qualified, " AS t")
  where_parts <- paste0("t.", value_col, " IS NOT NULL")

  if (!is.null(cohort_table) && has_person) {
    cohort_table <- .validateIdentifier(cohort_table, "cohort_table")
    from_clause <- paste0(from_clause,
                          " INNER JOIN (SELECT DISTINCT subject_id FROM ",
                          cohort_table, ") AS coh",
                          " ON t.person_id = coh.subject_id")
  }

  if (!is.null(window)) {
    if (!is.list(window)) {
      stop("window must be a list with optional start/end dates.", call. = FALSE)
    }
    window <- .validateAggregateDateBounds(window$start, window$end,
                                  "profiling window")
    date_col <- .getDateColumn(bp, table)
    if (!is.null(date_col)) {
      if (!is.null(window$start)) {
        where_parts <- c(where_parts,
                         paste0("t.", date_col, " >= ",
                                .quoteLiteral(window$start, handle)))
      }
      if (!is.null(window$end)) {
        where_parts <- c(where_parts,
                         paste0("t.", date_col, " <= ",
                                .quoteLiteral(window$end, handle)))
      }
    }
  }

  # Optional concept scope: restrict to one concept of this table. concept_col
  # defaults to the domain concept but may override to scope by unit_concept_id /
  # *_type_concept_id / value_as_concept_id.
  if (!is.null(concept_id)) {
    ccol <- .resolveConceptScopeColumn(bp, table, concept_col)
    if (is.null(ccol)) {
      stop("Table '", table, "' has no concept column to scope by.",
           call. = FALSE)
    }
    where_parts <- c(where_parts,
                     paste0("t.", ccol, " = ", as.integer(concept_id)))
  }

  where_sql <- paste0(" WHERE ", paste(where_parts, collapse = " AND "))

  # Fail-closed distinct-person gate over the scoped relation: quantiles are
  # disclosive when they describe < nfilter_subset PEOPLE, no matter how many
  # records they contribute (the record-count gate below is necessary but not
  # sufficient - one person with many values would otherwise pass it).
  .assertNumericDistPersons(handle, from_clause, where_sql, tbl_cols)

  distribution_sql <- .numericDistributionSql(
    handle, from_clause, where_sql, value_col, tbl_cols, unit = unit)
  values <- .executeQuery(handle, .renderSql(handle, distribution_sql))$value
  values <- values[is.finite(values)]
  quantiles <- .omopDsBaseQuantiles(values, probs)
  if (length(values) < max(.omopDisclosureSettings()$nfilter_tab, .omopDisclosureSettings()$nfilter_subset))
    return(data.frame(probability = numeric(), value = numeric(), count = numeric()))
  data.frame(probability = probs, value = quantiles, count = length(values))
}

#' Count records by time bin (year, quarter, month)
#'
#' @param handle CDM handle
#' @param table Character; table name
#' @param date_col Character; date column (NULL = auto-detect)
#' @param granularity Character; "year", "quarter", or "month"
#' @param cohort_table Character; cohort temp table name (NULL)
#' @param window List with start/end dates (NULL)
#' @param concept_id Integer or NULL; optional concept scope.
#' @param concept_col Character or NULL; concept column for that scope.
#' @return Data frame with period, released n_records and, for person-bearing
#'   tables, released n_persons. Unsafe periods are omitted.
#' @keywords internal
.profileDateCounts <- function(handle, table, date_col = NULL,
                                granularity = "year", cohort_table = NULL,
                                window = NULL, concept_id = NULL,
                                concept_col = NULL) {
  table <- tolower(.validateIdentifier(table, "table"))
  bp <- .buildBlueprint(handle)
  settings <- .omopDisclosureSettings()

  tbl_row <- bp$tables[bp$tables$table_name == table & bp$tables$present_in_db, ,
                       drop = FALSE]
  if (nrow(tbl_row) == 0) stop("Table '", table, "' not found.", call. = FALSE)

  qualified <- tbl_row$qualified_name[1]
  col_df <- bp$columns[[table]]
  tbl_cols <- col_df$column_name
  has_person <- .profilerHasReviewedPersonScope(
    bp, table, cohort_table = cohort_table
  )

  # Auto-detect date column if not provided
  if (is.null(date_col)) {
    date_col <- .getDateColumn(bp, table)
    if (is.null(date_col)) {
      stop("No date column found for table '", table,
           "'. Provide date_col explicitly.", call. = FALSE)
    }
  } else {
    date_col <- tolower(.validateIdentifier(date_col, "column"))
  }

  if (!date_col %in% tbl_cols) {
    stop("Column '", date_col, "' not found in '", table, "'.", call. = FALSE)
  }
  date_info <- .profilerColumnInfo(bp, table, date_col)
  if (!isTRUE(date_info$row$is_date[1])) {
    stop("Column '", date_col, "' is not a declared OMOP date field.",
         call. = FALSE)
  }

  granularity <- match.arg(granularity, c("year", "quarter", "month"))

  # Build date extraction expression based on dialect
  if (handle$target_dialect == "sqlite") {
    quarter_number <- .omopFloorDivideSql(
      paste0("CAST(strftime('%m', t.", date_col, ") AS INTEGER) + 2"),
      3L
    )
    date_expr <- switch(granularity,
      "year"    = paste0("strftime('%Y', t.", date_col, ")"),
      "quarter" = paste0("strftime('%Y', t.", date_col, ") || '-Q' || ",
                         quarter_number),
      "month"   = paste0("strftime('%Y-%m', t.", date_col, ")")
    )
  } else if (handle$target_dialect == "mysql") {
    date_expr <- switch(granularity,
      "year"    = paste0("CAST(YEAR(t.", date_col, ") AS CHAR)"),
      "quarter" = paste0("CONCAT(YEAR(t.", date_col, "), '-Q', QUARTER(t.", date_col, "))"),
      "month"   = paste0("DATE_FORMAT(t.", date_col, ", '%Y-%m')")
    )
  } else if (handle$target_dialect == "sql server") {
    date_expr <- switch(granularity,
      "year" = paste0("CAST(YEAR(t.", date_col, ") AS VARCHAR(4))"),
      "quarter" = paste0("CONCAT(YEAR(t.", date_col,
                         "), '-Q', DATEPART(quarter, t.", date_col, "))"),
      "month" = paste0("CONCAT(YEAR(t.", date_col,
                       "), '-', RIGHT('0' + CAST(MONTH(t.", date_col,
                       ") AS VARCHAR(2)), 2))")
    )
  } else {
    # PostgreSQL and other dialects: use EXTRACT
    date_expr <- switch(granularity,
      "year"    = paste0("CAST(EXTRACT(YEAR FROM t.", date_col, ") AS VARCHAR)"),
      "quarter" = paste0("CAST(EXTRACT(YEAR FROM t.", date_col, ") AS VARCHAR) || '-Q' || ",
                         "CAST(EXTRACT(QUARTER FROM t.", date_col, ") AS VARCHAR)"),
      "month"   = paste0("CAST(EXTRACT(YEAR FROM t.", date_col, ") AS VARCHAR) || '-' || ",
                         "LPAD(CAST(EXTRACT(MONTH FROM t.", date_col, ") AS VARCHAR), 2, '0')")
    )
  }

  # Build FROM / WHERE clauses
  from_clause <- paste0(qualified, " AS t")
  where_parts <- paste0("t.", date_col, " IS NOT NULL")

  if (!is.null(cohort_table) && has_person) {
    cohort_table <- .validateIdentifier(cohort_table, "cohort_table")
    from_clause <- paste0(from_clause,
                          " INNER JOIN (SELECT DISTINCT subject_id FROM ",
                          cohort_table, ") AS coh",
                          " ON t.person_id = coh.subject_id")
  }

  if (!is.null(window)) {
    if (!is.list(window)) {
      stop("window must be a list with start/end dates.", call. = FALSE)
    }
    if (is.null(window$start) || is.null(window$end)) {
      stop("Date-count windows require both start and end dates.",
           call. = FALSE)
    }
    window <- .validateAggregateDateBounds(window$start, window$end,
                                  "profiling window", granularity = granularity)
    if (!is.null(window$start)) {
      where_parts <- c(where_parts,
                       paste0("t.", date_col, " >= ",
                              .quoteLiteral(window$start, handle)))
    }
    if (!is.null(window$end)) {
      where_parts <- c(where_parts,
                       paste0("t.", date_col, " < ",
                              .quoteLiteral(window$end + 1, handle)))
    }
  }

  if (!is.null(concept_id)) {
    ccol <- .resolveConceptScopeColumn(bp, table, concept_col)
    if (is.null(ccol)) {
      stop("Table '", table, "' has no concept column to scope by.",
           call. = FALSE)
    }
    where_parts <- c(where_parts,
                     paste0("t.", ccol, " = ", as.integer(concept_id)))
  }

  where_sql <- paste0(" WHERE ", paste(where_parts, collapse = " AND "))

  sql <- paste0(
    "SELECT ", date_expr, " AS period, COUNT(*) AS n_records",
    if (has_person) ", COUNT(DISTINCT t.person_id) AS n_persons" else "",
    " FROM ", from_clause,
    where_sql,
    " GROUP BY ", date_expr,
    " ORDER BY period ASC"
  )

  result <- .executeQuery(handle, sql)

  if (nrow(result) == 0) {
    empty <- data.frame(period = character(0), n_records = numeric(0),
                        suppressed = logical(0), stringsAsFactors = FALSE)
    if (has_person) empty$n_persons <- numeric(0)
    return(.dropSuppressed(empty))
  }

  # For person-bearing tables, a period is gated on distinct PEOPLE as well as
  # records. Many longitudinal rows from one person therefore cannot make that
  # period releasable. Only after the exact gates pass are counts released.
  result$suppressed <- FALSE
  count_cols <- c("n_records", if (has_person) "n_persons")
  result <- .suppressSmallCounts(result, count_cols)
  if (nrow(result) > 0L) {
    for (cc in count_cols) {
      result[[cc]] <- as.numeric(result[[cc]])
    }
  }

  .dropSuppressed(result)
}

# --- Concept Drilldown & Locator ---

#' Full drilldown profile for a single concept within a table
#'
#' Returns summary stats, numeric distribution, categorical values, date
#' coverage, and missingness - all disclosure-controlled - for records
#' matching a given concept_id.
#'
#' @param handle CDM handle
#' @param table Character; table name
#' @param concept_id Integer; concept ID to drill into
#' @param concept_col Character; concept column (NULL = auto-detect)
#' @return Named list with summary, numeric_summary, categorical_values,
#'   date_range, missingness (\code{column_name}, \code{missing_rate} and
#'   the released record counts behind it, \code{n_total} and \code{n_missing},
#'   the latter released exactly when the rate is)
#' @keywords internal
.profileConceptDrilldown <- function(handle, table, concept_id,
                                      concept_col = NULL) {
  table <- tolower(.validateIdentifier(table, "table"))
  concept_id <- as.integer(concept_id)
  bp <- .buildBlueprint(handle)
  settings <- .omopDisclosureSettings()

  tbl_row <- bp$tables[bp$tables$table_name == table & bp$tables$present_in_db, ,
                       drop = FALSE]
  if (nrow(tbl_row) == 0) stop("Table '", table, "' not found.", call. = FALSE)

  qualified <- tbl_row$qualified_name[1]
  col_df <- bp$columns[[table]]
  tbl_cols <- col_df$column_name
  has_person <- .profilerHasReviewedPersonScope(bp, table)

  # Resolve the concept column through the single authoritative chokepoint:
  # auto-detect the domain concept when concept_col is NULL, otherwise validate
  # the override fail-closed (rejects blocked / source-value / identifier
  # columns) so it cannot be used as a forbidden WHERE filter below.
  concept_col <- .resolveConceptScopeColumn(bp, table, concept_col)
  if (is.null(concept_col)) {
    stop("No domain concept column found for table '", table,
         "'. Provide concept_col explicitly.", call. = FALSE)
  }

  where_concept <- paste0(concept_col, " = ", concept_id)

  # --- 1. Summary statistics ---

  if (has_person) {
    summary_sql <- paste0(
      "SELECT COUNT(*) AS n_records, ",
      "COUNT(DISTINCT person_id) AS n_persons ",
      "FROM ", qualified,
      " WHERE ", where_concept
    )
  } else {
    summary_sql <- paste0(
      "SELECT COUNT(*) AS n_records ",
      "FROM ", qualified,
      " WHERE ", where_concept
    )
  }
  summary_raw <- .executeQuery(handle, summary_sql)

  n_records <- summary_raw$n_records[1]
  n_persons <- if (has_person) summary_raw$n_persons[1] else NA_real_

  # Disclosure check on persons
  if (has_person) {
    .assertMinPersons(n_persons = n_persons)
  }

  # Suppress small counts
  if (!is.na(n_records) && n_records < settings$nfilter_tab) {
    n_records <- NA_real_
  }
  if (has_person && !is.na(n_persons) && n_persons < settings$nfilter_tab) {
    n_persons <- NA_real_
  }

  # Longitudinal: % persons with >1 record
  pct_persons_multi <- NA_real_
  if (has_person && !is.na(summary_raw$n_persons[1]) &&
      summary_raw$n_persons[1] >= settings$nfilter_tab) {
    multi_sql <- paste0(
      "SELECT COUNT(*) AS n_multi FROM (",
      "SELECT person_id FROM ", qualified,
      " WHERE ", where_concept,
      " GROUP BY person_id HAVING COUNT(*) > 1)"
    )
    n_multi <- tryCatch(.executeQuery(handle, multi_sql)$n_multi[1],
                        error = function(e) NA_real_)
    relation <- .omopCountRelations(data.frame(n_persons = summary_raw$n_persons[1], n_multi = n_multi),
      .omopCoreCountContracts()$omopConceptDrilldownDS)
    groups_safe <- nrow(relation) > 0L && .omopNonzeroSupport(n_multi, settings$nfilter_tab)
    if (groups_safe) {
      multi_released <- as.numeric(n_multi)
      persons_released <- as.numeric(summary_raw$n_persons[1])
      if (persons_released > 0 && (n_multi == 0 || multi_released > 0)) {
        pct_persons_multi <- multi_released / persons_released * 100
      }
    }
  }

  # Look up concept name
  concept_name <- ""
  cinfo <- tryCatch(.vocabLookupConcepts(handle, concept_id),
                    error = function(e) NULL)
  if (!is.null(cinfo) && nrow(cinfo) > 0) {
    concept_name <- cinfo$concept_name[1]
  }

  # Derive ratios from the released exact counts.
  n_records <- as.numeric(n_records)
  if (has_person) n_persons <- as.numeric(n_persons)
  rpm <- if (has_person && !is.na(n_records) && !is.na(n_persons) &&
             n_persons > 0) n_records / n_persons else NA_real_

  summary_out <- list(
    concept_id = concept_id,
    concept_name = concept_name,
    n_records = n_records,
    n_persons = n_persons,
    records_per_person_mean = rpm,
    pct_persons_multi = pct_persons_multi
  )

  # --- 2. Numeric summary (only if value_as_number exists) ---
  numeric_summary <- NULL
  if ("value_as_number" %in% tbl_cols) {
    # Reuse the central person-unit distribution paths. This keeps drilldown
    # semantics identical to the public profilers and prevents repeated records
    # from a few patients from dominating either edges or bin counts.
    quantiles <- tryCatch(
      .profileNumericQuantiles(
        handle, table, "value_as_number",
        concept_id = concept_id, concept_col = concept_col, unit = "person"
      ),
      error = function(e) NULL
    )
    histogram <- tryCatch(
      .profileNumericHistogram(
        handle, table, "value_as_number", bins = 20L,
        concept_id = concept_id, concept_col = concept_col, unit = "person"
      ),
      error = function(e) NULL
    )
    if (!is.null(quantiles) || !is.null(histogram)) {
      numeric_summary <- list(quantiles = quantiles, histogram = histogram)
    }
  }

  # --- 3. Categorical values (only if value_as_concept_id exists) ---
  categorical_values <- NULL
  if ("value_as_concept_id" %in% tbl_cols) {
    has_person_col <- "person_id" %in% tbl_cols
    cat_sql <- paste0(
      "SELECT value_as_concept_id, COUNT(*) AS n",
      if (has_person_col) ", COUNT(DISTINCT person_id) AS n_persons " else " ",
      "FROM ", qualified,
      " WHERE ", where_concept,
      " AND value_as_concept_id IS NOT NULL ",
      "GROUP BY value_as_concept_id"
    )
    cat_result <- tryCatch(.executeQuery(handle, cat_sql),
                           error = function(e) NULL)
    if (!is.null(cat_result)) cat_result <- .categorySupportGate(
      cat_result, if (has_person_col) "n_persons" else "n")

    if (!is.null(cat_result) && nrow(cat_result) > 0) {
      # No level-count gate: only categories passing the distinct-person cell
      # rule are released, with released counts.
      {
        # Require distinct-person support for every nonzero record cell.
        cat_result <- .suppressSmallCounts(
          cat_result, if (has_person_col) "n_persons" else "n")
        cat_result <- .omopCountTopN(
          cat_result, support_cols = "n", top_n = nrow(cat_result),
          key_cols = "value_as_concept_id"
        )
        if (nrow(cat_result) > 0) {

          cat_result$n <- as.numeric(cat_result$n)
          if ("n_persons" %in% names(cat_result)) {
            cat_result$n_persons <- as.numeric(cat_result$n_persons)
          }
        }

        # Decorate with concept names
        cat_ids <- cat_result$value_as_concept_id[!is.na(cat_result$value_as_concept_id)]
        if (length(cat_ids) > 0) {
          cat_concepts <- tryCatch(
            .vocabLookupConcepts(handle, cat_ids),
            error = function(e) data.frame(concept_id = integer(0),
                                           concept_name = character(0),
                                           stringsAsFactors = FALSE)
          )
          if (nrow(cat_concepts) > 0) {
            cmap <- stats::setNames(cat_concepts$concept_name,
                                    .conceptIdKey(cat_concepts$concept_id))
            cat_result$concept_name <- cmap[.conceptIdKey(cat_result$value_as_concept_id)]
            cat_result$concept_name[is.na(cat_result$concept_name)] <- ""
          } else {
            cat_result$concept_name <- ""
          }
        } else {
          cat_result$concept_name <- ""
        }
        if (anyDuplicated(.conceptIdKey(cat_result$value_as_concept_id))) {
          cat_result$concept_name <- .profileDistinctConceptLabels(
            cat_result$concept_name, cat_result$value_as_concept_id)
        }
        categorical_values <- cat_result[, c("value_as_concept_id",
                                             "concept_name", "n"),
                                         drop = FALSE]
      }
    }
  }

  # --- 4. Date coverage ---
  date_range <- NULL
  date_col <- .getDateColumn(bp, table)
  if (!is.null(date_col)) {
    month_counts <- tryCatch(
      .profileDateCounts(
        handle, table, date_col = date_col, granularity = "month",
        concept_id = concept_id, concept_col = concept_col
      ),
      error = function(e) NULL
    )
    year_counts <- tryCatch(
      .profileDateCounts(
        handle, table, date_col = date_col, granularity = "year",
        concept_id = concept_id, concept_col = concept_col
      ),
      error = function(e) NULL
    )
    if (!is.null(month_counts) && nrow(month_counts) > 0L) {
      supported_months <- sort(as.character(month_counts$period))
      date_range <- list(
        column = date_col,
        min_month_safe = supported_months[1],
        max_month_safe = supported_months[length(supported_months)],
        date_counts = year_counts
      )
    }
  }

  # --- 5. Missingness within concept-filtered rows ---
  safe_cols <- !col_df$is_blocked & !col_df$is_sensitive &
    !vapply(col_df$column_name, .detectSensitiveColumns, logical(1), table = table)
  check_cols <- col_df$column_name[safe_cols]
  total <- summary_raw$n_records[1]
  total_released <- as.numeric(total)

  missingness <- data.frame(column_name = character(0),
                            missing_rate = numeric(0),
                            n_total = numeric(0),
                            n_missing = numeric(0),
                            stringsAsFactors = FALSE)

  if (!is.na(total) && total > 0) {
    for (col in check_cols) {
      miss_sql <- paste0("SELECT ",
        "SUM(CASE WHEN ", col, " IS NULL THEN 1 ELSE 0 END) AS n_missing",
        if (has_person) paste0(
          ", COUNT(DISTINCT CASE WHEN ", col,
          " IS NULL THEN person_id END) AS n_missing_persons",
          ", COUNT(DISTINCT CASE WHEN ", col,
          " IS NOT NULL THEN person_id END) AS n_value_persons"
        ) else "",
        " FROM ", qualified,
        " WHERE ", where_concept
      )
      miss <- tryCatch(.executeQuery(handle, miss_sql),
                       error = function(e) NULL)
      n_missing <- if (!is.null(miss)) miss$n_missing[1] else NA_real_
      n_value <- total - n_missing
      if (has_person && !is.null(miss)) {
        missing_safe <- isTRUE(n_missing == 0) ||
          (!is.na(miss$n_missing_persons[1]) &&
             miss$n_missing_persons[1] >= settings$nfilter_tab)
        value_safe <- isTRUE(n_value == 0) ||
          (!is.na(miss$n_value_persons[1]) &&
             miss$n_value_persons[1] >= settings$nfilter_tab)
      } else {
        missing_safe <- isTRUE(n_missing == 0) ||
          (!is.na(n_missing) && n_missing >= settings$nfilter_tab)
        value_safe <- isTRUE(n_value == 0) ||
          (!is.na(n_value) && n_value >= settings$nfilter_tab)
      }
      missing_released <- as.numeric(n_missing)
      rate <- NA_real_
      if (missing_safe && value_safe && !is.na(total_released) &&
          total_released > 0 && (n_missing == 0 || missing_released > 0)) {
        rate <- missing_released / total_released
      }
      # The released record counts behind the rate, for pooling: the total is
      # the drilldown's released record count (its summary), the missing count
      # is released only with the rate (both groups pass nfilter.tab).
      missingness <- rbind(missingness, data.frame(
        column_name = col,
        missing_rate = rate,
        n_total = if (is.na(rate)) NA_real_ else total_released,
        n_missing = if (is.na(rate)) NA_real_ else missing_released,
        stringsAsFactors = FALSE
      ))
    }
  }

  out <- list(
    summary = summary_out,
    numeric_summary = numeric_summary,
    categorical_values = categorical_values,
    date_range = date_range,
    missingness = missingness
  )
  # Each part released beside the summary describes a subset of the concept's
  # people or records (calendar years, people with a numeric value, records
  # with a categorical value). A part whose difference from the summary is
  # unsupported is withheld whole, as tableDS withholds a table with one small
  # cell; the actual-return check repeats the same declared relations.
  contract <- .omopCoreCountContracts()$omopConceptDrilldownDS
  frames <- .omopDrilldownPartFrames(out)
  owner <- c(date_records = "date_range", date_persons = "date_range",
             numeric = "numeric_summary", categorical = "categorical_values")
  for (part in names(frames)) {
    if (nrow(.omopCountRelations(frames[[part]], contract$part_relations[[part]])) !=
        nrow(frames[[part]])) out[owner[[part]]] <- list(NULL)
  }
  out
}

#' Locate a concept across all CDM tables
#'
#' Searches all clinical tables with concept columns and returns a presence
#' matrix showing where the given concept IDs appear, with record and person
#' counts (disclosure-controlled).
#'
#' @param handle CDM handle
#' @param concept_ids Integer vector; concept IDs to locate
#' @return Data frame with table_name, concept_column, concept_id, n_records,
#'   n_persons
#' @keywords internal
.profileLocateConcept <- function(handle, concept_ids) {
  concept_ids <- .conceptIdList(concept_ids)
  if (length(concept_ids) == 0) {
    return(data.frame(table_name = character(0), concept_column = character(0),
                      concept_id = integer(0), n_records = numeric(0),
                      n_persons = numeric(0), stringsAsFactors = FALSE))
  }

  bp <- .buildBlueprint(handle)
  ids_csv <- paste(concept_ids, collapse = ", ")

  results <- data.frame(table_name = character(0),
                        concept_column = character(0),
                        concept_id = integer(0),
                        n_records = numeric(0),
                        n_persons = numeric(0),
                        stringsAsFactors = FALSE)

  # Iterate over present CDM tables
  present <- bp$tables[bp$tables$present_in_db &
                         bp$tables$schema_category == "CDM", , drop = FALSE]

  for (i in seq_len(nrow(present))) {
    tbl_name <- present$table_name[i]
    qualified <- present$qualified_name[i]
    col_df <- bp$columns[[tbl_name]]
    if (is.null(col_df)) next

    tbl_cols <- col_df$column_name
    has_person <- "person_id" %in% tbl_cols

    # Only genuine releasable concept fields may become output dimensions.
    candidates <- col_df$column_name[col_df$concept_role != "non_concept"]
    concept_cols <- candidates[vapply(candidates, function(ccol) {
      !is.null(tryCatch(
        .resolveConceptScopeColumn(bp, tbl_name, ccol),
        error = function(e) NULL
      ))
    }, logical(1))]
    if (length(concept_cols) == 0) next

    for (ccol in concept_cols) {
      if (has_person) {
        sql <- paste0(
          "SELECT ", ccol, " AS concept_id, ",
          "COUNT(*) AS n_records, ",
          "COUNT(DISTINCT person_id) AS n_persons ",
          "FROM ", qualified,
          " WHERE ", ccol, " IN (", ids_csv, ") ",
          "GROUP BY ", ccol
        )
      } else {
        sql <- paste0(
          "SELECT ", ccol, " AS concept_id, ",
          "COUNT(*) AS n_records ",
          "FROM ", qualified,
          " WHERE ", ccol, " IN (", ids_csv, ") ",
          "GROUP BY ", ccol
        )
      }

      res <- tryCatch(.executeQuery(handle, sql), error = function(e) NULL)
      if (is.null(res) || nrow(res) == 0) next
      res <- .categorySupportGate(res, if (has_person) "n_persons" else "n_records")

      res$table_name <- tbl_name
      res$concept_column <- ccol
      if (!has_person) res$n_persons <- NA_real_

      results <- rbind(results, res[, c("table_name", "concept_column",
                                         "concept_id", "n_records",
                                         "n_persons"),
                                    drop = FALSE])
    }
  }

  # Suppress small counts (drops rows)
  if (nrow(results) > 0) {
    results <- .suppressSmallCounts(results, c("n_records", "n_persons"))

    for (cc in c("n_records", "n_persons")) {
      results[[cc]] <- as.numeric(results[[cc]])
    }
  }

  results
}

# --- Disclosure-safe 2-way cross-tabulation ---------------------------------

#' Release counts under the DataSHIELD small-cell rule
#' @param M Integer matrix of true counts (rows = row_col levels, cols =
#'   col_col levels), missing combos already filled with 0.
#' @param t Numeric; \code{nfilter_tab} threshold.
#' @param include_margins Logical; attach margins only for a fully released table.
#' @param support Optional matrix of distinct-person support for record counts.
#' @return Named list with \code{matrix} (numeric, NA-masked) and optionally
#'   \code{row_margins}/\code{col_margins}/\code{grand_total} (released) when
#'   \code{include_margins = TRUE}.
#' @keywords internal
.crossTabSuppress <- function(M, t, include_margins = FALSE,
                              support = NULL) {
  M <- matrix(as.numeric(M), nrow = nrow(M), ncol = ncol(M), dimnames = dimnames(M))
  invalid <- any(!.omopNonzeroSupport(as.numeric(M), t))
  if (!is.null(support)) invalid <- invalid || any(M > 0 & !.omopNonzeroSupport(as.numeric(support), t))
  if (invalid) return(list(matrix = matrix(numeric(), 0L, 0L)))
  result <- list(matrix = M)
  if (isTRUE(include_margins)) {
    result$row_margins <- rowSums(M)
    result$col_margins <- colSums(M)
    result$grand_total <- sum(M)
  }
  result
}

#' Build a disclosure-safe 2-way (optionally stratified) cross-tabulation
#'
#' Server-side engine for \code{\link{omopCrossTabDS}}. Cross-tabulates two
#' categorical columns of an OMOP table, counting either distinct persons
#' (default) or records, then suppresses the complete matrix if any nonzero
#' cell is below nfilter.tab (see \code{\link{.crossTabSuppress}}).
#' Margins are available only when the complete table passes. When \code{stratify_by} is supplied, an
#' INDEPENDENT protected 2-way table is produced for each stratum level (see
#' section 7 of the disclosure spec); the unstratified total is never returned.
#'
#' @param handle CDM handle.
#' @param table Character; table name.
#' @param row_col Character; row categorical column.
#' @param col_col Character; column categorical column.
#' @param count_mode Character; "persons" (distinct person_id) or "records".
#' @param row_concept_ids,col_concept_ids Optional integer vectors restricting
#'   the levels of the row/column axes.
#' @param cohort_table Character; cohort temp table to scope the population.
#' @param stratify_by Character; optional 3rd categorical column for stratified
#'   chained 2-way tables.
#' @param include_margins Logical; attach exact margins only for a fully released table.
#' @return For a plain call: a named list \code{{row_col, col_col, count_mode,
#'   row_levels, col_levels, counts (NA-masked matrix)}}. For a
#'   stratified call: \code{{stratified = TRUE, stratify_by, strata = <named
#'   list of per-level protected tables>}}.
#' @keywords internal
.profileCrossTab <- function(handle, table, row_col, col_col,
                             count_mode = "persons",
                             row_concept_ids = NULL, col_concept_ids = NULL,
                             cohort_table = NULL, stratify_by = NULL,
                             include_margins = FALSE) {
  table <- tolower(.validateIdentifier(table, "table"))
  row_col <- tolower(.validateIdentifier(row_col, "row_col"))
  col_col <- tolower(.validateIdentifier(col_col, "col_col"))
  if (!is.null(stratify_by)) {
    stratify_by <- tolower(.validateIdentifier(stratify_by, "stratify_by"))
  }
  if (!is.null(cohort_table)) {
    cohort_table <- .validateIdentifier(cohort_table, "cohort_table")
  }

  count_mode <- match.arg(count_mode, c("persons", "records"))

  bp <- .buildBlueprint(handle)
  settings <- .omopDisclosureSettings()
  t <- max(settings$nfilter_tab, settings$nfilter_subset)

  tbl_row <- bp$tables[bp$tables$table_name == table & bp$tables$present_in_db, ,
                       drop = FALSE]
  if (nrow(tbl_row) == 0) stop("Table '", table, "' not found.", call. = FALSE)
  qualified <- tbl_row$qualified_name[1]
  col_df <- bp$columns[[table]]
  tbl_cols <- col_df$column_name
  has_person <- .profilerHasReviewedPersonScope(
    bp, table, cohort_table = cohort_table
  )

  # Every axis / stratifier is both WHERE-filtered and emitted as raw GROUP BY
  # level VALUES. Route all three through the same central release-policy gate;
  # in particular, person/entity keys are not blueprint-blocked but are still
  # forbidden as dimensions.
  for (cc in c(row_col, col_col, stratify_by)) {
    if (!is.null(cc)) {
      info <- .profilerColumnInfo(bp, table, cc, categorical = TRUE)
      .sqliteCategoryKind(handle, qualified, cc)
      if (isTRUE(info$is_numeric_measure)) {
        stop("Cross-tab axes must be categorical; continuous column '", cc,
             "' requires protected binning first.", call. = FALSE)
      }
    }
  }
  if (count_mode == "persons" && !has_person) {
    stop("Table '", table, "' has no person_id; use count_mode='records'.",
         call. = FALSE)
  }

  # FROM / cohort scoping (cohort INNER JOIN on subject_id, as in prevalence).
  from_clause <- paste0(qualified, " AS t")
  if (!is.null(cohort_table) && has_person) {
    from_clause <- paste0(from_clause,
                          " INNER JOIN (SELECT DISTINCT subject_id FROM ",
                          cohort_table, ") AS coh",
                          " ON t.person_id = coh.subject_id")
  }

  where_parts <- c(paste0("t.", row_col, " IS NOT NULL"),
                   paste0("t.", col_col, " IS NOT NULL"))
  if (!is.null(stratify_by)) {
    where_parts <- c(where_parts, paste0("t.", stratify_by, " IS NOT NULL"))
  }
  if (!is.null(row_concept_ids) && length(row_concept_ids) > 0) {
    where_parts <- c(where_parts,
      paste0("t.", row_col, " IN (", .sqlIdList(as.integer(row_concept_ids)), ")"))
  }
  if (!is.null(col_concept_ids) && length(col_concept_ids) > 0) {
    where_parts <- c(where_parts,
      paste0("t.", col_col, " IN (", .sqlIdList(as.integer(col_concept_ids)), ")"))
  }
  where_sql <- paste0(" WHERE ", paste(where_parts, collapse = " AND "))

  count_expr <- if (count_mode == "persons") {
    "COUNT(DISTINCT t.person_id)"
  } else {
    "COUNT(*)"
  }
  person_cell_support <- count_mode == "records" && has_person

  # Gate A (persons): distinct persons over the scoped population. For records
  # mode on a person-bearing table we still gate on distinct persons; on a
  # person-less table we cannot, so the build itself must remain safe.
  if (has_person) {
    n_sql <- paste0("SELECT COUNT(DISTINCT t.person_id) AS n FROM ",
                    from_clause, where_sql)
    n_persons <- .executeQuery(handle, .renderSql(handle, n_sql))$n[1]
    .assertMinPersons(n_persons = n_persons)
  }

  if (is.null(stratify_by)) {
    return(.crossTabOneSlice(handle, from_clause, where_sql, row_col, col_col,
                             count_expr, count_mode, t, include_margins, bp, table,
                             person_cell_support = person_cell_support))
  }

  # --- Stratified (section 7): independent protected 2-way per stratum ---
  max_strata <- 6L
  lv_sql <- if (has_person) {
    paste0("SELECT t.", stratify_by, " AS s FROM ", from_clause, where_sql,
           " GROUP BY t.", stratify_by,
           " HAVING COUNT(DISTINCT t.person_id) >= ",
           as.integer(settings$nfilter_subset),
           " ORDER BY t.", stratify_by)
  } else {
    paste0("SELECT DISTINCT t.", stratify_by, " AS s FROM ",
           from_clause, where_sql, " ORDER BY t.", stratify_by)
  }
  strata_levels <- .executeQuery(handle, .renderSql(handle, lv_sql), category_columns = "s")$s
  strata_levels <- strata_levels[!is.na(strata_levels)]

  # Cap strata: extra levels are not returned (slice suppressed by omission).
  if (length(strata_levels) > max_strata) {
    strata_levels <- strata_levels[seq_len(max_strata)]
  }

  strata_out <- list()
  released_levels <- strata_levels[0]
  for (i in seq_along(strata_levels)) {
    lv <- strata_levels[i]
    lv_where <- paste0(where_sql, " AND t.", stratify_by, " = ",
                       .categorySliceLiteral(handle, qualified, stratify_by, lv))

    slice <- tryCatch(
      .crossTabOneSlice(handle, from_clause, lv_where, row_col, col_col,
                        count_expr, count_mode, t, include_margins, bp, table,
                        person_cell_support = person_cell_support),
      error = function(e) NULL
    )
    if (!is.null(slice)) {
      strata_out[[length(strata_out) + 1L]] <- slice
      released_levels <- c(released_levels, lv)
    }
  }

  strata_keys <- if (grepl("(^|_)concept_id$", stratify_by))
    .conceptIdKey(released_levels) else as.character(released_levels)
  names(strata_out) <- .crossTabLabels(handle, stratify_by, released_levels)
  list(stratified = TRUE, stratify_by = stratify_by,
       strata_keys = strata_keys, strata = strata_out)
}

#' Build one protected 2-way slice (dense matrix + suppression + names)
#'
#' @keywords internal
.crossTabOneSlice <- function(handle, from_clause, where_sql, row_col, col_col,
                              count_expr, count_mode, t, include_margins,
                              bp, table, person_cell_support = FALSE) {
  settings <- .omopDisclosureSettings()

  # Gate B (dimensions): distinct level counts on each axis, NULLs dropped.
  rl_sql <- paste0("SELECT COUNT(DISTINCT t.", row_col, ") AS n FROM ",
                   from_clause, where_sql)
  cl_sql <- paste0("SELECT COUNT(DISTINCT t.", col_col, ") AS n FROM ",
                   from_clause, where_sql)
  total_expr <- if (count_mode == "persons" || person_cell_support) {
    "COUNT(DISTINCT t.person_id)"
  } else {
    "COUNT(*)"
  }
  nt_sql <- paste0("SELECT ", total_expr, " AS n FROM ",
                   from_clause, where_sql)
  n_rows_lv <- .executeQuery(handle, .renderSql(handle, rl_sql))$n[1]
  n_cols_lv <- .executeQuery(handle, .renderSql(handle, cl_sql))$n[1]
  n_total   <- .executeQuery(handle, .renderSql(handle, nt_sql))$n[1]
  # Recheck the population selected by the final slice predicate. The level
  # HAVING gate is not proof about a subsequently reconstructed WHERE clause.
  .assertMinPersons(n_persons = n_total)
  t <- max(t, settings$nfilter_subset)
  # Concept axes are categorical codes: only levels whose marginal support
  # clears nfilter_tab are released (below) and small cells are suppressed, so
  # unreleased rare codes do not refuse the supported ones. Other admitted categorical axes (free
  # codes) keep the level gate on all their distinct values.
  concept_axis <- function(col) isTRUE(.profilerColumnInfo(bp, table, col)$is_concept)
  if (!concept_axis(row_col)) .assertSafeLevels(n_rows_lv, n_total)
  if (!concept_axis(col_col)) .assertSafeLevels(n_cols_lv, n_total)

  # Gate F: reject degenerate (1xN / Nx1) axes - that is a 1-way distribution.
  if (is.na(n_rows_lv) || is.na(n_cols_lv) || n_rows_lv < 2 || n_cols_lv < 2) {
    stop("Disclosive: cross-tab requires at least 2 levels on each axis ",
         "(a 1xN table is a one-way distribution).", call. = FALSE)
  }

  # No-hints axis policy: a level name is itself output. Keep only levels whose
  # marginal support clears nfilter_tab (distinct people for person-bearing
  # tables), so an all-suppressed rare row/column cannot reveal its label.
  marginal_support_expr <- if (count_mode == "persons" || person_cell_support) {
    "COUNT(DISTINCT t.person_id)"
  } else {
    "COUNT(*)"
  }
  safe_row_sql <- paste0(
    "SELECT t.", row_col, " AS level_v FROM ", from_clause, where_sql,
    " GROUP BY t.", row_col)
  safe_col_sql <- paste0(
    "SELECT t.", col_col, " AS level_v FROM ", from_clause, where_sql,
    " GROUP BY t.", col_col)
  safe_rows <- .executeQuery(handle, .renderSql(handle, safe_row_sql))$level_v
  safe_cols <- .executeQuery(handle, .renderSql(handle, safe_col_sql))$level_v
  # A size bound for the dense table, not a disclosure rule.
  cap <- settings$max_pivot_concepts
  if (length(safe_rows) > cap || length(safe_cols) > cap) {
    stop("Cross-tab has more than ", cap, " supported levels on an axis; ",
         "restrict the rows or group the codes first.", call. = FALSE)
  }
  if (length(safe_rows) < 2L || length(safe_cols) < 2L) {
    stop("Disclosive: cross-tab requires at least 2 supported levels on each ",
         "axis.", call. = FALSE)
  }

  # Build the dense long-form counts.
  agg_sql <- paste0(
    "SELECT t.", row_col, " AS row_v, t.", col_col, " AS col_v, ",
    count_expr, " AS n",
    if (person_cell_support)
      ", COUNT(DISTINCT t.person_id) AS n_persons" else "",
    " FROM ", from_clause, where_sql,
    " GROUP BY t.", row_col, ", t.", col_col)
  long <- .executeQuery(handle, .renderSql(handle, agg_sql))
  names(long) <- tolower(names(long))
  long <- long[long$row_v %in% safe_rows & long$col_v %in% safe_cols, ,
               drop = FALSE]

  row_levels <- sort(unique(long$row_v))
  col_levels <- sort(unique(long$col_v))
  if (length(row_levels) < 2L || length(col_levels) < 2L) {
    stop("Disclosive: cross-tab requires at least 2 supported levels on each ",
         "axis.", call. = FALSE)
  }

  # Axis filtering changes the population represented by the matrix. Recheck
  # that intersection, including each margin's distinct-person support; sums
  # of per-cell supports can double-count people in record/multivalued tables.
  qualified <- bp$tables$qualified_name[match(table, bp$tables$table_name)]
  retained_where <- paste0(where_sql, " AND ",
    .categoryInPredicate(handle, qualified, row_col, row_levels), " AND ",
    .categoryInPredicate(handle, qualified, col_col, col_levels))
  retained_n <- .executeQuery(handle, .renderSql(handle, paste0(
    "SELECT ", total_expr, " AS n FROM ", from_clause, retained_where)))$n[1]
  .assertMinPersons(n_persons = retained_n)
  margin_support <- function(column, levels) {
    res <- .executeQuery(handle, .renderSql(handle, paste0(
      "SELECT t.", column, " AS level_v, ", total_expr, " AS n FROM ",
      from_clause, retained_where, " GROUP BY t.", column)))
    res$n[match(levels, res$level_v)]
  }

  M <- matrix(0L, nrow = length(row_levels), ncol = length(col_levels),
              dimnames = list(as.character(row_levels), as.character(col_levels)))
  P <- if (person_cell_support) {
    matrix(0L, nrow = length(row_levels), ncol = length(col_levels),
           dimnames = dimnames(M))
  } else NULL
  if (nrow(long) > 0) {
    ri <- match(long$row_v, row_levels)
    ci <- match(long$col_v, col_levels)
    for (k in seq_len(nrow(long))) {
      M[ri[k], ci[k]] <- as.integer(long$n[k])
      if (person_cell_support) {
        P[ri[k], ci[k]] <- as.integer(long$n_persons[k])
      }
    }
  }

  sup <- .crossTabSuppress(M, t, include_margins = include_margins, support = P)

  # Suppression decisions use exact cells; only surviving cells cross the
  # release boundary, released to remove one-person differencing resolution.
  visible <- !is.na(sup$matrix)
  sup$matrix[visible] <- as.numeric(sup$matrix[visible])

  # Decorate axis labels with concept names when the axis is a concept-id column.
  row_labels <- .crossTabLabels(handle, row_col, row_levels)
  col_labels <- .crossTabLabels(handle, col_col, col_levels)
  if (length(sup$matrix)) dimnames(sup$matrix) <- list(row_labels, col_labels)

  if (!length(sup$matrix)) return(list(row_col = row_col, col_col = col_col,
    count_mode = count_mode, row_levels = character(), col_levels = character(),
    row_keys = character(), col_keys = character(), counts = sup$matrix))
  out <- list(
    row_col    = row_col,
    col_col    = col_col,
    count_mode = count_mode,
    row_levels = row_labels,
    col_levels = col_labels,
    row_keys   = if (concept_axis(row_col)) .conceptIdKey(row_levels) else as.character(row_levels),
    col_keys   = if (concept_axis(col_col)) .conceptIdKey(col_levels) else as.character(col_levels),
    counts     = sup$matrix
  )
  if (isTRUE(include_margins)) {
    row_support <- margin_support(row_col, row_levels)
    col_support <- margin_support(col_col, col_levels)
    sup$row_margins[is.na(row_support) | row_support < t] <- NA_real_
    sup$col_margins[is.na(col_support) | col_support < t] <- NA_real_
    out$row_margins <- stats::setNames(sup$row_margins, row_labels)
    out$col_margins <- stats::setNames(sup$col_margins, col_labels)
    out$grand_total <- sup$grand_total
  }
  out
}

#' Map axis levels to human-readable labels for concept-id columns
#'
#' @keywords internal
.crossTabLabels <- function(handle, col, levels) {
  labs <- as.character(levels)
  if (length(levels) == 0) return(labs)
  if (grepl("(^|_)concept_id$", col)) {
    keys <- .conceptIdKey(levels)
    labs <- keys
    ids <- suppressWarnings(as.integer(keys))
    concepts <- tryCatch(.vocabLookupConcepts(handle, ids[!is.na(ids)]),
                         error = function(e) NULL)
    if (!is.null(concepts) && nrow(concepts) > 0) {
      cmap <- stats::setNames(concepts$concept_name,
                              .conceptIdKey(concepts$concept_id))
      named <- unname(cmap[keys])
      miss <- is.na(named) | !nzchar(named)
      named[miss] <- labs[miss]
      labs <- named
    }
    labs <- .profileDistinctConceptLabels(labs, levels)
  }
  labs
}

# Only released levels reach this presentation helper. Duplicate canonical
# keys are still separate raw SQL groups: label them by their raw level, never
# merge their already gated/released counts or imply that a partial group is all.
.profileDistinctConceptLabels <- function(labels, levels) {
  keys <- .conceptIdKey(levels)
  raw <- if (is.numeric(levels)) .conceptIdKey(levels) else as.character(levels)
  missing <- is.na(labels) | !nzchar(labels)
  labels[missing] <- keys[missing]
  duplicate_key <- duplicated(keys) | duplicated(keys, fromLast = TRUE)
  suffix <- keys
  suffix[duplicate_key] <- raw[duplicate_key]
  duplicate <- duplicate_key | duplicated(labels) | duplicated(labels, fromLast = TRUE)
  labels[duplicate] <- paste0(labels[duplicate], " [", suffix[duplicate], "]")
  labels
}

#' Preserve the aggregate date-window disclosure policy
#'
#' Assignment predicates use only structural date validation. Profiling retains
#' whole calendar periods in addition to its count/suppression gates.
#' @param start,end Optional ISO date bounds.
#' @param context Label used in structural errors.
#' @param granularity Calendar period: month, quarter or year.
#' @return Validated date bounds.
#' @keywords internal
.validateAggregateDateBounds <- function(start = NULL, end = NULL, context,
                                         granularity = "month") {
  .omopCalendarBounds(.validateDateBounds(start, end, context), context, granularity)
}
