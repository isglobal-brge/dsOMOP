# Physical interoperability is a projection of already reviewed releases.
# No reference table, calibrated result, coefficient or free text is released.
# Sources: CohortMethod 5.2.0/5.3.0/6.0.3 resultsDataModelSpecification.csv.
.ohdsiInteropLayout <- function(canonical, info) {
  if (identical(canonical, "sccs_result") && "database_id" %in% tolower(info$column_name)) {
    contract <- .ohdsiReviewedContracts()$sccs$sccs_result
    keys <- c("analysis_id", "exposures_outcome_set_id", "covariate_id", "database_id")
    model <- Filter(function(x) x$package == "SelfControlledCaseSeries" && x$table == canonical,
      .omopHadesModels())[[1L]]
    allowed <- vapply(model$columns, `[[`, "", "column_name")
    columns <- tolower(as.character(info$column_name))
    types <- stats::setNames(.ohdsiSchemaType(info$data_type), columns)
    required <- c(keys, contract$count_columns)
    valid <- !anyDuplicated(columns) && !length(setdiff(columns, allowed)) &&
      !length(setdiff(required, columns)) &&
      all(types[setdiff(keys, "database_id")] == "integer") &&
      identical(unname(types["database_id"]), "text") &&
      all(types[setdiff(columns, keys)] %in% c("integer", "number"))
    return(list(valid = valid, lookup = FALSE, keys = keys,
      layout_id = "sccs-inline-database-2", contract = contract))
  }
  if (!identical(canonical, "cm_result")) return(NULL)
  columns <- tolower(as.character(info$column_name))
  if (!any(c("database_id", "target_comparator_id") %in% columns)) return(NULL)
  lookup <- "target_comparator_id" %in% columns
  keys <- c("analysis_id", if (lookup) "target_comparator_id" else c("target_id", "comparator_id"),
            "outcome_id", "database_id")
  contract <- .ohdsiReviewedContracts()$cohort_method$cm_result
  scalar <- c("one_sided_p", "target_days", "comparator_days", "llr",
    "calibrated_rr", "calibrated_ci_95_lb", "calibrated_ci_95_ub", "calibrated_p",
    "calibrated_one_sided_p", "calibrated_log_rr", "calibrated_se_log_rr")
  allowed <- unique(c(keys, contract$count_columns, contract$statistic_columns,
                      scalar, "target_estimator"))
  required <- c(keys, contract$count_columns)
  types <- stats::setNames(.ohdsiSchemaType(info$data_type), columns)
  valid <- !anyDuplicated(columns) && !length(setdiff(columns, allowed)) &&
    !length(setdiff(required, columns)) &&
    all(types[setdiff(keys, "database_id")] == "integer") &&
    identical(unname(types["database_id"]), "text") &&
    all(types[intersect(c(contract$count_columns, contract$statistic_columns, scalar), columns)] %in% c("integer", "number")) &&
    (!"target_estimator" %in% columns || types[["target_estimator"]] == "text")
  list(valid = valid, lookup = lookup, keys = keys,
    layout_id = if (lookup) "cm-target-comparator-lookup-2" else "cm-inline-database-2",
    contract = contract)
}

.ohdsiInteropReference <- function(handle, physical, validate = FALSE) {
  # Prefixes stay within the same authorised results namespace as cm_result.
  table <- sub("cm_result$", "cm_target_comparator", physical$table_name)
  info <- tryCatch(.listColumnsRaw(handle, table, .effectiveResultsSchema(handle)),
                   error = function(e) NULL)
  keys <- c("target_comparator_id", "target_id", "comparator_id")
  if (is.null(info) || !all(c("column_name", "data_type") %in% names(info))) return(NULL)
  columns <- tolower(as.character(info$column_name))
  types <- stats::setNames(.ohdsiSchemaType(info$data_type), columns)
  if (anyDuplicated(columns) || length(setdiff(keys, columns)) ||
      length(setdiff(columns, c(keys, "nesting_cohort_id"))) ||
      any(types != "integer")) return(NULL)
  ref <- list(table_name = table,
    qualified_name = .qualifyTable(handle, table, .effectiveResultsSchema(handle)), blueprint = list(),
    schema = stats::setNames(as.list(tolower(as.character(info$data_type))), columns))
  if (validate) {
    .ohdsiValidateUniqueResultKeys(handle, ref, "target_comparator_id")
    # Validate arm keys without imposing uniqueness on an arm across pairs.
    .ohdsiInteropCheck(handle, paste0("SELECT TOP 1 1 AS invalid FROM ", ref$qualified_name,
      " WHERE target_id IS NULL OR comparator_id IS NULL",
      if (identical(handle$target_dialect, "sqlite"))
        " OR TYPEOF(target_id) <> 'integer' OR TYPEOF(comparator_id) <> 'integer'" else ""))
  }
  ref
}

.ohdsiInteropCheck <- function(handle, sql) {
  bad <- tryCatch(nrow(.executeQuery(handle, .sql_translate(sql, handle$target_dialect))) > 0L,
                  error = function(e) TRUE)
  if (bad) stop("results_schema_integrity: physical study references are missing, ambiguous or invalid.", call. = FALSE)
  invisible(NULL)
}

.ohdsiInteropCountIntegrity <- function(handle, physical, columns) {
  if (!length(columns)) return(invisible(NULL))
  sqlite <- identical(handle$target_dialect, "sqlite")
  invalid <- vapply(columns, function(col) paste0("(", col, " IS NOT NULL AND (",
    if (sqlite) paste0("TYPEOF(", col, ") NOT IN ('integer','real') OR ") else "",
    col, " <> ", if (sqlite) paste0("CAST(", col, " AS BIGINT)") else paste0("FLOOR(", col, ")"), "))"), "")
  .ohdsiInteropCheck(handle, paste0("SELECT TOP 1 1 AS invalid FROM ", physical$qualified_name,
    " WHERE ", paste(invalid, collapse = " OR ")))
}

.ohdsiInteropPrepare <- function(handle, resolved, physical, actual_cols) {
  if (!isTRUE(resolved$strict)) return(NULL)
  info <- .listColumnsRaw(handle, physical$table_name, .effectiveResultsSchema(handle))
  layout <- .ohdsiInteropLayout(resolved$canonical_table, info)
  if (is.null(layout)) return(NULL)
  if (!isTRUE(layout$valid)) stop("unsupported_results_schema: incomplete physical export or unknown columns.", call. = FALSE)
  .ohdsiIdentityTypes(handle, physical, layout$keys)
  .ohdsiValidateUniqueResultKeys(handle, physical, layout$keys)
  contract <- layout$contract
  .ohdsiInteropCountIntegrity(handle, physical,
    intersect(unique(c(contract$count_columns, .ohdsiStatisticBasisColumns(contract$statistic_basis))), actual_cols))
  if (layout$lookup) {
    ref <- .ohdsiInteropReference(handle, physical, validate = TRUE)
    if (is.null(ref)) stop("unsupported_results_schema: a complete cm_target_comparator reference is required.", call. = FALSE)
    .ohdsiInteropCheck(handle, paste0("SELECT TOP 1 1 AS invalid FROM ", physical$qualified_name,
      " r LEFT JOIN ", ref$qualified_name, " t ON r.target_comparator_id = t.target_comparator_id",
      " WHERE t.target_comparator_id IS NULL"))
    contract$public_columns <- c(contract$public_columns, "target_comparator_id")
  }
  contract$public_columns <- c(contract$public_columns, "database_id")
  arm_keys <- if (resolved$canonical_table == "cm_result") c("target_id", "comparator_id") else character()
  keys <- unique(c(layout$keys, arm_keys))
  contract$filter_columns <- contract$order_columns <- keys
  basis <- .ohdsiStatisticBasisColumns(contract$statistic_basis)
  projected <- intersect(unique(c(contract$public_columns, basis)), c(actual_cols, arm_keys))
  expr <- paste0("r.", projected)
  if (layout$lookup) expr[projected %in% c("target_id", "comparator_id")] <-
    paste0("t.", projected[projected %in% c("target_id", "comparator_id")])
  # Upstream uses -minCellCount for suppressed cells, never a zero.
  for (col in intersect(unique(c(contract$count_columns, basis)), projected)) expr[projected == col] <-
    paste0("CASE WHEN r.", col, " < 0 THEN NULL ELSE r.", col, " END AS ", col)
  physical$qualified_name <- paste0("(SELECT ", paste(expr, collapse = ", "), " FROM ",
    physical$qualified_name, " r", if (layout$lookup) paste0(" JOIN ", ref$qualified_name,
      " t ON r.target_comparator_id = t.target_comparator_id") else "", ") dsomop_result")
  list(physical = physical, columns = projected, keys = keys, contract = contract,
    schema = .ohdsiInspectResultSchema(handle, physical$table_name, resolved$tool_id))
}
