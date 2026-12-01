# Controller-side schema admission for catalogue computations. These checks
# inspect database metadata only; they never read patient rows or quote missing
# object names in an analyst-facing error.
.omopAnalysisSchemaUnavailable <- function() {
  stop("This analysis requires CDM tables or columns unavailable on this connection.",
       call. = FALSE)
}

.omopAnalysisSchemaCategory <- function(handle, table) {
  tables <- .buildBlueprint(handle)$tables
  index <- match(table, tables$table_name)
  if (is.na(index)) "CDM" else tables$schema_category[[index]]
}

.omopAnalysisRequireColumns <- function(handle, requirements) {
  for (table in names(requirements)) {
    schema <- .resolveTableSchema(handle, table,
      .omopAnalysisSchemaCategory(handle, table))
    columns <- .listColumnsRaw(handle, table, schema)$column_name
    if (!all(requirements[[table]] %in% columns)) {
      .omopAnalysisSchemaUnavailable()
    }
  }
  invisible(TRUE)
}

.omopAnalysisCheckDependencies <- function(handle, entry) {
  required <- unique(entry$dependencies$tables %||% character())
  # The blueprint can predate a controller-created table. Check live metadata
  # instead of its cached `present` flag, grouping lookups by schema.
  checked <- new.env(parent = emptyenv())
  for (table in required) {
    schema <- .resolveTableSchema(handle, table,
      .omopAnalysisSchemaCategory(handle, table))
    key <- paste0("schema:", schema %||% "")
    if (!exists(key, envir = checked, inherits = FALSE)) {
      assign(key, .listTablesRaw(handle, schema), envir = checked)
    }
    if (!table %in% get(key, envir = checked, inherits = FALSE)) {
      .omopAnalysisSchemaUnavailable()
    }
  }
  invisible(TRUE)
}

.omopAnalysisSchemaError <- function(error) {
  # DQD shares bounded SQL readers with derived analyses. Keep its typed
  # per-check schema status internally; catalogue calls use one public refusal.
  if (inherits(error, "dsomop_dqd_unavailable")) .omopAnalysisSchemaUnavailable()
  message <- conditionMessage(error)
  # Deliberately narrow: do not turn syntax, computation, allocation, or other
  # data-dependent errors into a permitted missing-schema answer. Metadata can
  # race controller changes; pinned SQL also refers to columns not represented
  # by its table-level dependency declaration.
  missing_schema <- paste(c(
    "no such (table|column):",
    "(relation|column) [^\\n]+ does not exist",
    "Table '[^']+' doesn't exist", "Unknown column '[^']+'",
    "Invalid (object|column) name",
    "ORA-00942:", "ORA-00904:",
    "Catalog Error: Table with name [^\\n]+ does not exist",
    "Binder Error: Referenced column [^\\n]+ not found",
    "Binder Error: Table [^\\n]+ does not have a column",
    "Not found: Table ", "Unrecognized name: "
  ), collapse = "|")
  if (grepl(missing_schema, message, ignore.case = TRUE, perl = TRUE)) {
    .omopAnalysisSchemaUnavailable()
  }
  stop(error)
}
