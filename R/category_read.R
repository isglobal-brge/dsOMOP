# SQLite assigns storage classes to values, not columns. RSQLite's result
# inference can therefore let a suppressed numeric group coerce released text
# to zero, or let an integer64 group truncate REAL values. Check the UNSCOPED
# source column before reading categories. Only losslessly compatible numeric
# storage classes may coexist; NULL never determines a representation.
.sqliteCategoryKind <- function(handle, qualified, column) {
  if (!identical(tolower(handle$target_dialect), "sqlite")) return(NULL)
  .dsomopSnapshotMemo(handle, paste("category-storage", qualified, column), function() {
    col <- as.character(DBI::dbQuoteIdentifier(.conn(handle), column))
    sql <- paste0("SELECT DISTINCT typeof(", col, ") AS storage FROM ", qualified,
                  " WHERE ", col, " IS NOT NULL")
    storage <- .withDbReconnect(handle, function(conn) DBI::dbGetQuery(conn, sql))$storage
    numeric <- all(storage %in% c("integer", "real"))
    incompatible <- !numeric && !identical(storage, "text") && length(storage) > 0L
    large_integer <- FALSE
    if (numeric && "integer" %in% storage) {
      # RSQLite promotes int32 to double exactly, but integer64/REAL mixtures
      # can truncate the REALs or round the integers, depending on row order.
      large <- paste0("SELECT COUNT(*) AS n FROM ", qualified, " WHERE typeof(", col,
        ") = 'integer' AND (", col, " < -2147483647 OR ", col, " > 2147483647)")
      large_integer <- .withDbReconnect(handle, function(conn) DBI::dbGetQuery(conn, large))$n[1] > 0
      incompatible <- large_integer && "real" %in% storage
    }
    if (incompatible) {
      stop("Column '", column, "' has mixed SQLite storage or BLOB values; ",
           "normalize the whole column to one lossless numeric or text representation before releasing categories.",
           call. = FALSE)
    }
    if (!length(storage) || identical(storage, "text")) "text" else
      if (large_integer) "integer64" else "numeric"
  })
}

# The common read hook also covers catalogue SQL, precomputed stratum tables,
# and bounded streams. Inspect generated SQL tokens, never strings or released
# rows. Derived tables/CTEs are traversed by the existing source parser. A view
# is checked over its entire exposed column, without the caller's predicates.
.sqliteCategoryReadGuard <- function(handle, sql, category_columns = character()) {
  if (!identical(tolower(handle$target_dialect), "sqlite")) return(invisible(NULL))
  # Schema-only reads cannot expose or coerce category values.
  if (grepl("\\bLIMIT\\s+0\\s*;?\\s*$", sql, ignore.case = TRUE, perl = TRUE))
    return(invisible(NULL))
  mode <- "ANSI_QUOTES,NO_BACKSLASH_ESCAPES"
  tokens <- .dsomopSnapshotSqlTokens(sql, mode)
  category_name <- .categoryColumnName
  identifiers <- tolower(tokens$value[tokens$id])
  wanted <- union(identifiers[category_name(identifiers)], tolower(category_columns))
  # A reviewed reader may expose an ordinary source column as a category.
  # Follow raw aliases backwards before inspecting the whole source column.
  repeat {
    previous <- wanted
    for (i in which(tokens$word == "AS")) {
      if (i > 1L && i < nrow(tokens) && tokens$id[i - 1L] && tokens$id[i + 1L] &&
          tolower(tokens$value[i + 1L]) %in% wanted)
        wanted <- union(wanted, tolower(tokens$value[i - 1L]))
    }
    if (identical(previous, wanted)) break
  }
  previous <- c("", head(tokens$syntax, -1L))
  previous_word <- c("", head(tokens$word, -1L))
  star <- any(tokens$syntax == "*" & (previous == "." | previous_word == "SELECT"))
  if (!length(wanted) && !star) return(invisible(NULL))
  sources <- .dsomopSnapshotSqlSources(sql, "", sql_mode = mode, check_functions = FALSE)
  conn <- .conn(handle)
  types <- character()
  incompatible_sources <- function(column) stop(
    "Column '", column, "' has incompatible SQLite category representations across sources; ",
    "normalize the whole source columns to one lossless representation.", call. = FALSE)
  for (i in seq_len(nrow(sources))) {
    parts <- c(sources$schema[i], sources$table[i])
    qualified <- paste(DBI::dbQuoteIdentifier(conn, parts[nzchar(parts)]), collapse = ".")
    fields <- .dsomopSnapshotMemo(handle, paste("category-fields", qualified), function() {
      names(DBI::dbGetQuery(conn, paste0("SELECT * FROM ", qualified, " LIMIT 0")))
    })
    selected <- fields[tolower(fields) %in% wanted | (star & category_name(tolower(fields)))]
    for (column in selected) {
      kind <- .sqliteCategoryKind(handle, qualified, column)
      key <- tolower(column)
      if (key %in% names(types) && types[[key]] != kind) incompatible_sources(key)
      types[key] <- kind
    }
  }
  if (any(tokens$word == "UNION") && length(unique(types)) > 1L)
    incompatible_sources("UNION categories")
  # Resolve simple raw-column aliases, including profiling's value/s/level_v
  # and catalogue concept_id/stratum_id. Expressions keep their text form.
  # Propagate through nested aliases too. UNION arms must agree on a type
  # before fetching, even when a scope makes one arm empty. Post-fetch text
  # formatting cannot undo the driver's numeric/text coercion of a UNION.
  aliases <- character()
  repeat {
    previous <- aliases
    for (i in which(tokens$word == "AS")) {
      if (i > 1L && i < nrow(tokens) && tokens$id[i - 1L] && tokens$id[i + 1L]) {
        source <- tolower(tokens$value[i - 1L])
        target <- tolower(tokens$value[i + 1L])
        kind <- if (source %in% names(types)) types[[source]] else aliases[source]
        if (length(kind) != 1L || is.na(kind)) next
        if (target %in% names(aliases) && aliases[[target]] != kind) incompatible_sources(target)
        aliases[target] <- kind
      }
    }
    if (identical(previous, aliases)) break
  }
  types[names(aliases)] <- aliases
  types
}

.categoryColumnName <- function(x) {
  grepl(paste0("(^|_)concept_id($|_)|^stratum($|_?[0-9]+$|_id$)|",
    "^(covariate_id|cohort_definition_id|outcome_id|target_id|comparator_id|feature_id|",
    "level|level_v|row_v|col_v|category|category_id)$"), x)
}

# One representation at the R boundary, including empty and NULL-only scopes.
# Numeric int32/REAL promotion is exact after the whole-column check. Columns
# containing large integers always use exact text, even in scopes returning
# only small integers. Expressions without a raw-column type use exact text.
# Static-type drivers stay native.
.categoryReadValues <- function(handle, result, columns = character(), types = character()) {
  if (!identical(tolower(handle$target_dialect), "sqlite")) return(result)
  original_names <- names(result)
  names(result) <- tolower(original_names)
  columns <- tolower(columns)
  columns <- union(columns, names(result)[.categoryColumnName(names(result)) |
    names(result) %in% names(types)])
  for (column in intersect(columns, names(result))) {
    x <- result[[column]]
    if (column %in% names(types) && identical(types[[column]], "numeric") &&
        (is.numeric(x) || is.logical(x)) && !inherits(x, "integer64")) {
      result[[column]] <- as.numeric(x)
      next
    }
    out <- as.character(x)
    if (is.numeric(x) && !inherits(x, "integer64")) {
      out[!is.na(x)] <- sprintf("%.17g", x[!is.na(x)])
      out[!is.na(x) & x == 0] <- "0"
    }
    result[[column]] <- out
  }
  names(result) <- original_names
  result
}

# Prepare once before opening a cursor. All chunks (including an empty schema)
# use the same whole-column decision. Callers retain their existing integer64
# policy for non-category columns and their existing name-casing contract.
.categoryQueryBoundary <- function(handle, sql, category_columns = character()) {
  .dsomopSnapshotReadSql(handle, sql)
  category_types <- .sqliteCategoryReadGuard(handle, sql, category_columns)
  function(result) .categoryReadValues(handle, result, category_columns, category_types)
}

# Connection-only readers use this for request-private spools and staged
# exports. Other DBI drivers already have static column types.
.categoryConnectionHandle <- function(conn) {
  list(conn = conn, target_dialect = if (inherits(conn, "SQLiteConnection")) "sqlite" else "")
}

.readCategoryQuery <- function(handle, sql, category_columns = character(), params = NULL) {
  normalize <- .categoryQueryBoundary(handle, sql, category_columns)
  result <- .withDbReconnect(handle, function(conn) {
    if (is.null(params)) DBI::dbGetQuery(conn, sql) else DBI::dbGetQuery(conn, sql, params = params)
  })
  normalize(result)
}

.categorySliceLiteral <- function(handle, qualified, column, value) {
  kind <- .sqliteCategoryKind(handle, qualified, column)
  if (is.numeric(value)) return(.predicateNumericLiteral(value, "stratum value"))
  if (length(kind) == 1L && kind %in% c("numeric", "integer64")) {
    # These are server-read numeric values in round-trip decimal form, including
    # exact int64 text. Re-parsing through double would lose integer identity.
    if (length(value) != 1L || is.na(value) ||
        !grepl("^[+-]?[0-9]+([.][0-9]*)?([eE][+-]?[0-9]+)?$", value)) {
      stop("Unsupported numeric category value.", call. = FALSE)
    }
    return(as.character(value))
  }
  .quoteLiteral(value, handle)
}

.categorySupportGate <- function(df, columns) {
  floor <- .omopDisclosureSettings()$nfilter_subset
  for (column in intersect(columns, names(df))) {
    support <- suppressWarnings(as.numeric(df[[column]]))
    df <- df[is.finite(support) & support >= floor, , drop = FALSE]
  }
  df
}

.categoryInPredicate <- function(handle, qualified, column, values) {
  literals <- vapply(seq_along(values), function(i)
    .categorySliceLiteral(handle, qualified, column, values[i]), "")
  chunks <- split(literals, ceiling(seq_along(literals) / 500L))
  paste0("(", paste(vapply(chunks, function(x)
    paste0("t.", column, " IN (", paste(x, collapse = ", "), ")"), ""),
    collapse = " OR "), ")")
}
