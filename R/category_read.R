# SQLite assigns storage classes to values, not columns. RSQLite's result
# inference can therefore let a suppressed numeric group coerce released text
# to zero, or let an integer64 group truncate REAL values. Check the UNSCOPED
# source column before reading values. Only losslessly compatible numeric
# storage classes may coexist; NULL never determines a representation.
.sqliteTempColumnKinds <- function(handle, qualified) {
  # A temporary relation is a request-selected subset, never a whole source.
  # Use its creation-time source certificate, including for empty copies. Do
  # not fall back to inspecting its values if the certificate is unavailable.
  tokens <- .dsomopSnapshotSqlTokens(qualified, "ANSI_QUOTES,NO_BACKSLASH_ESCAPES")
  parts <- tolower(tokens$value[tokens$id])
  if (!length(parts) || length(parts) > 2L ||
      (length(parts) == 2L && parts[1L] != "temp")) return(NULL)
  table <- tail(parts, 1L)
  conn <- .conn(handle)
  owned <- table %in% tolower(handle$temp_tables %||% character())
  uncertified <- function() stop(
    "Cannot certify SQLite temporary source-column types; recreate the temporary table through dsOMOP.",
    call. = FALSE)
  if (owned && !identical(handle$temp_connection, conn)) uncertified()
  temporary <- DBI::dbGetQuery(conn,
    "SELECT name FROM sqlite_temp_master WHERE lower(name) = ? AND type IN ('table', 'view')",
    params = list(table))
  if (!nrow(temporary)) {
    if (owned) uncertified()
    return(NULL)
  }
  kinds <- handle$sqlite_temp_kinds[[table]]
  if (is.null(kinds) || !owned) uncertified()
  kinds
}

.sqliteCategoryKind <- function(handle, qualified, column) {
  if (!identical(tolower(handle$target_dialect), "sqlite")) return(NULL)
  temporary <- .sqliteTempColumnKinds(handle, qualified)
  if (!is.null(temporary)) {
    kind <- temporary[tolower(column)]
    if (length(kind) != 1L || is.na(kind)) {
      stop("Cannot certify SQLite temporary source-column types; recreate the temporary table through dsOMOP.",
           call. = FALSE)
    }
    return(unname(kind))
  }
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
.sqliteCategoryReadGuard <- function(handle, sql, category_columns = character(),
                                     materialize = FALSE) {
  if (!identical(tolower(handle$target_dialect), "sqlite")) return(invisible(NULL))
  # Schema-only reads cannot expose or coerce category values.
  if (!materialize && grepl("\\bLIMIT\\s+0\\s*;?\\s*$", sql, ignore.case = TRUE, perl = TRUE))
    return(invisible(NULL))
  mode <- "ANSI_QUOTES,NO_BACKSLASH_ESCAPES"
  tokens <- .dsomopSnapshotSqlTokens(sql, mode)
  sources <- .dsomopSnapshotSqlSources(sql, "", sql_mode = mode, check_functions = FALSE)
  conn <- .conn(handle)
  source_types <- list()
  for (i in seq_len(nrow(sources))) {
    parts <- c(sources$schema[i], sources$table[i])
    qualified <- paste(DBI::dbQuoteIdentifier(conn, parts[nzchar(parts)]), collapse = ".")
    temporary <- .sqliteTempColumnKinds(handle, qualified)
    if (!is.null(temporary)) {
      source_types[[tolower(paste(parts, collapse = "."))]] <- temporary
      next
    }
    fields <- .dsomopSnapshotMemo(handle, paste("category-fields", qualified), function() {
      names(DBI::dbGetQuery(conn, paste0("SELECT * FROM ", qualified, " LIMIT 0")))
    })
    # Resolve SQL bindings before inspecting storage. Merely choosing an alias
    # equal to an unrelated source field must not add or remove a protection.
    kinds <- lapply(fields, function(column) local({
      source <- qualified; field <- column
      function() .sqliteCategoryKind(handle, source, field)
    }))
    names(kinds) <- tolower(fields)
    source_types[[tolower(paste(parts, collapse = "."))]] <- kinds
  }
  .sqliteReadTypes(tokens, source_types)
}

# Certify every CTAS input before it becomes a scope. Column labels come from
# the zero-row schema, while kinds come solely from whole sources and SQL
# expressions. Later copies inherit these decisions instead of reclassifying
# the subset (including its NULL-only or small-integer-only columns).
.sqliteTempReadKinds <- function(handle, sql) {
  if (!identical(tolower(handle$target_dialect), "sqlite")) return(NULL)
  .dsomopSnapshotReadSql(handle, sql)
  kinds <- .sqliteCategoryReadGuard(handle, sql, materialize = TRUE)
  fields <- names(.withDbReconnect(handle, function(conn) DBI::dbGetQuery(conn,
    paste0("SELECT * FROM (", sub(";\\s*$", "", sql), ") AS dsomop_schema LIMIT 0"))))
  if (length(kinds) != length(fields)) {
    stop("Cannot certify SQLite source-column bindings for this read.", call. = FALSE)
  }
  setNames(kinds, tolower(fields))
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
  # SQL projection order, not an output name's spelling, carries the type.
  for (i in seq_along(result)) {
    kind <- if (length(types) == length(result)) unname(types[i]) else ""
    if (!nzchar(kind) && !names(result)[i] %in% columns) next
    x <- result[[i]]
    if (identical(kind, "integer32")) {
      result[[i]] <- as.integer(x)
      next
    }
    if (identical(kind, "numeric") &&
        (is.numeric(x) || is.logical(x)) && !inherits(x, "integer64")) {
      result[[i]] <- as.numeric(x)
      next
    }
    out <- as.character(x)
    if (is.numeric(x) && !inherits(x, "integer64")) {
      out[!is.na(x)] <- sprintf("%.17g", x[!is.na(x)])
      out[!is.na(x) & x == 0] <- "0"
    }
    result[[i]] <- out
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
  .withDbReconnect(handle, function(conn) {
    normalize <- .categoryQueryBoundary(handle, sql, category_columns)
    result <- if (is.null(params)) DBI::dbGetQuery(conn, sql) else DBI::dbGetQuery(conn, sql, params = params)
    normalize(result)
  })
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
  threshold <- .omopDisclosureSettings()$nfilter_subset
  for (column in intersect(columns, names(df))) {
    support <- suppressWarnings(as.numeric(df[[column]]))
    df <- .omopWholeTable(df, .omopNonzeroSupport(support, threshold))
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
