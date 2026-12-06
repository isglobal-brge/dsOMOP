.dsomopStreamQuery <- function(handle, sql, callback, size = 2048L) {
  normalize <- .categoryQueryBoundary(handle, sql)
  conn <- .conn(handle)
  result <- DBI::dbSendQuery(conn, sql)
  on.exit(DBI::dbClearResult(result), add = TRUE)
  repeat {
    chunk <- normalize(DBI::dbFetch(result, n = size))
    if (!nrow(chunk)) break
    names(chunk) <- tolower(names(chunk))
    callback(.coerce_integer64(chunk))
  }
  invisible(NULL)
}

.dsomopPrivateSpool <- function(callback) {
  directory <- tempfile("dsomop-analysis-")
  dir.create(directory, mode = "0700")
  on.exit(unlink(directory, recursive = TRUE), add = TRUE)
  conn <- DBI::dbConnect(RSQLite::SQLite(), file.path(directory, "private.sqlite"))
  on.exit(DBI::dbDisconnect(conn), add = TRUE, after = FALSE)
  DBI::dbExecute(conn, "PRAGMA cache_size = -8192")
  DBI::dbExecute(conn, "PRAGMA temp_store = FILE")
  callback(conn)
}
