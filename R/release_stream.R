# Request-local spill storage. No patient data survives the call; files are
# owner-only and SQLite's working cache is bounded. Cursors fetch fixed chunks.
.dsomopStreamQuery <- function(handle, sql, callback, size = 2048L) {
  .dsomopSnapshotReadSql(handle, sql)
  category_types <- .sqliteCategoryReadGuard(handle, sql)
  conn <- .conn(handle)
  result <- DBI::dbSendQuery(conn, sql)
  on.exit(DBI::dbClearResult(result), add = TRUE)
  repeat {
    chunk <- DBI::dbFetch(result, n = size)
    if (!nrow(chunk)) break
    names(chunk) <- tolower(names(chunk))
    callback(.coerce_integer64(.categoryReadValues(handle, chunk, types = category_types)))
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

# Identical contribution fingerprint protocol to the in-memory builder. Tokens
# are sorted on disk; mechanism-owned chunks, not input fetch sizes, define it.
.dsomopReleaseFingerprintSql <- function(conn, sql, keys, owner, family, coordinate) {
  result <- DBI::dbSendQuery(conn, paste0(sql, " ORDER BY token COLLATE BINARY"))
  on.exit(DBI::dbClearResult(result), add = TRUE)
  digests <- character(); n <- 0; total <- 0
  repeat {
    x <- DBI::dbFetch(result, n = 10000L)
    if (!nrow(x)) break
    records <- paste0(nchar(x$token, type = "bytes"), ":", x$token, ":", .dsomopReleaseIntegerString(x$contribution))
    digests <- c(digests, .dsomopDpHmac(keys$fingerprint,
      paste(c("dsomop-contribution-chunk-v2", nrow(x), records), collapse = "\n")))
    n <- n + nrow(x); total <- total + sum(x$contribution)
  }
  list(value = total, fingerprint = .dsomopDpHmac(keys$fingerprint, .dsomopDpCanonicalJson(list(
    protocol = "dsomop-contributions-v1", owner = owner, family = family,
    coordinate = coordinate, n = n, chunks = paste(digests, collapse = ",")))))
}

.dsomopReleaseRecordSql <- function(conn, policy, protection, owner) {
  keys <- .dsomopReleaseKeys(policy); support <- .dsomopReleaseSupport()
  K <- owner$cap; frac <- owner$allocation
  grid <- owner$value_grid %||% .dsomopReleaseRecordValueGrid()
  cells <- .dsomopReleaseBinKeys(grid)
  groups <- DBI::dbGetQuery(conn, paste0("SELECT stratum, COUNT(DISTINCT token) AS n FROM contributions ",
    "GROUP BY stratum HAVING COUNT(DISTINCT token) >= ", support$floor))
  groups <- groups[order(groups$stratum), , drop = FALSE]
  rows <- hist <- vector("list", nrow(groups))
  noisy <- function(family, coordinate, sql, allocation, owner_id = owner$id) {
    component <- .dsomopReleaseFingerprintSql(conn, sql, keys, owner_id, family, coordinate)
    .dsomopReleaseNoisyComponent(policy, keys, protection, list(owner = owner_id,
      population = owner$population, family = family, coordinate = coordinate,
      value = component$value, allocation = allocation, sensitivity = K,
      fingerprint = component$fingerprint))
  }
  for (i in seq_len(nrow(groups))) {
    s <- groups$stratum[i]; predicate <- paste0("stratum = ", DBI::dbQuoteString(conn, s))
    base <- paste0(" FROM contributions WHERE ", predicate)
    n <- noisy("N", paste0("stratum=", s), paste0("SELECT DISTINCT token, 1 AS contribution", base), frac$N, .DSOMOP_RELEASE_N_OWNER)
    r <- noisy("R", paste0("stratum=", s), paste0("SELECT token, COUNT(*) AS contribution", base, " GROUP BY token"), frac$R)
    admitted <- groups$n[i] >= support$dist
    if (admitted) hist[[i]] <- vapply(seq_along(cells), function(b) noisy("H",
      paste0("stratum=", s, "|cell=", cells[b]), paste0("SELECT token, COUNT(*) AS contribution", base,
        " AND bin = ", b, " GROUP BY token"), frac$H), numeric(1L))
    rows[[i]] <- data.frame(stratum = s, n_noisy = n, r_noisy = r, s_noisy = NA_real_, q_noisy = NA_real_,
      dist_ok = admitted, h_drawn = admitted, scale_id = NA_character_, lower = NA_real_, upper = NA_real_,
      stratum_order = i)
  }
  strata <- if (length(rows)) do.call(rbind, rows) else data.frame(stratum = character(), n_noisy = numeric(),
    r_noisy = numeric(), s_noisy = numeric(), q_noisy = numeric(), dist_ok = logical(), h_drawn = logical(),
    scale_id = character(), lower = numeric(), upper = numeric(), stratum_order = integer())
  .dsomopReleaseRecordFinish(policy, protection, owner, strata, hist)
}

.omopAchillesStreamRelease <- function(handle, ctx, row, route) {
  sql <- .omopAchillesSql(handle, ctx, row)
  K <- .DSOMOP_RELEASE_MULTI_CAP
  sql <- paste0("SELECT * FROM (", sql, ") raw WHERE value IS NOT NULL ORDER BY person_id, ",
    "CASE WHEN event_date IS NULL THEN 1 ELSE 0 END, event_date, ",
    "CASE WHEN record_id IS NULL THEN 1 ELSE 0 END, record_id")
  .dsomopPrivateSpool(function(conn) {
    DBI::dbExecute(conn, "CREATE TABLE contributions (token TEXT, stratum TEXT, bin INTEGER)")
    DBI::dbExecute(conn, paste0("CREATE TABLE labels (stratum TEXT PRIMARY KEY, ",
      paste0("stratum_", 1:5, " TEXT", collapse = ", "), ")"))
    keys <- .dsomopReleaseKeys(route$policy); grid <- .dsomopReleaseRecordValueGrid()
    last_person <- NULL; seen <- 0L
    .dsomopStreamQuery(handle, sql, function(x) {
      x <- x[is.finite(x$value) & !is.na(x$person_id), , drop = FALSE]
      if (!nrow(x)) return(invisible(NULL))
      # The cap follows finite-value eligibility, including at a fetch boundary.
      # The database sorts; only the last person's counter lives across chunks.
      runs <- rle(.dsomopReleasePersonIdText(x$person_id))
      ranks <- integer(nrow(x)); offset <- 0L
      for (i in seq_along(runs$values)) {
        n <- runs$lengths[i]; id <- runs$values[i]
        previous <- if (identical(last_person, id)) seen else 0L
        ranks[offset + seq_len(n)] <- previous + seq_len(n)
        last_person <<- id; seen <<- min(K, previous + n)
        offset <- offset + n
      }
      x <- x[ranks <= K, , drop = FALSE]
      if (!nrow(x)) return(invisible(NULL))
      fields <- paste0("stratum_", 1:5)
      x[fields] <- lapply(x[fields], as.character)
      stratum <- vapply(seq_len(nrow(x)), function(i) .dsomopFrame(as.character(x[i, fields])), "")
      contribution <- data.frame(token = .dsomopReleasePersonTokens(keys, route$policy, x$person_id),
        stratum = stratum, bin = .dsomopReleaseBinIndex(x$value, grid))
      DBI::dbAppendTable(conn, "contributions", contribution)
      labels <- unique(data.frame(stratum = stratum, x[fields], row.names = NULL))
      for (i in seq_len(nrow(labels))) DBI::dbExecute(conn,
        "INSERT OR IGNORE INTO labels VALUES (?, ?, ?, ?, ?, ?)", params = unname(as.list(labels[i, ])))
    })
    n <- DBI::dbGetQuery(conn, "SELECT COUNT(DISTINCT token) AS n FROM contributions")$n
    if (n < .dsomopReleaseSupport()$floor)
      return(list(df = .omopAchillesCompleteEmpty(TRUE), built = list()))
    DBI::dbExecute(conn, "CREATE INDEX contribution_stratum ON contributions(stratum, bin, token)")
    owner <- .dsomopReleaseRecordOwner(
      id = paste0("achilles/", row$analysis_id, "/release-1.7.2/records-v1"),
      estimand = paste0(row$analysis_name, "; first 10 eligible records per person; signed 1-2-5 value histogram"),
      scale_of = function(...) NULL, record_order = c("event_date", "record_id"),
      domain = list(kind = "reviewed Achilles strata"))
    built <- .dsomopReleaseRecordSql(conn, route$policy, route$protection, owner)
    st <- built$strata; out <- .omopAchillesCompleteEmpty(TRUE)
    if (nrow(st)) {
      labels <- DBI::dbGetQuery(conn, paste0("SELECT l.* FROM labels l JOIN (SELECT stratum FROM contributions ",
        "GROUP BY stratum HAVING COUNT(DISTINCT token) >= ", .dsomopReleaseSupport()$floor,
        ") admitted ON admitted.stratum = l.stratum"))
      out <- data.frame(analysis_id = row$analysis_id,
        labels[match(st$stratum, labels$stratum), paste0("stratum_", 1:5), drop = FALSE],
        count_value = st$r_display, n_persons = st$n_display,
        avg_value = st$mean, stdev_value = st$sd, p10_value = NA_real_, p25_value = NA_real_,
        median_value = NA_real_, p75_value = NA_real_, p90_value = NA_real_, row.names = NULL)
      attr(out, "dsomop_record_strata") <- st$stratum
    }
    views <- .omopReleaseRecordHistogramViews(built, out,
      list(n_col = "count_value", mean_col = "avg_value", sd_col = "stdev_value"))
    attr(out, "dsomop_record_strata") <- NULL
    list(df = out, built = list(built), extra = views)
  })
}
