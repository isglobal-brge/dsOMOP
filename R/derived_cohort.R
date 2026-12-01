# Pregnancy indexes retain absolute dates in a session-owned database cohort.
# No dates, outcomes or person identifiers are returned with its table handle.
.derivedPregnancyCohort <- function(handle, spec, mode, cohort_id, ctx = NULL) {
  if (!identical(mode, "temporary")) stop("HIP cohorts are temporary only.", call. = FALSE)
  if (length(setdiff(names(spec), c("type", "pregnancy", "inclusion_criteria"))))
    stop("Unknown pregnancy cohort fields.", call. = FALSE)
  entry <- .derivedCatalogEntries(handle)[["dsomop:derived.pregnancy"]]
  params <- .omopAnalysisSanitizeParams(entry, spec$pregnancy %||% list())
  id <- cohort_id %||% 0L
  if (!is.numeric(id) || length(id) != 1L || !is.finite(id) || id < 0 ||
      id != floor(id) || id > .Machine$integer.max) stop("Invalid cohort id.", call. = FALSE)
  episodes <- if (.dsomopReadSnapshotActive(handle)) .derivedPregnancyRead(handle, list(), params) else
    .dsomopWithReadSnapshot(handle, .derivedPregnancyRead(handle, list(), params))
  rows <- episodes[c("person_id", "episode_start_date", "episode_end_date")]
  names(rows) <- c("subject_id", "cohort_start_date", "cohort_end_date")
  h <- .sqlDialectProfile(handle, probe = TRUE)
  table <- paste0("dsomop_cohort_", as.integer(id))
  types <- c(subject_id = "bigint", cohort_start_date = "date", cohort_end_date = "date")
  empty <- paste0("SELECT ", paste(vapply(names(types), function(col)
    paste(.compileTypedNull(h, types[[col]]), "AS", col), ""), collapse = ", "),
    .compileNoTableFrom(h), " WHERE 1 = 0")
  .createTempTable(handle, table, empty)
  if (nrow(rows)) {
    for (from in seq.int(1L, nrow(rows), by = 100L)) {
      idx <- seq.int(from, min(nrow(rows), from + 99L))
      values <- vapply(idx, function(i) paste0("SELECT ", paste(vapply(names(types),
        function(col) .intervalLiteral(h, rows[[col]][i], types[[col]]), ""), collapse = ", "),
        .compileNoTableFrom(h)), "")
      .executeStatement(handle, paste0("INSERT INTO ", table, " (", paste(names(types), collapse = ", "),
        ") ", paste(values, collapse = " UNION ALL ")))
    }
  }
  # Apply every criterion privately; only the final standalone cohort is gated.
  owned_context <- is.null(ctx)
  pctx <- if (owned_context) .planContext(handle, NULL) else ctx
  if (owned_context) on.exit(.planContextClose(pctx), add = TRUE)
  table <- .applyInclusionCriteria(handle, table, spec$inclusion_criteria, ctx = pctx)
  if (owned_context) .assertMinPersons(handle, sql = paste0(
    "SELECT COUNT(DISTINCT subject_id) AS n FROM ", table))
  table
}

# Recipe indexes own their HIP cohort only until the request context closes.
.derivedPregnancyIndexTable <- function(ctx, params) {
  handle <- ctx$handle
  id <- sample.int(.Machine$integer.max, 1L)
  table <- paste0("dsomop_cohort_", id)
  while (table %in% handle$temp_tables) {
    id <- sample.int(.Machine$integer.max, 1L)
    table <- paste0("dsomop_cohort_", id)
  }
  ctx$compile_temp_tables <- unique(c(ctx$compile_temp_tables %||% character(), table))
  .cohortCreate(handle, list(type = "pregnancy_hip", pregnancy = params),
                cohort_id = id, ctx = ctx$execution)
}
