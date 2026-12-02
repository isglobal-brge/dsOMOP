# Large private medicine histories spill to request-local storage. Input fetches
# and vocabulary lookups are bounded; SQL merges intervals and reduces output.
.derivedDrugSpool <- function(handle, ctx, callback) {
  columns <- c("person_id", "drug_concept_id", "drug_exposure_start_date", "drug_exposure_end_date",
    "quantity", "days_supply", "route_concept_id")
  source <- .dqdReader(handle)("drug_exposure", columns)
  sql <- paste0("SELECT * FROM ", source, " x", if (!is.null(ctx$person_set_sql))
    paste0(" WHERE person_id IN ", ctx$person_set_sql))
  .dsomopPrivateSpool(function(conn) {
    created <- FALSE
    .dsomopStreamQuery(handle, sql, function(x) {
      for (n in grep("_date$", names(x), value = TRUE)) x[[n]] <- as.character(.derivedDate(x[[n]]))
      if (!created) { DBI::dbWriteTable(conn, "exposures", x); created <<- TRUE } else DBI::dbAppendTable(conn, "exposures", x)
    })
    if (!created) DBI::dbWriteTable(conn, "exposures", data.frame(person_id = character(), drug_concept_id = integer(),
      drug_exposure_start_date = character(), drug_exposure_end_date = character(), quantity = numeric(),
      days_supply = numeric(), route_concept_id = integer()))
    normalize <- .categoryQueryBoundary(.categoryConnectionHandle(conn), "SELECT * FROM exposures")
    each <- function(fn) {
      last <- 0
      repeat {
        x <- normalize(DBI::dbGetQuery(conn, paste0("SELECT rowid AS input_row, * FROM exposures WHERE rowid > ", last, " ORDER BY rowid LIMIT 2048")))
        if (!nrow(x)) break
        last <- tail(x$input_row, 1L)
        fn(x)
      }
    }
    callback(conn, each)
  })
}

.derivedDoseStream <- function(handle, ctx, params) {
  .derivedCheckWindow(params)
  .derivedDrugSpool(handle, ctx, function(conn, each) {
    DBI::dbExecute(conn, paste0("CREATE TABLE doses (person_id TEXT, ingredient_concept_id INTEGER, unit TEXT, ",
      "dose REAL, ddd REAL, lo REAL, hi REAL, known INTEGER)"))
    each(function(x) {
      ids <- unique(x$drug_concept_id)
      s <- .derivedReadTable(handle, "drug_strength", c("drug_concept_id", "ingredient_concept_id", "amount_value",
        "amount_unit_concept_id", "numerator_value", "numerator_unit_concept_id", "denominator_value",
        "denominator_unit_concept_id", "invalid_reason"), vocabulary = TRUE,
        predicate = .sqlIdInPredicate("drug_concept_id", ids))
      s <- s[is.na(s$invalid_reason) | !nzchar(s$invalid_reason), , drop = FALSE]; s$invalid_reason <- NULL
      ids <- unique(unlist(s[c("amount_unit_concept_id", "numerator_unit_concept_id", "denominator_unit_concept_id")]))
      u <- .derivedReadTable(handle, "concept", c("concept_id", "concept_code"), vocabulary = TRUE,
        predicate = .sqlIdInPredicate("concept_id", ids[!is.na(ids)]))
      # Treat each input row independently for arithmetic; SQL later combines
      # all rows of each person/ingredient and unions their exposed intervals.
      persons <- .dsomopReleasePersonIdText(x$person_id)
      x$person_id <- seq_len(nrow(x))
      intervals <- .derivedDrugIntervals(x, params$start_date, params$end_date)
      doses <- .derivedDose(x, s, u, params$start_date, params$end_date, params$ddd_reference, params$quantity_unit %||% "omop")
      if (!nrow(doses)) return(invisible(NULL))
      j <- match(doses$person_id, intervals$person_id)
      DBI::dbAppendTable(conn, "doses", data.frame(person_id = persons[doses$person_id],
        ingredient_concept_id = doses$ingredient_concept_id, unit = doses$unit, dose = doses$cumulative_dose,
        ddd = doses$cumulative_ddd, lo = as.numeric(intervals$lo[j]), hi = as.numeric(intervals$hi[j]),
        known = as.integer(intervals$duration_known[j])))
    })
    # Running previous maximum, rather than LAG(end), also merges nested eras.
    DBI::dbExecute(conn, "CREATE INDEX dose_person ON doses(person_id, ingredient_concept_id, lo, hi)")
    sql <- paste0("WITH ordered AS (SELECT *, MAX(hi) OVER (PARTITION BY person_id, ingredient_concept_id ",
      "ORDER BY lo, hi ROWS BETWEEN UNBOUNDED PRECEDING AND 1 PRECEDING) AS previous FROM doses), ",
      "parts AS (SELECT *, CASE WHEN previous >= lo THEN MAX(0, hi - previous) ELSE hi - lo + 1 END AS days FROM ordered) ",
      "SELECT person_id, ingredient_concept_id, CASE WHEN COUNT(DISTINCT unit) = 1 AND COUNT(unit) = COUNT(*) THEN MIN(unit) END AS unit, ",
      "CASE WHEN COUNT(DISTINCT unit) = 1 AND COUNT(unit) = COUNT(*) AND COUNT(dose) = COUNT(*) THEN SUM(dose) END AS cumulative_dose, ",
      "CASE WHEN MIN(known) = 1 THEN SUM(days) END AS exposed_days, CASE WHEN COUNT(ddd) = COUNT(*) THEN SUM(ddd) END AS cumulative_ddd ",
      "FROM parts GROUP BY person_id, ingredient_concept_id ORDER BY person_id, ingredient_concept_id")
    out <- .readCategoryQuery(.categoryConnectionHandle(conn), sql)
    out$person_id <- as.character(out$person_id)
    out$unit <- as.character(out$unit)
    for (name in c("ingredient_concept_id", "cumulative_dose", "exposed_days", "cumulative_ddd"))
      out[[name]] <- as.numeric(out[[name]])
    out$average_daily_dose <- out$cumulative_dose / out$exposed_days
    out$average_daily_ddd <- out$cumulative_ddd / out$exposed_days
    out[c("person_id", "ingredient_concept_id", "unit", "cumulative_dose", "exposed_days",
      "average_daily_dose", "cumulative_ddd", "average_daily_ddd")]
  })
}

.derivedMappedStream <- function(handle, ctx, params, pathways = FALSE) {
  .derivedCheckWindow(params)
  .derivedDrugSpool(handle, ctx, function(conn, each) {
    DBI::dbExecute(conn, "CREATE TABLE intervals (person_id TEXT, group_id TEXT, lo REAL, hi REAL)")
    each(function(x) {
      x <- .derivedDrugIntervals(x, params$start_date, params$end_date)
      map <- .derivedDrugMap(handle, x, params$grouping, params$atc_level)
      x <- merge(x, unique(map), by.x = "drug_concept_id", by.y = "descendant_concept_id")
      x <- x[!is.na(x$group_id), , drop = FALSE]
      if (nrow(x)) DBI::dbAppendTable(conn, "intervals", data.frame(person_id = .dsomopReleasePersonIdText(x$person_id),
        group_id = as.character(x$group_id), lo = as.numeric(x$lo), hi = as.numeric(x$hi)))
    })
    DBI::dbExecute(conn, "CREATE INDEX interval_person ON intervals(person_id, group_id, lo, hi)")
    if (!pathways) {
      DBI::dbExecute(conn, "CREATE TABLE persons (person_id TEXT PRIMARY KEY)")
      source <- .dqdReader(handle)("person", "person_id")
      .dsomopStreamQuery(handle, paste0("SELECT DISTINCT person_id FROM ", source, " p",
        if (!is.null(ctx$person_set_sql)) paste0(" WHERE person_id IN ", ctx$person_set_sql)), function(x)
          DBI::dbAppendTable(conn, "persons", data.frame(person_id = .dsomopReleasePersonIdText(x$person_id))))
      out <- DBI::dbGetQuery(conn, paste0("SELECT p.person_id, COUNT(DISTINCT i.group_id) AS n_treatments FROM persons p ",
        "LEFT JOIN intervals i ON i.person_id = p.person_id GROUP BY p.person_id ORDER BY p.person_id"))
      out$polypharmacy <- cut(out$n_treatments, c(-Inf, 4, 9, Inf), labels = c("0-4", "5-9", "10+"), right = TRUE)
      return(out)
    }
    gap <- as.integer(params$gap_days %||% 0L)
    DBI::dbExecute(conn, paste0("CREATE TABLE eras AS WITH ordered AS (SELECT *, MAX(hi) OVER ",
      "(PARTITION BY person_id, group_id ORDER BY lo, hi ROWS BETWEEN UNBOUNDED PRECEDING AND 1 PRECEDING) AS previous FROM intervals), ",
      "numbered AS (SELECT *, SUM(CASE WHEN previous IS NULL OR lo > previous + ", gap + 1,
      " THEN 1 ELSE 0 END) OVER (PARTITION BY person_id, group_id ORDER BY lo, hi ROWS UNBOUNDED PRECEDING) AS era FROM ordered) ",
      "SELECT person_id, group_id, MIN(lo) AS lo, MAX(hi) AS hi FROM numbered GROUP BY person_id, group_id, era"))
    DBI::dbExecute(conn, "CREATE INDEX era_person ON eras(person_id, lo, hi)")
    DBI::dbExecute(conn, paste0("CREATE TABLE paths AS WITH boundaries AS (SELECT person_id, lo AS day FROM eras UNION ",
      "SELECT person_id, hi + 1 AS day FROM eras), labelled AS (SELECT b.person_id, b.day, COALESCE((SELECT GROUP_CONCAT(group_id, '+') ",
      "FROM (SELECT DISTINCT e.group_id FROM eras e WHERE e.person_id = b.person_id AND e.lo <= b.day AND e.hi >= b.day ORDER BY e.group_id)), 'gap') AS label ",
      "FROM boundaries b WHERE b.day < (SELECT MAX(hi) + 1 FROM eras e WHERE e.person_id = b.person_id)), ",
      "previous AS (SELECT *, LAG(label) OVER (PARTITION BY person_id ORDER BY day) AS previous FROM labelled) ",
      "SELECT person_id, GROUP_CONCAT(label, ' > ') AS pathway FROM (SELECT * FROM previous WHERE previous IS NULL OR previous <> label ORDER BY person_id, day) GROUP BY person_id"))
    DBI::dbExecute(conn, "CREATE TABLE path_counts AS SELECT pathway, COUNT(*) AS n FROM paths GROUP BY pathway")
    floor <- .omopDisclosureSettings()$nfilter_tab
    out <- .readCategoryQuery(.categoryConnectionHandle(conn), paste0("SELECT pathway, n AS person_count FROM path_counts WHERE n >= ", floor,
      " UNION ALL SELECT 'other' AS pathway, SUM(n) AS person_count FROM path_counts WHERE n < ", floor,
      " HAVING SUM(n) >= ", floor, " ORDER BY pathway"), category_columns = "pathway")
    data.frame(pathway = as.character(out$pathway), person_count = as.numeric(out$person_count))
  })
}
