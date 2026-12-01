# Closed Circe compatibility operators. These produce private fragments inside
# the ordinary recipe compiler; no endpoint, source SQL, release or persistent
# state is introduced. Every referenced source retains native role validation.

.circeEventDates <- function(h, table, role, start, options) {
  plus_one <- .sqlDateAddDays(h, start, 1L)
  recorded <- if (!is.null(role$end)) paste0("t.", role$end) else NULL
  end <- if (table == "drug_exposure") {
    paste0("COALESCE(", recorded, ", ", .sqlDateAddDays(h, start, "t.days_supply"), ", ", plus_one, ")")
  } else if (table %in% c("condition_occurrence", "device_exposure")) {
    paste0("COALESCE(", recorded, ", ", plus_one, ")")
  } else if (table %in% c("measurement", "observation", "procedure_occurrence", "death", "specimen")) {
    plus_one
  } else recorded %||% plus_one
  dates <- list(start = start, end = end)
  list(start = .sqlDateAddDays(h, dates[[options$start_field %||% "start"]], as.integer(options$start_offset %||% 0L)),
       end = .sqlDateAddDays(h, dates[[options$end_field %||% "end"]], as.integer(options$end_offset %||% 0L)))
}

.circeNumericSql <- function(h, expression, range) {
  value <- .predicateNumericLiteral(range$value)
  op <- c(lt = "<", lte = "<=", eq = "=", neq = "<>", gt = ">", gte = ">=")[range$op]
  if (length(op) && !is.na(op)) return(paste(expression, op, value))
  upper <- .predicateNumericLiteral(range$extent)
  paste0("(", expression, if (range$op == "!bt") " NOT BETWEEN " else " BETWEEN ", value, " AND ", upper, ")")
}

.circeEventPredicateSql <- function(ctx, options, predicate, catalogue) {
  h <- .compileDialect(ctx)
  if (!is.null(options$start_field)) predicate <- paste(c(predicate, "n.end_date >= n.start_date"), collapse = " AND ")
  cond <- character()
  if (!is.null(options[["age"]])) {
    year <- .sqlYear(h, "n.start_date")
    cond <- c(cond, .circeNumericSql(h, paste0("(", year, " - cp.year_of_birth)"), options[["age"]]))
  }
  if (!is.null(options$age_end)) cond <- c(cond, .circeNumericSql(h,
    paste0("(", .sqlYear(h, "n.end_date"), " - cp.year_of_birth)"), options$age_end))
  for (r in options$calculated) {
    expression <- if (r$field == "duration") .sqlDateDiffDays(h, "n.start_date", "n.end_date") else {
      col <- .predicateResolve(catalogue, if (r$field == "range_low_ratio") "range_low" else "range_high", "/circe/calculated")
      .predicateResolve(catalogue, "value", "/circe/calculated")
      paste0("(1.0 * n.value / NULLIF(n.", col$column, ", 0))")
    }
    predicate <- paste(c(predicate, .circeNumericSql(h, expression, r$range)), collapse = " AND ")
  }
  if (isTRUE(options$abnormal)) {
    for (col in c("value", "range_low", "range_high", "value_as_concept_id")) .predicateResolve(catalogue, col, "/circe/abnormal")
    predicate <- paste(c(predicate, "(n.value < n.range_low OR n.value > n.range_high OR n.value_as_concept_id IN (4155142, 4155143))"), collapse = " AND ")
  }
  for (key in c("period_start", "period_end")) if (!is.null(options[[key]])) {
    date <- .sqlDateLiteral(h, options[[key]])
    predicate <- paste(c(predicate, paste0("(n.start_date <= ", date, " AND n.end_date >= ", date, ")")), collapse = " AND ")
  }
  if (!is.null(options[["gender"]])) cond <- c(cond,
    .sqlIdInPredicate("cp.gender_concept_id", unlist(options[["gender"]])))
  if (!is.null(options$gender_set)) {
    resolved <- .compileConceptSet(ctx, options$gender_set)
    test <- .conceptPredicateSql("cp.gender_concept_id", resolved)
    if (isTRUE(options$gender_exclude)) test <- paste0("NOT (", test, ")")
    cond <- c(cond, test)
  }
  if (!is.null(options$visit_set) || !is.null(options$visit_concepts)) {
    if (!"visit_id" %in% names(catalogue$refused)) .irReject("linked visit predicate needs an event visit role", field = "/circe/visit_set")
    pred <- character()
    if (!is.null(options$visit_set)) {
      pred <- .conceptPredicateSql("cv.visit_concept_id", .compileConceptSet(ctx, options$visit_set))
      if (isTRUE(options$visit_exclude)) pred <- paste0("NOT (", pred, ")")
    }
    if (!is.null(options$visit_concepts)) pred <- c(pred, .sqlIdInPredicate("cv.visit_concept_id", unlist(options$visit_concepts)))
    predicate <- paste(c(predicate, paste0("EXISTS (SELECT 1 FROM ", .populationTable(ctx, "visit_occurrence"),
      " cv WHERE cv.visit_occurrence_id = n.visit_id AND ", paste(pred, collapse = " AND "), ")")), collapse = " AND ")
  }
  for (f in options$concept_filters) {
    col <- .predicateResolve(catalogue, f$column, "/circe/concept_filters")
    if (!isTRUE(col$concept)) .irReject("Circe concept filters need a filterable concept column", field = "/circe/concept_filters")
    resolved <- .compileConceptSet(ctx, f$concept_set)
    test <- .conceptPredicateSql(paste0("n.", col$column), resolved)
    if (isTRUE(f$exclude)) test <- paste0("NOT (", test, ")")
    predicate <- paste(c(predicate, test), collapse = " AND ")
  }
  if (length(cond)) predicate <- paste(c(predicate, paste0("EXISTS (SELECT 1 FROM ",
    .populationTable(ctx, "person"), " cp WHERE cp.person_id = n.person_id AND ",
    paste(cond, collapse = " AND "), ")")), collapse = " AND ")
  predicate
}

.circeWindowSql <- function(h, spec, alias) {
  parts <- if (!isTRUE(spec$ignore_observation)) c(
    paste0("e.start_date >= ", alias, ".op_start"), paste0("e.start_date <= ", alias, ".op_end")) else character()
  for (w in spec$windows) {
    event <- paste0("e.", if (w$field == "end") "end_date" else "start_date")
    anchor <- paste0(alias, if (w$anchor == "index_end") ".cohort_end_date" else ".cohort_start_date")
    for (side in c("lower", "upper")) {
      offset <- w[[side]]
      observed <- w[[paste0(side, "_observation")]]
      bound <- if (!is.null(offset)) .sqlDateAddDays(h, anchor, as.integer(offset)) else
        if (observed != "none") paste0(alias, if (observed == "start") ".op_start" else ".op_end") else NULL
      if (!is.null(bound)) parts <- c(parts, paste(event, if (side == "lower") ">=" else "<=", bound))
    }
  }
  parts
}

.compileCircePopulation <- function(ctx, name, node, cand, raw, cov, policy) {
  h <- .compileDialect(ctx); spec <- node$index$circe
  fragment <- function(suffix, body, deps, extra = list())
    .populationCandidateFragment(ctx, name, paste0("circe_", suffix), body, deps, indexed = TRUE, extra = extra)
  projection <- function(alias) paste(c(paste0(alias, ".cand_key AS cand_key"), .populationSelect(alias)), collapse = ", ")
  select <- function(from, limit, suffix, condition = "1 = 1") {
    body <- paste0("SELECT ", projection("c"), " FROM ", from$name, " c WHERE ", condition)
    if (limit != "all") {
      order <- c(paste0("z.cohort_start_date", if (limit == "last") " DESC"), "z.cand_key")
      body <- paste0("SELECT ", projection("y"), " FROM (SELECT z.*, ",
        .sqlRowNumber(h, "z.subject_id", order), " AS circe_rank FROM (", body,
        ") z) y WHERE y.circe_rank = 1")
    }
    fragment(suffix, body, from$name)
  }
  obs <- .coverageObservedSql(h, "c", "c.cohort_start_date", spec$prior_days, spec$post_days)
  primary <- select(cand, spec$primary_limit, "primary", obs)
  qualified <- primary
  if (!is.null(spec$additional)) {
    criteria <- .populationCriteriaFragment(ctx, name, spec$additional, primary, raw, policy,
      suffix = "circe_qualify")
    qualified <- select(criteria, spec$qualified_limit, "qualified", "c.crit_true = 1")
  }
  included <- .populationCriteriaFragment(ctx, name, node$where, qualified, raw, policy,
    suffix = "circe_include")
  included <- select(included, spec$expression_limit, "included", "c.crit_true = 1")
  # Circe always includes observation end. Invalid negative offsets are ignored
  # as end candidates, rather than silently dropping the qualifying episode.
  end <- "c.op_end"; deps <- included$name
  clamp <- function(date) paste0("CASE WHEN ", date, " >= c.cohort_start_date AND ", date,
                                " < ", end, " THEN ", date, " ELSE ", end, " END")
  if (spec$end_field != "observation_end") {
    date <- .sqlDateAddDays(h, if (spec$end_field == "start") "c.cohort_start_date" else "c.cohort_end_date",
                            as.integer(spec$end_offset))
    end <- clamp(date)
  }
  ends <- fragment("ends", paste0("SELECT c.cand_key AS cand_key, ",
    paste(.populationSelect("c", list(cohort_end_date = end)), collapse = ", "),
    " FROM ", included$name, " c"), deps)
  for (i in seq_along(spec$censors)) {
    source <- spec$censors[[i]]
    if (is.null(source$event)) .irReject("Circe censoring requires a table event", field = "/index/circe/censors")
    ev <- .compileEventByName(ctx, source$event)
    date <- paste0("(SELECT MIN(ce.start_date) FROM ", ev$name,
      " ce WHERE ce.person_id = c.subject_id AND ce.start_date >= c.cohort_start_date",
      " AND ce.start_date <= c.op_end)")
    end <- "c.cohort_end_date"
    ends <- fragment(paste0("censor", i), paste0("SELECT c.cand_key AS cand_key, ",
      paste(.populationSelect("c", list(cohort_end_date = clamp(date))), collapse = ", "),
      " FROM ", ends$name, " c"), c(ends$name, ev$name))
  }
  # Closed intervals collapse on overlap after padding, exactly as Circe-BE's
  # cohort_rows -> final_cohort. Stable representative keys remain private.
  padded <- .sqlDateAddDays(h, "c.cohort_end_date", as.integer(spec$collapse_pad))
  prior <- paste0("MAX(", padded, ") OVER (PARTITION BY c.subject_id ORDER BY c.cohort_start_date, c.cand_key",
                  " ROWS BETWEEN UNBOUNDED PRECEDING AND 1 PRECEDING)")
  mark <- fragment("mark", paste0("SELECT ", projection("c"), ", CASE WHEN ", prior,
    " >= c.cohort_start_date THEN 0 ELSE 1 END AS circe_new FROM ", ends$name, " c"), ends$name,
    list(circe_new = .fragmentColumn("integer", FALSE, "private")))
  group <- fragment("group", paste0("SELECT ", projection("c"),
    ", SUM(c.circe_new) OVER (PARTITION BY c.subject_id ORDER BY c.cohort_start_date, c.cand_key",
    " ROWS UNBOUNDED PRECEDING) AS circe_group FROM ", mark$name, " c"), mark$name,
    list(circe_group = .fragmentColumn("integer", FALSE, "private")))
  partition <- "PARTITION BY c.subject_id, c.circe_group"
  lo <- paste0("MIN(c.cohort_start_date) OVER (", partition, ")")
  hi <- paste0("MAX(c.cohort_end_date) OVER (", partition, ")")
  collapsed <- fragment("collapsed", paste0("SELECT c.cand_key AS cand_key, ",
    paste(.populationSelect("c", list(cohort_start_date = lo, cohort_end_date = hi)), collapse = ", "),
    ", ROW_NUMBER() OVER (", partition, " ORDER BY c.cohort_start_date, c.cand_key) AS circe_rank FROM ",
    group$name, " c"), group$name, list(circe_rank = .fragmentColumn("integer", FALSE, "private")))
  start <- "c.cohort_start_date"; end <- "c.cohort_end_date"
  if (!is.null(spec$censor_start)) start <- .sqlGreatest(h, start, .sqlDateLiteral(h, spec$censor_start))
  if (!is.null(spec$censor_end)) end <- .sqlLeast(h, end, .sqlDateLiteral(h, spec$censor_end))
  body <- paste0("SELECT ", paste(.populationSelect("c", list(cohort_start_date = start, cohort_end_date = end)),
                                  collapse = ", "), " FROM ", collapsed$name,
    " c WHERE c.circe_rank = 1 AND ", start, " <= ", end)
  selected <- .populationSelectionFragment(ctx, name, body, collapsed$name, indexed = TRUE)
  roster <- .populationRosterFragment(ctx, name, .rankedRosterSql(h, selected$name), selected$name, indexed = TRUE)
  # ERA padding/cropping can span or leave the entry observation component.
  # Retain entry eligibility metadata, but mark full episode identities for
  # actual observed-period intersections in downstream private reductions.
  cov$circe_rosters <- list(roster)
  list(candidates = cand, roster = roster, coverage = cov, segments = NULL)
}

.circeDemographicSql <- function(ctx, spec, state) {
  h <- .compileDialect(ctx); parts <- character()
  if (!is.null(spec$age) || length(spec$concept_filters)) .populationPersonJoin(ctx, state)
  if (!is.null(spec$age)) parts <- c(parts, .circeNumericSql(h,
    paste0("(", .sqlYear(h, "c.cohort_start_date"), " - pp.year_of_birth)"), spec$age))
  catalogue <- .predicateTableCatalogue(ctx$handle, "person", what = "Circe demographics")
  for (f in spec$concept_filters) {
    col <- .predicateResolve(catalogue, f$column, "/circe_demographic/concept_filters")
    if (!col$column %in% c("gender_concept_id", "race_concept_id", "ethnicity_concept_id"))
      .irReject("Circe demographic concepts are gender, race or ethnicity", field = "/circe_demographic")
    pred <- .conceptPredicateSql(paste0("pp.", col$column), .compileConceptSet(ctx, f$concept_set))
    if (isTRUE(f$exclude)) pred <- paste0("NOT (", pred, ")")
    parts <- c(parts, pred)
  }
  if (!is.null(spec$dates)) parts <- c(parts, .predicateSql(h, spec$dates,
    .predicateCatalogue(list(cohort_start_date = list(type = "date"), cohort_end_date = list(type = "date"))), "c", "/circe_demographic/dates"))
  if (length(parts)) paste0("(", paste(parts, collapse = " AND "), ")") else "1 = 1"
}
