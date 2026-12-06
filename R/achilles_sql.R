# Complete Achilles queries retain their private substrate in SQL. Only
# aggregate cells or a capped, streamed contribution relation leave the CDM.
.omopAchillesRelation <- function(h, table, columns, ctx = NULL) {
  relation <- tryCatch(.dqdReader(h)(table, columns), dsomop_dqd_unavailable = function(e)
    stop("This analysis requires CDM tables or columns unavailable on this connection.", call. = FALSE))
  if (!"person_id" %in% columns) return(relation)
  paste0("(SELECT e.* FROM ", relation, " e", .omopScopeJoin(ctx, "e", "person_id")$join,
    if (table != "person") paste0(" WHERE EXISTS (SELECT 1 FROM ",
      .qualifyTable(h, "person"), " p WHERE p.person_id = e.person_id)") else "", ")")
}

.omopAchillesSql <- function(h, ctx, row) {
  blocked <- .omopAchillesCompleteRestriction(row)
  if (!is.null(blocked)) stop(blocked, call. = FALSE)
  id <- row$analysis_id; rem <- id %% 100L
  read <- function(table, columns, scoped = TRUE) .omopAchillesRelation(h, table, unique(columns), if (scoped) ctx else NULL)
  text <- function(x) .omopTextCastSql(h, x, 255L)
  project <- function(from, strata = character(), value = "NULL", date = "NULL",
                      record = "x.person_id", entity = "NULL", where = "1 = 1") {
    s <- c(vapply(strata, text, ""), rep(text("NULL"), 5L - length(strata)))
    paste0("SELECT x.person_id, ", paste(paste0(s, " AS stratum_", 1:5), collapse = ", "),
      ", ", value, " AS value, ", date, " AS event_date, ", record,
      " AS record_id, ", entity, " AS entity_id FROM ", from, " WHERE ", where)
  }
  difference <- function(a, b) .sqlDateDiffDays(h, a, b)
  year <- function(x) .sqlYear(h, x)
  month <- function(x) paste0("(", year(x), " * 100 + ", .sqlMonth(h, x), ")")
  domains <- .omopAchillesCompleteDomains()
  if (id %in% 1100:1103) {
    care <- id %in% c(1102L, 1103L)
    p <- read("person", c("person_id", if (care) "care_site_id" else "location_id"))
    l <- read("location", c("location_id", "zip"), FALSE)
    from <- paste0(p, " x", if (care) paste0(" JOIN ",
      read("care_site", c("care_site_id", "location_id"), FALSE), " c ON c.care_site_id = x.care_site_id"),
      " LEFT JOIN ", l, " l ON l.location_id = ", if (care) "c.location_id" else "x.location_id")
    return(project(from, .omopQueryLibraryZipPrefixExpr(h, "l.zip"),
      entity = if (care) "c.care_site_id" else "NULL"))
  }
  if (id %in% c(7L, 8L, 9L, 11L)) {
    if (id == 11L) return(project(paste0(read("person", c("person_id", "year_of_birth", "gender_concept_id")), " x"),
      c("FLOOR(x.year_of_birth / 10.0) * 10", "x.gender_concept_id"),
      where = paste0("NOT EXISTS (SELECT 1 FROM ", read("death", "person_id", FALSE), " d WHERE d.person_id = x.person_id)")))
    field <- c(`7` = "provider_id", `8` = "location_id", `9` = "care_site_id")[[as.character(id)]]
    return(project(paste0(read("person", c("person_id", field)), " x"), where = paste0("x.", field,
      " IS NOT NULL AND NOT EXISTS (SELECT 1 FROM ", read(sub("_id$", "", field), field, FALSE),
      " r WHERE r.", field, " = x.", field, ")")))
  }
  if (id == 119L) return(project(paste0(read("observation_period", c("person_id", "period_type_concept_id")), " x"), "x.period_type_concept_id"))
  if (id %in% c(300L, 301L, 303L, 1200:1203)) {
    table <- if (id < 1000L) "provider" else "care_site"; field <- paste0(table, "_id")
    concept <- if (id < 1000L) "specialty_concept_id" else "place_of_service_concept_id"
    source <- if (id %in% c(300L, 301L, 1200L, 1202L)) "person" else "visit_occurrence"
    extra <- if (id == 303L) "visit_concept_id" else if (id == 1203L) "discharged_to_concept_id"
    from <- paste0(read(source, c("person_id", field, extra)), " x JOIN ", read(table, c(field, concept), FALSE),
      " r ON r.", field, " = x.", field)
    strata <- if (id == 300L) character() else if (id == 1203L) "x.discharged_to_concept_id" else paste0("r.", concept)
    if (id == 303L) strata <- c(strata, "x.visit_concept_id")
    return(project(from, strata, entity = if (id %in% c(300L, 301L, 1202L)) paste0("x.", field) else "NULL"))
  }
  if (id %in% 511:515) {
    d <- domains[[c("4", "7", "2", "6", "8")[id - 510L]]]
    from <- paste0("(SELECT person_id, MAX(", d$date, ") AS last_date FROM ", read(d$table, c("person_id", d$date)),
      " e GROUP BY person_id) x JOIN (SELECT person_id, MIN(death_date) AS death_date FROM ",
      read("death", c("person_id", "death_date")), " d GROUP BY person_id) d ON d.person_id = x.person_id")
    return(project(from, value = difference("d.death_date", "x.last_date"), date = "d.death_date"))
  }
  if (id %in% c(1502:1511, 1602:1608, 1610L)) {
    drug <- id < 1600L; d <- domains[[if (drug) "7" else "6"]]
    fields <- c("paid_patient_copay", "paid_patient_coinsurance", "paid_patient_deductible", "paid_by_payer",
      "paid_by_primary", "paid_by_patient", "total_paid", "paid_ingredient_cost", "paid_dispensing_fee", "total_cost")
    value <- if (id == 1610L) "revenue_code_concept_id" else fields[id %% 100L - 1L]
    from <- paste0(read(d$table, c("person_id", d$key, d$concept, d$date)), " x JOIN ",
      read("cost", c("cost_id", "cost_event_id", "cost_domain_id", "currency_concept_id", value), FALSE),
      " c ON c.cost_event_id = x.", d$key, " AND c.cost_domain_id = '", if (drug) "Drug" else "Procedure", "'")
    return(project(from, if (id == 1610L) paste0("c.", value) else c(paste0("x.", d$concept), "c.currency_concept_id"),
      paste0("c.", value), paste0("x.", d$date), "c.cost_id"))
  }
  if (id %in% c(226L, 1326L)) {
    visit <- if (id == 226L) "visit_occurrence" else "visit_detail"; key <- paste0(visit, "_id")
    concept <- if (id == 226L) "visit_concept_id" else "visit_detail_concept_id"
    v <- read(visit, c(key, concept), FALSE)
    return(paste(vapply(domains[c("4", "6", "7", "8", "18", "21")], function(d)
      project(paste0(read(d$table, c("person_id", key)), " x LEFT JOIN ", v, " v ON v.", key, " = x.", key),
        c(paste0("COALESCE(v.", concept, ", 0)"), .quoteLiteral(d$table, h))), ""), collapse = " UNION ALL "))
  }
  if (id == 2004L) {
    bits <- vapply(domains[c("4", "7", "21", "18", "5", "6", "8")], function(d) paste0(
      "CASE WHEN EXISTS (SELECT 1 FROM ", read(d$table, "person_id", FALSE),
      " e WHERE e.person_id = x.person_id) THEN '1' ELSE '0' END"), "")
    pattern <- paste0("CONCAT(", paste(bits, collapse = ", "), ")")
    return(.sql_translate(project(paste0(read("person", "person_id"), " x"), pattern), h$target_dialect))
  }
  if (id %in% c(110:117, 1406:1415)) {
    payer <- id >= 1400L; suffix <- if (payer) id - 1300L else id
    table <- if (payer) "payer_plan_period" else "observation_period"
    start <- paste0(table, "_start_date"); end <- paste0(table, "_end_date"); key <- paste0(table, "_id")
    from <- paste0(read(table, c("person_id", key, start, end)), " x JOIN ",
      read("person", c("person_id", "year_of_birth", "gender_concept_id"), FALSE), " p ON p.person_id = x.person_id")
    a <- paste0("x.", start); b <- paste0("x.", end)
    if (suffix %in% c(106L, 107L)) {
      from <- paste0("(SELECT x.*, p.year_of_birth, p.gender_concept_id, ROW_NUMBER() OVER (PARTITION BY x.person_id ORDER BY ",
        a, ", x.", key, ") AS rn FROM ", from, ") x")
      return(project(from, if (suffix == 106L) "x.gender_concept_id" else paste0("FLOOR((", year(a), " - x.year_of_birth) / 10.0)"),
        difference(a, b), a, paste0("x.", key), where = "x.rn = 1"))
    }
    if (suffix == 113L) return(project(paste0("(SELECT x.person_id, COUNT(*) AS n FROM ", from,
      " GROUP BY x.person_id) x"), "x.n"))
    if (suffix %in% c(111L, 112L, 114L, 115L)) return(project(from,
      if (suffix %in% c(111L, 112L)) month(if (suffix == 111L) a else b) else character(),
      where = if (suffix == 114L) paste0(year(a), " < p.year_of_birth") else if (suffix == 115L) paste0(b, " < ", a) else "1 = 1"))
    monthly <- suffix %in% c(110L, 117L)
    starts <- seq(as.Date("1900-01-01"), as.Date(paste0(.dsomopToolsReferenceYear() + 1L, "-01-01")), by = if (monthly) "month" else "year")
    # The calendar is public and small. Chunk UNIONs for engines with a 500
    # compound-select limit; no observed extrema define this domain.
    selects <- vapply(seq_len(length(starts) - 1L), function(i) paste0("SELECT ",
      .sqlDateLiteral(h, as.character(starts[i])), " AS lo, ", .sqlDateLiteral(h, as.character(starts[i + 1L] - 1L)),
      " AS hi, ", .quoteLiteral(format(starts[i], if (monthly) "%Y%m" else "%Y"), h), " AS label"), "")
    chunks <- split(selects, ceiling(seq_along(selects) / 300L))
    calendar <- paste(vapply(chunks, function(z) paste0("SELECT * FROM (", paste(z, collapse = " UNION ALL "), ") calpart"), ""), collapse = " UNION ALL ")
    return(project(paste0(from, " CROSS JOIN (", calendar, ") cal"),
      c("cal.label", if (suffix == 116L) c("p.gender_concept_id", paste0("FLOOR((", year("cal.lo"), " - p.year_of_birth) / 10.0)"))),
      where = if (suffix %in% c(109L, 110L)) paste0(a, " <= cal.lo AND ", b, " >= cal.hi") else paste0(a, " <= cal.hi AND ", b, " >= cal.lo")))
  }
  d <- domains[[as.character(id %/% 100L)]]
  if (is.null(d)) stop("This analysis requires a reviewed SQL kernel.", call. = FALSE)
  names <- unlist(row[paste0("stratum_", 1:5, "_name")], use.names = FALSE)
  names <- names[!is.na(names)]; names[names == "unit_as_concept_id"] <- "unit_concept_id"
  extra <- setdiff(names[grepl("_concept_id$", names)], "gender_concept_id")
  if (id %in% c(807L, 1807L, 1815:1817)) extra <- union(extra, "unit_concept_id")
  if (id %in% c(1811L, 1814L, 1819L, 1821L, 1833L, 1815:1817)) extra <- union(extra, c("value_as_number", "value_as_concept_id"))
  if (id %in% 1816:1817) extra <- union(extra, c("range_low", "range_high"))
  if (row$distribution == 1L || grepl("end date <", row$analysis_name)) extra <- union(extra, d$end)
  invalid <- c(provider = "provider_id", visit_occurrence = "visit_occurrence_id", care_site = "care_site_id")
  targets <- names(invalid)[vapply(c("invalid provider", "invalid visit", "invalid care_site"), grepl, logical(1), x = row$analysis_name)]
  extra <- union(extra, unname(invalid[targets]))
  from <- paste0(read(d$table, c("person_id", d$key, d$concept, d$date, extra)), " x JOIN ",
    read("person", c("person_id", "year_of_birth", "gender_concept_id"), FALSE), " p ON p.person_id = x.person_id")
  event <- paste0("x.", d$date); concept <- paste0("x.", d$concept)
  op <- read("observation_period", c("person_id", "observation_period_start_date", "observation_period_end_date"), FALSE)
  inside <- paste0("EXISTS (SELECT 1 FROM ", op, " op WHERE op.person_id = x.person_id AND ", event,
    " >= op.observation_period_start_date AND ", event, " <= op.observation_period_end_date)")
  where <- "1 = 1"
  if (rem %in% c(10L, 31L, 32L)) where <- paste0("NOT ", inside) else
    if (rem != 24L && !grepl("invalid|end date <", row$analysis_name)) where <- inside
  if (grepl("end date <", row$analysis_name)) where <- paste0(where, " AND x.", d$end, " < ", event)
  for (target in targets) {
    field <- invalid[[target]]
    where <- paste0(where, " AND x.", field, " IS NOT NULL AND NOT EXISTS (SELECT 1 FROM ",
      read(target, field, FALSE), " r WHERE r.", field, " = x.", field, ")")
  }
  if (id %in% c(1811L, 1819L)) where <- paste0(where, " AND x.value_as_number IS NOT NULL AND ", concept, " <> 0")
  if (id == 1821L) where <- paste0(where, " AND x.value_as_number IS NULL")
  if (id %in% c(1814L, 1833L)) where <- paste0(where, " AND x.value_as_number IS NULL AND (x.value_as_concept_id IS NULL OR x.value_as_concept_id = 0)")
  if (id %in% 1815:1817) where <- paste0(where, " AND x.unit_concept_id IS NOT NULL AND x.value_as_number IS NOT NULL")
  if (id %in% 1816:1817) where <- paste0(where, " AND x.range_low IS NOT NULL AND x.range_high IS NOT NULL")
  if (rem %in% c(24L, 91L, 31L, 32L) || id == 1833L) names <- character()
  strata <- vapply(names, function(n) {
    if (n == "calendar month") return(month(event))
    if (n == "calendar year") return(year(event))
    if (n %in% c("age decile", "age_decile")) return(paste0("FLOOR((", year(event), " - p.year_of_birth) / 10.0)"))
    if (n == "gender_concept_id") return("p.gender_concept_id")
    if (!n %in% c(d$key, d$concept, d$date, extra)) stop("This analysis requires a specialized SQL kernel.", call. = FALSE)
    paste0("x.", n)
  }, "")
  if (rem == 24L) {
    grouped <- paste0("SELECT x.person_id, ", concept, " AS concept, COUNT(*) AS n FROM ", from,
      " WHERE ", where, " AND ", concept, " <> 0 GROUP BY x.person_id, ", concept)
    return(project(paste0("(", grouped, ") x JOIN (", grouped, ") y ON y.person_id = x.person_id AND y.concept <> x.concept"),
      c("x.concept", "y.concept"), "x.n * y.n"))
  }
  if (rem == 91L) {
    grouped <- paste0("SELECT x.person_id, ", concept, " AS concept, COUNT(*) AS n FROM ", from,
      " WHERE ", where, " GROUP BY x.person_id, ", concept)
    grid <- .DSOMOP_TOOLS_COUNT_BREAKS
    bin <- paste0("CASE ", paste(vapply(seq_len(length(grid) - 1L), function(i) paste0(
      "WHEN x.n < ", grid[i + 1L], " THEN ", grid[i]), ""), collapse = " "), " ELSE ", tail(grid, 1L), " END")
    return(project(paste0("(", grouped, ") x"), c("x.concept", bin)))
  }
  value <- "NULL"
  if (row$distribution == 1L) {
    if (rem == 3L) return(project(paste0("(SELECT x.person_id, COUNT(DISTINCT ", concept, ") AS n FROM ",
      from, " WHERE ", where, " GROUP BY x.person_id) x"), value = "x.n"))
    if (rem == 6L) {
      from <- paste0("(SELECT x.*, p.year_of_birth, p.gender_concept_id, ROW_NUMBER() OVER (PARTITION BY x.person_id, ",
        concept, " ORDER BY ", event, ", x.", d$key, ") AS rn FROM ", from, " WHERE ", where, ") x")
      where <- "x.rn = 1"; value <- paste0(year(event), " - x.year_of_birth")
      strata <- c(concept, "x.gender_concept_id")
    } else if (id %in% 1815:1817) {
      value <- paste0("x.", c("value_as_number", "range_low", "range_high")[id - 1814L])
      strata <- c(concept, "x.unit_concept_id")
    } else value <- difference(event, paste0("x.", d$end))
  }
  project(from, strata, value, event, paste0("x.", d$key), where = where)
}

.omopAchillesSqlCounts <- function(h, ctx, row) {
  if (row$distribution == 1L) return(.omopAchillesSqlDistribution(h, ctx, row))
  sql <- .omopAchillesSql(h, ctx, row)
  strata <- paste0("stratum_", 1:5)
  persons <- grepl("Number of persons|Number of distinct people", row$analysis_name)
  entity <- row$analysis_id %in% c(300L, 301L, 1202L, 1102L, 1103L)
  count <- if (persons) "COUNT(DISTINCT person_id)" else if (entity) "COUNT(DISTINCT entity_id)" else "COUNT(*)"
  result <- .executeQuery(h, paste0("SELECT ", row$analysis_id, " AS analysis_id, ", paste(strata, collapse = ", "),
    ", ", count, " AS count_value, COUNT(DISTINCT person_id) AS n_persons FROM (", sql,
    ") raw", if (row$distribution == 1L) " WHERE value IS NOT NULL" else "", " GROUP BY ", paste(strata, collapse = ", ")))
  if (!nrow(result)) return(.omopAchillesCompleteEmpty(row$distribution == 1L))
  for (s in strata) result[[s]] <- as.character(result[[s]])
  if (row$distribution == 1L) for (column in .OMOP_DIST_FIELDS) result[[column]] <- rep(NA_real_, nrow(result))
  result
}

.omopAchillesSqlPairs <- function(h, ctx, row) {
  raw <- .omopAchillesSql(h, ctx, row)
  out <- .executeQuery(h, paste0("SELECT stratum_1, stratum_2, COUNT(DISTINCT person_id) AS n, SUM(value) AS pairs ",
    "FROM (", raw, ") x GROUP BY stratum_1, stratum_2"))
  floor <- max(.omopDisclosureSettings()$nfilter_subset, .omopDisclosureSettings()$nfilter_tab)
  out <- .omopWholeTable(out, .omopNonzeroSupport(out$n, floor))
  if (!nrow(out)) return(.omopAchillesCompleteEmpty())
  out$n <- as.numeric(out$n); out$pairs <- as.numeric(out$pairs)
  out <- out[order(out$stratum_1, -out$n, -out$pairs, out$stratum_2, method = "radix"), , drop = FALSE]
  ranks <- ave(seq_len(nrow(out)), out$stratum_1, FUN = seq_along)
  result <- data.frame(analysis_id = row$analysis_id, stratum_1 = as.character(out$stratum_1),
    stratum_2 = as.character(out$stratum_2), stratum_3 = as.character(ranks),
    stratum_4 = as.character(out$n), stratum_5 = as.character(out$pairs), count_value = out$n, n_persons = out$n)
  result[ranks <= 10L, , drop = FALSE]
}

.omopAchillesSqlQuality <- function(h, ctx, row) {
  d <- .omopAchillesCompleteDomains()[[as.character(row$analysis_id %/% 100L)]]
  x <- .omopAchillesRelation(h, d$table, c("person_id", d$date), ctx)
  op <- .omopAchillesRelation(h, "observation_period", c("person_id", "observation_period_start_date", "observation_period_end_date"))
  inside <- paste0("EXISTS (SELECT 1 FROM ", op, " op WHERE op.person_id = x.person_id AND x.", d$date,
    " >= op.observation_period_start_date AND x.", d$date, " <= op.observation_period_end_date)")
  per_person <- paste0("SELECT x.person_id, COUNT(*) AS records, SUM(CASE WHEN ", inside,
    " THEN 0 ELSE 1 END) AS outside FROM ", x, " x GROUP BY x.person_id")
  z <- .executeQuery(h, paste0("SELECT COUNT(*) AS persons, SUM(records) AS records, SUM(outside) AS outside_records, ",
    "SUM(CASE WHEN outside > 0 THEN 1 ELSE 0 END) AS outside_persons FROM (", per_person, ") p"))
  floor <- max(.omopDisclosureSettings()$nfilter_subset, .omopDisclosureSettings()$nfilter_tab)
  if (!nrow(z) || is.na(z$outside_persons) || z$outside_persons < floor || z$persons - z$outside_persons < floor)
    return(.omopAchillesCompleteEmpty())
  persons <- row$analysis_id %% 100L == 31L
  n <- as.numeric(if (persons) z$outside_persons else z$outside_records)
  total <- as.numeric(if (persons) z$persons else z$records)
  data.frame(analysis_id = row$analysis_id, stratum_1 = as.character(if (total > 0) n / total else NA_real_),
    stratum_2 = as.character(n), stratum_3 = as.character(total), stratum_4 = NA_character_, stratum_5 = NA_character_,
    count_value = if (persons) z$outside_persons else z$outside_records, n_persons = z$outside_persons)
}

.omopAchillesSqlMissing <- function(h, ctx, row) {
  x <- .omopAchillesRelation(h, "measurement", c("person_id", "measurement_concept_id", "measurement_date", "value_as_number", "value_as_concept_id"), ctx)
  op <- .omopAchillesRelation(h, "observation_period", c("person_id", "observation_period_start_date", "observation_period_end_date"))
  raw <- paste0("SELECT x.*, CASE WHEN value_as_number IS NULL AND (value_as_concept_id IS NULL OR value_as_concept_id = 0) ",
    "THEN 1 ELSE 0 END AS missing FROM ", x, " x WHERE EXISTS (SELECT 1 FROM ", op,
    " op WHERE op.person_id = x.person_id AND x.measurement_date >= op.observation_period_start_date AND x.measurement_date <= op.observation_period_end_date)")
  z <- .executeQuery(h, paste0("SELECT measurement_concept_id AS concept, COUNT(*) AS records, SUM(missing) AS absent, ",
    "COUNT(DISTINCT person_id) AS persons, COUNT(DISTINCT CASE WHEN missing = 1 THEN person_id END) AS yes, ",
    "COUNT(DISTINCT CASE WHEN missing = 0 THEN person_id END) AS no FROM (", raw, ") x GROUP BY measurement_concept_id"))
  floor <- max(.omopDisclosureSettings()$nfilter_subset, .omopDisclosureSettings()$nfilter_tab)
  z <- .omopWholeTable(z, .omopNonzeroSupport(z$yes, floor) & .omopNonzeroSupport(z$no, floor))
  if (!nrow(z)) return(.omopAchillesCompleteEmpty())
  n <- as.numeric(z$absent); total <- as.numeric(z$records)
  data.frame(analysis_id = row$analysis_id, stratum_1 = as.character(z$concept), stratum_2 = as.character(n),
    stratum_3 = as.character(ifelse(total > 0, n / total, NA_real_)), stratum_4 = NA_character_, stratum_5 = NA_character_,
    count_value = z$records, n_persons = z$persons)
}

.OMOP_DIST_FIELDS <- c("avg_value", "stdev_value", "median_value",
                       "p10_value", "p25_value", "p75_value", "p90_value")

# Stream into a private, request-local spool. Exact quantiles are computed by
# SQL ranks; the final catalogue gate checks persons, masks small distributions
# and removes extrema. No patient rows are returned to the analyst.
.omopAchillesSqlDistribution <- function(h, ctx, row) {
  .dsomopPrivateSpool(function(conn) {
    .dsomopStreamQuery(h, .omopAchillesSql(h, ctx, row), function(x) {
      x <- x[is.finite(x$value), c("person_id", paste0("stratum_", 1:5), "value"), drop = FALSE]
      x$person_id <- .omopPersonIdText(x$person_id)
      for (s in paste0("stratum_", 1:5)) x[[s]] <- as.character(x[[s]])
      if (!DBI::dbExistsTable(conn, "values_private")) DBI::dbWriteTable(conn, "values_private", x) else
        DBI::dbAppendTable(conn, "values_private", x)
    })
    if (!DBI::dbExistsTable(conn, "values_private")) return(.omopAchillesCompleteEmpty(TRUE))
    strata <- paste(paste0("stratum_", 1:5), collapse = ", ")
    quantile <- function(p, name) {
      rank <- paste0("CAST((n - 1) * ", p, " AS INTEGER) + 1")
      a <- paste0("MAX(CASE WHEN rn = ", rank, " THEN value END)")
      b <- paste0("COALESCE(MAX(CASE WHEN rn = ", rank, " + 1 THEN value END), ", a, ")")
      paste0(a, " + ((MAX(n) - 1) * ", p, " - CAST((MAX(n) - 1) * ", p,
             " AS INTEGER)) * (", b, " - ", a, ") AS ", name)
    }
    sql <- paste0("WITH ranked AS (SELECT *, ROW_NUMBER() OVER (PARTITION BY ", strata,
      " ORDER BY value) AS rn, COUNT(*) OVER (PARTITION BY ", strata,
      ") AS n FROM values_private) SELECT ", row$analysis_id, " AS analysis_id, ", strata,
      ", COUNT(*) AS count_value, COUNT(DISTINCT person_id) AS n_persons, AVG(value) AS avg_value, ",
      "CASE WHEN COUNT(*) > 1 THEN SQRT(MAX(0, (SUM(value * value) - SUM(value) * AVG(value)) / (COUNT(*) - 1))) END AS stdev_value, ",
      paste(mapply(quantile, c(.5, .1, .25, .75, .9),
        c("median_value", "p10_value", "p25_value", "p75_value", "p90_value")), collapse = ", "),
      " FROM ranked GROUP BY ", strata)
    result <- DBI::dbGetQuery(conn, sql)
    if (!nrow(result)) return(.omopAchillesCompleteEmpty(TRUE))
    for (s in paste0("stratum_", 1:5)) result[[s]] <- as.character(result[[s]])
    result
  })
}
