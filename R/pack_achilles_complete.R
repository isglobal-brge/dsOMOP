# Closed, release-pinned Achilles catalogue extension. Upstream SQL is provenance,
# never executable input. Private substrates contain person keys; only the
# contracted aggregate columns reach the unified release gate.

.omopAchillesUpstream <- function() {
  utils::read.csv(system.file("catalogues", "achilles.csv", package = "dsOMOP"),
                  stringsAsFactors = FALSE, na.strings = "")
}

.omopAchillesCompleteDomains <- function() {
  make <- function(table, concept, date, end = date, key = paste0(table, "_id"))
    list(table = table, concept = concept, date = date, end = end, key = key)
  list(
    `2` = make("visit_occurrence", "visit_concept_id", "visit_start_date", "visit_end_date"),
    `4` = make("condition_occurrence", "condition_concept_id", "condition_start_date", "condition_end_date"),
    `5` = make("death", "cause_concept_id", "death_date", key = "person_id"),
    `6` = make("procedure_occurrence", "procedure_concept_id", "procedure_date"),
    `7` = make("drug_exposure", "drug_concept_id", "drug_exposure_start_date", "drug_exposure_end_date"),
    `8` = make("observation", "observation_concept_id", "observation_date"),
    `9` = make("drug_era", "drug_concept_id", "drug_era_start_date", "drug_era_end_date"),
    `10` = make("condition_era", "condition_concept_id", "condition_era_start_date", "condition_era_end_date"),
    `13` = make("visit_detail", "visit_detail_concept_id", "visit_detail_start_date", "visit_detail_end_date"),
    `18` = make("measurement", "measurement_concept_id", "measurement_date"),
    `21` = make("device_exposure", "device_concept_id", "device_exposure_start_date", "device_exposure_end_date"),
    `22` = make("note", "note_type_concept_id", "note_date")
  )
}

# Shared by the original live ports and their protected twins. Achilles event
# analyses admit starts inside observation periods; EXISTS also keeps duplicate
# or overlapping periods from multiplying records or lending false support.
.omopAchillesObservedTable <- function(handle, table) {
  domains <- .omopAchillesCompleteDomains()
  spec <- Filter(function(x) identical(x$table, table), domains)
  if (length(spec) != 1L) stop("Unreviewed Achilles event table.", call. = FALSE)
  date <- spec[[1L]]$date
  paste0("(SELECT ae.* FROM ", .qualifyTable(handle, table), " ae WHERE EXISTS ",
    "(SELECT 1 FROM ", .qualifyTable(handle, "person"),
    " ap WHERE ap.person_id = ae.person_id) AND EXISTS ",
    "(SELECT 1 FROM ", .qualifyTable(handle, "observation_period"),
    " aop WHERE aop.person_id = ae.person_id AND ae.", date,
    " >= aop.observation_period_start_date AND ae.", date,
    " <= aop.observation_period_end_date))")
}

# These are actual release restrictions, not a way to label an unimplemented
# statistic as safe. Orphan records cannot establish a distinct-person basis;
# local source strings/concepts and geographical labels have no public domain.
.omopAchillesCompleteRestriction <- function(row) {
  id <- row$analysis_id
  if (id == 0L) return("Source names are custodian metadata; no analyst release.")
  if (!id %in% c(226L, 1326L) &&
      grepl("source_concept_id|source_value", paste(row, collapse = " ")))
    return("Local source identifiers are private; use the standard-concept counterpart.")
  if (grepl("invalid person|without valid person", row$analysis_name, ignore.case = TRUE))
    return("Orphan records have no verifiable distinct-person support; controller diagnostic only.")
  NULL
}

.omopAchillesCompleteColumns <- function(dist = FALSE) {
  c("analysis_id", paste0("stratum_", 1:5), "count_value", "n_persons",
    if (dist) .DSOMOP_RELEASE_DIST_FIELDS)
}

.omopAchillesCompleteEmpty <- function(dist = FALSE) {
  columns <- .omopAchillesCompleteColumns(dist)
  as.data.frame(stats::setNames(lapply(columns, function(n)
    if (startsWith(n, "stratum_")) character() else numeric()), columns))
}

# Select only named structural columns, never SELECT * or source/free-text
# fields. Reads are private intermediate computation inside the run snapshot.
.omopAchillesRead <- function(handle, table, columns, ctx = NULL) {
  bp <- .buildBlueprint(handle)
  fields <- bp$columns[[table]]$column_name
  if (!all(columns %in% tolower(fields)))
    stop("This analysis requires CDM tables or columns unavailable on this connection.", call. = FALSE)
  sj <- if (!is.null(ctx) && "person_id" %in% columns)
    .omopScopeJoin(ctx, "e", "person_id")$join else ""
  .omopReleaseFetch(handle, paste0("SELECT ",
    paste0("e.", columns, collapse = ", "), " FROM ",
    .qualifyTable(handle, table), " e", sj,
    if (table != "person" && "person_id" %in% columns) paste0(
      " WHERE EXISTS (SELECT 1 FROM ", .qualifyTable(handle, "person"),
      " vp WHERE vp.person_id = e.person_id)") else ""))
}

.omopAchillesDate <- function(x) {
  if (inherits(x, "Date")) return(x)
  if (is.numeric(x)) return(as.Date(x, origin = "1970-01-01"))
  as.Date(substr(as.character(x), 1L, 10L))
}

.omopAchillesYear <- function(x) as.integer(format(.omopAchillesDate(x), "%Y"))
.omopAchillesMonth <- function(x) format(.omopAchillesDate(x), "%Y%m")

.omopAchillesInObservation <- function(handle, raw, date) {
  op <- .omopAchillesRead(handle, "observation_period", c("person_id",
    "observation_period_start_date", "observation_period_end_date"))
  # A semi-join avoids multiplying a record by overlapping observation periods.
  dates <- .omopAchillesDate(raw[[date]])
  start <- .omopAchillesDate(op$observation_period_start_date)
  end <- .omopAchillesDate(op$observation_period_end_date)
  by_person <- split(seq_len(nrow(op)), as.character(op$person_id))
  vapply(seq_len(nrow(raw)), function(i) {
    j <- by_person[[as.character(raw$person_id[[i]])]]
    !is.na(dates[[i]]) && any(start[j] <= dates[[i]] & end[j] >= dates[[i]], na.rm = TRUE)
  }, logical(1L))
}

.omopAchillesStrata <- function(raw, values = list()) {
  for (i in 1:5) raw[[paste0("stratum_", i)]] <-
    if (i <= length(values)) as.character(values[[i]]) else rep(NA_character_, nrow(raw))
  raw
}

.omopAchillesGroup <- function(raw) {
  if (!nrow(raw)) return(list())
  keys <- vapply(seq_len(nrow(raw)), function(i)
    .dsomopFrame(as.character(raw[i, paste0("stratum_", 1:5)])), character(1))
  split(seq_len(nrow(raw)), keys)
}

.omopAchillesCountRows <- function(raw, id, persons = FALSE) {
  out <- lapply(.omopAchillesGroup(raw), function(i) {
    p <- length(unique(raw$person_id[i][!is.na(raw$person_id[i])]))
    data.frame(analysis_id = id, raw[i[1L], paste0("stratum_", 1:5), drop = FALSE],
      count_value = if (persons) p else if (".entity" %in% names(raw))
        length(unique(raw$.entity[i])) else length(i), n_persons = p,
      row.names = NULL, check.names = FALSE)
  })
  if (!length(out)) return(.omopAchillesCompleteEmpty())
  do.call(rbind, out)
}

# Period analyses use exactly one first period for distributions, all periods
# for coverage. Calendar expansion uses fixed calendar boundaries, never an
# observed minimum/maximum as a released value.
.omopAchillesPeriodRaw <- function(handle, ctx, id) {
  payer <- id >= 1400L
  suffix <- if (payer) id - 1300L else id
  table <- if (payer) "payer_plan_period" else "observation_period"
  start <- paste0(table, "_start_date"); end <- paste0(table, "_end_date")
  x <- .omopAchillesRead(handle, table, c("person_id", paste0(table, "_id"), start, end), ctx)
  p <- .omopAchillesRead(handle, "person", c("person_id", "year_of_birth", "gender_concept_id"))
  x <- merge(x, p, by = "person_id")
  x$.date <- .omopAchillesDate(x[[start]]); x$.end <- .omopAchillesDate(x[[end]])
  x$.record <- x[[paste0(table, "_id")]]
  x$.value <- as.numeric(x$.end - x$.date)
  if (suffix %in% c(106L, 107L)) {
    x <- x[order(x$person_id, x$.date, x$.record), , drop = FALSE]
    x <- x[!duplicated(x$person_id), , drop = FALSE]
    strata <- if (suffix == 106L) x$gender_concept_id else
      floor((.omopAchillesYear(x$.date) - x$year_of_birth) / 10)
    return(.omopAchillesStrata(x, list(strata)))
  }
  if (suffix == 108L) return(.omopAchillesStrata(x, list(floor(x$.value / 30))))
  if (suffix %in% c(111L, 112L)) return(.omopAchillesStrata(x,
    list(.omopAchillesMonth(if (suffix == 111L) x$.date else x$.end))))
  if (suffix == 113L) {
    n <- table(x$person_id); x <- x[!duplicated(x$person_id), , drop = FALSE]
    return(.omopAchillesStrata(x, list(as.integer(n[as.character(x$person_id)]))))
  }
  if (suffix %in% c(114L, 115L)) {
    ok <- if (suffix == 114L) .omopAchillesYear(x$.date) < x$year_of_birth else x$.end < x$.date
    return(.omopAchillesStrata(x[which(ok), , drop = FALSE]))
  }
  if (suffix %in% c(109L, 110L, 116L, 117L)) {
    monthly <- suffix %in% c(110L, 117L)
    starts <- seq(as.Date("1900-01-01"), as.Date(paste0(.dsomopToolsReferenceYear() + 1L, "-01-01")),
                  by = if (monthly) "month" else "year")
    pieces <- lapply(seq_len(length(starts) - 1L), function(i) {
      lo <- starts[i]; hi <- starts[i + 1L] - 1L
      ok <- if (suffix %in% c(109L, 110L)) x$.date <= lo & x$.end >= hi else
        x$.date <= hi & x$.end >= lo
      y <- x[which(ok), , drop = FALSE]
      values <- list(rep(if (monthly) format(lo, "%Y%m") else format(lo, "%Y"), nrow(y)))
      if (suffix == 116L) values <- c(values, list(y$gender_concept_id,
        floor((as.integer(format(lo, "%Y")) - y$year_of_birth) / 10)))
      .omopAchillesStrata(y, values)
    })
    return(do.call(rbind, pieces))
  }
  stop("No reviewed period kernel for this analysis.", call. = FALSE)
}

.omopAchillesClinicalRaw <- function(handle, ctx, row) {
  id <- row$analysis_id; d <- .omopAchillesCompleteDomains()[[as.character(id %/% 100L)]]
  remainder <- id %% 100L
  strata_names <- unlist(row[paste0("stratum_", 1:5, "_name")], use.names = FALSE)
  concept_fields <- unique(strata_names[!is.na(strata_names) & grepl("^[a-z][a-z0-9_]*_concept_id$", strata_names)])
  concept_fields[concept_fields == "unit_as_concept_id"] <- "unit_concept_id"
  extra <- setdiff(concept_fields, "gender_concept_id")
  value_col <- if (id %in% 1815:1817) c("value_as_number", "range_low", "range_high")[id - 1814L] else NULL
  if (id %in% c(807L, 1807L, 1815:1817)) extra <- union(extra, "unit_concept_id")
  if (id %in% 1816:1817) extra <- union(extra, c("value_as_number", "range_low", "range_high"))
  if (id %in% c(213L, 907L, 1007L, 1313L)) extra <- union(extra, d$end)
  if (grepl("end date < start date", row$analysis_name)) extra <- union(extra, d$end)
  if (grepl("invalid provider", row$analysis_name)) extra <- union(extra, "provider_id")
  if (grepl("invalid visit", row$analysis_name)) extra <- union(extra, "visit_occurrence_id")
  if (grepl("invalid care_site", row$analysis_name)) extra <- union(extra, "care_site_id")
  if (id %in% c(1811L, 1814L, 1819L, 1821L, 1833L)) extra <- union(extra, c("value_as_number", "value_as_concept_id"))
  x <- .omopAchillesRead(handle, d$table, unique(c("person_id", d$key, d$concept, d$date, extra, value_col)), ctx)
  p <- .omopAchillesRead(handle, "person", c("person_id", "year_of_birth", "gender_concept_id"))
  x <- merge(x, p, by = "person_id")
  x$.record <- x[[d$key]]; x$.date <- .omopAchillesDate(x[[d$date]])
  # Standard domain analyses restrict event starts to observation periods.
  inside <- .omopAchillesInObservation(handle, x, d$date)
  if (remainder %in% c(10L, 31L, 32L)) x <- x[!inside, , drop = FALSE] else
    if (remainder != 24L && !grepl("invalid|end date <", row$analysis_name)) x <- x[inside, , drop = FALSE]
  if (grepl("end date < start date", row$analysis_name))
    x <- x[which(.omopAchillesDate(x[[d$end]]) < x$.date), , drop = FALSE]
  for (target in c("provider", "visit_occurrence", "care_site")) {
    field <- paste0(target, "_id")
    if (field %in% extra && grepl("invalid", row$analysis_name)) {
      keys <- .omopAchillesRead(handle, target, field)[[field]]
      x <- x[which(!is.na(x[[field]]) & !x[[field]] %in% keys), , drop = FALSE]
    }
  }
  if (id %in% c(1811L, 1819L)) x <- x[which(!is.na(x$value_as_number) & x[[d$concept]] != 0), , drop = FALSE]
  if (id == 1821L) x <- x[is.na(x$value_as_number), , drop = FALSE]
  if (id %in% c(1814L, 1833L)) x <- x[which(is.na(x$value_as_number) &
    (is.na(x$value_as_concept_id) | x$value_as_concept_id == 0)), , drop = FALSE]
  if (id %in% 1815:1817) x <- x[which(!is.na(x$unit_concept_id) &
    !is.na(x$value_as_number)), , drop = FALSE]
  if (id %in% 1816:1817) x <- x[which(!is.na(x$range_low) & !is.na(x$range_high)), , drop = FALSE]
  if (remainder %in% c(24L, 91L) || id %in% c(226L, 1326L, 1833L) || remainder %in% c(31L, 32L)) strata_names <- character()
  strata <- lapply(strata_names[!is.na(strata_names)], function(n) {
    if (n == "calendar month") return(.omopAchillesMonth(x$.date))
    if (n == "calendar year") return(.omopAchillesYear(x$.date))
    if (n %in% c("age decile", "age_decile")) return(floor((.omopAchillesYear(x$.date) - x$year_of_birth) / 10))
    if (n == "unit_as_concept_id") n <- "unit_concept_id"
    if (!n %in% names(x)) stop("This analysis needs its specialized kernel.", call. = FALSE)
    x[[n]]
  })
  if (id %in% c(1815L, 1816L, 1817L)) strata <- list(x[[d$concept]], x$unit_concept_id)
  if (row$distribution == 1L) {
    if (remainder == 3L) {
      n <- tapply(x[[d$concept]], x$person_id, function(z) length(unique(z[!is.na(z)])))
      x <- x[!duplicated(x$person_id), , drop = FALSE]; x$.value <- as.numeric(n[as.character(x$person_id)]); strata <- list()
    } else if (remainder == 6L) {
      x <- x[order(x$person_id, x[[d$concept]], x$.date, x$.record), , drop = FALSE]
      x <- x[!duplicated(x[c("person_id", d$concept)]), , drop = FALSE]
      x$.value <- .omopAchillesYear(x$.date) - x$year_of_birth
      strata <- list(x[[d$concept]], x$gender_concept_id)
    } else if (!is.null(value_col)) x$.value <- as.numeric(x[[value_col]]) else
      x$.value <- as.numeric(.omopAchillesDate(x[[d$end]]) - x$.date)
  }
  .omopAchillesStrata(x, strata)
}

.omopAchillesSpecialRaw <- function(handle, ctx, row) {
  id <- row$analysis_id
  if (id %in% 1100:1103) {
    care <- id %in% c(1102L, 1103L)
    location <- .qualifyTable(handle, "location")
    person <- .qualifyTable(handle, "person")
    prefix <- .omopQueryLibraryZipPrefixExpr(handle, "l.zip")
    sj <- .omopScopeJoin(ctx, "p", "person_id")$join
    sql <- paste0("SELECT p.person_id, ", prefix, " AS zip_prefix",
      if (care) ", c.care_site_id AS entity_id" else "", " FROM ", person, " p",
      if (care) paste0(" JOIN ", .qualifyTable(handle, "care_site"),
        " c ON c.care_site_id = p.care_site_id") else "",
      " LEFT JOIN ", location, " l ON l.location_id = ",
      if (care) "c.location_id" else "p.location_id", sj)
    x <- .omopReleaseFetch(handle, sql)
    if (care) x$.entity <- x$entity_id
    return(.omopAchillesStrata(x, list(x$zip_prefix)))
  }
  if (id %in% c(7L, 8L, 9L, 11L)) {
    field <- switch(as.character(id), `7` = "provider_id", `8` = "location_id", `9` = "care_site_id", NULL)
    p <- .omopAchillesRead(handle, "person", c("person_id", if (id == 11L)
      c("year_of_birth", "gender_concept_id") else field), ctx)
    if (id == 11L) {
      death <- .omopAchillesRead(handle, "death", "person_id")
      p <- p[!p$person_id %in% death$person_id, , drop = FALSE]
      # Fixed decade coarsening; exact non-deceased birth years cannot bypass
      # the protected all-person birth-year owner.
      return(.omopAchillesStrata(p, list(floor(p$year_of_birth / 10) * 10, p$gender_concept_id)))
    }
    valid <- .omopAchillesRead(handle, sub("_id$", "", field), field)[[field]]
    return(.omopAchillesStrata(p[which(!is.na(p[[field]]) & !p[[field]] %in% valid), , drop = FALSE]))
  }
  if (id == 119L) {
    x <- .omopAchillesRead(handle, "observation_period", c("person_id", "period_type_concept_id"), ctx)
    return(.omopAchillesStrata(x, list(x$period_type_concept_id)))
  }
  if (id %in% c(300L, 301L, 303L, 1200:1203)) {
    provider <- id < 1000L
    table <- if (provider) "provider" else "care_site"
    field <- paste0(table, "_id")
    concept <- if (provider) "specialty_concept_id" else "place_of_service_concept_id"
    entity <- .omopAchillesRead(handle, table, c(field, concept))
    by_person <- id %in% c(300L, 301L, 1200L, 1202L)
    source <- if (by_person) "person" else "visit_occurrence"
    x <- .omopAchillesRead(handle, source, c("person_id", field,
      if (id == 303L) "visit_concept_id" else if (id == 1203L) "discharged_to_concept_id"), ctx)
    x <- merge(x, entity, by = field)
    if (id %in% c(300L, 301L, 1202L)) x$.entity <- x[[field]]
    values <- if (id == 300L) list() else if (id == 1203L) list(x$discharged_to_concept_id) else list(x[[concept]])
    if (id == 303L) values <- c(values, list(x$visit_concept_id))
    return(.omopAchillesStrata(x, values))
  }
  if (id %in% 511:515) {
    d <- .omopAchillesCompleteDomains()[[c("4", "7", "2", "6", "8")[id - 510L]]]
    x <- .omopAchillesRead(handle, d$table, c("person_id", d$date), ctx)
    if (!nrow(x)) return(.omopAchillesStrata(x))
    last <- aggregate(.omopAchillesDate(x[[d$date]]), list(person_id = x$person_id), max)
    names(last)[2L] <- ".last"
    death <- .omopAchillesRead(handle, "death", c("person_id", "death_date"), ctx)
    death <- death[order(death$person_id, death$death_date), , drop = FALSE]
    death <- death[!duplicated(death$person_id), , drop = FALSE]
    x <- merge(death, last, by = "person_id")
    x$.date <- .omopAchillesDate(x$death_date); x$.record <- x$person_id
    x$.value <- as.numeric(.omopAchillesDate(x$.last) - x$.date)
    return(.omopAchillesStrata(x))
  }
  if (id %in% c(1502:1511, 1602:1608, 1610L)) {
    drug <- id < 1600L
    d <- .omopAchillesCompleteDomains()[[if (drug) "7" else "6"]]
    measures <- c("paid_patient_copay", "paid_patient_coinsurance", "paid_patient_deductible",
      "paid_by_payer", "paid_by_primary", "paid_by_patient", "total_paid",
      "paid_ingredient_cost", "paid_dispensing_fee", "total_cost")
    value <- if (id == 1610L) "revenue_code_concept_id" else measures[id %% 100L - 1L]
    cost <- .omopAchillesRead(handle, "cost", c("cost_id", "cost_event_id", "cost_domain_id", "currency_concept_id", value))
    cost <- cost[cost$cost_domain_id == if (drug) "Drug" else "Procedure", , drop = FALSE]
    x <- .omopAchillesRead(handle, d$table, c("person_id", d$key, d$concept, d$date), ctx)
    x <- merge(x, cost, by.x = d$key, by.y = "cost_event_id")
    x$.record <- x$cost_id; x$.date <- .omopAchillesDate(x[[d$date]])
    x$.value <- as.numeric(x[[value]])
    # Currency is a required stratum: combining currencies changes the unit.
    return(.omopAchillesStrata(x, if (id == 1610L) list(x[[value]]) else
      list(x[[d$concept]], x$currency_concept_id)))
  }
  if (id %in% c(226L, 1326L)) {
    detail <- id == 1326L
    visit <- if (detail) "visit_detail" else "visit_occurrence"
    key <- paste0(visit, "_id"); concept <- if (detail) "visit_detail_concept_id" else "visit_concept_id"
    v <- .omopAchillesRead(handle, visit, c(key, concept))
    pieces <- lapply(c("4", "6", "7", "8", "18", "21"), function(k) {
      d <- .omopAchillesCompleteDomains()[[k]]
      x <- .omopAchillesRead(handle, d$table, c("person_id", key), ctx)
      x <- merge(x, v, by = key, all.x = TRUE)
      x[[concept]][is.na(x[[concept]])] <- 0
      .omopAchillesStrata(x, list(x[[concept]], rep(d$table, nrow(x))))
    })
    # Keep only shared private columns before binding different visit keys.
    return(do.call(rbind, lapply(pieces, function(x) x[c("person_id", paste0("stratum_", 1:5))])))
  }
  if (id == 2004L) {
    p <- .omopAchillesRead(handle, "person", "person_id", ctx)
    domains <- .omopAchillesCompleteDomains()[c("4", "7", "21", "18", "5", "6", "8")]
    bits <- lapply(domains, function(d) as.integer(p$person_id %in%
      .omopAchillesRead(handle, d$table, "person_id")$person_id))
    # Disjoint presence patterns, not all overlapping intersections. This
    # prevents subtraction of overlapping released totals exposing a tiny atom.
    return(.omopAchillesStrata(p, list(do.call(paste0, bits))))
  }
  NULL
}

.omopAchillesQualityRatio <- function(handle, ctx, row) {
  id <- row$analysis_id; d <- .omopAchillesCompleteDomains()[[as.character(id %/% 100L)]]
  x <- .omopAchillesRead(handle, d$table, c("person_id", d$date), ctx)
  valid <- .omopAchillesRead(handle, "person", "person_id")$person_id
  x <- x[x$person_id %in% valid, , drop = FALSE]
  inside <- .omopAchillesInObservation(handle, x, d$date)
  outside_persons <- unique(x$person_id[!inside])
  a <- length(outside_persons)
  b <- length(setdiff(unique(x$person_id), outside_persons))
  floor <- max(.omopDisclosureSettings()$nfilter_subset, .omopDisclosureSettings()$nfilter_tab)
  if (a < floor || b < floor) return(.omopAchillesCompleteEmpty())
  persons <- id %% 100L == 31L
  numerator <- if (persons) a else sum(!inside)
  denominator <- if (persons) length(unique(x$person_id)) else nrow(x)
  n <- .bandCount(numerator); total <- .bandCount(denominator)
  out <- .omopAchillesCountRows(.omopAchillesStrata(x[!inside, , drop = FALSE]), id, persons)
  out$stratum_1 <- as.character(if (total > 0) n / total else NA_real_)
  out$stratum_2 <- as.character(n)
  out$stratum_3 <- as.character(total)
  out
}

# The upstream pair query ranks directed pairs using both person and Cartesian
# event-pair counts. Rank only admitted, banded counts, so the ranking and the
# string-valued count strata cannot bypass suppression or reveal exact ties.
.omopAchillesPairCounts <- function(handle, ctx, row) {
  x <- .omopAchillesClinicalRaw(handle, ctx, row)
  d <- .omopAchillesCompleteDomains()[[as.character(row$analysis_id %/% 100L)]]
  pieces <- lapply(split(x, x$person_id), function(g) {
    n <- table(g[[d$concept]][!is.na(g[[d$concept]]) & g[[d$concept]] != 0])
    if (length(n) < 2L) return(NULL)
    ij <- expand.grid(a = seq_along(n), b = seq_along(n))
    ij <- ij[ij$a != ij$b, , drop = FALSE]
    z <- .omopAchillesStrata(data.frame(person_id = g$person_id[1L],
      .cases = as.numeric(n[ij$a]) * as.numeric(n[ij$b])),
      list(names(n)[ij$a], names(n)[ij$b]))
    z
  })
  pieces <- Filter(Negate(is.null), pieces)
  if (!length(pieces)) return(.omopAchillesCompleteEmpty())
  raw <- do.call(rbind, pieces)
  floor <- max(.omopDisclosureSettings()$nfilter_subset, .omopDisclosureSettings()$nfilter_tab)
  out <- lapply(.omopAchillesGroup(raw), function(i) {
    n <- length(unique(raw$person_id[i]))
    if (n < floor) return(NULL)
    z <- .omopAchillesCountRows(raw[i, , drop = FALSE], row$analysis_id, TRUE)
    z$count_value <- .bandCount(n); z$n_persons <- .bandCount(n)
    z$stratum_4 <- as.character(z$count_value)
    z$stratum_5 <- as.character(.bandCount(sum(raw$.cases[i])))
    z
  })
  out <- Filter(Negate(is.null), out)
  if (!length(out)) return(.omopAchillesCompleteEmpty())
  out <- do.call(rbind, out)
  out <- out[order(out$stratum_1, -out$count_value, -as.numeric(out$stratum_5),
                   out$stratum_2, method = "radix"), , drop = FALSE]
  ranks <- ave(seq_len(nrow(out)), out$stratum_1, FUN = seq_along)
  out$stratum_3 <- as.character(ranks)
  out[ranks <= 10L, , drop = FALSE]
}

.omopAchillesMissingValueRatio <- function(handle, ctx, id) {
  x <- .omopAchillesRead(handle, "measurement", c("person_id", "measurement_date",
    "measurement_concept_id", "value_as_number", "value_as_concept_id"), ctx)
  x <- x[.omopAchillesInObservation(handle, x, "measurement_date"), , drop = FALSE]
  missing <- is.na(x$value_as_number) & (is.na(x$value_as_concept_id) | x$value_as_concept_id == 0)
  floor <- max(.omopDisclosureSettings()$nfilter_subset, .omopDisclosureSettings()$nfilter_tab)
  pieces <- lapply(split(seq_len(nrow(x)), x$measurement_concept_id), function(i) {
    yes <- i[missing[i]]; no <- i[!missing[i]]
    if (length(unique(x$person_id[yes])) < floor || length(unique(x$person_id[no])) < floor) return(NULL)
    denominator <- .bandCount(length(i)); numerator <- .bandCount(length(yes))
    out <- .omopAchillesCountRows(.omopAchillesStrata(x[i, , drop = FALSE],
      list(x$measurement_concept_id[i])), id)
    out$stratum_2 <- as.character(numerator)
    out$stratum_3 <- as.character(if (denominator > 0) numerator / denominator else NA_real_)
    out
  })
  pieces <- Filter(Negate(is.null), pieces)
  if (length(pieces)) do.call(rbind, pieces) else .omopAchillesCompleteEmpty()
}

.omopAchillesCompleteRaw <- function(handle, ctx, row) {
  id <- row$analysis_id
  restriction <- .omopAchillesCompleteRestriction(row)
  if (!is.null(restriction)) stop(restriction, call. = FALSE)
  special <- .omopAchillesSpecialRaw(handle, ctx, row)
  if (!is.null(special)) return(special)
  if (id %in% c(110:117, 1406:1415)) return(.omopAchillesPeriodRaw(handle, ctx, id))
  x <- .omopAchillesClinicalRaw(handle, ctx, row)
  remainder <- id %% 100L
  if (remainder == 24L) {
    d <- .omopAchillesCompleteDomains()[[as.character(id %/% 100L)]]
    groups <- split(x, x$person_id)
    pairs <- lapply(groups, function(g) {
      ids <- sort(unique(g[[d$concept]][!is.na(g[[d$concept]])]))
      if (length(ids) < 2L) return(NULL)
      m <- t(utils::combn(ids, 2L))
      .omopAchillesStrata(data.frame(person_id = rep(g$person_id[1L], nrow(m))), list(m[, 1L], m[, 2L]))
    })
    pairs <- Filter(Negate(is.null), pairs)
    return(if (length(pairs)) do.call(rbind, pairs) else x[FALSE, , drop = FALSE])
  }
  if (remainder == 91L) {
    d <- .omopAchillesCompleteDomains()[[as.character(id %/% 100L)]]
    if (!nrow(x)) return(x)
    n <- aggregate(rep(1L, nrow(x)), x[c("person_id", d$concept)], sum)
    # Fixed disjoint frequency bins. Cumulative threshold views are formed
    # client-side only from these admitted bins, never from exact tail counts.
    grid <- .dsomopReleaseGrid("count_per_person")
    return(.omopAchillesStrata(n, list(n[[d$concept]],
      grid$breaks[.dsomopReleaseBinIndex(n$x, grid)])))
  }
  x
}

.omopAchillesCompleteStandard <- function(row) {
  force(row)
  function(handle, ctx, params) {
    if (row$analysis_id %% 100L == 24L) return(.omopAchillesPairCounts(handle, ctx, row))
    if (row$analysis_id == 1833L) return(.omopAchillesMissingValueRatio(handle, ctx, row$analysis_id))
    if (row$analysis_id %% 100L %in% c(31L, 32L))
      return(.omopAchillesQualityRatio(handle, ctx, row))
    raw <- .omopAchillesCompleteRaw(handle, ctx, row)
    if (row$distribution != 1L) return(.omopAchillesCountRows(raw, row$analysis_id,
      grepl("Number of persons|Number of distinct people", row$analysis_name)))
    # Exact moments are never a fallback for new distribution entries. Counts
    # remain usable when the deterministic-noise service has been disabled.
    raw <- raw[is.finite(raw$.value), , drop = FALSE]
    out <- .omopAchillesCountRows(raw, row$analysis_id)
    for (column in .DSOMOP_RELEASE_DIST_FIELDS) out[[column]] <- rep(NA_real_, nrow(out))
    out
  }
}

.omopAchillesCompleteRelease <- function(row) {
  force(row)
  function(handle, ctx, params, route, snap) {
    raw <- .omopAchillesCompleteRaw(handle, ctx, row)
    raw <- raw[is.finite(raw$.value), , drop = FALSE]
    if (!nrow(raw)) return(list(df = .omopAchillesCompleteEmpty(TRUE), built = list()))
    # Whole-person record cap precedes stratification. The ordering is public
    # and independent of the requested display, aliases and released values.
    ord <- order(raw$person_id, raw$.date, raw$.record, method = "radix", na.last = TRUE)
    raw <- raw[ord, , drop = FALSE]
    rank <- ave(seq_len(nrow(raw)), raw$person_id, FUN = seq_along)
    raw <- raw[rank <= .DSOMOP_RELEASE_MULTI_CAP, , drop = FALSE]
    keys <- vapply(seq_len(nrow(raw)), function(i)
      .dsomopFrame(as.character(raw[i, paste0("stratum_", 1:5)])), character(1))
    sub <- data.frame(person_id = raw$person_id, stratum = keys,
                      stratum_order = match(keys, sort(unique(keys))), v = raw$.value)
    # Scale-free record histogram: units, costs, durations and ages never
    # acquire data-dependent clipping bounds. Interval quantiles are useful
    # even where no defensible mean/SD scale has been registered.
    owner <- .dsomopReleaseRecordOwner(
      id = paste0("achilles/", row$analysis_id, "/release-1.7.2/records-v1"),
      estimand = paste0(row$analysis_name, "; first 10 eligible records per person; signed 1-2-5 value histogram"),
      scale_of = function(...) NULL, record_order = c("event_date", "record_id"),
      domain = list(kind = "reviewed Achilles strata"))
    built <- .dsomopReleaseBuildRecordMoments(route$policy, route$protection, owner, sub)
    st <- built$strata
    out <- .omopAchillesCompleteEmpty(TRUE)
    if (nrow(st)) {
      out <- data.frame(analysis_id = row$analysis_id,
        raw[match(st$stratum, keys), paste0("stratum_", 1:5), drop = FALSE],
        count_value = st$r_display, n_persons = st$n_display,
        avg_value = st$mean, stdev_value = st$sd,
        p10_value = NA_real_, p25_value = NA_real_, median_value = NA_real_,
        p75_value = NA_real_, p90_value = NA_real_, row.names = NULL)
      # Histogram values and censoring intervals are carried by the existing
      # record-histogram label, not inferred from private extrema.
      attr(out, "dsomop_record_strata") <- st$stratum
    }
    views <- .omopReleaseRecordHistogramViews(built, out,
      list(n_col = "count_value", mean_col = "avg_value", sd_col = "stdev_value"))
    attr(out, "dsomop_record_strata") <- NULL
    list(df = out, built = list(built), extra = views)
  }
}

.omopAchillesCompleteEntries <- function(handle, existing) {
  upstream <- .omopAchillesUpstream()
  out <- list()
  for (i in seq_len(nrow(upstream))) {
    row <- upstream[i, , drop = FALSE]
    name <- paste0("dsomop:achilles.", row$analysis_id)
    if (name %in% names(existing)) next
    blocked <- .omopAchillesCompleteRestriction(row)
    dist <- row$distribution == 1L
    disc <- .omopAnalysisDisclosure(if (dist) "dist" else "record",
      c("count_value", "n_persons"), person_id_col = "n_persons",
      dist_count_col = "n_persons", min_max = dist)
    disc$class <- if (!is.null(blocked)) "private_metadata_or_unverifiable_support" else
      if (dist) "record_distribution" else "person_supported_counts"
    disc$protection <- if (!is.null(blocked)) "withhold_private_output" else
      if (dist) "capped_record_histogram" else "distinct_person_suppression_and_banding"
    disc$rationale <- blocked %||% if (dist)
      "Repeated records are capped per person before deterministic noise; no raw moments or extrema are released." else
      "Every stratum is supported by distinct people; event or entity counts never substitute for people."
    variant <- .omopAchillesCompleteDefinition(row)
    out[[name]] <- .omopAnalysisEntry(name, paste(row$analysis_name, variant),
      tolower(gsub(" ", "_", row$category)), list(),
      list(kind = "r", fn = .omopAchillesCompleteStandard(row)),
      list(tables = character(), packages = character()), disc,
      .omopAnalysisScope(max_tables = 1L), meta = list(
        adapter = "achilles_complete", analysis_id = row$analysis_id,
        upstream = list(repository = "OHDSI/Achilles", release = "v1.7.2",
          commit = row$source_commit, path = row$source_path, sha256 = row$sha256),
        availability = if (is.null(blocked)) "supported" else "private_only",
        definition = list(upstream = as.list(row[1L, ]), protected_variant = variant),
        route_instructions = blocked %||% variant,
        catalogue_pooling = .omopPoolingNotPoolable(
          "Release-pinned Achilles extension: keep per-site protected strata and histogram labels.")))
  }
  out
}

.omopAchillesCompleteDefinition <- function(row) {
  id <- row$analysis_id
  notes <- c(
    "Native release variant: valid person support on every patient-derived stratum; small cells suppressed and counts banded.",
    if (row$distribution == 1L)
      "The automatic protected route uses at most 10 finite eligible values per person, ordered by event date and record ID. A deterministic signed 1-2-5 histogram and interval quantiles are in the protection label. The standard fallback returns uncapped, banded finite-value row/person counts only. Neither route returns exact moments or extrema.",
    if (id %in% c(300L, 301L, 1202L))
      "Entity totals include only entities linked to valid people in the requested population.",
    if (id == 11L) "Birth years are grouped into fixed decades.",
    if (id %in% 1100:1103)
      "Location ZIP is coarsened to a fixed leading digit (0 through 9 or Unknown); care-site totals require linked person support. Raw ZIP and state labels never leave the database.",
    if (id %in% c(1101L, 1103L))
      "The state-distribution question is served as the same fixed ZIP-leading-digit geography variant as analysis 1100 or 1102, respectively; this does not estimate a state distribution.",
    if (id %in% c(110:117, 1406:1415))
      "Coverage uses fixed calendar boundaries from 1900 through the current reference year; first-period ties use the period ID.",
    if (id %% 100L == 24L)
      "Directed co-occurrence pairs exclude concept zero. Both person and Cartesian event-pair counts are banded before top-10 ranking; rank ties use concept ID.",
    if (id %% 100L == 91L)
      "Frequency is a disjoint public count-per-person histogram; cumulative frequencies may be derived from its admitted bins.",
    if (id %% 100L %in% c(31L, 32L))
      "Proportions use banded numerator and denominator with person support for both outside and exclusive inside groups. count_value is the supported numerator, replacing the upstream presence flag.",
    if (id == 1833L)
      "The missing-value proportion uses banded counts; both missing and present groups require person support.",
    if (id %in% c(1502:1511, 1602:1608))
      "OMOP 5.4 cost records are separated by concept and currency.",
    if (id == 2004L)
      "Domain intersections are disjoint seven-bit presence patterns, ordered condition/drug/device/measurement/death/procedure/observation.")
  paste(notes, collapse = " ")
}
