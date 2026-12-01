# DQD 5.4 definitions are public, pinned data. Predicates below are code-owned;
# neither upstream SQL nor an analyst-supplied expression is evaluated.
.dqdDefinitions <- function() {
  jsonlite::fromJSON(system.file("dqd", "checks.json", package = "dsOMOP"),
                     simplifyVector = FALSE)
}

.dqdCatalogEntries <- function(handle) {
  defs <- .dqdDefinitions()$checks
  enum <- function(name, choices) list(name = name, type = "enum", required = FALSE,
    default = "all", choices = c("all", unique(choices)))
  entry <- .omopAnalysisEntry("dsomop:dqd.checks",
    paste("DQD 5.4 completeness, conformance and plausibility checks.",
      "Counts require actual people in both failure and non-failure partitions;",
      "percent intervals and threshold decisions use banded counts only.",
      "No row failures, source values or exact failure flags are released."),
    "general", params = list(
      enum("check_id", vapply(defs, `[[`, "", "checkId")),
      enum("table", vapply(defs, `[[`, "", "table")),
      enum("check", vapply(defs, `[[`, "", "checkName"))),
    compute = list(kind = "r", fn = .dqdRun),
    dependencies = list(tables = character(), packages = character()),
    disclosure = .omopAnalysisDisclosure("record", count_cols = c("violated", "compliant"),
      person_id_col = "violation_persons"),
    scope = .omopAnalysisScope(FALSE, FALSE), mode = "aggregate",
    meta = list(adapter = "dqd", accepts_cohort = FALSE, cdm_version = "5.4",
      source = .dqdDefinitions()$source, availability = "supported_protected_variant"))
  stats::setNames(list(entry), entry$name)
}

# Only schema-owned column names are accepted, including for private reads.
# Return SQL relations, never CDM rows. The database owns joins, predicates,
# denominators and distinct-person aggregation, including on an empty table.
.dqdReader <- function(handle) {
  bp <- .buildBlueprint(handle)
  function(table, columns) {
    columns <- unique(tolower(columns)); table <- tolower(table)
    if (!table %in% bp$tables$table_name[bp$tables$present_in_db] ||
        !all(columns %in% tolower(bp$columns[[table]]$column_name)))
      stop(structure(list(message = "Required DQD schema is unavailable.", call = NULL),
                     class = c("dsomop_dqd_unavailable", "error", "condition")))
    paste0("(SELECT ", paste(columns, collapse = ", "), " FROM ",
        .qualifyTable(handle, table, .resolveTableSchema(handle, table,
          if (table %in% c("concept", "concept_ancestor", "concept_relationship", "vocabulary",
            "concept_class", "domain", "relationship", "drug_strength")) "Vocabulary" else "CDM")), ")")
  }
}

.dqdRaw <- function(d, status = "computed", violated = NA_real_, compliant = NA_real_,
                    violation_persons = NA_real_, compliant_persons = NA_real_,
                    supported = FALSE, structural = FALSE) {
  data.frame(check_id = d$checkId, check_name = d$checkName, category = d$category,
    table = d$table, field = d$field, threshold = d$threshold, status = status,
    violated = violated, compliant = compliant, violation_persons = violation_persons,
    compliant_persons = compliant_persons, supported = supported,
    structural = structural, stringsAsFactors = FALSE)
}

.dqdAggregate <- function(d, persons, bad, eligible, valid, entity = NULL) {
  eligible <- !is.na(eligible) & eligible
  bad <- !is.na(bad) & bad & eligible
  good <- eligible & !bad
  # Never silently exclude orphan records from the upstream denominator.
  # An unowned failure or denominator makes the whole check unreleasable.
  owned <- all(!is.na(persons[eligible]) & persons[eligible] %in% valid)
  count <- function(i) if (is.null(entity)) sum(i) else length(unique(entity[i]))
  .dqdRaw(d, violated = count(bad), compliant = count(good),
    violation_persons = length(unique(persons[bad])),
    compliant_persons = length(unique(persons[good])), supported = owned)
}

.dqdDate <- function(x) {
  if (inherits(x, "Date")) return(x)
  if (is.numeric(x)) return(as.Date(x, origin = "1970-01-01"))
  value <- substr(as.character(x), 1L, 10L)
  out <- suppressWarnings(as.Date(value, format = "%Y-%m-%d"))
  # DQD's pinned static bounds use SQL's unseparated YYYYMMDD literals.
  compact <- !is.na(value) & grepl("^[0-9]{8}$", value)
  out[compact] <- suppressWarnings(as.Date(value[compact], format = "%Y%m%d"))
  out
}

.dqdCheck <- function(d, read, bp) {
  type <- d$checkName; p <- d$parameters; table <- d$table; field <- d$field
  fields <- c(field, unlist(p[grepl("FieldName$", names(p))], use.names = FALSE))
  if (any(grepl("(^|_)source_value$", tolower(fields)) |
          .sourceConceptColumn(fields, table)))
    return(.dqdRaw(d, "not_served_source_field"))
  if (type %in% c("cdmTable", "cdmField")) {
    present <- table %in% bp$tables$table_name[bp$tables$present_in_db]
    if (type == "cdmField") present <- present && field %in% tolower(bp$columns[[table]]$column_name)
    return(.dqdRaw(d, violated = as.numeric(!present), compliant = as.numeric(present),
      supported = TRUE, structural = TRUE))
  }
  # No fabricated person support for vocabulary, provider, cost or local entities.
  if (!"person_id" %in% tolower(bp$columns[[table]]$column_name))
    return(.dqdRaw(d, "not_served_no_person_basis"))
  persons <- read("person", "person_id")$person_id
  aggregate <- function(x, bad, eligible = rep(TRUE, nrow(x)), entity = NULL)
    .dqdAggregate(d, x$person_id, bad, eligible, persons, entity)
  if (type == "measurePersonCompleteness") {
    x <- data.frame(person_id = unique(persons))
    return(aggregate(x, !x$person_id %in% read(table, "person_id")$person_id))
  }
  if (type == "measureConditionEraCompleteness") {
    x <- read("condition_occurrence", c("person_id", "condition_concept_id"))
    x <- unique(x[which(x$condition_concept_id != 0), "person_id", drop = FALSE])
    return(aggregate(x, !x$person_id %in% read(table, "person_id")$person_id))
  }
  if (type == "measureObservationPeriodOverlap") {
    x <- read(table, c("person_id", "observation_period_id", "observation_period_start_date",
                       "observation_period_end_date"))
    start <- .dqdDate(x$observation_period_start_date); end <- .dqdDate(x$observation_period_end_date)
    ids <- unique(x$person_id)
    bad <- vapply(ids, function(id) {
      rows <- which(x$person_id == id)
      any(vapply(rows, function(i) any(x$observation_period_id[rows] != x$observation_period_id[i] &
        start[i] <= end[rows] + 1 & end[i] + 1 >= start[rows], na.rm = TRUE), logical(1)))
    }, logical(1))
    return(aggregate(data.frame(person_id = ids), bad))
  }
  # These checks can need nonunique cross-table joins, whose upstream numerator
  # is not bounded by the advertised denominator. Do not silently reinterpret.
  if (type == "plausibleTemporalAfter" &&
      !tolower(p$plausibleTemporalAfterTableName) %in% c(table, "person"))
    return(.dqdRaw(d, "not_served_cross_table_multiplicity"))
  columns <- c("person_id", field)
  if (type == "sourceValueCompleteness") columns <- c(columns, p$standardConceptFieldName)
  if (type == "plausibleStartBeforeEnd") columns <- c(columns, p$plausibleStartBeforeEndFieldName)
  if (type == "withinVisitDates") columns <- c(columns, "visit_occurrence_id")
  if (type == "plausibleUnitConceptIds") columns <- c(columns, "unit_concept_id")
  if (type == "plausibleTemporalAfter" && tolower(p$plausibleTemporalAfterTableName) == table)
    columns <- c(columns, p$plausibleTemporalAfterFieldName)
  x <- read(table, columns); value <- x[[field]]
  bad <- rep(FALSE, nrow(x)); eligible <- rep(TRUE, nrow(x)); entity <- NULL
  if (d$checkLevel == "CONCEPT") {
    ids <- as.numeric(trimws(strsplit(p$conceptId, ",", fixed = TRUE)[[1L]]))
    if (type == "plausibleGenderUseDescendants") {
      ca <- read("concept_ancestor", c("ancestor_concept_id", "descendant_concept_id"))
      ids <- ca$descendant_concept_id[ca$ancestor_concept_id %in% ids]
    }
    eligible <- value %in% ids
  }
  if (type %in% c("isRequired", "measureValueCompleteness")) bad <- is.na(value)
  else if (type == "cdmDatatype") {
    n <- suppressWarnings(as.numeric(as.character(value)))
    bad <- !is.na(value) & (!is.finite(n) | n != trunc(n))
  } else if (type == "isPrimaryKey") bad <- !is.na(value) &
    (duplicated(value) | duplicated(value, fromLast = TRUE))
  else if (type == "isForeignKey") {
    ref <- read(tolower(p$fkTableName), tolower(p$fkFieldName))[[tolower(p$fkFieldName)]]
    bad <- !is.na(value) & !value %in% ref
  } else if (type %in% c("fkDomain", "fkClass", "isStandardValidConcept")) {
    ref <- read("concept", c("concept_id", "domain_id", "concept_class_id", "standard_concept", "invalid_reason"))
    j <- match(value, ref$concept_id)
    bad <- !is.na(j) & value != 0 & switch(type,
      fkDomain = !is.na(ref$domain_id[j]) &
        !ref$domain_id[j] %in% strsplit(p$fkDomain, ";")[[1L]],
      fkClass = !is.na(ref$concept_class_id[j]) &
        !ref$concept_class_id[j] %in% strsplit(p$fkClass, ";")[[1L]],
      isStandardValidConcept = is.na(ref$standard_concept[j]) | ref$standard_concept[j] != "S" |
        !is.na(ref$invalid_reason[j]))
    if (type == "isStandardValidConcept") eligible <- !is.na(value)
  } else if (type %in% c("standardConceptRecordCompleteness", "sourceConceptRecordCompleteness"))
    bad <- !is.na(value) & value == 0
  else if (type == "sourceValueCompleteness") {
    # A source value is one entity, possibly present in both mapped and unmapped
    # rows. Partition entities by whether ANY occurrence maps to zero.
    zero <- !is.na(x[[tolower(p$standardConceptFieldName)]]) & x[[tolower(p$standardConceptFieldName)]] == 0
    bad <- value %in% unique(value[zero]); entity <- value
    result <- aggregate(x, bad, eligible, entity)
    # A mapped record sharing an unmapped source value contributes to the
    # entity denominator, but is not evidence for a failing person. Counting
    # those mapped people could publish a defect attributable to one person.
    result$violation_persons <- length(unique(x$person_id[zero & eligible]))
    return(result)
  } else if (type %in% c("plausibleValueLow", "plausibleValueHigh")) {
    bound <- p[[type]]
    if (p$cdmDatatype %in% c("date", "datetime")) {
      value <- .dqdDate(value); bound <- .dqdDate(gsub("'", "", bound, fixed = TRUE))
    } else bound <- suppressWarnings(as.numeric(bound))
    if (length(bound) != 1L || is.na(bound)) return(.dqdRaw(d, "not_served_dynamic_bound"))
    eligible <- !is.na(value)
    bad <- if (type == "plausibleValueLow") value < bound else value > bound
  } else if (type == "plausibleStartBeforeEnd") {
    other <- .dqdDate(x[[tolower(p$plausibleStartBeforeEndFieldName)]])
    value <- .dqdDate(value); eligible <- !is.na(value) & !is.na(other); bad <- value > other
  } else if (type %in% c("plausibleDuringLife", "plausibleBeforeDeath")) {
    death <- read("death", c("person_id", "death_date"))
    if (anyDuplicated(death$person_id)) return(.dqdRaw(d, "computed"))
    j <- match(x$person_id, death$person_id); value <- .dqdDate(value)
    eligible <- !is.na(j) & (type == "plausibleDuringLife" | !is.na(value))
    bad <- value > .dqdDate(death$death_date[j]) + 60
  } else if (type %in% c("plausibleAfterBirth", "plausibleTemporalAfter")) {
    if (type == "plausibleTemporalAfter" && tolower(p$plausibleTemporalAfterTableName) == table) {
      other <- .dqdDate(x[[tolower(p$plausibleTemporalAfterFieldName)]])
    } else {
      person <- read("person", c("person_id", "birth_datetime", "year_of_birth", "month_of_birth", "day_of_birth"))
      if (anyDuplicated(person$person_id)) return(.dqdRaw(d, "computed"))
      j <- match(x$person_id, person$person_id)
      month <- ifelse(is.na(person$month_of_birth), 1, person$month_of_birth)
      day <- ifelse(is.na(person$day_of_birth), 1, person$day_of_birth)
      if (type == "plausibleTemporalAfter") { month[] <- 6; day[] <- 1 }
      other <- .dqdDate(person$birth_datetime)
      fallback <- .dqdDate(sprintf("%04d-%02d-%02d", person$year_of_birth, month, day))
      other[is.na(other)] <- fallback[is.na(other)]; other <- other[j]
    }
    value <- .dqdDate(value); bad <- value < other
    if (type == "plausibleAfterBirth") eligible <- !is.na(value)
  } else if (type == "withinVisitDates") {
    visit <- read("visit_occurrence", c("visit_occurrence_id", "visit_start_date", "visit_end_date"))
    if (anyDuplicated(visit$visit_occurrence_id)) return(.dqdRaw(d, "computed"))
    j <- match(x$visit_occurrence_id, visit$visit_occurrence_id)
    value <- .dqdDate(value); eligible <- !is.na(j)
    bad <- value < .dqdDate(visit$visit_start_date[j]) - 7 |
      value > .dqdDate(visit$visit_end_date[j]) + 7
  } else if (type %in% c("plausibleGender", "plausibleGenderUseDescendants")) {
    person <- read("person", c("person_id", "gender_concept_id"))
    if (anyDuplicated(person$person_id)) return(.dqdRaw(d, "computed"))
    gender <- person$gender_concept_id[match(x$person_id, person$person_id)]
    bad <- gender != if (p[[type]] == "Male") 8507 else 8532
  } else if (type == "plausibleUnitConceptIds") {
    ids <- suppressWarnings(as.numeric(strsplit(p$plausibleUnitConceptIds, ",")[[1L]]))
    unit <- x$unit_concept_id
    eligible <- eligible & (is.na(unit) | unit != 0)
    no_unit <- identical(ids, -1)
    bad <- !is.na(unit) & if (no_unit) unit != 0 else !unit %in% c(0, ids)
  } else return(.dqdRaw(d, "not_served_predicate"))
  aggregate(x, bad, eligible, entity)
}

.dqdRun <- function(handle, ctx, params) {
  defs <- .dqdDefinitions()$checks
  for (pair in list(c("check_id", "checkId"), c("table", "table"), c("check", "checkName"))) {
    value <- params[[pair[1L]]] %||% "all"
    if (value != "all") defs <- Filter(function(d) identical(d[[pair[2L]]], value), defs)
  }
  read <- .dqdReader(handle); bp <- .buildBlueprint(handle)
  if (!length(defs)) return(.dqdRaw(.dqdDefinitions()$checks[[1L]])[FALSE, ])
  do.call(rbind, lapply(defs, function(d) tryCatch(.dqdCheckSql(d, read, bp, handle),
    dsomop_dqd_unavailable = function(e) .dqdRaw(d, "unavailable_schema"))))
}

.dqdGate <- function(df) {
  expected <- names(.dqdRaw(.dqdDefinitions()$checks[[1L]]))
  if (!identical(names(df), expected)) stop("Invalid protected DQD result schema.", call. = FALSE)
  settings <- .omopDisclosureSettings(); floor <- max(settings$nfilter_subset, settings$nfilter_tab)
  width <- max(1L, settings$nfilter_band)
  out <- df[c("check_id", "check_name", "category", "table", "field", "threshold", "status")]
  out$violated <- out$denominator <- out$percent_low <- out$percent_high <- NA_real_
  out$decision <- "indeterminate"
  for (i in seq_len(nrow(df))) {
    r <- df[i, ]
    if (r$status != "computed") next
    out$status[i] <- "suppressed"
    if (!isTRUE(r$supported)) next
    if (isTRUE(r$structural)) {
      out$status[i] <- "structural"
      out$decision[i] <- if (r$violated == 0) "pass" else "fail"
      next
    }
    values <- unlist(r[c("violated", "compliant", "violation_persons", "compliant_persons")])
    if (any(!is.finite(values)) || any(values < floor) || any(values != trunc(values))) next
    v <- .bandCount(r$violated, width); g <- .bandCount(r$compliant, width)
    # Complementary counts are protected BEFORE any ratio or decision. The
    # integer band intervals [v,v+w-1], [g,g+w-1] bound the upstream percentage.
    lo <- 100 * v / (v + g + width - 1)
    hi <- 100 * (v + width - 1) / (v + width - 1 + g)
    out$status[i] <- "released"
    out$violated[i] <- v; out$denominator[i] <- v + g
    out$percent_low[i] <- lo; out$percent_high[i] <- hi
    out$decision[i] <- if (lo > r$threshold) "fail" else if (hi <= r$threshold) "pass" else "indeterminate"
  }
  out
}
