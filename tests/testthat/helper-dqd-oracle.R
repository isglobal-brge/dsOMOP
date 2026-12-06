# Independent in-memory reference for the SQL check implementations.
.dqdAggregate <- function(d, persons, bad, eligible, valid, entity = NULL) {
  eligible <- !is.na(eligible) & eligible
  bad <- !is.na(bad) & bad & eligible
  good <- eligible & !bad
  # Never silently exclude orphan records from the upstream denominator.
  # The release gate checks the support of both resulting cells.
  owned <- TRUE
  count <- function(i) if (is.null(entity)) sum(i) else length(unique(entity[i]))
  .dqdRaw(d, violated = count(bad), compliant = count(good),
    violation_persons = length(unique(persons[bad & !is.na(persons)])),
    compliant_persons = length(unique(persons[good & !is.na(persons)])), supported = owned)
}

.dqdCheck <- function(d, read, bp) {
  type <- d$checkName; p <- d$parameters; table <- d$table; field <- d$field
  unavailable <- .dqdAdmission(d)
  if (!is.null(unavailable)) return(.dqdRaw(d, unavailable))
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
    return(.dqdRaw(d, "unavailable_schema"))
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
    death <- .dqdReduceReference(death, "person_id")
    j <- match(x$person_id, death$person_id); value <- .dqdDate(value)
    eligible <- !is.na(j) & (type == "plausibleDuringLife" | !is.na(value))
    bad <- value > .dqdDate(death$death_date[j]) + 60
  } else if (type %in% c("plausibleAfterBirth", "plausibleTemporalAfter")) {
    if (type == "plausibleTemporalAfter" && tolower(p$plausibleTemporalAfterTableName) == table) {
      other <- .dqdDate(x[[tolower(p$plausibleTemporalAfterFieldName)]])
    } else {
      person <- read("person", c("person_id", "birth_datetime", "year_of_birth", "month_of_birth", "day_of_birth"))
      person <- .dqdReduceReference(person, "person_id")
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
    visit <- .dqdReduceReference(visit, "visit_occurrence_id")
    j <- match(x$visit_occurrence_id, visit$visit_occurrence_id)
    value <- .dqdDate(value); eligible <- !is.na(j)
    bad <- value < .dqdDate(visit$visit_start_date[j]) - 7 |
      value > .dqdDate(visit$visit_end_date[j]) + 7
  } else if (type %in% c("plausibleGender", "plausibleGenderUseDescendants")) {
    person <- read("person", c("person_id", "gender_concept_id"))
    person <- .dqdReduceReference(person, "person_id")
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

.dqdReduceReference <- function(x, key) {
  if (!nrow(x) || !anyDuplicated(x[[key]])) return(x)
  rows <- split(seq_len(nrow(x)), x[[key]])
  do.call(rbind, lapply(rows, function(i) {
    out <- x[i[1L], , drop = FALSE]
    for (column in setdiff(names(x), key)) {
      values <- x[[column]][i]; values <- values[!is.na(values)]
      out[[column]] <- if (length(values)) min(values) else NA
    }
    out
  }))
}
