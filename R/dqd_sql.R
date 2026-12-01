# DQD reductions execute inside the CDM. Only one row of counts per public
# check is fetched into R; no patient, source-string or vocabulary cache exists.
.dqdCheckSql <- function(d, read, bp, handle) {
  type <- d$checkName; p <- d$parameters; table <- d$table; field <- d$field
  fields <- c(field, unlist(p[grepl("FieldName$", names(p))], use.names = FALSE))
  if (any(grepl("(^|_)source_value$", tolower(fields)) | .sourceConceptColumn(fields, table)))
    return(.dqdRaw(d, "not_served_source_field"))
  if (type %in% c("cdmTable", "cdmField")) return(.dqdCheck(d, NULL, bp))
  if (!"person_id" %in% tolower(bp$columns[[table]]$column_name))
    return(.dqdRaw(d, "not_served_no_person_basis"))
  if (type == "plausibleTemporalAfter" &&
      !tolower(p$plausibleTemporalAfterTableName) %in% c(table, "person"))
    return(.dqdRaw(d, "not_served_cross_table_multiplicity"))
  quote <- function(x) .quoteLiteral(x, handle)
  literal <- function(x) paste(vapply(x, quote, ""), collapse = ", ")
  add <- function(x, days) .sqlDateAddDays(handle, x, as.character(days))
  columns <- unique(c("person_id", field,
    if (type == "plausibleStartBeforeEnd") tolower(p$plausibleStartBeforeEndFieldName),
    if (type == "withinVisitDates") "visit_occurrence_id",
    if (type == "plausibleUnitConceptIds") "unit_concept_id",
    if (type == "plausibleTemporalAfter" && tolower(p$plausibleTemporalAfterTableName) == table)
      tolower(p$plausibleTemporalAfterFieldName)))
  columns <- columns[nzchar(columns)]
  source <- read(table, columns)
  value <- paste0("x.", field); from <- paste0(source, " x")
  bad <- "1 = 0"; eligible <- "1 = 1"
  person <- read("person", "person_id")
  exists <- function(relation, predicate) paste0("EXISTS (SELECT 1 FROM ", relation, " WHERE ", predicate, ")")
  # Existence reductions do not multiply records through nonunique references.
  if (type %in% c("measurePersonCompleteness", "measureConditionEraCompleteness")) {
    from <- if (type == "measurePersonCompleteness") paste0("(SELECT DISTINCT person_id FROM ", person, " p) x") else
      paste0("(SELECT DISTINCT person_id FROM ", read("condition_occurrence", c("person_id", "condition_concept_id")),
        " c WHERE condition_concept_id <> 0) x")
    bad <- paste0("NOT ", exists(paste0(read(table, "person_id"), " e"), "e.person_id = x.person_id"))
  } else if (type == "measureObservationPeriodOverlap") {
    periods <- read(table, c("person_id", "observation_period_id", "observation_period_start_date", "observation_period_end_date"))
    from <- paste0("(SELECT DISTINCT person_id FROM ", periods, " p) x")
    bad <- exists(paste0(periods, " a JOIN ", periods, " b ON a.person_id = b.person_id"),
      paste0("a.person_id = x.person_id AND a.observation_period_id <> b.observation_period_id AND ",
        "a.observation_period_start_date <= ", add("b.observation_period_end_date", 1),
        " AND ", add("a.observation_period_end_date", 1), " >= b.observation_period_start_date"))
  } else {
    if (d$checkLevel == "CONCEPT") {
      ids <- as.numeric(trimws(strsplit(p$conceptId, ",", fixed = TRUE)[[1L]]))
      eligible <- if (type == "plausibleGenderUseDescendants") paste0(value, " IN (SELECT descendant_concept_id FROM ",
        read("concept_ancestor", c("ancestor_concept_id", "descendant_concept_id")),
        " ca WHERE ancestor_concept_id IN (", paste(ids, collapse = ","), "))") else
          paste0(value, " IN (", paste(ids, collapse = ","), ")")
    }
    if (type %in% c("isRequired", "measureValueCompleteness")) bad <- paste0(value, " IS NULL")
    else if (type == "cdmDatatype") {
      # On typed CDMs the schema enforces integer storage. SQLite permits
      # mixed storage: inspect its type without a lossy numeric cast.
      bad <- if (.sqlFamily(handle) == "sqlite") paste0(value, " IS NOT NULL AND (typeof(", value,
        ") NOT IN ('integer', 'real') OR ", value, " <> CAST(", value, " AS INTEGER))") else
        paste0(value, " IS NOT NULL AND ", value, " <> FLOOR(", value, ")")
    } else if (type == "isPrimaryKey") bad <- paste0(value, " IN (SELECT ", field, " FROM ",
      source, " duplicates GROUP BY ", field, " HAVING COUNT(*) > 1)")
    else if (type == "isForeignKey") bad <- paste0(value, " IS NOT NULL AND NOT ",
      exists(paste0(read(tolower(p$fkTableName), tolower(p$fkFieldName)), " r"),
        paste0("r.", tolower(p$fkFieldName), " = ", value)))
    else if (type %in% c("fkDomain", "fkClass", "isStandardValidConcept")) {
      ref <- read("concept", c("concept_id", "domain_id", "concept_class_id", "standard_concept", "invalid_reason"))
      predicate <- switch(type,
        fkDomain = paste0("r.domain_id NOT IN (", literal(strsplit(p$fkDomain, ";")[[1L]]), ")"),
        fkClass = paste0("r.concept_class_id NOT IN (", literal(strsplit(p$fkClass, ";")[[1L]]), ")"),
        isStandardValidConcept = "(r.standard_concept IS NULL OR r.standard_concept <> 'S' OR r.invalid_reason IS NOT NULL)")
      bad <- exists(paste0(ref, " r"), paste0("r.concept_id = ", value, " AND ", value, " <> 0 AND ", predicate))
      if (type == "isStandardValidConcept") eligible <- paste0(value, " IS NOT NULL")
    } else if (type == "standardConceptRecordCompleteness") bad <- paste0(value, " = 0")
    else if (type %in% c("plausibleValueLow", "plausibleValueHigh")) {
      bound <- if (p$cdmDatatype %in% c("date", "datetime")) .dqdDate(gsub("'", "", p[[type]], fixed = TRUE)) else
        suppressWarnings(as.numeric(p[[type]]))
      if (length(bound) != 1L || is.na(bound)) return(.dqdRaw(d, "not_served_dynamic_bound"))
      bound <- if (inherits(bound, "Date")) .sqlDateLiteral(handle, as.character(bound)) else as.character(bound)
      eligible <- paste0(value, " IS NOT NULL")
      bad <- paste0(value, if (type == "plausibleValueLow") " < " else " > ", bound)
    } else if (type == "plausibleStartBeforeEnd") {
      other <- paste0("x.", tolower(p$plausibleStartBeforeEndFieldName))
      eligible <- paste0(value, " IS NOT NULL AND ", other, " IS NOT NULL")
      bad <- paste0(value, " > ", other)
    } else if (type %in% c("plausibleDuringLife", "plausibleBeforeDeath", "plausibleAfterBirth",
                           "plausibleTemporalAfter", "withinVisitDates", "plausibleGender", "plausibleGenderUseDescendants")) {
      if (type == "plausibleTemporalAfter" && tolower(p$plausibleTemporalAfterTableName) == table) {
        bad <- paste0(value, " < x.", tolower(p$plausibleTemporalAfterFieldName))
      } else {
        ref_table <- if (type %in% c("plausibleDuringLife", "plausibleBeforeDeath")) "death" else
          if (type == "withinVisitDates") "visit_occurrence" else "person"
        ref_key <- if (type == "withinVisitDates") "visit_occurrence_id" else "person_id"
        ref_columns <- c(ref_key, if (ref_table == "death") "death_date" else
          if (ref_table == "visit_occurrence") c("visit_start_date", "visit_end_date") else
            if (type %in% c("plausibleGender", "plausibleGenderUseDescendants")) "gender_concept_id" else
              c("birth_datetime", "year_of_birth", "month_of_birth", "day_of_birth"))
        ref <- read(ref_table, ref_columns)
        duplicate <- .executeQuery(handle, paste0("SELECT COUNT(*) AS n FROM (SELECT ", ref_key,
          " FROM ", ref, " r GROUP BY ", ref_key, " HAVING COUNT(*) > 1) duplicates"))$n[1L]
        if (duplicate > 0) return(.dqdRaw(d))
        from <- paste0(from, " LEFT JOIN ", ref, " r ON r.", ref_key, " = x.", ref_key)
        if (ref_table == "death") {
          eligible <- paste0("r.person_id IS NOT NULL", if (type == "plausibleBeforeDeath") paste0(" AND ", value, " IS NOT NULL"))
          bad <- paste0(value, " > ", add("r.death_date", 60))
        } else if (ref_table == "visit_occurrence") {
          eligible <- "r.visit_occurrence_id IS NOT NULL"
          bad <- paste0("(", value, " < ", add("r.visit_start_date", -7), " OR ", value, " > ", add("r.visit_end_date", 7), ")")
        } else if (type %in% c("plausibleGender", "plausibleGenderUseDescendants")) {
          bad <- paste0("r.gender_concept_id <> ", if (p[[type]] == "Male") 8507 else 8532)
        } else {
          month <- if (type == "plausibleTemporalAfter") "6" else "COALESCE(r.month_of_birth, 1)"
          day <- if (type == "plausibleTemporalAfter") "1" else "COALESCE(r.day_of_birth, 1)"
          birth <- paste0("COALESCE(r.birth_datetime, ", .sqlMakeDate(handle, "r.year_of_birth", month, day), ")")
          bad <- paste0(value, " < ", birth)
          if (type == "plausibleAfterBirth") eligible <- paste0(value, " IS NOT NULL")
        }
      }
    } else if (type == "plausibleUnitConceptIds") {
      ids <- suppressWarnings(as.numeric(strsplit(p$plausibleUnitConceptIds, ",")[[1L]]))
      eligible <- paste0("(", eligible, ") AND (x.unit_concept_id IS NULL OR x.unit_concept_id <> 0)")
      bad <- paste0("x.unit_concept_id NOT IN (", paste(c(0, if (!identical(ids, -1)) ids), collapse = ","), ")")
    } else return(.dqdRaw(d, "not_served_predicate"))
  }
  sql <- paste0("SELECT COUNT(CASE WHEN bad = 1 THEN 1 END) AS violated, ",
    "COUNT(CASE WHEN bad = 0 THEN 1 END) AS compliant, ",
    "COUNT(DISTINCT CASE WHEN bad = 1 THEN person_id END) AS violation_persons, ",
    "COUNT(DISTINCT CASE WHEN bad = 0 THEN person_id END) AS compliant_persons, ",
    "COUNT(CASE WHEN owned = 0 THEN 1 END) AS orphans FROM (SELECT x.person_id, CASE WHEN ",
    bad, " THEN 1 ELSE 0 END AS bad, CASE WHEN ",
    exists(paste0(person, " valid"), "valid.person_id = x.person_id"),
    " THEN 1 ELSE 0 END AS owned FROM ", from, " WHERE ", eligible, ") checked")
  result <- .executeQuery(handle, sql)
  .dqdRaw(d, violated = result$violated, compliant = result$compliant,
    violation_persons = result$violation_persons, compliant_persons = result$compliant_persons,
    supported = result$orphans == 0)
}
