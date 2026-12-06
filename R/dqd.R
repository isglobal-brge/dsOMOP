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
      "Exact percentages and decisions are derived from the two released cells.",
      "No patient rows or source values are released."),
    "general", params = list(
      enum("check_id", vapply(defs, `[[`, "", "checkId")),
      enum("table", vapply(defs, `[[`, "", "table")),
      enum("check", vapply(defs, `[[`, "", "checkName"))),
    compute = list(kind = "r", fn = .dqdRun),
    dependencies = list(tables = character(), packages = character()),
    disclosure = .omopAnalysisDisclosure("record", count_cols = c("violated", "compliant"),
      person_id_col = "violation_persons",
      ratio_cols = "percent",
      independent_counts = "Violated and compliant are disjoint record cells, each with a separate distinct-person support gate. The denominator and percentage derive only from these released cells."),
    scope = .omopAnalysisScope(FALSE, FALSE), mode = "aggregate",
    meta = list(adapter = "dqd", accepts_cohort = FALSE, cdm_version = "5.4",
      source = .dqdDefinitions()$source, availability = "supported_summary"))
  entry$disclosure$count_cols <- c("violated", "compliant", "denominator",
    "violation_persons", "compliant_persons")
  entry$disclosure$statistic_cols <- "threshold"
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
    table = d$table, field = d$field, check_level = d$checkLevel, threshold = d$threshold, status = status,
    violated = violated, compliant = compliant, violation_persons = violation_persons,
    compliant_persons = compliant_persons, supported = supported,
    structural = structural, stringsAsFactors = FALSE)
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

.dqdRun <- function(handle, ctx, params) {
  defs <- .dqdDefinitions()$checks
  for (pair in list(c("check_id", "checkId"), c("table", "table"), c("check", "checkName"))) {
    value <- params[[pair[1L]]] %||% "all"
    if (value != "all") defs <- Filter(function(d) identical(d[[pair[2L]]], value), defs)
  }
  if (!.dqdEnabled()) return(do.call(rbind, lapply(defs, .dqdRaw, status = "not_served_institution")))
  read <- .dqdReader(handle); bp <- .buildBlueprint(handle)
  if (!length(defs)) return(.dqdRaw(.dqdDefinitions()$checks[[1L]])[FALSE, ])
  do.call(rbind, lapply(defs, function(d) tryCatch(.dqdCheckSql(d, read, bp, handle),
    dsomop_dqd_unavailable = function(e) .dqdRaw(d, "unavailable_schema"),
    error = function(e) .dqdRaw(d, "not_served_execution"))))
}

.dqdEnabled <- function() {
  isTRUE(getOption("dsomop.dqd", getOption("default.dsomop.dqd", TRUE)))
}

.dqdGate <- function(df) {
  expected <- names(.dqdRaw(.dqdDefinitions()$checks[[1L]]))
  if (!identical(names(df), expected)) stop("Invalid DQD result schema.", call. = FALSE)
  threshold <- .omopDisclosureSettings()$nfilter_tab
  out <- df[c("check_id", "check_name", "category", "table", "field", "check_level", "threshold", "status")]
  out$violated <- out$compliant <- out$denominator <- out$percent <- NA_real_
  out$decision <- NA_character_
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
    counts <- unlist(r[c("violated", "compliant")], use.names = FALSE)
    persons <- unlist(r[c("violation_persons", "compliant_persons")], use.names = FALSE)
    if (any(!is.finite(c(counts, persons))) || any(counts != trunc(counts)) ||
        any(!.omopNonzeroSupport(counts, threshold)) ||
        any(counts > 0 & persons < threshold)) next
    # Concept-level absence and a small failure cell have the same output.
    if (r$check_level == "CONCEPT" && any(counts < threshold)) next
    out$status[i] <- "released"
    out$violated[i] <- counts[1L]; out$compliant[i] <- counts[2L]
    out$denominator[i] <- sum(counts)
    out$percent[i] <- if (sum(counts) == 0) 0 else 100 * counts[1L] / sum(counts)
    out$decision[i] <- if (out$percent[i] > r$threshold) "fail" else "pass"
  }
  out
}

.dqdAdmission <- function(d) {
  fields <- c(d$field, unlist(d$parameters[grepl("FieldName$", names(d$parameters))], use.names = FALSE))
  if (any(grepl("(^|_)source_value$", tolower(fields)) | .sourceConceptColumn(fields, d$table)))
    return("not_served_source_field")
  if (d$checkName %in% c("cdmTable", "cdmField")) return(NULL)
  # Only standard CDM person-bearing tables establish a patient basis.
  tables <- c("person", "observation_period", "visit_occurrence", "visit_detail",
    "condition_occurrence", "drug_exposure", "procedure_occurrence", "device_exposure",
    "measurement", "observation", "death", "note", "specimen", "payer_plan_period",
    "drug_era", "dose_era", "condition_era", "episode")
  if (!d$table %in% tables) return("not_served_no_person_basis")
  if (d$checkName %in% c("sourceValueCompleteness", "sourceConceptRecordCompleteness"))
    return("not_served_source_field")
  if (d$checkName == "plausibleTemporalAfter" &&
      !tolower(d$parameters$plausibleTemporalAfterTableName) %in% c(d$table, "person"))
    return("not_served_cross_table_multiplicity")
  if (d$checkName %in% c("plausibleValueLow", "plausibleValueHigh")) {
    p <- d$parameters
    bound <- if (p$cdmDatatype %in% c("date", "datetime"))
      .dqdDate(gsub("'", "", p[[d$checkName]], fixed = TRUE)) else
      suppressWarnings(as.numeric(p[[d$checkName]]))
    if (length(bound) != 1L || is.na(bound)) return("not_served_dynamic_bound")
  }
  NULL
}
