# Reviewed automatic patient-data ports. Only code-owned table/column/formula
# specifications enter SQL. Public fixed bands replace exact support values;
# each released record cell carries its distinct-person support through the
# existing unified gate. No raw upstream patient SQL is installed or executed.

.omopQueryLibraryPatientSpecs <- function() {
  out <- list()
  add <- function(ids, table, metric = "records", concept = NULL,
                  column = NULL, date = NULL, end = NULL, gender = FALSE,
                  by_concept = FALSE, by_year = FALSE, group = NULL,
                  predicate = NULL, note = NULL) {
    for (id in ids) out[[id]] <<- list(
      table = table, metric = metric, concept = concept, column = column,
      date = date, end = end, gender = gender, by_concept = by_concept,
      by_year = by_year, group = group, predicate = predicate, note = note)
  }
  co <- "condition_occurrence"; ce <- "condition_era"
  de <- "drug_exposure"; dr <- "drug_era"; op <- "observation_period"
  add(c("CO10", "CO11", "CO18"), co, concept = "condition_concept_id")
  add(c("DER08", "DER09"), dr, concept = "drug_concept_id")
  add("DEX25", de, concept = "drug_concept_id")
  add("PE02", "person", concept = "gender_concept_id")
  add("CS02", "person", group = "care_site", note = "Person care-site attribution, matching the upstream person-to-care-site join.")
  add("PE03", "person", group = "gender")
  add(c("CE09", "CE10"), ce, concept = "condition_concept_id", by_concept = TRUE)
  add(c("DEX01", "DEX05"), de, concept = "drug_concept_id", by_concept = TRUE,
      note = "Distinct persons and supported exposure records; corrects upstream DEX01's record-count-as-person-count defect.")
  add(c("DER12", "DEX18"), de, concept = "drug_concept_id", group = "drug_type_concept_id")
  add("DEX28", de, concept = "drug_type_concept_id", group = "drug_type_concept_id",
      note = "Drug-type counts require a matching person's drug era for the exposure concept, replacing the source's cross-person concept-presence filter. The optional concept_id filters drug_type_concept_id exactly.")
  out$DEX28$requires_drug_era <- TRUE
  add("DEX06", de, metric = "distinct", concept = "drug_concept_id",
      note = "A fixed-bin distribution of distinct standard RxNorm drugs per person replaces the global distinct-drug scalar; only public vocabulary Drug/RxNorm/standard-S concepts qualify.")
  out$DEX06$rxnorm_only <- TRUE
  add("DEX22", de, note = "Distinct persons and supported exposure records for descendants of ancestor_concept_id (default4324992), using the vocabulary concept_ancestor table and the CDM drug_exposure table. The ancestor itself qualifies only if the vocabulary contains its self-relationship.")
  out$DEX22$ancestor_filter <- TRUE
  add("DEX40", de, concept = "drug_concept_id", by_concept = TRUE, group = "visit_condition",
      note = "concept_id identifies the drug; condition_concept_id identifies the co-recorded condition. n_records counts drug/condition record pairs with the same person and nonmissing visit ID, so repeated records can produce multiple pairs. Optional condition_concept_id=0 includes all conditions; a positive value filters exactly that condition.")
  add("DEX39", de, concept = "drug_concept_id", by_concept = TRUE, group = "drug_type_concept_id")
  add("CO24", co, concept = "condition_concept_id", by_concept = TRUE, gender = TRUE)
  add("DER26", dr, concept = "drug_concept_id", by_concept = TRUE, gender = TRUE)
  add(c("DEX04", "DEX42"), de, concept = "drug_concept_id", by_concept = TRUE, gender = TRUE)
  add("CO20", co, group = "stop_reason")
  add(c("DEX17", "DEX38"), de, group = "stop_reason")
  add("PE08", "person", group = "zip_prefix",
      note = "Only the leading numeric ZIP digit is returned; nonnumeric/missing geography is Unknown. Exact ZIPs and state/ZIP combinations remain private.")
  add("PE07", "person", group = "zip_prefix",
      note = "Alternative coarse geography: leading numeric ZIP digit replaces the original state-label counts. This does not estimate counts by state; arbitrary state labels remain private, and nonnumeric/missing ZIP is Unknown.")
  add("CO15", co, metric = "distinct", concept = "condition_concept_id")
  add(c("CO16", "CO17", "CO25"), co, metric = "count", concept = "condition_concept_id",
      note = "A public-bin distribution of condition record counts per person. CO16's original SQL counts records, despite its distinct-condition title; no person rows are returned.")
  out$CO25$by_concept <- TRUE
  out$CO17$note <- out$CO25$note <- "A public-bin distribution of condition record counts per person; no person rows are returned."
  add("DER13", dr, metric = "distinct", concept = "drug_concept_id")
  add("DER14", dr, metric = "distinct", concept = "drug_concept_id",
      predicate = "value IN (3, 4)")
  add("DER15", dr, metric = "count", concept = "drug_concept_id")
  add("DER16", dr, metric = "count", concept = "drug_concept_id", predicate = "value IN (3, 4)")
  add(c("DEX08", "DEX09", "DEX29"), de, metric = "distinct", concept = "drug_concept_id")
  add("DEX30", de, metric = "distinct", concept = "drug_concept_id", predicate = "value > 10")
  add(c("DEX07", "DEX31"), de, metric = "count", concept = "drug_concept_id")
  add("DEX32", de, metric = "count", concept = "drug_concept_id", predicate = "value IN (3, 4)")
  add("DEX43", de, metric = "count", concept = "drug_concept_id", by_concept = TRUE)
  add("OP04", op, metric = "count", predicate = "value > 1")
  add("OP08", op, metric = "count")
  add("OP09", op, metric = "count", predicate = "value = 3")
  add("CE13", ce, metric = "value", concept = "condition_concept_id",
      column = "condition_occurrence_count", by_concept = TRUE)
  add(c("DEX36", "DEX37"), de, metric = "value", concept = "drug_concept_id", column = "refills")
  add(c("CE02", "CO05"), co, metric = "age", concept = "condition_concept_id",
      date = "condition_start_date", gender = TRUE)
  # CE02 is era-based, not an occurrence approximation.
  out$CE02$table <- ce; out$CE02$date <- "condition_era_start_date"
  add("CO21", co, metric = "age", concept = "condition_concept_id", date = "condition_start_date", by_concept = TRUE)
  add("DER18", dr, metric = "age", concept = "drug_concept_id", date = "drug_era_start_date", by_concept = TRUE)
  add("DEX02", de, metric = "age", concept = "drug_concept_id", date = "drug_exposure_start_date", by_concept = TRUE, gender = TRUE, by_year = TRUE)
  add("DEX03", de, metric = "age", concept = "drug_concept_id", date = "drug_exposure_start_date", by_concept = TRUE)
  add("OP07", op, metric = "age", date = "observation_period_start_date")
  add(c("OP14", "OP15"), op, metric = "age", date = "observation_period_start_date", gender = TRUE)
  add("PE09", "person", metric = "year", column = "year_of_birth", gender = TRUE)
  add("CO03", co, concept = "condition_concept_id", group = "specialty")
  add("DEX13", de, concept = "drug_concept_id", group = "specialty")
  add("CO04", co, concept = "condition_concept_id", group = "visit_place",
      note = "Corrects the upstream care_site_id-to-concept_id join: place of service is obtained through care_site.place_of_service_concept_id.")
  add("CE05", ce, concept = "condition_concept_id", date = "condition_era_start_date", group = "season")
  add("CE06", ce, concept = "condition_concept_id", date = "condition_era_end_date", by_concept = TRUE,
      note = "Era end must be0..30 calendar days before a recorded death, inclusive. Corrects the source's missing nonnegative bound, which admitted future eras. Multiple death rows cannot multiply an era, and exact death dates remain private.")
  out$CE06$death_window <- TRUE
  add("CO09", co, concept = "condition_concept_id", date = "condition_start_date", group = "season")
  add("CO19", co, date = "condition_start_date", group = "month")
  add("CO23", co, concept = "condition_concept_id", date = "condition_start_date", group = "month", by_concept = TRUE, by_year = TRUE)
  add("DER17", dr, date = "drug_era_start_date", group = "month")
  add("DEX33", de, date = "drug_exposure_start_date", group = "month")
  add("OP17", op, date = "observation_period_end_date", group = "month")
  add("OP18", op, date = "observation_period_start_date", group = "month")
  add("OP10", op, date = "observation_period_start_date", end = "observation_period_end_date", group = "coverage_month",
      note = "Counts exact calendar-month occurrences touched by each valid observation period, summed by month-of-year. A multi-year period can contribute more than once to one month. Replaces the source's rounded 30-day month approximation and data-dependent month list with the fixed domain 1..12.")
  add("CE04", ce, concept = "condition_concept_id", date = "condition_era_start_date", group = "age_band", by_concept = TRUE, by_year = TRUE, gender = TRUE)
  add("DER21", dr, concept = "drug_concept_id", date = "drug_era_start_date", group = "age_band", by_concept = TRUE, by_year = TRUE, gender = TRUE)
  add("PP01", "payer_plan_period", metric = "duration", date = "payer_plan_period_start_date", end = "payer_plan_period_end_date",
      note = "Fixed duration bands in days replace exact continuous-year frequencies.")
  add("CE11", ce, metric = "last_year", concept = "condition_concept_id", date = "condition_era_end_date", by_concept = TRUE)
  add("CE12", ce, metric = "first_year", concept = "condition_concept_id", date = "condition_era_start_date", by_concept = TRUE)
  add("CO12", co, metric = "last_year", concept = "condition_concept_id", date = "condition_end_date")
  add(c("CO02", "CO13"), co, metric = "first_year", concept = "condition_concept_id", date = "condition_start_date")
  add("DER10", dr, metric = "last_year", concept = "drug_concept_id", date = "drug_era_end_date")
  add("DER11", dr, metric = "first_year", concept = "drug_concept_id", date = "drug_era_start_date")
  add("DER23", dr, metric = "first_year", concept = "drug_concept_id", date = "drug_era_start_date", by_concept = TRUE)
  add("DEX26", de, metric = "last_year", concept = "drug_concept_id", date = "drug_exposure_end_date")
  add("DEX27", de, metric = "first_year", concept = "drug_concept_id", date = "drug_exposure_start_date")
  add("DEX41", de, metric = "first_year", concept = "drug_concept_id", date = "drug_exposure_start_date", by_concept = TRUE)
  add("OP11", op, metric = "last_year", date = "observation_period_end_date")
  add("OP13", op, metric = "first_year", date = "observation_period_start_date")
  add(c("OP05", "OP06", "OP12"), op, metric = "duration", date = "observation_period_start_date", end = "observation_period_end_date",
      note = "Public-day-bin distribution of each person's mean observation-period length; replaces raw means/extrema. OP05's months are represented in days.")
  add("CE03", ce, metric = "duration", concept = "condition_concept_id",
      date = "condition_era_start_date", end = "condition_era_end_date", group = "age_band", gender = TRUE,
      note = "Inclusive era duration (end minus start plus one), reduced to a person mean within each age/gender stratum and fixed day bands; concept filtering is exact, without automatic descendants.")
  out$CE03$duration_offset <- 1L
  add("DER03", dr, metric = "distinct", concept = "drug_concept_id",
      note = "A fixed-bin distribution of distinct ingredients per person replaces the unbounded exact mean.")
  add("OP02", op, metric = "duration", date = "observation_period_start_date", end = "observation_period_end_date",
      note = "First observation periods only; ties at the earliest start date reduce to a person mean, returned in fixed day bands instead of exact months.")
  out$OP02$first_only <- TRUE
  add("OP03", op, date = "observation_period_start_date", end = "observation_period_end_date",
      note = "Counts persons continuously observed from January 1 through December 31 of calendar_year (default 2011).")
  out$OP03$full_year <- TRUE
  add("OP16", op, date = "observation_period_start_date", group = "first_age_band", by_year = TRUE, gender = TRUE,
      note = "Age is calculated at the person's first observation date; n_persons counts distinct people in each observation-start-year, age and gender stratum.")
  add("OP19", op, metric = "duration", date = "observation_period_start_date", end = "observation_period_end_date", group = "first_age_band",
      note = "Age is calculated at the person's first observation date; fixed day bins describe mean period duration per person. Corrects the source's end-minus-start-minus-one duration defect.")
  add("CE16", co, concept = "condition_concept_id", by_concept = TRUE, group = "condition_type_concept_id",
      note = "Counts condition occurrences with a matching person/concept era, by concept and type. Corrects the source's many-to-many era multiplication; its SQL counts occurrences despite its era-length title.")
  add("CE17", co, metric = "count", concept = "condition_concept_id", by_concept = TRUE, group = "condition_type_concept_id",
      note = "Fixed-bin occurrence counts per person, concept and type, restricted to matching person/concept eras; corrects the source's many-to-many era multiplication.")
  out$CE16$requires_era <- out$CE17$requires_era <- TRUE
  add("DER07", dr, metric = "era_gap", concept = "drug_concept_id", date = "drug_era_start_date", end = "drug_era_end_date", by_concept = TRUE,
      note = "Gap to the next era of the same person and drug concept, ordered by start date, end date and drug_era_id. The final era without a successor is excluded. Mean gaps per person/concept use fixed day bins; negative overlaps fall in the underflow bin.")
  c(out, .omopQueryLibraryClinicalSpecs())
}

.omopQueryLibraryZipPrefixExpr <- function(handle, expression) {
  # Callers supply only a code-owned qualified location.zip expression.
  prefix <- if (identical(handle$target_dialect, "sql server")) {
    paste0("SUBSTRING(", expression, ", 1, 1)")
  } else paste0("SUBSTR(", expression, ", 1, 1)")
  paste0("CASE ", prefix, " ", paste0("WHEN '", 0:9, "' THEN '", 0:9,
         "'", collapse = " "), " ELSE 'Unknown' END")
}

.omopQueryLibraryPatientBand <- function(value, breaks) {
  bounds <- vapply(breaks, function(x) format(x, scientific = FALSE, trim = TRUE), character(1))
  paste0("CASE WHEN ", value, " IS NULL THEN 'Unknown' ",
         paste0("WHEN ", value, " < ", bounds, " THEN '",
                c(paste0('<', bounds[[1L]]), paste0(head(bounds, -1L), '-', tail(bounds, -1L))),
                "' ", collapse = ""),
         "ELSE '", tail(bounds, 1L), "+' END")
}

.omopQueryLibraryPatientBreaks <- function(spec) {
  if (spec$metric == "records") return(NULL)
  if (!is.null(spec$histogram_edges)) return(spec$histogram_edges)
  if (spec$metric %in% c("year", "first_year", "last_year")) return(seq(1900, 2040, 5))
  if (spec$metric == "age") return(seq(0, 110, 10))
  if (spec$metric %in% c("duration", "era_gap")) return(c(0, 1, 7, 30, 90, 180, 365, 730, 1825, 3650, 10957))
  c(0, 1, 2, 5, 10, 20, 50, 100)
}

.omopQueryLibraryPatientSemantics <- function(spec, strata) {
  metric <- switch(spec$metric,
    records = if (identical(spec$group, "coverage_month")) {
      "COUNT(DISTINCT person_id) as n_persons and SUM(covered calendar-month occurrences per observation period) as n_records within each calendar_month stratum"
    } else if (identical(spec$group, "zip_outcome")) "COUNT(DISTINCT person_id) as both n_persons and n_records within each fixed geography/status stratum" else "COUNT(DISTINCT person_id) as n_persons and COUNT(*) as n_records within each stratum",
    count = "COUNT(*) per person and stratum (record count, not distinct concepts)",
    distinct = paste0("COUNT(DISTINCT ", spec$concept, ") per person and stratum"),
    value = paste0("AVG(", spec$column, ") over nonmissing records per person and stratum"),
    year = paste0("AVG(", spec$column, ") per person and stratum"),
    age = paste0("AVG(calendar year of ", spec$date, " minus person.year_of_birth) per person and stratum; this approximates age without birthday adjustment"),
    first_year = paste0("MIN(calendar year of ", spec$date, ") per person and stratum; earliest observed start year, not an exact date"),
    last_year = paste0("MAX(calendar year of ", spec$date, ") per person and stratum; latest observed end year, not an exact date"),
    era_gap = paste0("AVG(day difference of next ", spec$date, " minus current ", spec$end, ") per person and drug concept"),
    duration = paste0("AVG(day difference ", spec$end, " minus ", spec$date,
                      if (!is.null(spec$duration_offset)) paste0(" plus ", spec$duration_offset),
                      ") per person and stratum"))
  grouping <- paste0("Output strata: ", if (length(strata)) paste(strata, collapse = ", ") else "none", ".")
  if (isTRUE(spec$by_year)) grouping <- paste(grouping,
    paste0("calendar_year is the calendar year of each ", spec$date, "."))
  if (any(spec$group %in% c("age_band", "first_age_band"))) grouping <- paste(grouping,
    if (identical(spec$group, "first_age_band")) paste0("Age is calendar year of the person's earliest ", spec$date, " minus year_of_birth;") else paste0("Age is calendar year of each ", spec$date, " minus year_of_birth;"),
    "fixed age edges are 0,10,20,30,40,50,60,70,80,90,100,110, with underflow/overflow and Unknown.")
  breaks <- .omopQueryLibraryPatientBreaks(spec)
  protection <- if (spec$metric == "records") {
    if (identical(spec$group, "zip_outcome")) "Both counts are distinct-person counts and pass person-support suppression and count small-cell suppression." else "Both counts pass distinct-person support suppression and count small-cell suppression; n_records is not a distinct-person count."
  } else if (isTRUE(spec$summary)) {
    "Release the per-person summary using dsBase quantileMeanDS and sample SD; exact extrema are excluded. Pooled quantiles use the dsBase sample-size weighted approximation."
  } else paste0("Release a histogram of the reduced person values with fixed public edges ",
    paste(breaks, collapse = ","), "; underflow, overflow and Unknown are retained as fixed categories. ",
    "Each histogram cell is COUNT(DISTINCT person_id), followed by person-support suppression and count small-cell suppression. Raw means, extrema, quantiles and person rows are not returned.")
  paste(
    paste0("Input table: ", spec$table, "; only records with an existing person row qualify."),
    if (is.null(spec$clinical_id)) "Time coverage: all available source history, subject only to the declared private population scope and the restrictions below; there is no general time-window parameter." else "Time coverage: the clinical selection and explicit time windows below, within the declared private population scope.",
    paste0("Reduced metric: ", metric, "."), grouping, protection,
    "People without qualifying source records are absent; numeric histograms are not zero-completed across all people.",
    if (!is.null(spec$concept) && is.null(spec$clinical_id)) paste0("concept_id=0 includes all concepts; a positive concept_id filters exactly ", spec$concept, ", without descendant expansion or a concept-set parameter."),
    if (isTRUE(spec$first_only)) paste0("Only records tied at the person's earliest ", spec$date, " qualify; tied durations are averaged before binning."),
    if (isTRUE(spec$full_year)) "Only periods covering January 1 through December 31 of calendar_year (default2011) qualify; calendar_year must be1900..2100.",
    if (isTRUE(spec$requires_era)) "Require existence of a condition_era with the same person and concept. This is a semijoin without era multiplication and without date-containment matching.",
    if (isTRUE(spec$requires_drug_era)) "Require existence of a drug_era with the same person and drug concept, without date-containment matching.",
    if (isTRUE(spec$rxnorm_only)) "Require a concept row with domain_id Drug (case-insensitive), vocabulary_id RxNorm and standard_concept S.",
    if (!is.null(spec$predicate)) paste0("After per-person reduction retain only values satisfying: ", spec$predicate, "."),
    if (identical(spec$group, "stop_reason")) "Source reasons are normalized into INVALID, COMPLETED, ADVERSE EVENT, LACK OF EFFICACY, PATIENT REQUEST, Other and Unknown; raw labels remain private.",
    if (length(spec$clinical_params)) paste0("Clinical parameter defaults: ", paste(vapply(spec$clinical_params, function(p) paste0(p$name, "=", p$default), character(1)), collapse = ", "), ". Only declared bounded numeric parameters are accepted."),
    spec$note %||% "")
}

.omopQueryLibraryPatientColumns <- function(spec) {
  required <- list(person = "person_id")
  add <- function(table, columns) {
    required[[table]] <<- unique(c(required[[table]], columns))
  }
  group <- spec$group %||% ""
  # Clinical sources have their own derived column names. Their physical
  # tables are admitted centrally and missing joined columns are sanitized by
  # the narrow schema handler; do not mistake a derived column for a CDM one.
  if (is.null(spec$clinical_id)) {
    add(spec$table, c("person_id", spec$concept, spec$column, spec$date, spec$end))
    if (identical(spec$metric, "era_gap")) add(spec$table, c("drug_era_id", "drug_concept_id"))
    keys <- switch(group, gender = "gender_concept_id", care_site = "care_site_id",
      specialty = "provider_id", visit_place = "visit_occurrence_id",
      visit_condition = "visit_occurrence_id", zip_prefix = "location_id",
      zip_outcome = "location_id", coverage_month = NULL, month = NULL,
      season = NULL, age_band = NULL, first_age_band = NULL,
      if (nzchar(group)) group else NULL)
    add(spec$table, keys)
    if (isTRUE(spec$ancestor_filter)) add(spec$table, "drug_concept_id")
    if (isTRUE(spec$requires_drug_era)) add(spec$table, "drug_concept_id")
  }
  if (isTRUE(spec$gender)) add("person", "gender_concept_id")
  if (identical(spec$metric, "age") || group %in% c("age_band", "first_age_band"))
    add("person", "year_of_birth")
  if (group %in% c("care_site", "visit_place"))
    add("care_site", c("care_site_id", "place_of_service_concept_id"))
  if (group == "specialty") add("provider", c("provider_id", "specialty_concept_id"))
  if (group == "visit_place") add("visit_occurrence", c("visit_occurrence_id", "person_id", "care_site_id"))
  if (group == "visit_condition") add("condition_occurrence", c("person_id", "visit_occurrence_id", "condition_concept_id"))
  if (group %in% c("zip_prefix", "zip_outcome")) add("location", c("location_id", "zip"))
  if (isTRUE(spec$requires_era)) add("condition_era", c("person_id", "condition_concept_id"))
  if (isTRUE(spec$requires_drug_era)) add("drug_era", c("person_id", "drug_concept_id"))
  if (isTRUE(spec$rxnorm_only)) add("concept", c("concept_id", "domain_id", "vocabulary_id", "standard_concept"))
  if (isTRUE(spec$ancestor_filter)) add("concept_ancestor", c("ancestor_concept_id", "descendant_concept_id"))
  if (isTRUE(spec$death_window)) add("death", c("person_id", "death_date"))
  required
}

.omopQueryLibraryPatientRun <- function(handle, ctx, params, spec) {
  .omopAnalysisRequireColumns(handle, .omopQueryLibraryPatientColumns(spec))
  from <- if (!is.null(spec$clinical_id)) {
    paste0("(", .omopQueryLibraryClinicalSource(handle, spec$clinical_id, params), ") x")
  } else paste0(.qualifyTable(handle, spec$table, handle$cdm_schema), " x")
  if (identical(spec$metric, "era_gap")) {
    from <- paste0("(SELECT dr0.*, LEAD(dr0.", spec$date,
      ") OVER (PARTITION BY dr0.person_id, dr0.drug_concept_id ORDER BY dr0.",
      spec$date, ", dr0.", spec$end, ", dr0.drug_era_id) AS ql_next_start FROM ",
      .qualifyTable(handle, spec$table, handle$cdm_schema), " dr0) x")
  }
  # Event keys are not evidence of people. Require a real person row without
  # joining it into the event stream (duplicate person rows cannot multiply
  # counts in ports that do not otherwise need person attributes).
  where <- c("x.person_id IS NOT NULL", paste0("EXISTS (SELECT 1 FROM ",
    .qualifyTable(handle, "person", handle$cdm_schema),
    " valid_person WHERE valid_person.person_id = x.person_id)"))
  if (!is.null(spec$concept) && is.null(spec$clinical_id)) {
    cid <- suppressWarnings(as.numeric(params$concept_id %||% 0))
    if (!is.finite(cid) || cid < 0 || cid != floor(cid)) stop("Invalid concept_id.", call. = FALSE)
    if (cid > 0) where <- c(where, paste0("x.", spec$concept, " = ", as.integer(cid)))
  }
  if (!is.null(ctx$person_set_sql)) where <- c(where, paste0("x.person_id IN ", ctx$person_set_sql))
  if (identical(spec$metric, "era_gap")) where <- c(where, "x.ql_next_start IS NOT NULL")
  if (isTRUE(spec$ancestor_filter)) {
    ancestor <- suppressWarnings(as.numeric(params$ancestor_concept_id %||% 4324992))
    if (length(ancestor) != 1L || !is.finite(ancestor) || ancestor < 1 || ancestor != floor(ancestor) || ancestor > .Machine$integer.max) stop("Invalid ancestor_concept_id.", call. = FALSE)
    where <- c(where, paste0("EXISTS (SELECT 1 FROM ",
      .qualifyTable(handle, "concept_ancestor", handle$vocab_schema %||% handle$cdm_schema),
      " ca WHERE ca.ancestor_concept_id = ", as.integer(ancestor),
      " AND ca.descendant_concept_id = x.drug_concept_id)"))
  }
  if (isTRUE(spec$death_window)) {
    difference <- .omopDateDiffDays(handle, "death_window.death_date", paste0("x.", spec$date))
    where <- c(where, paste0("EXISTS (SELECT 1 FROM ", .qualifyTable(handle, "death", handle$cdm_schema),
      " death_window WHERE death_window.person_id = x.person_id AND ", difference,
      " >= 0 AND ", difference, " <= 30)"))
  }
  if (isTRUE(spec$first_only)) where <- c(where, paste0("x.", spec$date,
    " = (SELECT MIN(first_op.", spec$date, ") FROM ", .qualifyTable(handle, spec$table, handle$cdm_schema),
    " first_op WHERE first_op.person_id = x.person_id)"))
  if (isTRUE(spec$full_year)) {
    year <- suppressWarnings(as.numeric(params$calendar_year %||% 2011))
    if (length(year) != 1L || !is.finite(year) || year != floor(year) || year < 1900 || year > 2100) {
      stop("calendar_year must be an integer from 1900 to 2100.", call. = FALSE)
    }
    where <- c(where, paste0("x.", spec$date, " <= ", .quoteLiteral(sprintf("%04d-01-01", as.integer(year)), handle)),
               paste0("x.", spec$end, " >= ", .quoteLiteral(sprintf("%04d-12-31", as.integer(year)), handle)))
  }
  if (isTRUE(spec$requires_era)) where <- c(where, paste0("EXISTS (SELECT 1 FROM ",
    .qualifyTable(handle, "condition_era", handle$cdm_schema),
    " ce WHERE ce.person_id = x.person_id AND ce.condition_concept_id = x.condition_concept_id)"))
  if (isTRUE(spec$requires_drug_era)) where <- c(where, paste0("EXISTS (SELECT 1 FROM ",
    .qualifyTable(handle, "drug_era", handle$cdm_schema),
    " dr WHERE dr.person_id = x.person_id AND dr.drug_concept_id = x.drug_concept_id)"))
  if (isTRUE(spec$rxnorm_only)) where <- c(where, paste0("EXISTS (SELECT 1 FROM ",
    .qualifyTable(handle, "concept", handle$vocab_schema %||% handle$cdm_schema),
    " vocab WHERE vocab.concept_id = x.drug_concept_id AND LOWER(vocab.domain_id) = 'drug'",
    " AND vocab.vocabulary_id = 'RxNorm' AND vocab.standard_concept = 'S')"))
  person <- if (spec$table == "person") "x" else "p"
  needs_person <- isTRUE(spec$gender) || identical(spec$metric, "age") || any(spec$group %in% c("age_band", "first_age_band"))
  if (needs_person && person == "p") {
    from <- paste0(from, " JOIN ", .qualifyTable(handle, "person", handle$cdm_schema), " p ON p.person_id = x.person_id")
  }
  strata <- list()
  record_count <- "COUNT(*)"
  if (isTRUE(spec$by_concept)) strata$concept_id <- paste0("x.", spec$concept)
  if (isTRUE(spec$gender)) strata$gender_concept_id <- paste0(person, ".gender_concept_id")
  if (isTRUE(spec$by_year)) strata$calendar_year <- .omopYearExpr(handle, paste0("x.", spec$date))
  if (!is.null(spec$group)) {
    if (spec$group == "gender") strata$gender_concept_id <- "x.gender_concept_id" else if (spec$group == "care_site") {
      from <- paste0(from, " JOIN ", .qualifyTable(handle, "care_site", handle$cdm_schema), " cs ON cs.care_site_id = x.care_site_id")
      strata$place_of_service_concept_id <- "cs.place_of_service_concept_id"
    } else if (spec$group == "specialty") {
      from <- paste0(from, " LEFT JOIN ", .qualifyTable(handle, "provider", handle$cdm_schema), " prov ON prov.provider_id = x.provider_id")
      strata$specialty_concept_id <- "prov.specialty_concept_id"
    } else if (spec$group == "visit_place") {
      from <- paste0(from, " LEFT JOIN ", .qualifyTable(handle, "visit_occurrence", handle$cdm_schema), " vis ON vis.visit_occurrence_id = x.visit_occurrence_id AND vis.person_id = x.person_id",
                     " LEFT JOIN ", .qualifyTable(handle, "care_site", handle$cdm_schema), " cs ON cs.care_site_id = vis.care_site_id")
      strata$place_of_service_concept_id <- "cs.place_of_service_concept_id"
    } else if (spec$group == "visit_condition") {
      from <- paste0(from, " JOIN ", .qualifyTable(handle, "condition_occurrence", handle$cdm_schema),
        " co ON co.person_id = x.person_id AND co.visit_occurrence_id = x.visit_occurrence_id")
      strata$condition_concept_id <- "co.condition_concept_id"
      condition <- suppressWarnings(as.numeric(params$condition_concept_id %||% 0))
      if (length(condition) != 1L || !is.finite(condition) || condition < 0 || condition != floor(condition) || condition > .Machine$integer.max) stop("Invalid condition_concept_id.", call. = FALSE)
      if (condition > 0) where <- c(where, paste0("co.condition_concept_id = ", as.integer(condition)))
    } else if (spec$group == "coverage_month") {
      dual <- if (identical(handle$target_dialect, "oracle")) " FROM DUAL" else ""
      months <- paste0("SELECT ", 1:12, " AS calendar_month", dual, collapse = " UNION ALL ")
      from <- paste0(from, " CROSS JOIN (", months, ") months")
      start_year <- .omopYearExpr(handle, paste0("x.", spec$date))
      end_year <- .omopYearExpr(handle, paste0("x.", spec$end))
      start_month <- paste0("(", .omopMonthKeySql(handle, paste0("x.", spec$date)), " - 100 * ", start_year, ")")
      end_month <- paste0("(", .omopMonthKeySql(handle, paste0("x.", spec$end)), " - 100 * ", end_year, ")")
      coverage <- paste0("(CASE WHEN ", start_year, " = ", end_year,
        " THEN CASE WHEN months.calendar_month >= ", start_month,
        " AND months.calendar_month <= ", end_month, " THEN 1 ELSE 0 END ELSE (",
        end_year, " - ", start_year, " - 1) + CASE WHEN months.calendar_month >= ",
        start_month, " THEN 1 ELSE 0 END + CASE WHEN months.calendar_month <= ",
        end_month, " THEN 1 ELSE 0 END END)")
      where <- c(where, paste0("x.", spec$end, " >= x.", spec$date), paste0(coverage, " > 0"))
      strata$calendar_month <- "months.calendar_month"
      record_count <- paste0("SUM(", coverage, ")")
    } else if (spec$group %in% c("month", "season")) {
      month <- paste0("(", .omopMonthKeySql(handle, paste0("x.", spec$date)), " - 100 * ", .omopYearExpr(handle, paste0("x.", spec$date)), ")")
      if (spec$group == "month") strata$calendar_month <- month else strata$season <- paste0(
        "CASE WHEN ", month, " IN (12,1,2) THEN 'Winter' WHEN ", month,
        " IN (3,4,5) THEN 'Spring' WHEN ", month, " IN (6,7,8) THEN 'Summer' WHEN ",
        month, " IN (9,10,11) THEN 'Autumn' ELSE 'Unknown' END")
    } else if (spec$group %in% c("age_band", "first_age_band")) {
      age_date <- paste0("x.", spec$date)
      if (spec$group == "first_age_band") {
        from <- paste0(from, " JOIN (SELECT person_id, MIN(", spec$date, ") AS first_date FROM ",
          .qualifyTable(handle, spec$table, handle$cdm_schema),
          " GROUP BY person_id) first_op ON first_op.person_id = x.person_id")
        age_date <- "first_op.first_date"
      }
      strata$age_band <- .omopQueryLibraryPatientBand(paste0("(", .omopYearExpr(handle, age_date), " - ", person, ".year_of_birth)"), seq(0, 110, 10))
    } else if (spec$group == "stop_reason") {
      # Only these code-owned labels can leave the server. Every other source
      # string, including names and arbitrary free text, falls into Other.
      strata$reason_category <- paste0("CASE WHEN x.stop_reason IS NULL THEN 'Unknown' ",
        "WHEN UPPER(TRIM(x.stop_reason)) IN ('INVALID','COMPLETED','ADVERSE EVENT',",
        "'LACK OF EFFICACY','PATIENT REQUEST') THEN UPPER(TRIM(x.stop_reason)) ELSE 'Other' END")
    } else if (spec$group %in% c("zip_prefix", "zip_outcome")) {
      from <- paste0(from, " LEFT JOIN ", .qualifyTable(handle, "location", handle$cdm_schema), " l ON l.location_id = x.location_id")
      # Exact-match the first digit against a fixed domain; no raw ZIP text or
      # data-dependent prefix is returned (including malformed strings).
      strata$zip_leading_digit <- .omopQueryLibraryZipPrefixExpr(handle, "l.zip")
      if (spec$group == "zip_outcome") {
        strata$case_status <- "x.case_status"
        record_count <- "COUNT(DISTINCT x.person_id)"
      }
    } else strata[[spec$group]] <- paste0("x.", spec$group)
  }
  group_by <- unlist(strata, use.names = FALSE)
  select_strata <- if (length(strata)) paste0(unlist(strata), " AS ", names(strata)) else character()
  from_where <- paste0(" FROM ", from, " WHERE ", paste(where, collapse = " AND "))
  if (spec$metric == "records") {
    sql <- paste0("SELECT ", paste(c(select_strata, "COUNT(DISTINCT x.person_id) AS n_persons", paste0(record_count, " AS n_records")), collapse = ", "), from_where,
                  if (length(group_by)) paste0(" GROUP BY ", paste(group_by, collapse = ", ")) else "")
  } else {
    metric <- switch(spec$metric,
      count = "COUNT(*)", distinct = paste0("COUNT(DISTINCT x.", spec$concept, ")"),
      value = paste0("AVG(x.", spec$column, ")"),
      year = paste0("AVG(x.", spec$column, ")"),
      age = paste0("AVG(", .omopYearExpr(handle, paste0("x.", spec$date)), " - ", person, ".year_of_birth)"),
      first_year = paste0("MIN(", .omopYearExpr(handle, paste0("x.", spec$date)), ")"),
      last_year = paste0("MAX(", .omopYearExpr(handle, paste0("x.", spec$date)), ")"),
      era_gap = paste0("AVG(", .omopDateDiffDays(handle, "x.ql_next_start", paste0("x.", spec$end)), ")"),
      duration = paste0("AVG(", .omopDateDiffDays(handle, paste0("x.", spec$end), paste0("x.", spec$date)),
                        if (!is.null(spec$duration_offset)) paste0(" + ", spec$duration_offset), ")"),
      stop("Unsupported QueryLibrary metric.", call. = FALSE))
    per_person <- paste0("SELECT x.person_id, ",
      paste(c(select_strata, paste0(metric, " AS value")), collapse = ", "), from_where,
      " GROUP BY ", paste(c("x.person_id", group_by), collapse = ", "))
    if (isTRUE(spec$summary)) {
      raw <- .executeQuery(handle, paste0("SELECT * FROM (", per_person, ") reduced",
        if (!is.null(spec$predicate)) paste0(" WHERE ", spec$predicate) else ""))
      return(.omopDsBaseGroupedSummary(raw, names(strata)))
    }
    breaks <- .omopQueryLibraryPatientBreaks(spec)
    band <- .omopQueryLibraryPatientBand("value", breaks)
    selected <- paste0("SELECT ", paste(c(names(strata), paste0(band, " AS value_band"), "person_id"), collapse = ", "), " FROM (", per_person, ") per",
                       if (!is.null(spec$predicate)) paste0(" WHERE ", spec$predicate) else "")
    keys <- c(names(strata), "value_band")
    sql <- paste0("SELECT ", paste(c(keys, "COUNT(DISTINCT person_id) AS n_persons"), collapse = ", "),
                  " FROM (", selected, ") b GROUP BY ", paste(keys, collapse = ", "))
  }
  .executeQuery(handle, sql)
}

.omopQueryLibraryPatientEntry <- function(id, query, spec) {
  strata <- c(if (isTRUE(spec$by_concept)) "concept_id", if (isTRUE(spec$gender)) "gender_concept_id",
              if (isTRUE(spec$by_year)) "calendar_year",
              switch(spec$group %||% "", gender = "gender_concept_id", care_site = "place_of_service_concept_id",
                     stop_reason = "reason_category", zip_prefix = "zip_leading_digit", zip_outcome = c("zip_leading_digit", "case_status"), specialty = "specialty_concept_id",
                     visit_place = "place_of_service_concept_id", visit_condition = "condition_concept_id", month = "calendar_month", coverage_month = "calendar_month", season = "season", age_band = "age_band", first_age_band = "age_band", spec$group))
  spec$summary <- (identical(query$output_type, "continuous_summary") ||
                   identical(id, "DEX16")) && spec$metric != "records"
  fields <- if (isTRUE(spec$summary)) c(strata, "n_persons", "count_value", .OMOP_DIST_FIELDS) else
    c(strata, if (spec$metric != "records") "value_band", "n_persons", if (spec$metric == "records") "n_records")
  counts <- intersect(c("n_persons", "n_records", "count_value"), fields)
  semantics <- .omopQueryLibraryPatientSemantics(spec, strata)
  variant <- spec
  variant["histogram_edges"] <- list(.omopQueryLibraryPatientBreaks(spec))
  run <- local({ s <- spec; function(handle, ctx, params) .omopQueryLibraryPatientRun(handle, ctx, params, s) })
  disc <- .omopAnalysisDisclosure(unit = if (isTRUE(spec$summary)) "dist" else if (spec$metric == "records") "record" else "person",
                                 count_cols = counts, person_id_col = "n_persons",
                                 dist_count_col = "n_persons",
      independent_counts = "One distinct-person support and a record/value total; repeated records are not a person subset.")
  if (isTRUE(spec$summary)) disc$summary_cols <- .OMOP_DIST_FIELDS
  disc$class <- if (identical(spec$group, "stop_reason")) "source_labels_with_public_domain_aggregate" else if (any(spec$group %in% c("zip_prefix", "zip_outcome"))) "fine_geography_with_coarse_aggregate" else "patient_aggregate"
  disc$release_rule <- "fixed_coarsening_distinct_person_whole_table_nfilter"
  disc$rationale <- paste("Every released stratum has its own distinct-person count; the common gate suppresses small support and releases all counts.", semantics)
  disc$disclosive <- TRUE
  tables <- unique(c(spec$table, spec$clinical_tables, "person",
                     if (any(spec$group %in% c("care_site", "visit_place"))) "care_site",
                     if (identical(spec$group, "visit_place")) "visit_occurrence",
                     if (identical(spec$group, "specialty")) "provider",
                     if (any(spec$group %in% c("zip_prefix", "zip_outcome"))) "location", if (isTRUE(spec$requires_era)) "condition_era",
                     if (isTRUE(spec$requires_drug_era)) "drug_era", if (isTRUE(spec$rxnorm_only)) "concept",
                     if (identical(spec$group, "visit_condition")) "condition_occurrence",
                     if (isTRUE(spec$ancestor_filter)) "concept_ancestor", if (isTRUE(spec$death_window)) "death"))
  params <- if (is.null(spec$concept)) list() else list(list(name = "concept_id", type = "concept_id", required = FALSE, default = 0L, min = 0L))
  if (isTRUE(spec$full_year)) params <- c(params, list(list(name = "calendar_year", type = "int", required = FALSE, default = 2011L, min = 1900L, max = 2100L)))
  if (isTRUE(spec$ancestor_filter)) params <- c(params, list(list(name = "ancestor_concept_id", type = "concept_id", required = FALSE, default = 4324992L, min = 1L)))
  if (identical(spec$group, "visit_condition")) params <- c(params, list(list(name = "condition_concept_id", type = "concept_id", required = FALSE, default = 0L, min = 0L)))
  if (!is.null(spec$clinical_id)) params <- spec$clinical_params
  .omopAnalysisEntry(paste0("dsomop:querylibrary.", id), paste(query$title, semantics),
    tolower(dirname(query$path)), params, list(kind = "r", fn = run),
    list(tables = tables, packages = character()), disc,
    .omopAnalysisScope(TRUE, TRUE, 1L), meta = list(
      adapter = "querylibrary_catalogue", availability = "supported",
      querylibrary_semantics = semantics, querylibrary_original_output = "aggregate_adapter",
      querylibrary_variant = variant,
      output_fields = fields, catalogue_pooling = if (isTRUE(spec$summary))
        .omopPoolingDistribution(fields, counts) else
        .omopPoolingTabular(fields, sum_cols = counts)))
}
