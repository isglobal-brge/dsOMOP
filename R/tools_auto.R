# Reviewed OHDSI summaries under the shared nfilter gate.

# The replacements build their SQL from the dialect-aware helpers only.
.DSOMOP_TOOLS_DIALECTS <- c("postgresql", "sql server", "oracle", "redshift",
                            "bigquery", "snowflake", "spark", "sqlite",
                            "duckdb", "mysql")
.DSOMOP_TOOLS_ADAPTER_VERSION <- 1L
# days supply and counts per person.
.DSOMOP_TOOLS_DAY_BREAKS <- c(0, 1, 7, 14, 21, 28, 30, 60, 90, 120, 180,
                              270, 365, 545, 730, 1095, 1460, 1825, 3650,
                              7300, 10957)
.DSOMOP_TOOLS_SUPPLY_BREAKS <- c(0, 7, 14, 30, 60, 90, 180, 365)
.DSOMOP_TOOLS_COUNT_BREAKS <- c(0:20, 25, 30, 40, 50, 75, 100)
.DSOMOP_TOOLS_FIRST_BIRTH_YEAR <- 1900L
.DSOMOP_TOOLS_AGE_GROUPS <- c("0-9", "10-19", "20-29", "30-39", "40-49",
                              "50-59", "60-69", "70-79", "80-89", "90+",
                              "unknown")

# The OMOP Gender vocabulary is small and fixed. A fixed public domain keeps
# the released cells independent of which concepts a site happens to load.
# Any other gender value is counted under concept 0.
.dsomopToolsGenders <- function() {
  data.frame(
    gender_concept_id = c(8507L, 8532L, 8521L, 8551L, 8570L, 0L),
    gender_name = c("MALE", "FEMALE", "OTHER", "UNKNOWN", "AMBIGUOUS",
                    "No matching concept"),
    stringsAsFactors = FALSE
  )
}


# --- Reviewed questions --------------------------------------------------------

#' Reviewed replacements for the QueryLibrary distribution templates
#'
#' Each template uses its original summary or partition schema and the
#' shared catalogue gate. Person-row loads remain private assignments.
#'
#' @return Named list of question specs.
#' @keywords internal
.dsomopToolsReviewedQueries <- function() {
  day_diff <- function(end, start) {
    force(end); force(start)
    function(handle) .omopDateDiffDays(handle, end, start)
  }
  column <- function(name) {
    force(name)
    function(handle) name
  }
  concept_summary <- function(concept_col, n_col, mean_col, sd_col,
                              extra = character(0)) {
    list(group = "concept", concept_col = concept_col,
         cols = c(concept_col, "concept_name", extra, "n_persons", n_col,
                  mean_col, sd_col),
         n_col = n_col, mean_col = mean_col, sd_col = sd_col)
  }
  list(
    "condition.duration_stats" = list(
      kind = "histogram", table = "condition_occurrence",
      concept_param = "concept_id", concept_col = "condition_concept_id",
      value = day_diff("x.condition_end_date", "x.condition_start_date"),
      where = c("x.condition_start_date IS NOT NULL",
                "x.condition_end_date IS NOT NULL"),
      reducer = "mean", valid_min = 0, breaks = .DSOMOP_TOOLS_DAY_BREAKS,
      value_label = "mean duration in days of the person's records",
      summary = concept_summary("condition_concept_id", "n_records",
                                "avg_days", "sd_days")
    ),
    "drug.duration_stats" = list(
      kind = "histogram", table = "drug_exposure",
      concept_param = "concept_id", concept_col = "drug_concept_id",
      value = day_diff("x.drug_exposure_end_date",
                       "x.drug_exposure_start_date"),
      where = c("x.drug_exposure_start_date IS NOT NULL",
                "x.drug_exposure_end_date IS NOT NULL"),
      reducer = "mean", valid_min = 0, breaks = .DSOMOP_TOOLS_DAY_BREAKS,
      value_label = "mean exposure duration in days of the person's records",
      summary = concept_summary("drug_concept_id", "n_records",
                                "avg_days", "sd_days")
    ),
    "drug.days_supply_stats" = list(
      kind = "histogram", table = "drug_exposure",
      concept_param = "concept_id", concept_col = "drug_concept_id",
      value = column("x.days_supply"),
      where = "x.days_supply IS NOT NULL",
      reducer = "mean", valid_min = 0, breaks = .DSOMOP_TOOLS_SUPPLY_BREAKS,
      value_label = "mean days supply of the person's records",
      summary = concept_summary("drug_concept_id", "n_records",
                                "avg_days_supply", "sd_days_supply")
    ),
    "drug_era.exposure_count_stats" = list(
      kind = "histogram", table = "drug_era",
      concept_param = "concept_id", concept_col = "drug_concept_id",
      value = column("x.drug_exposure_count"),
      where = "x.drug_exposure_count IS NOT NULL",
      reducer = "mean", valid_min = 1, breaks = .DSOMOP_TOOLS_COUNT_BREAKS,
      value_label = "mean number of exposures per era of the person",
      summary = concept_summary("drug_concept_id", "n_records",
                                "avg_exposure_count", "sd_exposure_count")
    ),
    "condition_era.eras_per_person_stats" = list(
      kind = "histogram", table = "condition_era",
      concept_param = "concept_id", concept_col = "condition_concept_id",
      value = NULL, where = character(0),
      reducer = "count", valid_min = 1, breaks = .DSOMOP_TOOLS_COUNT_BREAKS,
      value_label = "number of eras of the person",
      summary = list(group = "none", reducer = "person_count",
                     cols = c("n_persons", "avg_eras", "stddev_eras"),
                     n_col = NULL, mean_col = "avg_eras",
                     sd_col = "stddev_eras")
    ),
    "visit.duration_stats" = list(
      kind = "histogram", table = "visit_occurrence",
      concept_param = "visit_concept_id", concept_col = "visit_concept_id",
      all_concepts_value = 0L, label_name = "visit_name",
      value = day_diff("x.visit_end_date", "x.visit_start_date"),
      where = c("x.visit_start_date IS NOT NULL",
                "x.visit_end_date IS NOT NULL"),
      reducer = "mean", valid_min = 0, breaks = .DSOMOP_TOOLS_DAY_BREAKS,
      value_label = "mean visit duration in days of the person's visits",
      summary = list(group = "visit", concept_col = "visit_concept_id",
                     cols = c("visit_concept_id", "visit_name", "n_persons",
                              "n_records", "avg_days", "sd_days"),
                     n_col = "n_records", mean_col = "avg_days",
                     sd_col = "sd_days", order = "n_persons")
    ),
    "observation_period.length_by_gender" = list(
      kind = "histogram", table = "observation_period",
      concept_param = NULL, strata = "gender",
      value = day_diff("x.observation_period_end_date",
                       "x.observation_period_start_date"),
      where = c("x.observation_period_start_date IS NOT NULL",
                "x.observation_period_end_date IS NOT NULL"),
      reducer = "mean", valid_min = 0, breaks = .DSOMOP_TOOLS_DAY_BREAKS,
      value_label = "mean observation period length in days of the person",
      summary = list(group = "gender",
                     cols = c("gender_concept_id", "gender_name", "n_persons",
                              "avg_days"),
                     n_col = NULL, mean_col = "avg_days", sd_col = NULL,
                     order = "n_persons")
    ),
    "person.year_of_birth_distribution" = list(
      kind = "partition", partition = "year_of_birth",
      value_label = "persons by year of birth"
    ),
    "person.birth_month_distribution" = list(
      kind = "partition", partition = "month_of_birth",
      value_label = "persons with a recorded birth month, by month"
    ),
    "person.gender_by_age_decade" = list(
      kind = "partition", partition = "gender_age",
      value_label = "persons by gender and age group (years since birth year)"
    ),
    "drug.quantity_stats" = list(
      kind = "summary", table = "drug_exposure",
      concept_param = "concept_id", concept_col = "drug_concept_id",
      value = column("x.quantity"), where = "x.quantity IS NOT NULL",
      value_label = "quantity of the drug records",
      summary = concept_summary("drug_concept_id", "n_records",
                                "avg_quantity", "sd_quantity")
    ),
    "measurement.value_stats" = list(
      kind = "summary", table = "measurement",
      concept_param = "concept_id", concept_col = "measurement_concept_id",
      value = column("x.value_as_number"),
      where = "x.value_as_number IS NOT NULL",
      value_label = "numeric values of the measurement, per unit",
      summary = c(concept_summary("measurement_concept_id", "n_values",
                                  "mean_value", "sd_value",
                                  extra = c("unit_concept_id", "unit_name")),
                  list(split = "unit"))
    ),
    "drug_cost.cost_per_unit_stats" = list(
      kind = "summary", table = "drug_exposure", cost = TRUE,
      concept_param = "concept_id", concept_col = "drug_concept_id",
      value = column("(co.total_paid / x.quantity)"),
      where = c("x.quantity > 0", "co.total_paid IS NOT NULL"),
      value_label = "total paid per unit of the drug records, per currency",
      summary = c(concept_summary("drug_concept_id", "n_records",
                                  "avg_cost_per_unit", "sd_cost_per_unit",
                                  extra = c("currency_concept_id",
                                            "currency_name")),
                  list(split = "currency"))
    ),
    "drug_cost.out_of_pocket_stats" = list(
      kind = "summary", table = "drug_exposure", cost = TRUE,
      concept_param = "concept_id", concept_col = "drug_concept_id",
      value = column("co.paid_by_patient"),
      where = "co.paid_by_patient IS NOT NULL",
      value_label = "amount paid by the patient for the drug records, per currency",
      summary = c(concept_summary("drug_concept_id", "n_records",
                                  "avg_out_of_pocket", "sd_out_of_pocket",
                                  extra = c("currency_concept_id",
                                            "currency_name")),
                  list(split = "currency"))
    ),
    "condition_era.length_stats" = list(
      kind = "summary", table = "condition_era", concept_param = NULL,
      value = day_diff("x.condition_era_end_date",
                       "x.condition_era_start_date"),
      where = c("x.condition_era_start_date IS NOT NULL",
                "x.condition_era_end_date IS NOT NULL"),
      value_label = "condition era length in days",
      summary = list(group = "all_concepts", concept_col = "condition_concept_id",
                     cols = c("condition_concept_id", "concept_name",
                              "n_persons", "n_records", "avg_days",
                              "stddev_days"),
                     n_col = "n_records", mean_col = "avg_days",
                     sd_col = "stddev_days", order = "n_persons")
    ),
    "drug_era.length_stats" = list(
      kind = "summary", table = "drug_era", concept_param = NULL,
      value = day_diff("x.drug_era_end_date", "x.drug_era_start_date"),
      where = c("x.drug_concept_id <> 0", "x.drug_era_start_date IS NOT NULL",
                "x.drug_era_end_date IS NOT NULL"),
      value_label = "drug era length in days",
      summary = list(group = "all_concepts", concept_col = "drug_concept_id",
                     cols = c("drug_concept_id", "concept_name", "n_persons",
                              "n_records", "avg_days", "sd_days"),
                     n_col = "n_records", mean_col = "avg_days",
                     sd_col = "sd_days", order = "n_persons",
                     top_n = TRUE)
    ),
    "observation_period.length_stats" = list(
      kind = "summary", table = "observation_period", concept_param = NULL,
      value = day_diff("x.observation_period_end_date",
                       "x.observation_period_start_date"),
      where = c("x.observation_period_start_date IS NOT NULL",
                "x.observation_period_end_date IS NOT NULL"),
      value_label = "observation period length in days, by start year",
      summary = list(group = "start_year",
                     cols = c("start_year", "n_persons", "avg_days"),
                     n_col = NULL, mean_col = "avg_days", sd_col = NULL)
    ),
    "observation_period.length_months_stats" = list(
      kind = "summary", table = "observation_period", concept_param = NULL,
      value = function(handle) paste0(
        "(", .dsomopToolsMonthIndexSql(handle, "x.observation_period_end_date"),
        " - ",
        .dsomopToolsMonthIndexSql(handle, "x.observation_period_start_date"),
        ")"),
      where = c("x.observation_period_start_date IS NOT NULL",
                "x.observation_period_end_date IS NOT NULL"),
      value_label = "observation period length in calendar months, by start year",
      summary = list(group = "start_year",
                     cols = c("start_year", "n_persons", "avg_months",
                              "stddev_months"),
                     n_col = NULL, mean_col = "avg_months",
                     sd_col = "stddev_months")
    )
  )
}

# Calendar month index (year * 12 + month) of a date column.
.dsomopToolsMonthIndexSql <- function(handle, date_expr) {
  dialect <- tolower(handle$target_dialect %||% "")
  if (identical(dialect, "sqlite")) {
    paste0("(CAST(strftime('%Y', ", date_expr, ") AS INTEGER) * 12 + ",
           "CAST(strftime('%m', ", date_expr, ") AS INTEGER))")
  } else if (dialect %in% c("mysql", "sql server", "spark")) {
    paste0("(YEAR(", date_expr, ") * 12 + MONTH(", date_expr, "))")
  } else {
    paste0("(", .omopIntegerCastSql(handle, paste0("EXTRACT(YEAR FROM ",
                                                   date_expr, ")")),
           " * 12 + ",
           .omopIntegerCastSql(handle, paste0("EXTRACT(MONTH FROM ",
                                              date_expr, ")")),
           ")")
  }
}

# --- Output shapes -------------------------------------------------------------

# Summary schemas and pooling contracts are fixed for the session.
.dsomopToolsShape <- function(spec) {
  if (identical(spec$kind, "histogram")) "summary" else spec$kind
}

.dsomopToolsLabelCols <- function(spec) {
  if (identical(spec$strata, "gender")) {
    return(c("gender_concept_id", "gender_name"))
  }
  c(spec$concept_col, spec$label_name %||% "concept_name")
}

.dsomopToolsPartitionCols <- function(spec) {
  switch(spec$partition,
    year_of_birth = "year_of_birth",
    month_of_birth = "month_of_birth",
    gender_age = c("gender_concept_id", "gender_name", "age_group")
  )
}

.dsomopToolsOutputCols <- function(spec, shape) {
  switch(shape,
    histogram = c(.dsomopToolsLabelCols(spec), "bin", "bin_label",
                  "bin_lower", "bin_upper", "n_persons"),
    partition = c(.dsomopToolsPartitionCols(spec), "n_persons"),
    summary = spec$summary$cols
  )
}

.dsomopToolsDisclosure <- function(spec, shape) {
  if (shape %in% c("histogram", "partition")) {
    return(.omopAnalysisDisclosure(unit = "person", count_cols = "n_persons",
                                   person_id_col = "n_persons",
      independent_counts = "One person count and record/value totals from a reviewed per-person summary."))
  }
  s <- spec$summary
  count_cols <- c("n_persons", s$n_col)
  disclosure <- .omopAnalysisDisclosure(unit = "dist", count_cols = count_cols,
                                        person_id_col = "n_persons",
      independent_counts = "One person count and record/value totals from a reviewed per-person summary.")
  disclosure$dist_count_col <- unique(c(s$n_col, "n_persons"))
  disclosure$summary_cols <- c(s$mean_col, s$sd_col)
  disclosure$extreme_cols <- character(0)
  disclosure
}

# Presentation columns: they depend only on the grouping keys (concept, unit,
# currency, gender and visit ids, bins, cells), so they never split a pooled
# group. Every other non-statistic column is a grouping key.
.DSOMOP_TOOLS_LABEL_COLS <- c("concept_name", "visit_name", "gender_name",
                              "unit_name", "currency_name", "bin_label",
                              "bin_lower", "bin_upper")

.dsomopToolsPoolingContract <- function(entry) {
  spec <- entry$meta$tools_spec
  shape <- entry$meta$tools_shape
  columns <- .dsomopToolsOutputCols(spec, shape)
  labels <- intersect(.DSOMOP_TOOLS_LABEL_COLS, columns)
  if (shape %in% c("histogram", "partition")) {
    return(.omopPoolingTabular(columns, sum_cols = "n_persons",
                               label_cols = labels))
  }
  s <- spec$summary
  sum_cols <- c("n_persons", s$n_col)
  weight <- s$n_col %||% "n_persons"
  weighted <- stats::setNames(list(list(weight = weight)), s$mean_col)
  pooled <- if (!is.null(s$sd_col)) {
    stats::setNames(list(list(mean = s$mean_col, count = weight)), s$sd_col)
  } else list()
  .omopPoolingTabular(columns, sum_cols = sum_cols, weighted_means = weighted,
                      pooled_sds = pooled, label_cols = labels)
}

# --- Catalog entries -------------------------------------------------------------

#' Build the catalog entry of one reviewed QueryLibrary question
#'
#' @param qid Template id.
#' @param q Parsed template.
#' @param spec Reviewed spec from \code{.dsomopToolsReviewedQueries()}.
#' @return An \code{omop_analysis_entry} with adapter "tools_auto".
#' @keywords internal
.dsomopToolsAutoEntry <- function(qid, q, spec) {
  shape <- .dsomopToolsShape(spec)
  name <- paste0("dsomop:", qid)
  tables <- if (identical(spec$kind, "partition")) "person" else
    unique(c(spec$table, if (isTRUE(spec$cost)) "cost",
             if (identical(spec$strata, "gender")) "person"))
  .omopAnalysisEntry(
    name = name,
    description = q$description,
    domain = tolower(q$group %||% "general"),
    params = .omopAnalysisParamsFromInputs(q$inputs),
    compute = list(kind = "r", sql = NULL, fn = function(handle, ctx, params) {
      .dsomopToolsAutoCompute(handle, ctx, params)
    }),
    dependencies = list(tables = tables, packages = character(0)),
    disclosure = .dsomopToolsDisclosure(spec, shape),
    scope = .omopAnalysisScope(accepts_cohort = FALSE, accepts_tables = FALSE,
                               max_tables = 0L),
    mode = "aggregate",
    meta = list(adapter = "tools_auto", query_id = qid,
                inputs_df = q$inputs, tools_spec = spec,
                supported_dialects = .DSOMOP_TOOLS_DIALECTS,
                tools_shape = shape,
                output_fields = .dsomopToolsOutputCols(spec, shape),
                cdm_version = q$cdm_version)
  )
}


# --- Compute ---------------------------------------------------------------------

.dsomopToolsConceptParam <- function(spec, params) {
  if (is.null(spec$concept_param)) return(NULL)
  value <- suppressWarnings(as.numeric(params[[spec$concept_param]]))
  if (length(value) != 1L || is.na(value) || value != floor(value) ||
      value < 0 || value > .Machine$integer.max) {
    stop("Parameter '", spec$concept_param, "' must be one non-negative ",
         "concept id.", call. = FALSE)
  }
  as.integer(value)
}

# The rows of the question's population with the filters of the template.
.dsomopToolsFromSql <- function(handle, spec, concept_id) {
  from <- paste0(" FROM ", .qualifyTable(handle, spec$table), " x")
  if (isTRUE(spec$cost)) {
    from <- paste0(" FROM ", .qualifyTable(handle, "cost"), " co",
                   " INNER JOIN ", .qualifyTable(handle, spec$table),
                   " x ON x.drug_exposure_id = co.cost_event_id")
  }
  where <- spec$where %||% character(0)
  where <- c(where, paste0("EXISTS (SELECT 1 FROM ", .qualifyTable(handle, "person"),
    " vp WHERE vp.person_id = x.person_id)"))
  if (isTRUE(spec$cost)) where <- c("co.cost_domain_id = 'Drug'", where)
  if (!is.null(concept_id) &&
      !identical(concept_id, spec$all_concepts_value %||% -1L)) {
    where <- c(where, paste0("x.", spec$concept_col, " = ", concept_id))
  }
  list(from = from, where = where)
}

.dsomopToolsWhere <- function(where) {
  if (length(where) == 0L) "" else
    paste0(" WHERE ", paste(where, collapse = " AND "))
}



# The fixed custodial reference year of the birth-year basis
# (dsomop.reference_year); the current calendar year when unset. A new
# reference year is a new basis (a new disclosure, once a year by default).
.dsomopToolsReferenceYear <- function() {
  configured <- getOption("dsomop.reference_year",
                          getOption("default.dsomop.reference_year", NULL))
  if (!is.null(configured)) {
    year <- suppressWarnings(as.numeric(configured))
    if (length(year) != 1L || is.na(year) || year != floor(year) ||
        year < 1900 || year > 2200) {
      stop("dsomop.reference_year must be one calendar year.",
           call. = FALSE)
    }
    return(as.integer(year))
  }
  as.integer(format(Sys.Date(), "%Y"))
}

# The complete public cells of a person partition, with exact counts.
.dsomopToolsPartitionCells <- function(handle, spec) {
  person <- .qualifyTable(handle, "person")
  if (identical(spec$partition, "year_of_birth")) {
    reference_year <- .dsomopToolsReferenceYear()
    raw <- .executeQuery(handle, .sql_translate(paste0(
      "SELECT p.year_of_birth AS cell, COUNT(DISTINCT p.person_id) AS n",
      " FROM ", person, " p GROUP BY p.year_of_birth"),
      handle$target_dialect))
    domain <- c(seq.int(.DSOMOP_TOOLS_FIRST_BIRTH_YEAR, reference_year),
                NA_integer_)
    cells <- data.frame(year_of_birth = domain)
    cell <- suppressWarnings(as.integer(raw$cell))
    cell[!is.na(cell) & (cell < .DSOMOP_TOOLS_FIRST_BIRTH_YEAR |
                           cell > reference_year)] <- NA_integer_
    key <- ifelse(is.na(cell), "unknown", as.character(cell))
    cell_key <- ifelse(is.na(domain), "unknown", as.character(domain))
    extra <- list(reference_year = reference_year)
  } else if (identical(spec$partition, "month_of_birth")) {
    raw <- .executeQuery(handle, .sql_translate(paste0(
      "SELECT p.month_of_birth AS cell, COUNT(DISTINCT p.person_id) AS n",
      " FROM ", person, " p WHERE p.month_of_birth IS NOT NULL",
      " GROUP BY p.month_of_birth"),
      handle$target_dialect))
    domain <- c(seq_len(12L), NA_integer_)
    cells <- data.frame(month_of_birth = domain)
    cell <- suppressWarnings(as.integer(raw$cell))
    cell[!is.na(cell) & (cell < 1L | cell > 12L)] <- NA_integer_
    key <- ifelse(is.na(cell), "unknown", as.character(cell))
    cell_key <- ifelse(is.na(domain), "unknown", as.character(domain))
    extra <- list()
  } else {
    reference_year <- .dsomopToolsReferenceYear()
    raw <- .executeQuery(handle, .sql_translate(paste0(
      "SELECT p.gender_concept_id AS gender, p.year_of_birth AS yob,",
      " COUNT(DISTINCT p.person_id) AS n FROM ", person, " p",
      " GROUP BY p.gender_concept_id, p.year_of_birth"),
      handle$target_dialect))
    genders <- .dsomopToolsGenders()
    groups <- .DSOMOP_TOOLS_AGE_GROUPS
    cells <- data.frame(
      gender_concept_id = rep(genders$gender_concept_id, each = length(groups)),
      gender_name = rep(genders$gender_name, each = length(groups)),
      age_group = rep(groups, nrow(genders)),
      stringsAsFactors = FALSE
    )
    gender <- suppressWarnings(as.integer(raw$gender))
    gender[is.na(gender) | !gender %in% genders$gender_concept_id] <- 0L
    age <- reference_year - suppressWarnings(as.integer(raw$yob))
    group <- rep("unknown", length(age))
    known <- !is.na(age) & age >= 0L
    group[known] <- groups[pmin(age[known] %/% 10L, 9L) + 1L]
    key <- paste(gender, group)
    cell_key <- paste(cells$gender_concept_id, cells$age_group)
    extra <- list(reference_year = reference_year)
  }
  index <- match(key, cell_key)
  counts <- numeric(nrow(cells))
  if (length(index) > 0L) {
    sums <- tapply(suppressWarnings(as.numeric(raw$n)), index, sum)
    counts[as.integer(names(sums))] <- as.numeric(sums)
  }
  rownames(cells) <- NULL
  list(cells = cells, counts = counts, extra = extra)
}

# The standard summary: per-stratum person and record counts with the mean and
# SD of the template's value, computed from SQL sufficient statistics.
.dsomopToolsSummary <- function(handle, spec, concept_id) {
  s <- spec$summary
  src <- .dsomopToolsFromSql(handle, spec, concept_id)
  concept <- .qualifyTable(handle, "concept",
                           handle$vocab_schema %||% handle$cdm_schema)
  group_select <- character(0)
  group_by <- character(0)
  joins <- ""
  if (s$group %in% c("concept", "all_concepts", "visit")) {
    name_col <- if (identical(s$group, "visit")) "visit_name" else
      "concept_name"
    group_select <- c(paste0("x.", s$concept_col, " AS ", s$concept_col),
                      paste0("c.concept_name AS ", name_col))
    group_by <- c(paste0("x.", s$concept_col), "c.concept_name")
    joins <- paste0(" LEFT JOIN ", concept, " c ON c.concept_id = x.",
                    s$concept_col)
  }
  if (identical(s$split, "unit")) {
    group_select <- c(group_select, "x.unit_concept_id AS unit_concept_id",
                      "u.concept_name AS unit_name")
    group_by <- c(group_by, "x.unit_concept_id", "u.concept_name")
    joins <- paste0(joins, " LEFT JOIN ", concept,
                    " u ON u.concept_id = x.unit_concept_id")
  } else if (identical(s$split, "currency")) {
    group_select <- c(group_select,
                      "co.currency_concept_id AS currency_concept_id",
                      "cur.concept_name AS currency_name")
    group_by <- c(group_by, "co.currency_concept_id", "cur.concept_name")
    joins <- paste0(joins, " LEFT JOIN ", concept,
                    " cur ON cur.concept_id = co.currency_concept_id")
  }
  if (identical(s$group, "gender")) {
    joins <- paste0(" INNER JOIN ", .qualifyTable(handle, "person"),
                    " p ON p.person_id = x.person_id LEFT JOIN ", concept,
                    " c ON c.concept_id = p.gender_concept_id")
    group_select <- c("p.gender_concept_id AS gender_concept_id",
                      "c.concept_name AS gender_name")
    group_by <- c("p.gender_concept_id", "c.concept_name")
  } else if (identical(s$group, "start_year")) {
    year <- .omopYearExpr(handle, "x.observation_period_start_date")
    group_select <- paste0(year, " AS start_year")
    group_by <- year
  }
  if (identical(s$reducer, "person_count")) {
    sql <- paste0(
      "SELECT COUNT(*) AS n_persons, COUNT(*) AS n_records,",
      " SUM(CAST(pp.v AS FLOAT)) AS s1,",
      " SUM(CAST(pp.v AS FLOAT) * CAST(pp.v AS FLOAT)) AS s2",
      " FROM (SELECT x.person_id AS person_id, COUNT(*) AS v", src$from,
      .dsomopToolsWhere(src$where), " GROUP BY x.person_id) pp")
  } else {
    value <- paste0("CAST(", spec$value(handle), " AS FLOAT)")
    select <- c(group_select,
                "COUNT(DISTINCT x.person_id) AS n_persons",
                "COUNT(*) AS n_records",
                paste0("SUM(", value, ") AS s1"),
                paste0("SUM(", value, " * ", value, ") AS s2"))
    sql <- paste0(
      "SELECT ", paste(select, collapse = ", "), src$from, joins,
      .dsomopToolsWhere(src$where),
      if (length(group_by)) paste0(" GROUP BY ", paste(group_by,
                                                      collapse = ", ")))
  }
  raw <- .executeQuery(handle, .sql_translate(sql, handle$target_dialect))
  columns <- s$cols
  if (!is.data.frame(raw) || nrow(raw) == 0L) {
    return(.dsomopToolsEmptyFrame(columns))
  }
  names(raw) <- tolower(names(raw))
  n_persons <- suppressWarnings(as.numeric(raw$n_persons))
  n <- suppressWarnings(as.numeric(raw$n_records))
  s1 <- suppressWarnings(as.numeric(raw$s1))
  s2 <- suppressWarnings(as.numeric(raw$s2))
  if (identical(s$reducer, "person_count")) n <- n_persons
  keep <- !is.na(n) & n > 0
  raw <- raw[keep, , drop = FALSE]
  n_persons <- n_persons[keep]; n <- n[keep]; s1 <- s1[keep]; s2 <- s2[keep]
  if (nrow(raw) == 0L) return(.dsomopToolsEmptyFrame(columns))
  mean_value <- s1 / n
  variance <- ifelse(n > 1, (s2 - s1 * s1 / n) / (n - 1), NA_real_)
  sd_value <- sqrt(pmax(variance, 0))
  out <- raw[, intersect(names(raw), columns), drop = FALSE]
  out$n_persons <- n_persons
  if (!is.null(s$n_col)) out[[s$n_col]] <- n
  out[[s$mean_col]] <- mean_value
  if (!is.null(s$sd_col)) out[[s$sd_col]] <- sd_value
  for (col in setdiff(columns, names(out))) out[[col]] <- NA
  out <- out[, columns, drop = FALSE]
  rownames(out) <- NULL
  out
}

.dsomopToolsEmptyFrame <- function(columns) {
  out <- stats::setNames(rep(list(logical(0)), length(columns)), columns)
  as.data.frame(out, stringsAsFactors = FALSE, optional = TRUE,
                check.names = FALSE)
}

#' Compute one run of a reviewed question
#'
#' @param handle CDM handle.
#' @param ctx Run-path context; \code{ctx$tools_route} and \code{ctx$entry}.
#' @param params Sanitized parameters.
#' @return Data frame of the reviewed summary shape.
#' @keywords internal
.dsomopToolsAutoCompute <- function(handle, ctx, params) {
  entry <- ctx$entry
  spec <- entry$meta$tools_spec
  shape <- entry$meta$tools_shape
  concept_id <- .dsomopToolsConceptParam(spec, params)
  if (identical(shape, "summary")) return(.dsomopToolsSummary(handle, spec, concept_id))
  built <- .dsomopToolsPartitionCells(handle, spec)
  cells <- built$cells
  cells$n_persons <- built$counts
  cells <- cells[cells$n_persons > 0, , drop = FALSE]
  rownames(cells) <- NULL
  cells
}


# --- Finalize ------------------------------------------------------------------------

#' Release one standard-route run of a reviewed question
#'
#' Protected histograms and partitions are released by their contract
#' standard partitions and the standard fallback of auto mode go through the
#' unified gate.
#'
#' @param handle CDM handle.
#' @param df Computed frame.
#' @param entry Catalog entry (adapter "tools_auto").
#' @param sanitized Sanitized parameters.
#' @return The released, labelled data frame.
#' @keywords internal
.dsomopToolsFinalize <- function(handle, df, entry, sanitized) {
  df <- .omopAnalysisGate(handle, df, entry)
  df <- .dsomopToolsOrder(df, entry, sanitized)
  .omopAnalysisNormalizePoolingOutput(df, entry)
}

# Standard outputs are ordered from released values and public keys only.
# Histograms and partitions keep the order of their public cells.
.dsomopToolsOrder <- function(df, entry, sanitized) {
  if (!is.data.frame(df) || nrow(df) < 2L ||
      !identical(entry$meta$tools_shape, "summary")) {
    return(df)
  }
  s <- entry$meta$tools_spec$summary
  keys <- setdiff(names(df), c("n_persons", s$n_col, s$mean_col, s$sd_col))
  if (identical(s$order, "n_persons")) {
    top_n <- if (isTRUE(s$top_n)) {
      spec <- Filter(function(p) identical(p$name, "top_n"), entry$params)
      default <- if (length(spec) == 1L) spec[[1L]]$default else NULL
      suppressWarnings(as.integer(sanitized$top_n %||% default))
    } else nrow(df)
    if (length(top_n) != 1L || is.na(top_n) || top_n < 1L) {
      stop("top_n must be a positive integer.", call. = FALSE)
    }
    return(.omopCountTopN(df, support_cols = "n_persons", top_n = top_n,
                           key_cols = keys))
  }
  ord <- do.call(order, c(lapply(keys, function(k) df[[k]]),
                          list(na.last = TRUE, method = "radix")))
  out <- df[ord, , drop = FALSE]
  rownames(out) <- NULL
  out
}
