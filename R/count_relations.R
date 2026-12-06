# Declarative within-result count relations. All adapters use this gate before
# projecting private bases, ranking rows, or releasing any coupled statistic.
.omopCountRelations <- function(df, disclosure) {
  if (!is.data.frame(df) || !nrow(df)) return(df)
  threshold <- .omopDisclosureSettings()$nfilter_tab
  value <- function(col) {
    if (!is.character(col) || length(col) != 1L || !col %in% names(df) ||
        !is.numeric(df[[col]]))
      stop("Missing or invalid declared count relation column: ", col, call. = FALSE)
    v <- df[[col]]
    v[!is.finite(v) | v < 0] <- NA_real_
    v
  }
  supported <- function(x) all(.omopNonzeroSupport(x, threshold))
  refuse <- function() df[FALSE, , drop = FALSE]
  for (pair in disclosure$partitions) {
    if (!supported(value(pair[[1L]]) - value(pair[[2L]]))) return(refuse())
  }
  for (sequence in disclosure$sequences) {
    group_by <- unique(c(sequence$group_by %||% character(),
      intersect(sequence$optional_group_by %||% character(), names(df))))
    order_by <- sequence$order_by
    if (!all(c(group_by, order_by) %in% names(df)))
      stop("Missing declared count sequence keys.", call. = FALSE)
    groups <- if (length(group_by)) vapply(seq_len(nrow(df)), function(i)
      .dsomopFrame(as.list(df[i, group_by, drop = FALSE])), character(1)) else rep("", nrow(df))
    for (indices in split(seq_len(nrow(df)), groups)) {
      keys <- if (is.null(order_by)) seq_along(indices) else df[[order_by]][indices]
      if (anyNA(keys)) return(refuse())
      for (col in sequence$cols) {
        vals <- value(col)[indices]
        if (isTRUE(sequence$aggregate)) {
          vals <- vapply(split(vals, keys), sum, numeric(1))
          vals <- vals[order(utils::type.convert(names(vals), as.is = TRUE))]
        } else {
          if (anyDuplicated(keys)) stop("Count sequence keys must be unique.", call. = FALSE)
          vals <- vals[order(keys)]
        }
        if (!is.null(sequence$total)) {
          total <- unique(value(sequence$total)[indices])
          if (length(total) != 1L) stop("Count sequence total must be constant.", call. = FALSE)
          vals <- c(total, vals)
        }
        if (!supported(-diff(vals))) return(refuse())
      }
    }
  }
  # A reference row (for example all CDM persons) is a superset of every row.
  for (reference in disclosure$references) {
    if (!reference$key %in% names(df)) stop("Missing count reference key.", call. = FALSE)
    total <- value(reference$col)[df[[reference$key]] == reference$value]
    if (!length(total) && isTRUE(reference$optional)) next
    rows <- rep(TRUE, nrow(df))
    if (!is.null(reference$subset)) {
      if (!reference$subset$key %in% names(df)) stop("Missing reference subset key.", call. = FALSE)
      rows <- df[[reference$subset$key]] %in% reference$subset$values
    }
    if (length(total) != 1L || !supported(total - value(reference$col)[rows])) return(refuse())
  }
  df
}

# Conservatively include every declared count, even a record count, and every
# ratio in a semantic output/pooling contract. A new SAFE output cannot silently
# inherit an exception based on its spelling or adapter.
.omopValidateCountRelations <- function(entry, output = NULL) {
  d <- entry$disclosure
  pooling <- entry$meta$pooling_contract
  if (is.null(pooling) && !is.null(entry$name) && is.null(entry$core_method))
    pooling <- .omopAnalysisDirectPoolingContract(entry)
  contracts <- c(pooling$columns, entry$meta$output_contract$columns)
  ratios <- names(Filter(function(x) is.list(x) &&
    (identical(x$semantic, "ratio") || identical(x$role, "ratio") ||
     identical(x$kind, "ratio")), contracts))
  counts <- unique(c(d$count_cols, d$person_id_col, d$dist_count_col,
    names(Filter(function(x) is.list(x) && (identical(x$semantic, "count") ||
      any(x$role %in% c("count", "sum"))), contracts))))
  relation_columns <- unique(c(unlist(d$partitions, use.names = FALSE),
    unlist(lapply(d$sequences, function(x) c(x$cols, x$total)), use.names = FALSE),
    vapply(d$references, function(x) x$col, character(1))))
  counts <- unique(c(counts, relation_columns))
  counts <- unique(c(counts, d$output_schema$count))
  ratios <- unique(c(ratios, d$output_schema$ratio))
  if (!is.null(output)) {
    if (!is.data.frame(output)) stop("Aggregate output must be a data frame.", call. = FALSE)
    declared_columns <- unique(c(names(contracts), counts, d$ratio_cols,
      d$private_cols, d$extreme_cols, d$summary_cols, d$key_cols, d$statistic_cols))
    unknown <- setdiff(names(output)[vapply(output, is.numeric, logical(1))], declared_columns)
    if (length(unknown)) stop("Undeclared numeric output in '", entry$name,
      "'. Declare every count, ratio, statistic, key or private basis.", call. = FALSE)
  }
  declared <- length(d$partitions) + length(d$sequences) + length(d$references) > 0L
  independent <- is.character(d$independent_counts) && length(d$independent_counts) == 1L &&
    !is.na(d$independent_counts) && nzchar(trimws(d$independent_counts))
  if ((length(counts) >= 2L || length(ratios) || length(d$ratio_cols)) && !declared && !independent)
    stop("SAFE analysis '", entry$name,
         "' requires declared count relations or a reviewed independent-count reason.", call. = FALSE)
  for (pair in d$partitions) if (!is.character(pair) || length(pair) != 2L ||
      anyNA(pair) || any(!nzchar(pair))) stop("Invalid count partition declaration.", call. = FALSE)
  valid_names <- function(x, optional = FALSE) {
    if (is.null(x)) return(optional)
    is.character(x) && length(x) > 0L && !anyNA(x) && all(nzchar(x)) && !anyDuplicated(x)
  }
  for (sequence in d$sequences) {
    if (!is.list(sequence) || !valid_names(sequence$cols) ||
        !valid_names(sequence$order_by, TRUE) || length(sequence$order_by) > 1L ||
        !valid_names(sequence$group_by, TRUE) || !valid_names(sequence$optional_group_by, TRUE) ||
        !valid_names(sequence$total, TRUE) || length(sequence$total) > 1L ||
        (!is.null(sequence$aggregate) && !identical(sequence$aggregate, TRUE) &&
         !identical(sequence$aggregate, FALSE)))
      stop("Invalid count sequence declaration.", call. = FALSE)
  }
  for (reference in d$references) {
    if (!is.list(reference) || !valid_names(reference$key) || length(reference$key) != 1L ||
        !valid_names(reference$col) || length(reference$col) != 1L ||
        length(reference$value) != 1L || anyNA(reference$value) ||
        (!is.null(reference$optional) && !identical(reference$optional, TRUE) &&
          !identical(reference$optional, FALSE)) ||
        (!is.null(reference$subset) && (!valid_names(reference$subset$key) ||
          length(reference$subset$key) != 1L || !length(reference$subset$values) || anyNA(reference$subset$values))))
      stop("Invalid count reference declaration.", call. = FALSE)
  }
  invisible(TRUE)
}

# Person-keyed CDM tables derived from another table: their people are a
# subset of the source table's people by construction (eras are built from
# exposures and occurrences; visit details belong to visits).
.omopCdmDerivedPersonTables <- function() {
  c(condition_era = "condition_occurrence", drug_era = "drug_exposure",
    dose_era = "drug_exposure", visit_detail = "visit_occurrence")
}

# Every person-keyed table count is a subset of the CDM's persons; a derived
# table's count is also a subset of its source table's (when that is present).
.omopCdmPersonReferences <- function() {
  derived <- .omopCdmDerivedPersonTables()
  c(list(list(key = "table_name", value = "person", col = "n_persons")),
    lapply(unique(unname(derived)), function(source) list(key = "table_name", value = source,
      col = "n_persons", optional = TRUE,
      subset = list(key = "table_name", values = names(derived)[derived == source]))))
}

# Core methods have the same explicit contract as catalogue and physical readers.
# Generic wrappers delegate to their named statistic/entry contracts.
.omopCoreCountContracts <- function() {
  record <- function(cols) .omopAnalysisDisclosure(count_cols = cols,
    independent_counts = "Record totals and distinct-person support are different units; repeated records are not a person subset.")
  contracts <- list(
    omopDomainCoverageDS = .omopAnalysisDisclosure(count_cols = "n_persons",
      references = .omopCdmPersonReferences()),
    omopMissingnessDS = .omopAnalysisDisclosure(count_cols = c("n_total", "n_missing"),
      partitions = list(c("n_total", "n_missing")), ratio_cols = "missing_rate"),
    omopColumnStatsDS = .omopAnalysisDisclosure(count_cols = c("n_total", "n_persons", "n_missing"),
      partitions = list(c("n_persons", "n_missing")),
      independent_counts = "n_total counts records; missingness counts persons with no nonmissing value, a subset of n_persons."),
    omopConceptDrilldownDS = .omopAnalysisDisclosure(count_cols = c("n_records", "n_persons"),
      partitions = list(c("n_persons", "n_multi")),
      ratio_cols = c("pct_persons_multi", "records_per_person_mean"), private_cols = "n_multi",
      independent_counts = "Record totals are a different unit from persons; the private multi-record-person numerator is a subset of persons."),
    omopTableSummaryDS.binary_rate = .omopAnalysisDisclosure(
      count_cols = c("numerator", "denominator", "n_persons"),
      partitions = list(c("denominator", "numerator")), ratio_cols = "rate"),
    omopCrossTabDS = .omopAnalysisDisclosure(count_cols = c("counts", "row_margins", "col_margins", "grand_total"),
      independent_counts = "Categorical cells have separate person support; margins sum only released supported cells. There is no additional person population or hidden complement."),
    omopTableStatsDS = record(c("rows", "persons")),
    omopValueCountsDS = record(c("n", "n_persons")),
    omopConceptPrevalenceDS = record(c("n_records", "n_persons")),
    omopLocateConceptDS = record(c("n_records", "n_persons")),
    omopDateCountsDS = record(c("n_records", "n_persons")),
    omopTableSummaryDS = record(c("count", "n_persons")))
  contracts$omopConceptDrilldownDS$relation_component <- "summary"
  contracts$omopConceptDrilldownDS$derived_bases <- list(n_multi = list(
    total = "n_persons", ratio = "pct_persons_multi", scale = 100))
  # The other parts released beside the summary are subsets of the concept's
  # records or people (.omopDrilldownPartFrames builds their relation frames).
  contracts$omopConceptDrilldownDS$part_relations <- list(
    date_persons = .omopAnalysisDisclosure(count_cols = "n_persons",
      references = list(list(key = "part", value = "concept", col = "n_persons"))),
    date_records = .omopAnalysisDisclosure(count_cols = c("n_records", "n_records_parts"),
      partitions = list(c("n_records", "n_records_parts"))),
    numeric = .omopAnalysisDisclosure(count_cols = "n",
      references = list(list(key = "part", value = "concept", col = "n"))),
    categorical = .omopAnalysisDisclosure(count_cols = c("n_records", "n_records_parts"),
      partitions = list(c("n_records", "n_records_parts"))))
  contracts$omopCohortListDS <- .omopAnalysisDisclosure(count_cols = "size",
    independent_counts = "Institution- or analyst-defined cohorts are independently selected populations; their possible nesting is the ordinary dsBase overlapping-subsets residual, not an asserted partition.")
  # Every released table count is a subset of the CDM's persons, whether or not
  # the plan lists the person table: the reference row is computed privately
  # when it is not released (a conforming CDM gives every person an
  # observation period, so it is also that table's population). Derived tables
  # are compared with their source tables in the same way.
  contracts$omopPlanPreviewDS <- .omopAnalysisDisclosure(count_cols = "n_persons",
    references = .omopCdmPersonReferences())
  contracts$omopPlanPreviewDS$private_reference_tables <- c("person",
    unique(unname(.omopCdmDerivedPersonTables())))
  catalog <- .achilles_catalog_static()
  contracts$omopAchillesResultsDS <- .omopAnalysisDisclosure(count_cols = "count_value",
    references = list(list(key = "analysis_id", value = 1L, col = "count_value", optional = TRUE,
      subset = list(key = "analysis_id", values = catalog$analysis_id[catalog$unit == "person"]))),
    independent_counts = paste("One analysis is read per request: person-unit analyses nest by definition",
      "(partitions of all persons or of persons with an observation period, 2002 within 2000, 200 within 2003,",
      "402 within 400). Rows of one analysis are disjoint or overlapping strata, and record-unit analyses are",
      "different units. Analysis 1 remains the reference for any person-unit row returned with it."))
  contracts$omopAchillesDistributionDS <- .omopAnalysisDisclosure(count_cols = c("count_value", "n_persons"),
    independent_counts = paste("One analysis is read per request, so distributions of nested populations",
      "(persons with an observation period, with a condition, with one concept) are never released together.",
      "Rows of one analysis are disjoint or overlapping strata; record totals and distinct-person support are",
      "different units."))
  schemas <- .omopCoreOutputSchemas()
  for (name in names(schemas)) {
    if (is.null(contracts[[name]])) contracts[[name]] <- .omopAnalysisDisclosure()
    contracts[[name]]$output_schema <- schemas[[name]]
  }
  contracts$omopTableSummaryDS.binary_rate$output_schema <- list(
    count = c("numerator", "denominator", "n_persons"), ratio = "rate")
  for (name in names(contracts)) {
    .omopValidateCountRelations(list(name = name, core_method = TRUE, disclosure = contracts[[name]]))
    for (part in names(contracts[[name]]$part_relations))
      .omopValidateCountRelations(list(name = paste(name, part, sep = "."), core_method = TRUE,
        disclosure = contracts[[name]]$part_relations[[part]]))
  }
  contracts
}

.omopCountRelationSpec <- function(disclosure) {
  spec <- disclosure[intersect(c("count_cols", "person_id_col", "dist_count_col", "partitions",
    "sequences", "references", "ratio_cols", "independent_counts", "private_cols",
    "key_cols", "statistic_cols", "output_schema", "relation_component", "derived_bases",
    "private_reference_tables"), names(disclosure))]
  if (length(disclosure$part_relations))
    spec$part_relations <- lapply(disclosure$part_relations, .omopCountRelationSpec)
  spec
}

# Relation frames for the parts a concept drilldown releases beside its
# summary. Calendar years are subsets of the concept's people, and their
# records sum to at most the concept's records (the rest have no date).
# Quantile and histogram populations (people, or records for a table without
# people) are subsets of the concept's. Records with a categorical value sum
# to at most all records. A part that is absent or withheld has no frame.
.omopDrilldownPartFrames <- function(value) {
  scalar <- function(x) if (is.numeric(x) && length(x) == 1L) as.numeric(x) else NA_real_
  records <- scalar(value$summary$n_records)
  persons <- scalar(value$summary$n_persons)
  frames <- list()
  years <- value$date_range$date_counts
  if (is.data.frame(years) && nrow(years)) {
    year_records <- suppressWarnings(as.numeric(years$n_records))
    frames$date_records <- data.frame(part = c("concept", paste0("period:", years$period)),
      n_records = c(records, year_records), n_records_parts = c(sum(year_records), year_records),
      stringsAsFactors = FALSE)
    if ("n_persons" %in% names(years))
      frames$date_persons <- data.frame(part = c("concept", paste0("period:", years$period)),
        n_persons = c(persons, suppressWarnings(as.numeric(years$n_persons))), stringsAsFactors = FALSE)
  }
  numeric <- value$numeric_summary
  parts <- c(
    quantiles = if (is.data.frame(numeric$quantiles) && nrow(numeric$quantiles))
      max(suppressWarnings(as.numeric(numeric$quantiles$count))) else NA_real_,
    histogram = if (is.data.frame(numeric$histogram) && nrow(numeric$histogram))
      sum(suppressWarnings(as.numeric(numeric$histogram$count))) else NA_real_)
  parts <- parts[!is.na(parts)]
  if (length(parts))
    frames$numeric <- data.frame(part = c("concept", names(parts)),
      n = c(if (is.na(persons)) records else persons, unname(parts)), stringsAsFactors = FALSE)
  categories <- value$categorical_values
  if (is.data.frame(categories) && nrow(categories))
    frames$categorical <- data.frame(n_records = records,
      n_records_parts = sum(suppressWarnings(as.numeric(categories$n))))
  frames
}
