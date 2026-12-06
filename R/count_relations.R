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
    if (length(total) != 1L || !supported(total - value(reference$col))) return(refuse())
  }
  df
}

# Conservatively include every declared count, even a record count, and every
# ratio in a semantic output/pooling contract. A new SAFE output cannot silently
# inherit an exception based on its spelling or adapter.
.omopValidateCountRelations <- function(entry) {
  d <- entry$disclosure
  contracts <- c(entry$meta$pooling_contract$columns, entry$meta$output_contract$columns)
  ratios <- names(Filter(function(x) is.list(x) &&
    (identical(x$semantic, "ratio") || identical(x$role, "ratio") ||
     identical(x$kind, "ratio")), contracts))
  counts <- unique(c(d$count_cols, d$person_id_col, d$dist_count_col,
    names(Filter(function(x) is.list(x) && (identical(x$semantic, "count") ||
      identical(x$role, "count")), contracts))))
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
        length(reference$value) != 1L || anyNA(reference$value))
      stop("Invalid count reference declaration.", call. = FALSE)
  }
  invisible(TRUE)
}

# Core methods have the same explicit contract as catalogue and physical readers.
# Generic wrappers delegate to their named statistic/entry contracts.
.omopCoreCountContracts <- function() {
  record <- function(cols) .omopAnalysisDisclosure(count_cols = cols,
    independent_counts = "Record totals and distinct-person support are different units; repeated records are not a person subset.")
  contracts <- list(
    omopDomainCoverageDS = .omopAnalysisDisclosure(count_cols = "n_persons",
      references = list(list(key = "table_name", value = "person", col = "n_persons"))),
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
  for (name in names(contracts)) .omopValidateCountRelations(list(name = name, disclosure = contracts[[name]]))
  contracts
}

.omopCountRelationSpec <- function(disclosure) {
  disclosure[intersect(c("count_cols", "person_id_col", "dist_count_col", "partitions",
    "sequences", "references", "ratio_cols", "independent_counts", "private_cols"), names(disclosure))]
}
