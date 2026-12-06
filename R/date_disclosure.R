# Calendar precision is a release contract, independent of all nfilter options.
.omopCalendarDomainGrain <- function(calendar) {
  if (!is.null(calendar$precision)) return(calendar$precision)
  switch(calendar$category %||% "",
    calendar_year = "year", month_of_year = "month", birth_year_band = "year",
    age_band = "duration", age_band_index = "duration", "day")
}

.omopCalendarGrain <- function(column) {
  inherited <- attr(column, "calendar_grain", exact = TRUE)
  if (!is.null(inherited)) return(inherited)
  spec <- attr(column, "date_spec", exact = TRUE)
  op <- attr(column, "date_operation", exact = TRUE)
  if (isTRUE(op$kind %in% c("time_between", "age_at"))) {
    unit <- op$unit %||% if (identical(op$kind, "age_at")) "years" else "days"
    # Fine durations from an analyst-known calendar anchor encode exact dates.
    if (isTRUE(op$fixed_calendar_anchor) && unit %in% c("days", "weeks", "decimal_years")) return("day")
    return(NULL)
  }
  if (identical(spec$precision, "relative_days"))
    return(if (.omopFixedDateSource(spec$anchor)) "day" else NULL)
  if (identical(op$kind, "date_part")) {
    return(if (op$part %in% c("year", "quarter", "month", "month_name", "month_abbr",
      "semester", "fiscal_year", "fiscal_quarter", "season", "month_sin", "month_cos",
      "season_sin", "season_cos")) "month" else "day")
  }
  if (!is.null(spec)) return(spec$precision %||% "day")
  calendar <- attr(column, "category_domain", exact = TRUE)$calendar
  if (!is.null(calendar)) return(.omopCalendarDomainGrain(calendar))
  if (isTRUE(column$type %in% c("date", "datetime", "datetime_utc"))) return("day")
  NULL
}

.omopFixedDateSource <- function(source) {
  is.list(source) && (!is.null(source$date) ||
    (identical(source$kind, "date_components") && all(vapply(
      source[intersect(names(source), c("year", "month", "day"))],
      function(x) is.null(x) || identical(x$kind, "integer"), logical(1)))))
}

.omopInheritDateGrain <- function(column, sources) {
  grains <- unlist(lapply(sources, .omopCalendarGrain), use.names = FALSE)
  grains <- setdiff(grains, "duration")
  if (length(grains)) attr(column, "calendar_grain") <- if (all(grains %in%
    c("month", "quarter", "year", "semester", "fiscal_month", "fiscal_quarter", "fiscal_year", "fiscal_semester"))) "month" else "day"
  column
}

# Calendar grains from finest to coarsest. A duration from a private index is
# not a calendar date and ranks last; an unknown grain ranks as the finest.
.OMOP_DATE_GRAIN_ORDER <- c("day", "week", "iso_week", "month", "fiscal_month",
  "quarter", "fiscal_quarter", "semester", "fiscal_semester", "year", "fiscal_year",
  "duration")

# The finest of several grains describing one column. A date column is never
# coarsened: values of the finest source remain in the column.
.omopFinestDateGrain <- function(grains) {
  grains <- unique(as.character(unlist(grains, use.names = FALSE)))
  grains <- grains[!is.na(grains) & nzchar(grains)]
  if (!length(grains)) return(NULL)
  rank <- match(grains, .OMOP_DATE_GRAIN_ORDER)
  rank[is.na(rank)] <- 0L
  grains[[which.min(rank)]]
}

.omopTagDateGrains <- function(frame, columns) {
  grains <- attr(frame, "dsomop_date_grains", exact = TRUE) %||% list()
  grains <- grains[intersect(names(grains), names(frame))]
  for (col in intersect(names(columns), names(frame))) {
    grain <- .omopCalendarGrain(columns[[col]])
    # A contract adds or refines a grain; it never coarsens an existing one.
    if (!is.null(grain)) grains[[col]] <- .omopFinestDateGrain(c(grains[[col]], grain))
  }
  attr(frame, "dsomop_date_grains") <- if (length(grains)) grains else NULL
  frame
}

.omopRenameDateGrains <- function(grains, mapping) {
  if (!length(grains)) return(NULL)
  matched <- names(grains) %in% names(mapping)
  names(grains)[matched] <- unname(mapping[names(grains)[matched]])
  grains
}

.omopDateContractGrains <- function(contracts, grains, mapping = NULL) {
  for (col in names(contracts)) {
    physical <- if (col %in% names(mapping)) unname(mapping[[col]]) else col
    grain <- grains[[physical]]
    if (!is.null(grain))
      contracts[[col]]$date_grain <- .omopFinestDateGrain(c(contracts[[col]]$date_grain, grain))
  }
  contracts
}

.omopDateLevelVerdict <- function(assessment) {
  # A refused factor must not leak its labels through an accompanying codebook.
  if ("calendar month precision" %in% assessment$rules)
    .omopDateRelease(as.Date(character()))
  invisible(TRUE)
}

.omopFrameDateGrain <- function(frame, column) {
  grain <- (attr(frame, "dsomop_date_grains", exact = TRUE) %||% list())[[column]]
  domain <- (attr(frame, "omop_category_columns", exact = TRUE) %||% list())[[column]]$calendar
  fragment <- (attr(frame, "omop_column_contract", exact = TRUE) %||% list())[[column]]
  .omopFinestDateGrain(c(grain, if (!is.null(domain)) .omopCalendarDomainGrain(domain),
    if (!is.null(fragment)) .omopCalendarGrain(fragment)))
}

.omopDateRelease <- function(value, grain = NULL, statistic = "category") {
  own <- attr(value, "omop_date_contract", exact = TRUE)
  if (!is.null(own)) {
    own_grain <- .omopCalendarDomainGrain(own$spec)
    if (is.null(grain) || !own_grain %in% c("month", "quarter", "year", "duration")) grain <- own_grain
  }
  typed <- inherits(value, c("Date", "POSIXct", "POSIXlt"))
  if (!typed && identical(grain, "duration")) return(invisible(TRUE))
  if (!typed && is.null(grain)) return(invisible(TRUE))
  # Only a typed calendar histogram can validate actual calendar-month breaks.
  if (typed && identical(statistic, "numeric_histogram")) return(invisible(TRUE))
  coarse <- grain %in% c("month", "quarter", "year", "semester", "fiscal_month",
                        "fiscal_quarter", "fiscal_year", "fiscal_semester")
  if (!typed && isTRUE(coarse) && statistic %in%
      c("category", "categorical_histogram", "binary_rate", "distinct")) return(invisible(TRUE))
  stop("Closed: calendar date cells, levels and statistics require calendar month or coarser precision; use date counts or a monthly date histogram.", call. = FALSE)
}

.omopCalendarBounds <- function(bounds, context, granularity = "month") {
  start <- bounds$start; end <- bounds$end
  period_start <- function(x) {
    day <- format(x, "%d") == "01"
    month <- as.integer(format(x, "%m"))
    day & switch(granularity, year = month == 1L,
      quarter = month %in% c(1L, 4L, 7L, 10L), month = TRUE)
  }
  if ((!is.null(start) && !all(period_start(start))) ||
      (!is.null(end) && !all(period_start(end + 1))))
    stop(context, " must use whole calendar ", granularity,
         " periods (first day through last day).", call. = FALSE)
  bounds
}
