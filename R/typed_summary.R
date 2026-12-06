# Typed summaries of private OMOP tables under nfilter controls.
.omopSummarySpecAtomic <- function(value, name, required = TRUE) {
  if (is.null(value)) {
    if (required) stop("summary specification field '", name, "' is required.",
                       call. = FALSE)
    return(NULL)
  }
  if (is.list(value)) {
    if (length(value) == 0L) value <- character(0) else {
      atomic <- vapply(value, function(item) {
        is.atomic(item) && length(item) == 1L && !is.object(item)
      }, logical(1L))
      if (!all(atomic)) {
        stop("summary specification field '", name, "' must be an atomic vector.",
             call. = FALSE)
      }
      value <- unlist(value, recursive = FALSE, use.names = FALSE)
    }
  }
  if (!is.atomic(value) || is.object(value) || !is.null(names(value)) ||
      anyNA(value)) {
    stop("summary specification field '", name, "' must be an unnamed, complete ",
         "atomic vector.", call. = FALSE)
  }
  value
}

.omopSummarySpecScalar <- function(value, name, required = TRUE) {
  value <- .omopSummarySpecAtomic(value, name, required)
  if (is.null(value)) return(NULL)
  if (length(value) != 1L) {
    stop("summary specification field '", name, "' must contain one value.",
         call. = FALSE)
  }
  value[[1L]]
}


.omopSummarySpecNumber <- function(value, name) {
  value <- .omopSummarySpecScalar(value, name)
  if (!is.numeric(value) || !is.finite(value)) {
    stop("summary specification field '", name, "' must be finite numeric.",
         call. = FALSE)
  }
  as.numeric(value)
}

.omopSummaryColumn <- function(x, value, name, required = TRUE) {
  value <- .omopSummarySpecScalar(value, name, required)
  if (is.null(value)) return(NULL)
  if (!is.character(value) || !nzchar(value)) {
    stop("summary specification field '", name, "' must name one column.",
         call. = FALSE)
  }
  value <- .validateIdentifier(value, paste0("summary ", name))
  if (!value %in% names(x)) {
    stop("The summary ", name, " column is unavailable in the assigned table.",
         call. = FALSE)
  }
  protected <- union(
    attr(x, "dsomop_protected", exact = TRUE) %||% character(0),
    .identifierColumns()
  )
  if (tolower(value) %in% tolower(protected)) {
    stop("Protected identifier columns cannot be summary statistic values.",
         call. = FALSE)
  }
  value
}

.omopSummaryValueType <- function(value, label = "selected summary value") {
  if (inherits(value, "Date")) return("date")
  if (inherits(value, c("POSIXct", "POSIXlt"))) return("datetime_utc")
  if (is.factor(value)) return("factor")
  if (is.logical(value)) return("logical")
  if (is.integer(value)) return("integer")
  if (is.numeric(value)) return("numeric")
  if (is.character(value)) return("character")
  stop("The ", label, " column has an unsupported type.", call. = FALSE)
}

.omopSummaryOrderVector <- function(x, order_by) {
  if (is.null(order_by)) return(NULL)
  value <- x[[order_by]]
  if (inherits(value, "Date")) return(as.numeric(value))
  if (inherits(value, c("POSIXct", "POSIXlt"))) {
    return(as.numeric(as.POSIXct(value, tz = "UTC")))
  }
  if (is.factor(value) || is.character(value)) {
    return(enc2utf8(as.character(value)))
  }
  if (is.logical(value)) return(as.integer(value))
  if (is.numeric(value)) return(value)
  stop("The summary order_by column has an unsupported type.", call. = FALSE)
}

.omopSummaryOrderedGroups <- function(token) {
  people <- sort(unique(token), method = "radix")
  group_index <- match(token, people)
  groups <- split(seq_along(token), group_index)
  names(groups) <- people[as.integer(names(groups))]
  groups
}

.omopSummaryPickIndex <- function(indices, values, order_value, last = FALSE) {
  if (is.null(order_value)) {
    stop("Longitudinal first/last reducers require a public order_by column.",
         call. = FALSE)
  }
  usable <- indices[!is.na(values[indices])]
  if (length(usable) == 0L) return(integer(0))
  usable <- usable[!is.na(order_value[usable])]
  if (length(usable) == 0L) return(integer(0))
  tie_value <- values[usable]
  tie <- if (inherits(tie_value, "Date")) {
    as.numeric(tie_value)
  } else if (inherits(tie_value, c("POSIXct", "POSIXlt"))) {
    as.numeric(as.POSIXct(tie_value, tz = "UTC"))
  } else if (is.factor(tie_value) || is.character(tie_value)) {
    enc2utf8(as.character(tie_value))
  } else if (is.logical(tie_value)) {
    as.integer(tie_value)
  } else if (is.numeric(tie_value)) {
    unname(tie_value)
  } else {
    stop("The summary first/last tie value has an unsupported type.",
         call. = FALSE)
  }
  ordering <- order(order_value[usable], tie, method = "radix",
                    na.last = NA)
  usable[[if (last) utils::tail(ordering, 1L) else ordering[[1L]]]]
}

.omopSummaryReduceOne <- function(token, values, reducer, order_value = NULL) {
  groups <- .omopSummaryOrderedGroups(token)
  people <- names(groups)
  reduced <- vector("list", length(groups))
  keep <- logical(length(groups))
  for (i in seq_along(groups)) {
    indices <- groups[[i]]
    usable <- values[indices]
    usable <- usable[!is.na(usable)]
    if (length(usable) == 0L) next
    result <- switch(
      reducer,
      any = usable[[1L]],
      min = min(usable),
      max = max(usable),
      mean = mean(sort(usable, method = "radix")),
      median = stats::median(sort(usable, method = "radix")),
      mode = {
        labels <- enc2utf8(as.character(usable))
        frequencies <- table(labels)
        sort(names(frequencies)[frequencies == max(frequencies)],
             method = "radix")[[1L]]
      },
      first = {
        index <- .omopSummaryPickIndex(indices, values, order_value, FALSE)
        if (length(index) == 0L) NULL else values[[index]]
      },
      last = {
        index <- .omopSummaryPickIndex(indices, values, order_value, TRUE)
        if (length(index) == 0L) NULL else values[[index]]
      },
      stop("Unsupported longitudinal summary reducer.", call. = FALSE)
    )
    if (!is.null(result) && length(result) == 1L && !is.na(result)) {
      reduced[[i]] <- result
      keep[[i]] <- TRUE
    }
  }
  list(person = people[keep], value = unlist(reduced[keep], use.names = FALSE))
}

.omopSummaryNumericValues <- function(value) {
  type <- .omopSummaryValueType(value)
  if (identical(type, "date")) {
    return(list(value = as.numeric(value), type = type))
  }
  if (identical(type, "datetime_utc")) {
    return(list(value = as.numeric(as.POSIXct(value, tz = "UTC")), type = type))
  }
  if (!type %in% c("integer", "numeric")) {
    stop("This summary statistic requires a numeric, Date, or UTC datetime column.",
         call. = FALSE)
  }
  numeric <- suppressWarnings(as.numeric(value))
  numeric[!is.finite(numeric)] <- NA_real_
  list(value = numeric, type = "number")
}

# Released time series use calendar months or coarser periods (the published
# disclosure contract); exact days and finer instants stay closed. Every break
# of a date or UTC datetime histogram must start a calendar month, so no cell can
# be narrower than one month. No setting relaxes this.
.omopSummaryMonthGrid <- function(on_grid) {
  if (!all(on_grid)) {
    stop("Closed: date and datetime histogram breaks must be the first day of a ",
         "calendar month (00:00:00 UTC); daily or finer time bins are not released.",
         call. = FALSE)
  }
  invisible(TRUE)
}

.omopSummaryBreaks <- function(value, type, policy) {
  value <- .omopSummarySpecAtomic(value, "breaks")
  if (type == "date") {
    if (!is.character(value) ||
        any(!grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", value))) {
      stop("Date histogram breaks must be ISO YYYY-MM-DD values.",
           call. = FALSE)
    }
    parsed <- as.Date(value)
    if (anyNA(parsed) || !identical(format(parsed, "%Y-%m-%d"), value)) {
      stop("Date histogram breaks contain an invalid calendar date.",
           call. = FALSE)
    }
    .omopSummaryMonthGrid(format(parsed, "%d") == "01")
    numeric <- as.numeric(parsed)
    public <- value
  } else if (type == "datetime_utc") {
    if (!is.character(value) ||
        any(!grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}Z$",
                   value))) {
      stop("Datetime breaks must use canonical UTC YYYY-MM-DDTHH:MM:SSZ.",
           call. = FALSE)
    }
    parsed <- as.POSIXct(value, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    if (anyNA(parsed) ||
        !identical(format(parsed, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), value)) {
      stop("Datetime histogram breaks contain an invalid instant.",
           call. = FALSE)
    }
    .omopSummaryMonthGrid(format(parsed, "%d %H:%M:%S", tz = "UTC") == "01 00:00:00")
    numeric <- as.numeric(parsed)
    public <- value
  } else {
    if (!is.numeric(value) || any(!is.finite(value))) {
      stop("Numeric histogram breaks must be finite numbers.", call. = FALSE)
    }
    numeric <- as.numeric(value)
    public <- numeric
  }
  if (length(numeric) < 2L || length(numeric) - 1L > policy$max_levels ||
      any(diff(numeric) <= 0)) {
    stop("Histogram breaks must be strictly increasing and within the ",
         "server-owned level cap.", call. = FALSE)
  }
  list(numeric = numeric, public = public)
}

#' Summarize a private OMOP table (Aggregate)
#'
#' Applies the same person-support, count-small-cell suppression and distribution gates as
#' the analysis catalogue. Repeated records never replace person support.
#' @param x A server-created, pseudonymised omop.table.
#' @param spec Named statistic specification, usually JSON encoded by the client.
#' @return A disclosure-controlled data frame. Suppressed cells are absent.
#' @export
omopTableSummaryDS <- function(x, spec) {
  on.exit(.omopCoreValidateOutput("omopTableSummaryDS", returnValue(), environment()), add = TRUE)
  .dsomopRequireCommunityTool()
  if (!is.data.frame(x) || !.is_omop.table(x))
    stop("A server-created omop.table is required.", call. = FALSE)
  .assertOmopTablePseudonymization(x, caller = "omopTableSummaryDS")
  keys <- .omopPersonKeys(x)
  if (!length(keys)) stop("A protected person key is required.", call. = FALSE)
  key <- if ("person_id" %in% keys) "person_id" else keys[[1L]]
  if (!key %in% attr(x, "dsomop_protected", exact = TRUE))
    stop("The protected person-key guard is missing.", call. = FALSE)
  spec <- .ds_arg(spec)
  allowed <- c("statistic", "variable", "levels", "breaks", "lower", "upper",
               "positive", "reducer", "order_by", "denominator",
               "method", "k", "noise", "bins", "probs", "phase", "shared_range")
  if (!is.list(spec) || is.null(names(spec)) || anyNA(names(spec)) ||
      anyDuplicated(names(spec)) || any(!names(spec) %in% allowed))
    stop("Invalid summary specification.", call. = FALSE)
  statistic <- .omopSummarySpecScalar(spec$statistic, "statistic")
  choices <- c("count", "record_count", "categorical_histogram", "numeric_histogram",
               "distinct", "mean", "quantiles", "range", "binary_rate")
  if (!is.character(statistic) || !statistic %in% choices)
    stop("Unsupported summary statistic.", call. = FALSE)
  phase <- .omopSummarySpecScalar(spec$phase %||% "histogram", "phase")
  if (!phase %in% c("histogram", "range") ||
      (phase == "range" && statistic != "numeric_histogram"))
    stop("Invalid summary phase.", call. = FALSE)
  settings <- .omopDisclosureSettings()
  floor <- max(settings$nfilter_subset, settings$nfilter_tab)
  variable <- if (!statistic %in% c("count", "record_count"))
    .omopSummaryColumn(x, spec$variable, "variable") else NULL
  order_by <- .omopSummaryColumn(x, spec$order_by, "order_by", required = FALSE)
  if (!is.null(variable)) .omopDateRelease(x[[variable]],
    .omopFrameDateGrain(x, variable), statistic)
  keep <- !is.na(x[[key]])
  x <- x[keep, , drop = FALSE]
  token <- as.character(x[[key]])
  if (any(!nzchar(token))) stop("Invalid person key.", call. = FALSE)
  people <- length(unique(token))
  if (people < floor && !(people == 0L && statistic %in% c("count", "record_count")))
    stop("Disclosive: insufficient distinct persons.", call. = FALSE)
  reducer <- .omopSummarySpecScalar(spec$reducer %||% switch(statistic,
    categorical_histogram = "presence", numeric_histogram = "mean",
    mean = "mean", quantiles = "mean", range = "mean", binary_rate = "any", "any"), "reducer")
  order_value <- .omopSummaryOrderVector(x, order_by)
  if (reducer %in% c("first", "last") && is.null(order_value))
    stop("first/last reducers require order_by.", call. = FALSE)
  if (!is.null(variable)) values <- x[[variable]]
  if (statistic %in% c("numeric_histogram", "mean", "quantiles", "range")) {
    numeric <- .omopSummaryNumericValues(values)
    values <- numeric$value
  }
  unit <- "record"
  counts <- c("count", "n_persons")
  if (statistic %in% c("count", "record_count")) {
    out <- data.frame(count = if (statistic == "count") people else nrow(x), n_persons = people)
  } else if (statistic == "binary_rate") {
    if (!reducer %in% c("any", "all", "first", "last"))
      stop("Unsupported binary reducer.", call. = FALSE)
    positive <- as.character(.omopSummarySpecAtomic(spec$positive, "positive"))
    if (!length(positive)) stop("positive must name at least one value.", call. = FALSE)
    denominator <- .omopSummarySpecScalar(spec$denominator %||% "all_persons", "denominator")
    if (!denominator %in% c("all_persons", "nonmissing")) stop("Invalid denominator.", call. = FALSE)
    groups <- .omopSummaryOrderedGroups(token)
    status <- vapply(groups, function(i) {
      usable <- i[!is.na(values[i])]
      if (!length(usable)) return(NA)
      if (reducer %in% c("first", "last")) {
        j <- .omopSummaryPickIndex(i, values, order_value, reducer == "last")
        if (!length(j)) return(NA)
        return(as.character(values[j]) %in% positive)
      }
      if (reducer == "all") all(as.character(values[usable]) %in% positive) else
        any(as.character(values[usable]) %in% positive)
    }, logical(1))
    n <- if (denominator == "all_persons") people else sum(!is.na(status))
    yes <- sum(status, na.rm = TRUE)
    out <- data.frame(numerator = yes, denominator = n, n_persons = n, rate = NA_real_)
    # Both binary cells must be supported. No denominator may reveal a small complement.
    out <- .omopCountRelations(out, .omopCoreCountContracts()$omopTableSummaryDS.binary_rate)
    if (!.omopNonzeroSupport(yes, floor)) out <- out[FALSE, , drop = FALSE]
    counts <- c("numerator", "denominator", "n_persons")
  } else if (statistic == "distinct") {
    pairs <- unique(data.frame(person = token, value = as.character(values)))
    pairs <- pairs[!is.na(pairs$value), , drop = FALSE]
    support <- table(pairs$value)
    # Count only categories with releasable person support, never rare labels.
    out <- data.frame(count = length(support), n_persons = people)
    # Category cardinality is a dimension, not a count of persons or records.
    counts <- "n_persons"
    if (any(!.omopNonzeroSupport(as.numeric(support), floor))) out <- out[FALSE, , drop = FALSE]
  } else {
    valid <- if (statistic == "categorical_histogram") c("presence", "records", "mode", "first", "last") else
      c("mean", "median", "min", "max", "first", "last", "records")
    if (!reducer %in% valid || (statistic %in% c("mean", "quantiles", "range") && reducer == "records"))
      stop("Unsupported longitudinal reducer.", call. = FALSE)
    if (!reducer %in% c("records", "presence")) {
      reduced <- .omopSummaryReduceOne(token, values, reducer, order_value)
      values <- reduced$value
      token <- reduced$person
    }
    if (statistic == "range") {
      if (numeric$type %in% c("date", "datetime_utc"))
        stop("Closed: extreme dates cannot be released.", call. = FALSE)
      out <- data.frame(minimum = NA_real_, maximum = NA_real_,
        count = sum(is.finite(values)), n_persons = length(unique(token[is.finite(values)])))
      if (out$n_persons < floor) return(out[FALSE, ])
      limits <- .omopDsBaseRange(values)
      out$minimum <- limits[1L]; out$maximum <- limits[2L]
      return(out)
    } else if (statistic == "quantiles") {
      if (numeric$type %in% c("date", "datetime_utc"))
        stop("Closed: exact date quantiles cannot be released.", call. = FALSE)
      probs <- .omopSummarySpecAtomic(spec$probs %||% .omopDsBaseProbabilities(), "probs")
      q <- .omopDsBaseQuantiles(values, probs)
      out <- data.frame(probability = probs, value = q,
        count = sum(is.finite(values)), n_persons = length(unique(token[is.finite(values)])))
      if (anyNA(q) || !.omopNonzeroSupport(out$n_persons[1L], floor)) out <- out[FALSE, ]
      return(out)
    } else if (statistic == "mean") {
      if (!is.null(spec$lower) || !is.null(spec$upper)) {
        lower <- .omopSummarySpecNumber(spec$lower, "lower")
        upper <- .omopSummarySpecNumber(spec$upper, "upper")
        if (lower >= upper) stop("lower must be below upper.", call. = FALSE)
        values <- pmax(lower, pmin(upper, values))
      }
      finite <- is.finite(values)
      out <- data.frame(count = sum(finite), n_persons = length(unique(token[finite])),
                        mean = mean(values[finite]), sd = stats::sd(values[finite]))
      unit <- "dist"
    } else {
      if (statistic == "categorical_histogram") {
        levels <- as.character(.omopSummarySpecAtomic(spec$levels, "levels"))
        if (!length(levels) || anyDuplicated(levels) || any(!nzchar(levels)) ||
            length(levels) > settings$nfilter_levels_max)
          stop("Invalid levels or nfilter.levels.max exceeded.", call. = FALSE)
        labels <- levels
        cell <- match(as.character(values), levels)
      } else {
        if (numeric$type == "number" && reducer != "records") {
          if (phase == "range") {
            method <- match.arg(.omopSummarySpecScalar(spec$method %||% "smallCellsRule", "method"),
              c("smallCellsRule", "deterministic", "probabilistic"))
            usable <- values[is.finite(values)]
            if (length(usable) < floor) return(data.frame(lower = numeric(), upper = numeric()))
            limits <- .omopDsBaseCall("histogramDS1", usable,
              match(method, c("smallCellsRule", "deterministic", "probabilistic")),
              .omopSummarySpecScalar(spec$k %||% 3L, "k"),
              .omopSummarySpecScalar(spec$noise %||% .25, "noise"))
            return(data.frame(lower = limits[1L], upper = limits[2L]))
          }
          hist <- .omopDsBaseHistogram(values,
            bins = .omopSummarySpecScalar(spec$bins %||% 10L, "bins"),
            breaks = .omopSummarySpecAtomic(spec$breaks, "breaks", required = FALSE),
            method = .omopSummarySpecScalar(spec$method %||% "smallCellsRule", "method"),
            k = .omopSummarySpecScalar(spec$k %||% 3L, "k"),
            noise = .omopSummarySpecScalar(spec$noise %||% .25, "noise"),
            shared_range = .omopSummarySpecAtomic(spec$shared_range, "shared_range", required = FALSE))
          return(data.frame(level = paste0("[", hist$bin_start, ", ", hist$bin_end, "]"),
            bin_start = hist$bin_start, bin_end = hist$bin_end,
            count = hist$count, n_persons = hist$count))
        }
        if (phase == "range") stop("Closed: histogram range requires numeric person values.", call. = FALSE)
        if (!is.null(spec$method) && spec$method != "smallCellsRule")
          stop("Date and record histograms require smallCellsRule.", call. = FALSE)
        breaks <- .omopSummaryBreaks(spec$breaks, numeric$type,
                                     list(max_levels = settings$max_temporal_bins))
        cell <- cut(values, breaks$numeric, labels = FALSE, include.lowest = FALSE, right = FALSE)
        labels <- paste0("[", head(breaks$public, -1), ", ", tail(breaks$public, -1), ")")
      }
      if (length(labels) > settings$nfilter_levels_density * length(unique(token)))
        stop("Histogram levels exceed nfilter.levels.density.", call. = FALSE)
      hidden <- length(unique(token[is.na(cell) & !is.na(values)]))
      if (hidden > 0 && hidden < floor) {
        empty <- data.frame(level = character(), count = numeric(), n_persons = numeric())
        if (statistic == "numeric_histogram") {
          empty$bin_start <- breaks$public[FALSE]
          empty$bin_end <- breaks$public[FALSE]
        }
        return(empty)
      }
      pairs <- data.frame(person = token, cell = cell)
      if (reducer == "presence") pairs <- unique(pairs)
      out <- data.frame(level = labels,
        count = vapply(seq_along(labels), function(i) sum(pairs$cell == i, na.rm = TRUE), numeric(1)),
        n_persons = vapply(seq_along(labels), function(i)
          length(unique(pairs$person[!is.na(pairs$cell) & pairs$cell == i])), integer(1)))
    }
  }
  if (statistic == "numeric_histogram") {
    out$bin_start <- head(breaks$public, -1L)
    out$bin_end <- tail(breaks$public, -1L)
  }
  out <- .omopWholeTable(out, .omopNonzeroSupport(out$n_persons, floor))
  entry <- list(name = "typed.summary", meta = list(), disclosure = list(
    unit = unit, count_cols = counts, person_id_col = "n_persons",
    dist_count_col = if (statistic == "distinct") "n_persons" else c("count", "n_persons"), summary_cols = c("mean", "sd")))
  entry$disclosure$partitions <- if (statistic == "binary_rate") list(c("denominator", "numerator")) else list()
  entry$disclosure$statistic_cols <- c("mean", "sd", "bin_start", "bin_end",
    if (statistic == "distinct") "count")
  entry$disclosure$ratio_cols <- if (statistic == "binary_rate") "rate" else character()
  entry$disclosure$independent_counts <- if (statistic != "binary_rate")
    "Record/category totals and their distinct-person support have different units." else NULL
  out <- .omopAnalysisGate(NULL, out, entry)
  if (statistic == "binary_rate") out$rate <- out$numerator / out$denominator
  rownames(out) <- NULL
  out
}
