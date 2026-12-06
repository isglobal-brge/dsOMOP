# DataSHIELD disclosure primitives. These use dsBase's implementation and
# options; there is no separate release policy or administrator bypass.
.omopDsBaseCall <- function(fun, ...) {
  defaults <- list(nfilter.tab = 3, nfilter.subset = 3, nfilter.glm = 0.33,
    nfilter.string = 80, nfilter.stringShort = 20, nfilter.kNN = 3,
    nfilter.levels.max = 40, nfilter.levels.density = 0.33, nfilter.noise = 0.25)
  missing <- names(defaults)[vapply(names(defaults), function(n)
    is.null(getOption(n)) && is.null(getOption(paste0("default.", n))), logical(1))]
  old <- options(defaults[missing])
  on.exit(options(old), add = TRUE)
  implementation <- switch(fun,
    quantileMeanDS = dsBase::quantileMeanDS, histogramDS1 = dsBase::histogramDS1,
    histogramDS2 = dsBase::histogramDS2, rangeDS = dsBase::rangeDS,
    stop("Unknown dsBase disclosure method.", call. = FALSE))
  do.call(implementation, list(...))
}

.omopDsBaseProbabilities <- function() c(.05, .1, .25, .5, .75, .9, .95)

.omopDsBaseQuantiles <- function(x, probs = .omopDsBaseProbabilities()) {
  if (!is.numeric(probs) || !length(probs) || anyNA(probs) ||
      anyDuplicated(probs) || any(!probs %in% .omopDsBaseProbabilities()))
    stop("Closed: only the fixed dsBase quantileMeanDS probabilities are releasable.", call. = FALSE)
  x <- as.numeric(x)
  x <- x[is.finite(x)]
  q <- .omopDsBaseCall("quantileMeanDS", x)
  if (length(q) != 8L) return(rep(NA_real_, length(probs)))
  unname(q[match(probs, .omopDsBaseProbabilities())])
}

.omopDsBaseRange <- function(x) {
  x <- as.numeric(x)
  x <- x[is.finite(x)]
  .assertMinPersons(n_persons = length(x))
  if (length(x) < .omopDisclosureSettings()$nfilter_tab)
    return(c(NA_real_, NA_real_))
  .omopDsBaseCall("rangeDS", x)
}

.omopDsBaseHistogram <- function(x, bins = 10L, breaks = NULL,
    method = "smallCellsRule", k = 3L, noise = 0.25, shared_range = NULL) {
  method <- match.arg(method, c("smallCellsRule", "deterministic", "probabilistic"))
  x <- as.numeric(x)
  x <- x[is.finite(x)]
  empty <- data.frame(bin_start = numeric(), bin_end = numeric(), count = numeric())
  if (!length(x)) return(empty)
  .assertMinPersons(n_persons = length(x))
  settings <- .omopDisclosureSettings()
  if (!is.null(breaks) && !is.null(shared_range))
    stop("Supply either public breaks or a shared histogram range.", call. = FALSE)
  if (!is.null(shared_range) && (!is.numeric(shared_range) || length(shared_range) != 2L ||
      any(!is.finite(shared_range)) || shared_range[1L] >= shared_range[2L]))
    stop("Invalid shared histogram range.", call. = FALSE)
  if (!is.null(breaks)) {
    if (method != "smallCellsRule")
      stop("Custom breaks require method='smallCellsRule'.", call. = FALSE)
    if (!is.numeric(breaks) || length(breaks) < 2L || any(!is.finite(breaks)) ||
        any(diff(breaks) <= 0)) stop("Invalid histogram breaks.", call. = FALSE)
    bins <- length(breaks) - 1L
    if (bins > settings$nfilter_levels_density * length(x))
      stop("Number of breaks exceeds nfilter.levels.density.", call. = FALSE)
    # A public cut followed by tableDS's non-zero small-cell rule. Account for
    # out-of-range values before omitting them from the requested histogram.
    outside <- c(sum(x < breaks[1L]), sum(x > utils::tail(breaks, 1L)))
    if (any(outside > 0 & outside < settings$nfilter_tab)) return(empty)
    inside <- x >= breaks[1L] & x <= utils::tail(breaks, 1L)
    h <- if (any(inside)) graphics::hist(x[inside], breaks = breaks, plot = FALSE) else
      list(breaks = breaks, counts = numeric(length(breaks) - 1L))
    invalid <- any(h$counts > 0 & h$counts < settings$nfilter_tab)
  } else {
    indicator <- match(method, c("smallCellsRule", "deterministic", "probabilistic"))
    if (!is.numeric(bins) || length(bins) != 1L || !is.finite(bins) ||
        bins < 1L || bins != floor(bins)) stop("bins must be a positive integer.", call. = FALSE)
    # dsBase owns neighbour validation, masking, and datashield.seed handling.
    range <- shared_range %||% .omopDsBaseCall("histogramDS1", x, indicator, k, noise)
    if (!is.numeric(range) || length(range) != 2L ||
        any(!is.finite(range)) || range[1L] >= range[2L]) return(empty)
    result <- .omopDsBaseCall("histogramDS2", x, bins, range[1L], range[2L], indicator, k, noise)
    h <- result$histobject
    invalid <- result$invalidcells > 0L
  }
  # David's whole-table rule replaces dsBase's display of individual masked
  # histogram cells. No surviving bins or margins can expose a hidden cell.
  if (invalid) return(empty)
  data.frame(bin_start = head(h$breaks, -1L), bin_end = tail(h$breaks, -1L),
             count = as.numeric(h$counts))
}

.omopWholeTable <- function(df, safe) {
  if (length(safe) != nrow(df) || anyNA(safe) || !all(safe))
    return(df[FALSE, , drop = FALSE])
  df
}

.omopNonzeroSupport <- function(x, threshold) {
  is.finite(x) & x >= 0 & (x == 0 | x >= threshold)
}

.omopDsBaseGroupedSummary <- function(x, keys = character()) {
  fields <- c(keys, "n_persons", "count_value", .OMOP_DIST_FIELDS)
  empty <- as.data.frame(stats::setNames(lapply(fields, function(n)
    if (n %in% keys) character() else numeric()), fields))
  if (!nrow(x)) return(empty)
  group <- if (length(keys)) vapply(seq_len(nrow(x)), function(i)
    .dsomopFrame(as.list(x[i, keys, drop = FALSE])), "") else rep("all", nrow(x))
  parts <- lapply(split(seq_len(nrow(x)), group), function(i) {
    values <- as.numeric(x$value[i])
    usable <- is.finite(values)
    values <- values[usable]
    q <- .omopDsBaseQuantiles(values, c(.5, .1, .25, .75, .9))
    out <- x[i[1L], keys, drop = FALSE]
    out$n_persons <- length(unique(x$person_id[i][usable]))
    out$count_value <- length(values)
    out$avg_value <- if (length(values)) mean(values) else NA_real_
    out$stdev_value <- stats::sd(values)
    for (j in seq_along(q)) out[[.OMOP_DIST_FIELDS[j + 2L]]] <- q[j]
    out
  })
  out <- do.call(rbind, parts)
  rownames(out) <- NULL
  out[, fields, drop = FALSE]
}
