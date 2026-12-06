# Native private survival controls used by the public OHDSI definition adapter.
# Normalizes scientific time-at-risk definitions without reading patient data.

.survivalIndexObservationBlocks <- function(roster) {
  lapply(seq_len(nrow(roster)), function(i) data.frame(
    start = as.Date(roster$op_start[[i]]), end = as.Date(roster$op_end[[i]])))
}

.survivalApplyRiskControls <- function(entry, exit, eligible, roster, opts) {
  maximum <- opts[["max_days_at_risk"]]
  if (!is.null(maximum)) {
    limit <- entry + as.numeric(maximum) - 1
    at <- !is.na(limit) & (is.na(exit) | limit < exit)
    exit[at] <- limit[at]
  }
  next_window <- opts[["next_risk_window"]] %||% "none"
  if (!identical(next_window, "none")) {
    ids <- which(eligible & !is.na(entry))
    # CohortMethod 6.0.3 sorts by relative riskStart, stably within each
    # person's input rows. The native roster has a stable cohort_row_id order.
    coordinate <- if (identical(next_window, "start_offset")) {
      as.numeric(entry - as.Date(roster$cohort_start_date))
    } else as.numeric(entry)
    ids <- ids[order(as.character(roster$person_id[ids]), coordinate[ids], ids,
                     method = "radix")]
    if (length(ids) > 1L) {
      prev <- ids[-length(ids)]; following <- ids[-1L]
      overlap <- as.character(roster$person_id[prev]) == as.character(roster$person_id[following]) &
        !is.na(exit[prev]) & exit[prev] >= entry[following]
      if (any(overlap)) {
        exit[prev[overlap]] <- entry[following[overlap]] - 1L
        # Upstream drops reversed windows after an overlap correction,
        # including when minDaysAtRisk = 0 disables the subsequent filter.
        eligible <- eligible & !is.na(exit) & exit >= entry
      }
    }
  }
  minimum <- opts[["min_days_at_risk"]] %||% 1L
  eligible <- eligible & !is.na(entry) & !is.na(exit)
  if (minimum != 0L) eligible <- eligible & as.numeric(exit - entry) + 1 >= minimum
  eligible[is.na(eligible)] <- FALSE
  list(entry = entry, exit = exit, eligible = eligible)
}

.survivalPriorWindowHit <- function(ctx, cons, src, window, name, field, roster,
                                     observation_anchor) {
  stream <- .reduceStream(ctx, cons, src, window, name)
  rows <- .reduceStreamRows(ctx, cons, stream, window, field)$rows
  i <- match(as.character(rows$row_key), as.character(roster$cohort_row_id))
  keep <- !is.na(i)
  if (identical(observation_anchor, "index")) {
    keep <- keep & rows$start_date >= as.Date(roster$op_start[i]) &
      rows$start_date <= as.Date(roster$op_end[i])
  }
  seq_len(nrow(roster)) %in% i[which(keep)]
}
