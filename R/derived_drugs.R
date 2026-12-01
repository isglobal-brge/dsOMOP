# Private clinical derivations. No kernel in this file is a release method.

.derivedDate <- function(x) {
  if (inherits(x, "Date")) return(x)
  if (is.numeric(x)) return(as.Date(x, origin = "1970-01-01"))
  # Invalid CDM dates are missing dates, independently of row/chunk order.
  # Format guessing can throw only when the first nonmissing value is invalid.
  as.Date(as.character(x), format = "%Y-%m-%d")
}

.derivedUnits <- function(code) {
  # UCUM codes, not translated concept names. Never infer a mass from percent
  # or a time-dependent delivery rate.
  scale <- c(kg = 1e6, g = 1000, mg = 1, ug = .001, mcg = .001,
             ng = 1e-6, L = 1000, l = 1000, mL = 1, ml = 1, uL = .001,
             `[iU]` = 1, IU = 1, `[IU]` = 1, mmol = 1, mol = 1000)
  unit <- c(rep("mg", 6), rep("mL", 5), rep("IU", 3), rep("mmol", 2))
  names(unit) <- names(scale)
  data.frame(unit = unname(unit[code]), scale = unname(scale[code]))
}

.derivedDrugIntervals <- function(x, start_date = NULL, end_date = NULL) {
  x$start <- .derivedDate(x$drug_exposure_start_date)
  x$end <- .derivedDate(x$drug_exposure_end_date)
  supply <- as.numeric(x$days_supply)
  supplied <- is.finite(supply) & supply > 0 & supply == floor(supply)
  fill <- is.na(x$end) & supplied
  x$end[fill] <- x$start[fill] + supply[fill] - 1
  x$duration_known <- !is.na(x$end) & !is.na(x$start) & x$end >= x$start
  x$duration <- as.numeric(x$end - x$start) + 1
  x$end[is.na(x$end)] <- x$start[is.na(x$end)]
  x <- x[!is.na(x$start) & !is.na(x$end) & x$end >= x$start, , drop = FALSE]
  x$lo <- x$start
  x$hi <- x$end
  if (!is.null(start_date)) x$lo <- pmax(x$lo, as.Date(start_date))
  if (!is.null(end_date)) x$hi <- pmin(x$hi, as.Date(end_date))
  x[x$lo <= x$hi, , drop = FALSE]
}

.derivedUnionDays <- function(lo, hi, gap = 0L) {
  if (!length(lo)) return(0)
  o <- order(lo, hi)
  lo <- as.numeric(lo[o]); hi <- as.numeric(hi[o])
  total <- 0; a <- lo[1L]; b <- hi[1L]
  for (i in seq_along(lo)[-1L]) {
    if (lo[i] <= b + gap + 1) b <- max(b, hi[i]) else {
      total <- total + b - a + 1; a <- lo[i]; b <- hi[i]
    }
  }
  total + b - a + 1
}

.derivedDddReference <- function(x) {
  cols <- c("ingredient_concept_id", "route_concept_id", "ddd", "unit")
  if (is.null(x)) return(NULL)
  if (!is.data.frame(x)) {
    if (!is.list(x) || !length(x)) stop("DDD reference must contain rows.", call. = FALSE)
    x <- tryCatch(do.call(rbind, lapply(x, as.data.frame)), error = function(e) NULL)
  }
  if (!is.data.frame(x) || !setequal(names(x), cols) || !nrow(x)) {
    stop("DDD reference columns: ingredient_concept_id, route_concept_id, ddd, unit.", call. = FALSE)
  }
  for (col in cols[1:3]) {
    if (!is.numeric(x[[col]]) || any(!is.finite(x[[col]])))
      stop("DDD reference identifiers and amounts must be finite numbers.", call. = FALSE)
  }
  if (any(x$ddd <= 0) || any(x$ingredient_concept_id <= 0) ||
      any(x$route_concept_id < 0) || any(x$ingredient_concept_id != floor(x$ingredient_concept_id)) ||
      any(x$route_concept_id != floor(x$route_concept_id)) ||
      any(x$ingredient_concept_id > .Machine$integer.max) || any(x$route_concept_id > .Machine$integer.max) ||
      anyNA(x$unit) || any(!x$unit %in% c("mg", "g", "ug", "mL", "L", "IU", "mmol", "mol")) ||
      anyDuplicated(x[c("ingredient_concept_id", "route_concept_id")])) {
    stop("DDD reference needs positive amounts, supported units and unique ingredient/route keys.", call. = FALSE)
  }
  u <- .derivedUnits(as.character(x$unit))
  x$ddd <- x$ddd * u$scale; x$unit <- u$unit
  x[cols]
}

.derivedDose <- function(exposures, strengths, units, start_date = NULL,
                         end_date = NULL, ddd_reference = NULL,
                         quantity_unit = "omop") {
  ref <- .derivedDddReference(ddd_reference)
  x <- .derivedDrugIntervals(exposures, start_date, end_date)
  empty <- data.frame(person_id = exposures$person_id[FALSE], ingredient_concept_id = integer(),
    unit = character(), cumulative_dose = numeric(), exposed_days = numeric(),
    average_daily_dose = numeric(), cumulative_ddd = numeric(), average_daily_ddd = numeric())
  if (!nrow(x)) return(empty)
  s <- unique(strengths)
  # Conflicting strength rows are unknown, never an arbitrary first value or
  # a many-to-many sum. Exact duplicate vocabulary rows are harmless.
  key <- paste(s$drug_concept_id, s$ingredient_concept_id)
  ambiguous <- duplicated(key) | duplicated(key, fromLast = TRUE)
  s$ambiguous <- ambiguous
  s <- s[!duplicated(key), , drop = FALSE]
  x <- merge(x, s, by = "drug_concept_id", all.x = TRUE, sort = FALSE)
  code <- function(id) as.character(units$concept_code[match(id, units$concept_id)])
  amount <- !is.na(x$amount_value)
  strength <- ifelse(amount, x$amount_value, x$numerator_value)
  u <- .derivedUnits(code(ifelse(amount, x$amount_unit_concept_id, x$numerator_unit_concept_id)))
  denominator <- code(x$denominator_unit_concept_id)
  quantified <- !is.na(x$denominator_value) & x$denominator_value > 0
  multiplier <- rep(1, nrow(x))
  concentration <- !amount & !quantified
  du <- .derivedUnits(denominator)
  # OMOP quantity is pieces for quantified products; otherwise mL or g for
  # divisible products. numerator_value already describes a quantified pack.
  multiplier[concentration & du$unit %in% "mg"] <- 1000 / du$scale[concentration & du$unit %in% "mg"]
  multiplier[concentration & du$unit %in% "mL"] <- 1 / du$scale[concentration & du$unit %in% "mL"]
  allowed_denominator <- is.na(denominator) | denominator %in% c("{actuat}", "{tbl}", "{dose}", "1") |
    du$unit %in% c("mg", "mL")
  if (!identical(quantity_unit, "omop")) {
    qu <- .derivedUnits(quantity_unit)
    multiplier[!amount] <- qu$scale / du$scale[!amount] /
      ifelse(quantified[!amount], x$denominator_value[!amount], 1)
    allowed_denominator[!amount] <- !is.na(du$unit[!amount]) & du$unit[!amount] == qu$unit
    allowed_denominator[amount] <- FALSE
  }
  dose <- x$quantity * strength * u$scale * multiplier
  bad <- is.na(x$ambiguous) | x$ambiguous | !is.finite(x$quantity) | x$quantity < 0 |
    !is.finite(strength) | strength < 0 | is.na(u$unit) | (!amount & !allowed_denominator)
  dose[bad | !is.finite(dose)] <- NA_real_
  clipped <- x$lo != x$start | x$hi != x$end
  dose[clipped] <- dose[clipped] * as.numeric(x$hi[clipped] - x$lo[clipped] + 1) / x$duration[clipped]
  x$dose <- dose; x$unit <- u$unit
  x$ddd <- NA_real_
  if (!is.null(ref)) {
    m <- match(paste(x$ingredient_concept_id, x$route_concept_id),
               paste(ref$ingredient_concept_id, ref$route_concept_id))
    ok <- !is.na(m) & !is.na(x$unit) & x$unit == ref$unit[m]
    x$ddd[which(ok)] <- dose[which(ok)] / ref$ddd[m[which(ok)]]
  }
  # The missing-ingredient group is explicit (NA), with unknown dose.
  groups <- split(seq_len(nrow(x)), paste(x$person_id, x$ingredient_concept_id))
  out <- lapply(groups, function(i) {
    z <- x[i, , drop = FALSE]
    compatible <- length(unique(z$unit)) == 1L && !anyNA(z$unit)
    total <- if (compatible) sum(z$dose) else NA_real_
    days <- if (all(z$duration_known)) .derivedUnionDays(z$lo, z$hi) else NA_real_
    ddd <- sum(z$ddd)
    data.frame(person_id = z$person_id[1L], ingredient_concept_id = z$ingredient_concept_id[1L],
      unit = if (compatible) z$unit[1L] else NA_character_, cumulative_dose = total,
      exposed_days = days, average_daily_dose = total / days,
      cumulative_ddd = ddd, average_daily_ddd = ddd / days)
  })
  out <- do.call(rbind, out); rownames(out) <- NULL; out
}

.derivedPolypharmacy <- function(exposures, mapping, persons, start_date = NULL, end_date = NULL) {
  x <- .derivedDrugIntervals(exposures, start_date, end_date)
  x <- merge(x, unique(mapping), by.x = "drug_concept_id", by.y = "descendant_concept_id")
  x <- unique(x[!is.na(x$group_id), c("person_id", "group_id"), drop = FALSE])
  counts <- table(as.character(x$person_id))
  n <- as.integer(counts[match(as.character(persons), names(counts))]); n[is.na(n)] <- 0L
  data.frame(person_id = persons, n_treatments = n,
    polypharmacy = cut(n, c(-Inf, 4, 9, Inf), labels = c("0-4", "5-9", "10+"), right = TRUE))
}

.derivedPathSequences <- function(exposures, mapping, start_date = NULL,
                                  end_date = NULL, gap_days = 0L) {
  x <- .derivedDrugIntervals(exposures, start_date, end_date)
  x <- merge(x, unique(mapping), by.x = "drug_concept_id", by.y = "descendant_concept_id")
  x <- x[!is.na(x$group_id), , drop = FALSE]
  paths <- lapply(split(x, as.character(x$person_id)), function(z) {
    eras <- lapply(split(z, as.character(z$group_id)), function(a) {
      a <- a[order(a$lo, a$hi), , drop = FALSE]
      starts <- as.numeric(a$lo); ends <- as.numeric(a$hi)
      groups <- cumsum(c(TRUE, starts[-1L] > cummax(ends)[-length(ends)] + gap_days + 1))
      do.call(rbind, lapply(split(seq_len(nrow(a)), groups), function(i) {
        data.frame(lo = min(starts[i]), hi = max(ends[i]), group_id = as.character(a$group_id[i[1L]]))
      }))
    })
    e <- do.call(rbind, eras)
    boundaries <- sort(unique(c(e$lo, e$hi + 1)))
    labels <- vapply(head(boundaries, -1L), function(day) {
      active <- sort(unique(e$group_id[e$lo <= day & e$hi >= day]))
      if (!length(active)) "gap" else paste(active, collapse = "+")
    }, "")
    labels <- labels[c(TRUE, labels[-1L] != labels[-length(labels)])]
    paste(labels, collapse = " > ")
  })
  if (!length(paths)) character() else unlist(paths, use.names = TRUE)
}

.derivedPathCounts <- function(paths) {
  # Every element represents ONE distinct person. Labels of rare complete
  # sequences never reach the released frame, including as attributes/names.
  if (!length(paths)) return(data.frame(pathway = character(), person_count = numeric()))
  count <- table(unname(paths))
  threshold <- .omopDisclosureSettings()$nfilter_tab
  small <- count < threshold
  out <- data.frame(pathway = names(count)[!small], person_count = as.numeric(count[!small]))
  other <- sum(count[small])
  if (other >= threshold) out <- rbind(out, data.frame(pathway = "other", person_count = other))
  out <- out[order(out$pathway), , drop = FALSE]; rownames(out) <- NULL; out
}
