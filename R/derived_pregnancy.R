# Changed adaptation of PregnancyIdentifier HIP.R / initPregnancies.R,
# commit 47666d6043b483dc12cfe45a7d051f391a3c594d. The database stages have been
# rewritten as private, in-memory kernels. See inst/derived/pregnancy_hip_SOURCE.md.
#
# Copyright (c) 2024 Louisa Smith
# Permission is hereby granted, free of charge, to any person obtaining a copy
# of this software and associated documentation files (the "Software"), to deal
# in the Software without restriction, including without limitation the rights
# to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
# copies of the Software, and to permit persons to whom the Software is
# furnished to do so, subject to the following conditions:
#
# The above copyright notice and this permission notice shall be included in all
# copies or substantial portions of the Software.
#
# THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
# IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
# FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
# AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
# LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
# OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
# SOFTWARE.

.derivedPregnancyReference <- function(name) {
  utils::read.csv(system.file("derived", paste0("pregnancy_hip_", name, ".csv"),
                             package = "dsOMOP", mustWork = TRUE),
                  stringsAsFactors = FALSE)
}

.derivedPregnancyConcepts <- function() .derivedPregnancyReference("concepts")

.derivedPregnancyDate <- function(x) {
  if (inherits(x, "Date")) return(x)
  if (inherits(x, "POSIXt")) return(as.Date(x, tz = "UTC"))
  if (is.numeric(x)) return(as.Date(x, origin = "1970-01-01"))
  suppressWarnings(as.Date(as.character(x), format = "%Y-%m-%d"))
}

.derivedPregnancyEmpty <- function(person_id = character()) {
  data.frame(person_id = person_id[FALSE], episode_start = as.Date(character()),
             episode_end = as.Date(character()), outcome = character(),
             episode_id = integer(), stringsAsFactors = FALSE)
}

.derivedPregnancyAgeBounds <- function(age_bounds) {
  if (!is.numeric(age_bounds) || length(age_bounds) != 2L ||
      anyNA(age_bounds) || any(!is.finite(age_bounds)) ||
      any(age_bounds != floor(age_bounds)) || age_bounds[1L] < 0 ||
      age_bounds[2L] < age_bounds[1L]) {
    stop("HIP age bounds must be two ordered non-negative whole ages.", call. = FALSE)
  }
  age_bounds
}

.derivedPregnancyEligible <- function(events, persons, age_bounds) {
  need <- c("person_id", "gender_concept_id", "year_of_birth")
  if (!is.data.frame(persons) || !all(need %in% names(persons)) ||
      anyDuplicated(persons$person_id)) {
    stop("HIP persons need unique person_id, gender_concept_id and year_of_birth.",
         call. = FALSE)
  }
  p <- match(as.character(events$person_id), as.character(persons$person_id))
  dob_part <- function(name, default = NA_real_) {
    if (!name %in% names(persons)) return(rep(default, nrow(events)))
    x <- suppressWarnings(as.numeric(persons[[name]][p]))
    if (!is.na(default)) x[is.na(x)] <- default
    x
  }
  year <- dob_part("year_of_birth")
  month <- dob_part("month_of_birth", 1)
  day <- dob_part("day_of_birth", 1)
  dob <- .derivedPregnancyDate(sprintf("%04.0f-%02.0f-%02.0f", year, month, day))
  age <- as.numeric(events$event_date - dob) / 365.25
  keep <- !is.na(p) & !is.na(age) & persons$gender_concept_id[p] == 8532 &
    age >= age_bounds[1L] & age < age_bounds[2L] + 1
  events[which(keep), , drop = FALSE]
}

#' Infer HIP pregnancy episodes in server memory
#'
#' Implements the outcome and gestation stages of the Hierarchy-based Inference
#' of Pregnancy (HIP) algorithm. The maintained, licensed implementation is
#' pinned to PregnancyIdentifier commit
#' \code{47666d6043b483dc12cfe45a7d051f391a3c594d}. This is HIP alone, without the
#' separate PPS and ESD algorithms. No records, counts or intermediate files are
#' released by this kernel.
#'
#' Outcome visits follow LB, SB, ECT, AB/SA, DELIV priority and the directional
#' Matcho spacing rules. Start dates use outcome-specific maximum terms unless
#' gestational-age trajectories support a different start. Gestation sequences
#' split at non-increasing weeks separated by at least 70 days, or an increasing
#' week value whose elapsed time exceeds its increase by at least 28 days.
#' Inconsistent outcomes become PREG. Overlaps use the preceding outcome's
#' retry interval. See the shipped \code{derived/pregnancy_hip_SOURCE.md} for
#' reference provenance and deterministic tie handling.
#'
#' @param events Private data frame with \code{person_id}, \code{concept_id},
#'   \code{event_date}, and optional \code{value_as_number} (gestational weeks
#'   for gestational-age measurement concepts). Unmapped concepts are ignored.
#' @param persons Optional private OMOP person frame. If provided, only records
#'   for gender concept 8532 within \code{age_bounds} at the event date are used.
#'   Missing birth month/day become 1. NULL means records are already eligible;
#'   the CDM reader always supplies the person frame.
#' @param concepts Definition frame with unique \code{concept_id},
#'   \code{category} (LB, SB, ECT, AB, SA, DELIV, PREG), and \code{gest_value}
#'   (weeks or NA). Defaults to the pinned upstream enumerated concept set.
#' @param include_gestation_only Include unmatched gestation-only PREG episodes.
#'   FALSE defaults to outcome-anchored episodes; inconsistent outcome anchors
#'   may still be reclassified to PREG.
#' @param age_bounds Inclusive whole-year bounds; default 15 to 55. Age is
#'   elapsed days divided by 365.25, as in the maintained HIP initialization.
#' @return Private frame with person_id, episode_start, episode_end, outcome,
#'   and within-person episode_id. Dates and identifiers stay on the server.
#' @references Jones et al. (2023), doi:10.1093/jamiaopen/ooad067.
#'   Matcho et al. (2018), doi:10.1371/journal.pone.0192033.
#'   \url{https://darwin-eu.github.io/PregnancyIdentifier/articles/hip.html}
#' @examples
#' # Synthetic records: 30 gestational weeks on day 210, birth on day 280.
#' # The inferred pregnancy starts on day 0 and ends on day 280.
#' defs <- data.frame(concept_id = c(1L, 2L), category = c("LB", "PREG"),
#'                    gest_value = c(NA_real_, 30))
#' ev <- data.frame(person_id = 1L, concept_id = c(2L, 1L),
#'                  event_date = as.Date("2020-01-01") + c(210L, 280L))
#' ep <- dsOMOP:::.derivedPregnancyEpisodes(ev, concepts = defs)
#' stopifnot(ep$episode_start == as.Date("2020-01-01"), ep$outcome == "LB")
#' @keywords internal
.derivedPregnancyEpisodes <- function(events, persons = NULL,
                                      concepts = .derivedPregnancyConcepts(),
                                      include_gestation_only = FALSE,
                                      age_bounds = c(15, 55)) {
  age_bounds <- .derivedPregnancyAgeBounds(age_bounds)
  if (!is.logical(include_gestation_only) || length(include_gestation_only) != 1L ||
      is.na(include_gestation_only)) {
    stop("include_gestation_only must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is.data.frame(events) ||
      !all(c("person_id", "concept_id", "event_date") %in% names(events))) {
    stop("HIP events need person_id, concept_id and event_date.", call. = FALSE)
  }
  categories <- c("LB", "SB", "ECT", "AB", "SA", "DELIV", "PREG")
  if (!is.data.frame(concepts) ||
      !all(c("concept_id", "category", "gest_value") %in% names(concepts)) ||
      anyNA(concepts$concept_id) || anyDuplicated(concepts$concept_id) ||
      anyNA(concepts$category) || any(!concepts$category %in% categories) ||
      !is.numeric(concepts$gest_value) ||
      any(!is.finite(concepts$gest_value[!is.na(concepts$gest_value)]))) {
    stop("Invalid HIP concept definition frame.", call. = FALSE)
  }
  out <- .derivedPregnancyEmpty(events$person_id)
  events$event_date <- .derivedPregnancyDate(events$event_date)
  events <- events[!is.na(events$person_id) & is.finite(as.numeric(events$event_date)),
                   , drop = FALSE]
  if (!is.null(persons)) events <- .derivedPregnancyEligible(events, persons, age_bounds)
  at <- match(events$concept_id, concepts$concept_id)
  events$category <- concepts$category[at]
  events$gest_value <- concepts$gest_value[at]
  events <- events[!is.na(at), , drop = FALSE]
  if (!nrow(events)) return(out)
  if (!"value_as_number" %in% names(events)) events$value_as_number <- NA_real_
  events$value_as_number <- suppressWarnings(as.numeric(events$value_as_number))
  # Measurement values are eligible only for GA concepts or a concept that
  # encodes a gestational week. Unrelated numeric values never imply gestation.
  ga_concepts <- c(3048230L, 3002209L, 3012266L)
  use_value <- events$concept_id %in% ga_concepts | !is.na(events$gest_value)
  effective <- events$value_as_number
  effective[is.na(effective)] <- events$gest_value[is.na(effective)]
  events$gest_week <- ifelse(use_value & is.finite(effective) &
                              effective > 0 & effective <= 44, effective, NA_real_)
  events <- events[order(as.character(events$person_id), events$event_date,
                         as.numeric(events$concept_id)), , drop = FALSE]
  limits <- .derivedPregnancyReference("outcome_limits")
  terms <- .derivedPregnancyReference("term_durations")
  groups <- split(seq_len(nrow(events)), as.character(events$person_id))
  episodes <- lapply(groups, function(rows) {
    ev <- events[rows, , drop = FALSE]
    x <- .derivedPregnancyPerson(ev, limits, terms, include_gestation_only)
    if (!nrow(x)) return(NULL)
    x$person_id <- rep(ev$person_id[1L], nrow(x))
    x[, c("person_id", "episode_start", "episode_end", "outcome", "episode_id")]
  })
  episodes <- Filter(Negate(is.null), episodes)
  if (!length(episodes)) return(out)
  out <- do.call(rbind, unname(episodes))
  rownames(out) <- NULL
  out
}

.derivedPregnancyOutcomes <- function(ev, limits) {
  limit <- function(a, b) {
    limits$min_days[match(paste(a, b),
                         paste(limits$first_preg_category, limits$outcome_preg_category))]
  }
  priority <- c("LB", "SB", "ECT", "AB", "SA", "DELIV")
  groups <- list("LB", "SB", "ECT", c("AB", "SA"), "DELIV")
  final <- data.frame(date = numeric(), category = character())
  for (group in groups) {
    visits <- ev[ev$category %in% group, , drop = FALSE]
    visits <- visits[order(visits$event_date, as.numeric(visits$concept_id)), , drop = FALSE]
    visits <- visits[!duplicated(visits$event_date), , drop = FALSE]
    if (!nrow(visits)) next
    day <- as.numeric(visits$event_date)
    take <- c(TRUE, diff(day) >= limit(group[1L], group[1L]))
    candidates <- data.frame(date = day[take], category = visits$category[take])
    if (!nrow(final)) { final <- candidates; next }
    merged <- rbind(final, candidates)
    merged <- merged[order(merged$date, match(merged$category, priority)), , drop = FALSE]
    is_candidate <- merged$category %in% group
    previous <- c(NA_character_, head(merged$category, -1L))
    following <- c(tail(merged$category, -1L), NA_character_)
    previous_date <- c(NA_real_, head(merged$date, -1L))
    following_date <- c(tail(merged$date, -1L), NA_real_)
    above <- unique(final$category)
    prev_high <- previous %in% above
    next_high <- following %in% above
    # These are the upstream immediate-neighbour hierarchy rules, including
    # the requirement that a high-priority neighbour's opposite side is also
    # high priority or absent (rather than another current-category visit).
    keep <- (!prev_high & !next_high) |
      ((prev_high | is.na(previous)) & (next_high | is.na(following)) &
         (is.na(previous) | merged$date - previous_date >= limit(previous, merged$category)) &
         (is.na(following) | following_date - merged$date >= limit(merged$category, following)))
    if (identical(group, "DELIV")) {
      shift <- !is_candidate & merged$category %in% c("LB", "SB") &
        previous %in% "DELIV" & merged$date - previous_date < limit("DELIV", "SB")
      merged$date[which(shift)] <- previous_date[which(shift)]
    }
    final <- unique(merged[!is_candidate | (!is.na(keep) & keep), , drop = FALSE])
  }
  final[order(final$date, match(final$category, priority)), , drop = FALSE]
}

.derivedPregnancyGestation <- function(ev) {
  ev <- ev[!is.na(ev$gest_week), , drop = FALSE]
  if (!nrow(ev)) return(data.frame(id = integer(), start = numeric(), end = numeric()))
  ev <- ev[order(ev$event_date, -ev$gest_week, as.numeric(ev$concept_id)), , drop = FALSE]
  ev <- ev[!duplicated(ev$event_date), , drop = FALSE]
  dates <- as.numeric(ev$event_date)
  weeks <- ev$gest_week
  week_diff <- diff(weeks)
  day_diff <- diff(dates)
  new_episode <- c(TRUE, (week_diff <= 0 & day_diff >= 70) |
                         (week_diff > 0 & day_diff >= 7 * week_diff + 28))
  groups <- split(seq_along(dates), cumsum(new_episode))
  do.call(rbind, lapply(seq_along(groups), function(i) {
    rows <- groups[[i]]
    max_week <- max(weeks[rows])
    min_week <- min(weeks[rows])
    max_date <- min(dates[rows][weeks[rows] == max_week])
    min_date <- min(dates[rows][weeks[rows] == min_week])
    data.frame(id = i, start = min(max_date - as.integer(7 * max_week),
                                  min_date - as.integer(7 * min_week)), end = max_date)
  }))
}

.derivedPregnancyPerson <- function(ev, limits, terms, include_gestation_only) {
  outcomes <- .derivedPregnancyOutcomes(ev, limits)
  gest <- .derivedPregnancyGestation(ev)
  no <- nrow(outcomes)
  ng <- nrow(gest)
  term <- match(outcomes$category, terms$category)
  outcomes$min_term <- terms$min_term[term]
  outcomes$max_term <- terms$max_term[term]
  outcomes$retry <- terms$retry[term]
  outcomes$start <- outcomes$date - outcomes$max_term
  chosen <- data.frame(oi = integer(), gi = integer())
  if (no && ng) {
    pairs <- expand.grid(oi = seq_len(no), gi = seq_len(ng))
    o <- outcomes[pairs$oi, , drop = FALSE]
    g <- gest[pairs$gi, , drop = FALSE]
    overlap <- o$start <= g$end & g$start <= o$date
    pairs <- pairs[overlap, , drop = FALSE]
    if (nrow(pairs)) {
      o <- outcomes[pairs$oi, , drop = FALSE]
      g <- gest[pairs$gi, , drop = FALSE]
      days <- o$date - g$end
      duration <- o$date - g$start
      # Preserve upstream ranking; ties are defined here rather than left to
      # database row order. Assignment is one outcome, then one gestation.
      score <- ifelse(duration >= o$min_term | duration <= o$max_term | days < -28,
                      10000, abs(days))
      pairs <- pairs[order(score, abs(days), o$date, g$end, pairs$oi, pairs$gi), , drop = FALSE]
      chosen <- pairs[!duplicated(pairs$oi), , drop = FALSE]
      chosen <- chosen[!duplicated(chosen$gi), , drop = FALSE]
    }
  }
  ep <- data.frame(start = outcomes$start, end = outcomes$date,
                   outcome = outcomes$category, retry = outcomes$retry,
                   min_term = outcomes$min_term, max_term = outcomes$max_term,
                   gest_id = rep(NA_integer_, no), gest_end = rep(NA_real_, no))
  if (nrow(chosen)) {
    oi <- chosen$oi
    gi <- chosen$gi
    ep$start[oi] <- gest$start[gi]
    ep$gest_id[oi] <- gi
    ep$gest_end[oi] <- gest$end[gi]
    bad <- (ep$end[oi] - ep$start[oi] > ep$max_term[oi]) |
      (ep$end[oi] - ep$gest_end[oi] < -28)
    ep$outcome[oi[bad]] <- "PREG"
    ep$end[oi[bad]] <- ep$gest_end[oi[bad]]
  }
  unused <- setdiff(seq_len(ng), chosen$gi)
  if (include_gestation_only && length(unused)) {
    ep <- rbind(ep, data.frame(start = gest$start[unused], end = gest$end[unused],
      outcome = "PREG", retry = NA_real_, min_term = NA_real_, max_term = NA_real_,
      gest_id = unused, gest_end = gest$end[unused]))
  }
  if (!nrow(ep)) return(.derivedPregnancyEmpty()[, -1L, drop = FALSE])
  ep <- ep[order(ep$end, ep$start, ep$outcome), , drop = FALSE]
  # Drop a preceding PREG episode whose interval overlaps the following one.
  previous_end <- c(NA_real_, head(ep$end, -1L))
  previous_outcome <- c(NA_character_, head(ep$outcome, -1L))
  remove <- which(ep$start < previous_end & previous_outcome == "PREG") - 1L
  if (length(remove)) ep <- ep[-remove, , drop = FALSE]
  previous_end <- c(NA_real_, head(ep$end, -1L))
  previous_retry <- c(NA_real_, head(ep$retry, -1L))
  overlap <- which(ep$start < previous_end & !is.na(previous_retry))
  ep$start[overlap] <- previous_end[overlap] + previous_retry[overlap]
  under <- which(!is.na(ep$gest_id) & !is.na(ep$min_term) &
                   ep$end - ep$start < ep$min_term)
  ep$outcome[under] <- "PREG"
  ep$end[under] <- ep$gest_end[under]
  ep <- unique(ep[is.finite(ep$start) & is.finite(ep$end) & ep$start <= ep$end,
                  c("start", "end", "outcome"), drop = FALSE])
  ep <- ep[order(ep$end, ep$start, ep$outcome), , drop = FALSE]
  data.frame(episode_start = as.Date(ep$start, origin = "1970-01-01"),
             episode_end = as.Date(ep$end, origin = "1970-01-01"),
             outcome = ep$outcome, episode_id = seq_len(nrow(ep)))
}

# Private CDM adapter shared by assign and index-event routes. ctx is created by
# the reviewed analysis/cohort dispatcher; person_set_sql never comes from an
# analyst SQL string. No nfilter gate belongs to this private intermediate.
.derivedPregnancyRead <- function(handle, ctx, params) {
  scope <- if (is.null(ctx$person_set_sql)) "" else
    paste0(" AND p.person_id IN ", ctx$person_set_sql)
  age_bounds <- .derivedPregnancyAgeBounds(suppressWarnings(as.numeric(
    c(params$min_age %||% 15, params$max_age %||% 55))))
  include_gestation <- params$include_gestation_only %||% FALSE
  if (!is.logical(include_gestation) || length(include_gestation) != 1L || is.na(include_gestation))
    stop("include_gestation_only must be TRUE or FALSE.", call. = FALSE)
  outcome <- params$outcome %||% "all"
  if (!is.character(outcome) || length(outcome) != 1L || is.na(outcome) ||
      !outcome %in% c("all", "LB", "SB", "SA", "AB", "ECT", "DELIV", "PREG"))
    stop("HIP outcome must be all, LB, SB, SA, AB, ECT, DELIV or PREG.", call. = FALSE)
  start <- if (is.null(params$start_date)) NULL else .sqlParseIsoDate(params$start_date)
  end <- if (is.null(params$end_date)) NULL else .sqlParseIsoDate(params$end_date)
  if (!is.null(start) && !is.null(end) && start > end)
    stop("HIP start_date must not follow end_date.", call. = FALSE)
  person_sql <- paste0("SELECT p.person_id, p.gender_concept_id, p.year_of_birth, ",
    "p.month_of_birth, p.day_of_birth FROM ", .qualifyTable(handle, "person"),
    " p WHERE p.gender_concept_id = 8532", scope)
  concepts <- .derivedPregnancyConcepts()
  specs <- list(
    c("condition_occurrence", "condition_concept_id", "condition_start_date", "NULL"),
    c("procedure_occurrence", "procedure_concept_id", "procedure_date", "NULL"),
    c("observation", "observation_concept_id", "observation_date", "p.value_as_number"),
    c("measurement", "measurement_concept_id", "measurement_date", "p.value_as_number")
  )
  # OR groups respect Oracle's 1000-item IN syntax limit without limiting data.
  ids <- split(as.integer(concepts$concept_id),
               ceiling(seq_len(nrow(concepts)) / 500L))
  event_sql <- lapply(specs, function(spec) {
    concept_filter <- paste(vapply(ids, function(x) paste0("p.", spec[2L], " IN (",
                          paste(x, collapse = ","), ")"), ""), collapse = " OR ")
    window <- paste0(
      if (!is.null(start)) paste0(" AND p.", spec[3L], " >= ", .sqlDateLiteral(handle, start)),
      if (!is.null(end)) paste0(" AND p.", spec[3L], " <= ", .sqlDateLiteral(handle, end)))
    paste0("SELECT p.person_id, p.", spec[2L], " AS concept_id, p.", spec[3L],
      " AS event_date, ", spec[4L], " AS value_as_number FROM ",
      .qualifyTable(handle, spec[1L]), " p WHERE (", concept_filter, ")", scope, window)
  })
  # Stream the CDM into private disk storage, then reduce each history in SQL
  # to the evidence HIP actually uses: five outcome groups and one gestational
  # observation per day, within the public age bounds. Memory is independent
  # of the number of source records (including duplicate numeric measurements).
  person_type <- NULL
  ep <- .dsomopPrivateSpool(function(conn) {
    DBI::dbExecute(conn, "CREATE TABLE persons (person_id TEXT, gender_concept_id INTEGER, year_of_birth INTEGER, month_of_birth INTEGER, day_of_birth INTEGER)")
    DBI::dbExecute(conn, "CREATE TABLE events (person_id TEXT, concept_id INTEGER, event_date REAL, value_as_number REAL)")
    reference <- concepts
    reference$outcome_group <- ifelse(reference$category %in% c("AB", "SA"), "ABSA", reference$category)
    DBI::dbWriteTable(conn, "definitions", reference)
    .dsomopStreamQuery(handle, person_sql, function(x) {
      if (is.null(person_type)) person_type <<- typeof(x$person_id)
      x$person_id <- .dsomopReleasePersonIdText(x$person_id)
      DBI::dbAppendTable(conn, "persons", x)
    })
    for (sql in event_sql) .dsomopStreamQuery(handle, sql, function(x) {
      x$person_id <- .dsomopReleasePersonIdText(x$person_id)
      x$event_date <- as.numeric(.derivedPregnancyDate(x$event_date))
      DBI::dbAppendTable(conn, "events", x)
    })
    DBI::dbExecute(conn, "CREATE INDEX pregnancy_person ON events(person_id)")
    if (DBI::dbGetQuery(conn, "SELECT COUNT(*) AS n FROM (SELECT person_id FROM persons GROUP BY person_id HAVING COUNT(*) > 1)")$n > 0)
      stop("HIP persons need unique person_id, gender_concept_id and year_of_birth.", call. = FALSE)
    spool <- .categoryConnectionHandle(conn)
    normalize_person <- .categoryQueryBoundary(spool, "SELECT * FROM persons")
    normalize_event <- .categoryQueryBoundary(spool, "SELECT * FROM events")
    parts <- list(); last <- 0
    repeat {
      person <- normalize_person(DBI::dbGetQuery(conn, paste0("SELECT rowid AS input_row, * FROM persons WHERE rowid > ", last, " ORDER BY rowid LIMIT 1")))
      if (!nrow(person)) break
      last <- person$input_row
      month <- if (is.na(person$month_of_birth)) 1 else person$month_of_birth
      day <- if (is.na(person$day_of_birth)) 1 else person$day_of_birth
      birth <- .derivedPregnancyDate(sprintf("%04.0f-%02.0f-%02.0f", person$year_of_birth, month, day))
      if (is.na(birth)) next
      limits <- as.numeric(birth) + c(age_bounds[1L], age_bounds[2L] + 1) * 365.25
      sql <- paste0("WITH eligible AS (SELECT e.*, d.category, d.outcome_group, CASE WHEN ",
        "(e.concept_id IN (3048230, 3002209, 3012266) OR d.gest_value IS NOT NULL) ",
        "AND COALESCE(e.value_as_number, d.gest_value) > 0 AND COALESCE(e.value_as_number, d.gest_value) <= 44 ",
        "THEN COALESCE(e.value_as_number, d.gest_value) END AS week FROM events e JOIN definitions d USING (concept_id) ",
        "WHERE e.person_id = ? AND e.event_date >= ? AND e.event_date < ?), ",
        "outcomes AS (SELECT *, ROW_NUMBER() OVER (PARTITION BY event_date, outcome_group ORDER BY concept_id) AS rn ",
        "FROM eligible WHERE category <> 'PREG'), gestation AS (SELECT *, ROW_NUMBER() OVER ",
        "(PARTITION BY event_date ORDER BY week DESC, concept_id) AS rn FROM eligible WHERE week IS NOT NULL) ",
        "SELECT person_id, concept_id, event_date, value_as_number FROM outcomes WHERE rn = 1 UNION ",
        "SELECT person_id, concept_id, event_date, value_as_number FROM gestation WHERE rn = 1")
      events <- normalize_event(DBI::dbGetQuery(conn, sql, params = list(person$person_id, limits[1L], limits[2L])))
      if (!nrow(events)) next
      part <- .derivedPregnancyEpisodes(events, person, concepts, include_gestation, age_bounds)
      if (nrow(part)) parts[[length(parts) + 1L]] <- part
    }
    if (length(parts)) do.call(rbind, parts) else .derivedPregnancyEmpty()
  })
  if (identical(person_type, "integer")) ep$person_id <- as.integer(ep$person_id)
  else if (identical(person_type, "double")) ep$person_id <- as.numeric(ep$person_id)
  # Filtering before inference would change hierarchy and gestation matching.
  if (outcome != "all") ep <- ep[ep$outcome == outcome, , drop = FALSE]
  names(ep)[match(c("episode_start", "episode_end"), names(ep))] <-
    c("episode_start_date", "episode_end_date")
  ep
}
