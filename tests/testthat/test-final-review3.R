# Round-3 p18: a month-start anchor plus a public day offset used to encode
# every calendar day. These tests run against the aggregate entry, not a
# private recipe execution.
.review3_bound <- function(day) {
  day <- as.Date(day)
  grid <- .dsomopReleaseSignedDayGrid()
  offsets <- grid[format(day - grid, "%d") == "01"]
  offset <- offsets[which.min(abs(offsets))]
  list(anchor = list(date = format(day - offset)), offset = as.integer(offset))
}

.review3_spec <- function(window) list(kind = "recipe", population = "p",
  plan = .ws6_plan(events = list(m = .ws6_event("measurement", 3004410L)),
    populations = list(p = list(kind = "criteria", where = list(has = list(
      source = list(event = "m"), window = window))))))

test_that("R3-1: effective fixed-date bounds are snapped after all addition", {
  withr::local_seed(311)
  days <- as.Date("2020-01-01") + c(0:365, sample(-5000:5000, 100))
  offsets <- sample(-3650:3650, length(days), replace = TRUE)
  for (i in seq_along(days)) {
    # Non-grid anchors and offsets distinguish final snapping from snapping
    # the pieces first (including month crossings and leap days).
    w <- list(anchor = list(date = format(days[i])), start = offsets[i], end = offsets[i])
    s <- .dsomopReleaseSnapDefinition(.review3_spec(w))
    effective <- s$plan$populations$p$where$has$window
    for (side in c("start", "end")) {
      b <- .windowBound(effective[[side]], effective$anchor %||% "index", side)
      expect_identical(b$anchor$date,
        .dsomopReleaseSnapDate(format(days[i] + offsets[i]), end = side == "end"))
      expect_identical(b$offset, 0L)
    }
  }
  for (day in format(as.Date("2020-01-01") + 0:365)) {
    w <- list(start = .review3_bound(day), end = .review3_bound(day))
    s <- .dsomopReleaseSnapDefinition(.review3_spec(w))
    e <- s$plan$populations$p$where$has$window
    expect_identical(e$start$anchor$date, .dsomopReleaseSnapDate(day))
    expect_identical(e$end$anchor$date, .dsomopReleaseSnapDate(day, TRUE))
    expect_identical(.dsomopReleaseSnapDefinition(s), s)
  }
  # Ordinary relative windows keep the established nearest-day rule.
  for (offset in sample(-10000:10000, 100)) {
    w <- list(start = offset, end = offset)
    e <- .dsomopReleaseSnapDefinition(.review3_spec(w))$plan$populations$p$where$has$window
    expect_true(all(unlist(e) %in% .dsomopReleaseSignedDayGrid()))
    expect_equal(e$start, .dsomopReleaseSnap(offset, .dsomopReleaseSignedDayGrid()))
  }
})

test_that("R3-1: nested source searches, variables and output windows share the rule", {
  w <- list(anchor = list(date = "2020-01-25"), start = 7L, end = 7L)
  s <- .review3_spec(w)
  s$plan$populations$p$where$has$window <- list(start = list(anchor = list(
    source = list(event = "m"), search = w), offset = 69L))
  s$plan$variables <- list(ids = list(source = list(event = "m"), reducer = list(fn = "count", window = w)))
  s$plan$outputs$o_p$options <- list(time_window = w)
  expect_no_error(.irPrepare(s$plan))
  e <- .dsomopReleaseSnapDefinition(s)
  expect_no_error(.irPrepare(e$plan))
  expected <- list(start = list(anchor = list(date = "2020-02-01"), offset = 0L),
    end = list(anchor = list(date = "2020-02-29"), offset = 0L))
  expect_identical(e$plan$variables$ids$reducer$window, expected)
  expect_identical(e$plan$outputs$o_p$options$time_window, expected)
  expect_identical(e$plan$populations$p$where$has$window$start$anchor$search, expected)
})

test_that("R3-1: ambiguous relative chains are refused before data are read", {
  withr::local_seed(312)
  for (offset in sample(setdiff(.dsomopReleaseSignedDayGrid(), 0), 40)) {
    s <- .review3_spec(list(start = 0L, end = 7L))
    s$plan$populations$p$kind <- "index"
    s$plan$populations$p$index <- list(source = list(event = "m"), offset = as.integer(offset))
    expect_no_error(.irPrepare(s$plan))
    expect_error(.dsomopReleaseSnapDefinition(s), "Aggregate recipe.*index.offset")
    s$plan$populations$p$index$offset <- 0L
    s$plan$populations$p$index$end <- list(strategy = "fixed", days = as.integer(offset))
    s$plan$populations$p$where$has$window$anchor <- "index_end"
    expect_error(.dsomopReleaseSnapDefinition(s), "Aggregate recipe.*index_end")
  }
  s <- .review3_spec(list(start = 0L, end = 7L))
  s$plan$events$m$circe <- list(start_offset = 7L)
  expect_error(.dsomopReleaseSnapDefinition(s), "Aggregate recipe.*shifted event")
  s$plan$events$m$circe <- NULL
  s$plan$intervals <- list(i = list(source = list(event = "m"), persistence = 7L))
  s$plan$populations$p$where$has$window$anchor <- list(source = list(interval = "i"), field = "end")
  expect_error(.dsomopReleaseSnapDefinition(s), "Aggregate recipe.*extended interval")
  # Inherited rosters and Circe's separate window grammar must not bypass the
  # same guard. Refusals use the original input, including near-zero offsets.
  s <- .review3_spec(list(anchor = "index_end", start = 0L, end = 2L))
  s$plan$populations$parent <- list(kind = "index", index = list(source = list(event = "m"),
    end = list(strategy = "event_end", pad = 7L)))
  s$plan$populations$p$parent <- "parent"
  expect_no_error(.irPrepare(s$plan))
  expect_error(.dsomopReleaseSnapDefinition(s), "Aggregate recipe.*index_end")
  s$plan$populations$p$where$has$window <- NULL
  s$plan$populations$p$where$has$circe <- list(ignore_observation = FALSE, windows = list(list(
    field = "start", anchor = "index_end", lower = 0L, upper = 2L,
    lower_observation = "none", upper_observation = "none")))
  expect_no_error(.irPrepare(s$plan))
  expect_error(.dsomopReleaseSnapDefinition(s), "Aggregate recipe.*index_end")
  s$plan$populations$p$where$has$circe$windows[[1L]]$anchor <- "index"
  expect_no_error(.dsomopReleaseSnapDefinition(s))
})

test_that("all catalogue date windows pass the central release quantizer", {
  h <- create_test_handle(20); on.exit(cleanup_handle(h))
  entries <- suppressWarnings(.omopAnalysisRegistry(h))
  checked <- character()
  for (entry in entries) {
    if (identical(entry$mode, "assign")) next
    specs <- entry$params %||% list()
    date_names <- vapply(Filter(function(p) identical(p$type, "date"), specs), function(p) p$name, "")
    if (!length(date_names)) next
    expect_true(all(date_names %in% c("start_date", "end_date")), info = entry$name)
    values <- list(start_date = "2020-03-11", end_date = "2020-08-08")
    effective <- .omopToolsSnapReleaseParams(entry, values[date_names])$effective
    if ("start_date" %in% date_names) expect_identical(effective$start_date, "2020-03-01", info = entry$name)
    if ("end_date" %in% date_names) expect_identical(effective$end_date, "2020-08-31", info = entry$name)
    checked <- c(checked, entry$name)
  }
  expect_true("dsomop:derived.pathways" %in% checked)
  # Dose, polypharmacy and pregnancy are private assign routes, not releases.
  expect_false(any(paste0("dsomop:derived.", c("dose", "polypharmacy", "pregnancy")) %in% checked))
})

test_that("Circe censor_start cannot turn inherited index offsets into exact dates", {
  .release_state(enabled = FALSE)
  h <- create_test_handle(20); on.exit(cleanup_handle(h))
  DBI::dbExecute(h$conn, "UPDATE observation_period SET observation_period_start_date = '1990-01-01', observation_period_end_date = '2040-01-01'")
  DBI::dbExecute(h$conn, "DELETE FROM condition_occurrence")
  .release_add_condition(h, 1:3, 201820L, "2000-01-01")
  DBI::dbExecute(h$conn, "DELETE FROM measurement")
  DBI::dbWriteTable(h$conn, "measurement", data.frame(measurement_id = 1:3, person_id = 1:3,
    measurement_concept_id = 3004410L, measurement_date = c("2020-03-11", "2020-05-20", "2020-08-08"),
    measurement_type_concept_id = 44818702L, value_as_number = 1), append = TRUE)
  for (day in c("2020-08-07", "2020-08-08")) {
    bound <- .review3_bound(day)
    s <- .review3_spec(list(start = .review3_bound("2000-01-01"),
      end = list(anchor = "index", offset = bound$offset)))
    s$plan$events$c <- .ws6_event("condition_occurrence", 201820L)
    s$plan$populations$base <- list(kind = "index", index = list(source = list(event = "c"), select = "all",
      circe = list(primary_limit = "first", qualified_limit = "first", expression_limit = "first",
        prior_days = 0L, post_days = 0L, end_field = "observation_end", end_offset = 0L,
        censors = list(), collapse_pad = 0L, censor_start = bound$anchor$date)))
    s$plan$populations$p$parent <- "base"
    expect_no_error(.irPrepare(s$plan))
    expect_error(.omopAnalysisRun(h, "dsomop:derived.attrition", list(attrition_spec = s)),
      "Aggregate recipe.*censor_start")
  }
})

test_that("R3-1 p18: server bisection returns the month cell, never the exact day", {
  .release_state(enabled = FALSE)
  h <- create_test_handle(20); on.exit(cleanup_handle(h))
  DBI::dbExecute(h$conn, "DELETE FROM measurement")
  DBI::dbWriteTable(h$conn, "measurement", data.frame(measurement_id = 1:3, person_id = 1:3,
    measurement_concept_id = 3004410L, measurement_date = c("2020-03-11", "2020-05-20", "2020-08-08"),
    measurement_type_concept_id = 44818702L, value_as_number = c(5.1, 6.2, 7.3)), append = TRUE)
  run <- function(day) .omopAnalysisRun(h, "dsomop:derived.attrition", list(attrition_spec =
    .review3_spec(list(start = .review3_bound("2000-01-01"), end = .review3_bound(day)))))
  a <- run("2020-08-07"); b <- run("2020-08-08")
  expect_identical(.release_values(a), .release_values(b))
  expect_identical(tail(a$status, 1L), "released")
  effective <- attr(a, "dsomop_protection")$effective_parameters$attrition_spec$effective
  expect_identical(effective$plan$populations$p$where$has$window$end,
    list(anchor = list(date = "2020-08-31"), offset = 0L))
  lo <- as.Date("2020-01-01"); hi <- as.Date("2020-12-31")
  while (as.numeric(hi - lo) > 1) {
    mid <- lo + floor(as.numeric(hi - lo) / 2)
    if (identical(tail(run(format(mid))$status, 1L), "released")) hi <- mid else lo <- mid
  }
  expect_identical(format(hi), "2020-08-01")
})
