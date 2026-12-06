test_that("DQD pins real IDs and gates complementary people before decisions", {
  defs <- .dqdDefinitions()
  expect_equal(defs$version, "2.9.1")
  expect_equal(length(defs$checks), 2545L)
  expect_equal(length(unique(vapply(defs$checks, `[[`, "", "checkName"))), 27L)
  d <- Filter(function(d) d$checkId == "field_isrequired_person_gender_concept_id", defs$checks)[[1L]]
  withr::local_options(list(nfilter.subset = 5, nfilter.tab = 3))
  small <- .dqdRaw(d, violated = 1000, compliant = 50,
    violation_persons = 2, compliant_persons = 20, supported = TRUE)
  expect_equal(.dqdGate(small)$status, "suppressed")
  expect_true(is.na(.dqdGate(small)$denominator))
  expect_true(is.na(.dqdGate(small)$decision))
  safe <- small; safe$violation_persons <- 20; safe$violated <- 23
  a <- .dqdGate(safe)
  safe$violated <- 24
  expect_equal(.dqdGate(safe)$violated, 24)
  expect_equal(a$violated, 23)
  expect_equal(a$decision, "fail")
  safe$compliant_persons <- 1
  expect_equal(.dqdGate(safe)$status, "suppressed")
  safe$compliant_persons <- 20; safe$supported <- FALSE
  expect_equal(.dqdGate(safe)$status, "suppressed")
  expect_false(any(grepl("person|support", names(a))))
})

test_that("DQD predicates retain upstream denominators and reduce orphan rows without multiplying counts", {
  defs <- .dqdDefinitions()$checks
  get <- function(id) Filter(function(d) d$checkId == id, defs)[[1L]]
  tables <- list(person = data.frame(person_id = 1:20),
    condition_occurrence = data.frame(person_id = c(1:20, 999),
      condition_concept_id = c(rep(0, 10), rep(1, 10), 0)))
  bp <- list(columns = list(condition_occurrence = data.frame(column_name = names(tables$condition_occurrence))))
  read <- function(table, columns) tables[[table]][, columns, drop = FALSE]
  d <- get("field_standardconceptrecordcompleteness_condition_occurrence_condition_concept_id")
  raw <- .dqdCheck(d, read, bp)
  expect_equal(raw$violated, 11)
  expect_equal(raw$compliant, 10)
  expect_true(raw$supported)
  tables$condition_occurrence <- tables$condition_occurrence[-21, ]
  raw <- .dqdCheck(d, read, bp)
  expect_equal(raw$violation_persons, 10)
  expect_true(raw$supported)
})

test_that("source fields never contribute to a DQD release", {
  defs <- .dqdDefinitions()$checks
  d <- Filter(function(d) d$checkId ==
    "field_sourcevaluecompleteness_condition_occurrence_condition_source_value", defs)[[1L]]
  tables <- list(person = data.frame(person_id = 1:21),
    condition_occurrence = data.frame(
      person_id = c(rep(1L, 10), 2:11, 12:21),
      condition_concept_id = c(rep(0, 10), rep(1, 20)),
      condition_source_value = c(rep(paste0("unmapped", 1:10), 2), paste0("mapped", 1:10))))
  bp <- list(columns = list(condition_occurrence = data.frame(column_name = names(tables$condition_occurrence))))
  read <- function(table, columns) tables[[table]][, tolower(columns), drop = FALSE]
  raw <- .dqdCheck(d, read, bp)
  expect_identical(raw$status, "not_served_source_field")
  expect_true(is.na(raw$violated))
  expect_true(is.na(raw$compliant))
  expect_true(is.na(raw$violation_persons))
  expect_true(is.na(raw$compliant_persons))
  withr::local_options(list(nfilter.subset = 5, nfilter.tab = 3))
  expect_equal(.dqdGate(raw)$status, "not_served_source_field")
  expect_true(is.na(.dqdGate(raw)$denominator))
  # NULL is a source-value entity in upstream SQL's explicit NULL term.
  tables$condition_occurrence$condition_source_value[c(1, 11)] <- NA_character_
  expect_identical(.dqdCheck(d, read, bp), raw)
})

test_that("within-visit denominator includes matched NULL dates and excludes unmatched visits", {
  d <- Filter(function(d) d$checkName == "withinVisitDates" &&
    d$table == "condition_occurrence" && d$field == "condition_start_date", .dqdDefinitions()$checks)[[1L]]
  tables <- list(person = data.frame(person_id = 1:5),
    condition_occurrence = data.frame(person_id = 1:5,
      condition_start_date = c("2019-12-01", NA, "2020-01-03", "1800-01-01", "1800-01-01"),
      visit_occurrence_id = c(1L, 2L, 3L, NA_integer_, 999L)),
    visit_occurrence = data.frame(visit_occurrence_id = 1:3,
      visit_start_date = rep("2020-01-01", 3), visit_end_date = rep("2020-01-05", 3)))
  bp <- list(columns = list(condition_occurrence = data.frame(column_name = names(tables$condition_occurrence))))
  read <- function(table, columns) tables[[table]][, tolower(columns), drop = FALSE]
  raw <- .dqdCheck(d, read, bp)
  expect_equal(raw$violated, 1)
  expect_equal(raw$compliant, 2)
  expect_equal(raw$violation_persons, 1)
  expect_equal(raw$compliant_persons, 2)
  expect_true(raw$supported)
})

test_that("pinned SQL compact date bounds remain executable", {
  expect_equal(.dqdDate(c("19500101", "2020-03-02", "2020-03-02 12:34:56", NA)),
    as.Date(c("1950-01-01", "2020-03-02", "2020-03-02", NA)))
  d <- Filter(function(d) d$checkName == "plausibleValueLow" &&
    d$table == "condition_occurrence" && d$field == "condition_start_date", .dqdDefinitions()$checks)[[1L]]
  tables <- list(person = data.frame(person_id = 1:3),
    condition_occurrence = data.frame(person_id = 1:3,
      condition_start_date = c("1900-01-01", "2020-01-01", NA)))
  bp <- list(columns = list(condition_occurrence = data.frame(column_name = names(tables$condition_occurrence))))
  read <- function(table, columns) tables[[table]][, tolower(columns), drop = FALSE]
  raw <- .dqdCheck(d, read, bp)
  expect_equal(raw$status, "computed")
  expect_equal(raw$violated, 1)
  expect_equal(raw$compliant, 1)
})

test_that("FK domain and class checks preserve SQL NULL semantics", {
  defs <- .dqdDefinitions()$checks
  for (type in c("fkDomain", "fkClass")) {
    checked_table <- if (type == "fkClass") "dose_era" else "condition_occurrence"
    d <- Filter(function(d) d$checkName == type &&
      d$table == checked_table, defs)[[1L]]
    accepted <- strsplit(d$parameters[[type]], ";")[[1L]][[1L]]
    table <- data.frame(person_id = 1:6)
    table[[d$field]] <- c(101, 102, 103, 999, NA, 0)
    concepts <- data.frame(concept_id = c(0, 101, 102, 103),
      domain_id = c(NA, NA, accepted, "Other"),
      concept_class_id = c(NA, NA, accepted, "Other"),
      standard_concept = "S", invalid_reason = NA_character_)
    tables <- list(person = data.frame(person_id = 1:6), concept = concepts)
    tables[[d$table]] <- table
    bp <- list(columns = stats::setNames(list(data.frame(column_name = names(table))), d$table))
    read <- function(table, columns) tables[[table]][, tolower(columns), drop = FALSE]
    raw <- .dqdCheck(d, read, bp)
    expect_equal(raw$violated, 1)
    expect_equal(raw$compliant, 5)
  }
})

test_that("no-unit sentinel flags every nonzero unit and preserves the denominator", {
  d <- Filter(function(d) d$checkName == "plausibleUnitConceptIds" &&
    identical(d$parameters$plausibleUnitConceptIds, "-1"), .dqdDefinitions()$checks)[[1L]]
  tables <- list(person = data.frame(person_id = 1:4),
    measurement = data.frame(person_id = 1:4,
      measurement_concept_id = rep(as.numeric(d$parameters$conceptId), 4),
      unit_concept_id = c(-1, 8554, 0, NA)))
  bp <- list(columns = list(measurement = data.frame(column_name = names(tables$measurement))))
  read <- function(table, columns) tables[[table]][, tolower(columns), drop = FALSE]
  raw <- .dqdCheck(d, read, bp)
  expect_equal(raw$violated, 2)
  expect_equal(raw$compliant, 1)
})

test_that("DQD releases exact clean checks and suppresses entire small checks", {
  withr::local_options(list(nfilter.tab = 3))
  d <- Filter(function(d) d$checkId == "field_isrequired_person_gender_concept_id",
    .dqdDefinitions()$checks)[[1L]]
  raw <- .dqdRaw(d, violated = 0, compliant = 20, violation_persons = 0,
    compliant_persons = 20, supported = TRUE)
  expect_equal(.dqdGate(raw)$percent, 0)
  expect_equal(.dqdGate(raw)$decision, "pass")
  raw$violated <- 3; raw$violation_persons <- 3
  expect_equal(.dqdGate(raw)$percent, 300 / 23)
  raw$violated <- 2; raw$violation_persons <- 2
  small <- .dqdGate(raw)
  expect_true(all(is.na(small[c("violated", "compliant", "denominator", "percent", "decision")])))
  raw$violated <- 100; raw$violation_persons <- 0
  expect_equal(.dqdGate(raw)$status, "suppressed")
  raw$check_level <- "CONCEPT"; raw$violated <- 0
  zero <- .dqdGate(raw)
  raw$violated <- 2; raw$violation_persons <- 2
  expect_identical(.dqdGate(raw), zero)
})

test_that("CDM source is standard institutional metadata with capped text", {
  h <- create_test_handle(); on.exit(cleanup_handle(h))
  DBI::dbWriteTable(h$conn, "cdm_source", data.frame(cdm_source_name = strrep("x", 100),
    cdm_holder = "Institution", local_person_id = 123, source_release_date = "2026-01-01"), overwrite = TRUE)
  h$blueprint <- NULL
  withr::local_options(list(nfilter.string = 80))
  out <- .vocabCdmSource(h)
  expect_false("local_person_id" %in% names(out))
  expect_equal(nchar(out$cdm_source_name), 80L)
  expect_equal(out$source_release_date, "2026-01-01")
})


test_that("every closed DQD check stays closed under permissive server settings", {
  withr::local_options(list(nfilter.tab = 0, nfilter.subset = 0, dsomop.dqd = TRUE,
    dsomop.query_strict = FALSE, dsomop.allow_sensitive_columns = TRUE))
  for (d in .dqdDefinitions()$checks) {
    reason <- .dqdAdmission(d)
    if (is.null(reason)) next
    got <- .dqdCheckSql(d, function(...) stop("Unapproved read"), list(), NULL)
    expect_identical(got$status, reason, info = d$checkId)
    released <- .dqdGate(got)
    expect_true(all(is.na(unlist(released[c("violated", "compliant", "percent", "decision")]))), info = d$checkId)
  }
})

test_that("the institutional DQD switch only restricts service", {
  withr::local_options(list(dsomop.dqd = FALSE))
  local_mocked_bindings(.dqdReader = function(...) stop("PATIENT_READ"))
  out <- .dqdGate(.dqdRun(NULL, NULL,
    list(check_id = "field_isrequired_person_gender_concept_id")))
  expect_identical(out$status, "not_served_institution")
  expect_true(all(is.na(out[c("violated", "compliant", "denominator", "percent", "decision")])))
})
