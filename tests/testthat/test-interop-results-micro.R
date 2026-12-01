.interop_cm_fixture <- function(h, lookup = TRUE) {
  DBI::dbExecute(h$conn, "DROP TABLE cm_result")
  x <- data.frame(analysis_id = c(1L, 1L), outcome_id = c(20L, 21L),
    database_id = "test", target_subjects = c(40L, 2L), comparator_subjects = 40L,
    target_outcomes = 10L, comparator_outcomes = 10L,
    rr = 1.1, log_rr = log(1.1), se_log_rr = .2,
    target_days = 300L, target_estimator = "PRIVATE TEXT", calibrated_rr = 99)
  if (lookup) x$target_comparator_id <- 5L else {
    x$target_id <- 10L; x$comparator_id <- 11L
  }
  DBI::dbWriteTable(h$conn, "cm_result", x)
  DBI::dbWriteTable(h$conn, "cm_target_comparator", data.frame(
    target_comparator_id = 5L, target_id = 10L, comparator_id = 11L,
    nesting_cohort_id = NA_integer_), overwrite = TRUE)
  h$blueprint <- NULL
}

test_that("current and older physical CM exports preserve identities through the gate", {
  h <- create_test_handle(); on.exit(cleanup_handle(h))
  withr::local_options(list(nfilter.subset = 5, nfilter.tab = 3))
  for (lookup in c(TRUE, FALSE)) {
    .interop_cm_fixture(h, lookup)
    x <- .ohdsiGetResults(h, "cm_result")
    expect_equal(nrow(x), 1L)
    expect_identical(x$database_id, "test")
    expect_equal(x$target_id, 10L)
    expect_equal(x$comparator_id, 11L)
    expect_equal(x$log_rr, log(1.1))
    expect_false(any(c("target_estimator", "calibrated_rr", "target_days") %in% names(x)))
    expect_equal(.ohdsiGetResults(h, "cm_result", columns = "rr")$rr, 1.1)
    expect_identical(attr(x, "dsomop.results_schema")$status, "supported")
    expect_identical(.ohdsiResultPoolingContract(h, "cm_result")$pooling_contract$strategy, "not_poolable")
    DBI::dbExecute(h$conn, "UPDATE cm_result SET target_outcomes = -5")
    masked <- .ohdsiGetResults(h, "cm_result", columns = c("rr", "log_rr", "se_log_rr"))
    expect_true(all(is.na(masked)))
  }
})

test_that("CM lookup integrity is checked before any caller slice", {
  h <- create_test_handle(); on.exit(cleanup_handle(h))
  .interop_cm_fixture(h)
  for (mutation in c(
    "INSERT INTO cm_target_comparator SELECT * FROM cm_target_comparator",
    "DELETE FROM cm_target_comparator",
    "UPDATE cm_target_comparator SET target_id = NULL",
    "UPDATE cm_target_comparator SET comparator_id = 'private'",
    "UPDATE cm_result SET target_comparator_id = 99 WHERE outcome_id = 21",
    "INSERT INTO cm_result SELECT * FROM cm_result WHERE outcome_id = 21")) {
    .interop_cm_fixture(h)
    DBI::dbExecute(h$conn, mutation)
    expect_error(.ohdsiGetResults(h, "cm_result", columns = "rr",
      filters = list(outcome_id = 20L), limit = 1L), "results_schema_integrity")
  }
  .interop_cm_fixture(h)
  DBI::dbExecute(h$conn, "ALTER TABLE cm_result ADD COLUMN private_dimension INTEGER")
  h$blueprint <- NULL
  expect_error(.ohdsiGetResults(h, "cm_result"), "unsupported_results_schema")
  expect_error(.ohdsiGetResults(h, "cm_propensity_model"), "registered|contract")
})

test_that("SCCS current identities keep private exposure support behind the gate", {
  h <- create_test_handle(); on.exit(cleanup_handle(h))
  withr::local_options(list(nfilter.subset = 5, nfilter.tab = 3))
  x <- data.frame(analysis_id = 1L, exposures_outcome_set_id = 2L, covariate_id = 3L,
    database_id = c("site-a", "site-b"), outcome_subjects = 40L, outcome_events = 20L,
    covariate_subjects = c(30L, 2L), covariate_outcomes = 10L, rr = 1.2,
    log_rr = log(1.2), se_log_rr = .2, observed_days = 1000L)
  DBI::dbWriteTable(h$conn, "sccs_result", x, overwrite = TRUE); h$blueprint <- NULL
  out <- .ohdsiGetResults(h, "sccs_result")
  expect_equal(nrow(out), 2)
  expect_setequal(out$database_id, c("site-a", "site-b"))
  expect_equal(out$rr[out$database_id == "site-a"], 1.2)
  expect_true(is.na(out$rr[out$database_id == "site-b"]))
  expect_false(any(c("covariate_subjects", "covariate_outcomes", "observed_days") %in% names(out)))
  DBI::dbExecute(h$conn, "UPDATE sccs_result SET covariate_outcomes = -5")
  expect_true(all(is.na(.ohdsiGetResults(h, "sccs_result", columns = "rr")$rr)))
})

test_that("current count identities remain distinct by database and text setting", {
  h <- create_test_handle(); on.exit(cleanup_handle(h))
  withr::local_options(list(nfilter.subset = 5, nfilter.tab = 3, dsomop.nfilter.band = 5))
  models <- .omopHadesModels(); specs <- .omopHadesCountSpecs()
  for (model in models) {
    spec <- specs[[paste(model$package, model$table, sep = "/")]]
    if (is.null(spec)) next
    keys <- stats::setNames(rep(list(1L), length(spec$keys)), spec$keys)
    counts <- stats::setNames(rep(list(40L), length(spec$counts)), spec$counts)
    x <- as.data.frame(c(keys, counts))
    if ("setting_id" %in% names(x)) x$setting_id <- "settings-a"
    if ("cohort_type" %in% names(x)) x$cohort_type <- "case"
    x <- x[rep(1, 3), ]; x$database_id <- c("one", "two", "small")
    x[[spec$persons]][3] <- 2L
    DBI::dbWriteTable(h$conn, model$table, x, overwrite = TRUE)
    e <- .omopHadesCatalogueEntries(h, list())[[paste0("dsomop:hades.", tolower(model$package), ".", model$table)]]
    out <- .omopAnalysisGate(h, e$compute$fn(h, list(), list()), e)
    expect_equal(nrow(out), 2, info = model$table)
    expect_setequal(out$database_id, c("one", "two"))
    DBI::dbExecute(h$conn, paste0("UPDATE ", model$table, " SET database_id = 'one'"))
    expect_error(e$compute$fn(h, list(), list()), "identit|keys", info = model$table)
  }
})
