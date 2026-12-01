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
