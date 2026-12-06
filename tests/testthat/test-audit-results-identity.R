test_that("integer identity contract validates exact representations without coercion", {
  valid <- list(integer(), character(), 0L, 42, 9007199254740991,
                c("0", "2147483648", "9007199254740993", "9223372036854775807",
                  "-9223372036854775808"), bit64::as.integer64("9007199254740993"))
  for (x in valid) expect_true(.ohdsiExactIntegerIdentity(x))
  invalid <- list(1.5, Inf, NaN, NA_integer_, TRUE, factor("1"), as.Date("2020-01-01"),
                  9007199254740992, "9223372036854775808", "-9223372036854775809",
                  "", "01", "+1", "-0", "1.0", "1e3", " 1", "1 ", "AUDIT_INVALID_ID",
                  list(1L), bit64::as.integer64(NA))
  for (x in invalid) expect_false(.ohdsiExactIntegerIdentity(x))
  expect_error(.ohdsiValidateResultIdentity(data.frame(database_id = 1L),
    "database_id", character()), "results_schema_integrity")
})


test_that("physical identities are validated before caller filters and projections", {
  h <- create_test_handle(); on.exit(cleanup_handle(h))
  DBI::dbExecute(h$conn, "UPDATE cohort_count SET cohort_subjects = 41, cohort_entries = 43")
  for (key in c("0", "2147483648", "9007199254740993", "9223372036854775807", "-9223372036854775808")) {
    DBI::dbExecute(h$conn, "DELETE FROM cohort_count")
    DBI::dbExecute(h$conn, paste0("INSERT INTO cohort_count VALUES (", key, ",43,41,'test_db')"))
    out <- .ohdsiGetResults(h, "cohort_count")
    expect_identical(as.character(out$cohort_id), key)
    expect_equal(.ohdsiGetResults(h, "cohort_count", columns = "cohort_entries")$cohort_entries, 43)
  }
  for (literal in c("1.5", "'PRIVATE_ID'", "NULL", "X'313030'")) {
    DBI::dbExecute(h$conn, paste0("UPDATE cohort_count SET cohort_id = ", literal))
    expect_error(.ohdsiGetResults(h, "cohort_count", columns = "cohort_entries"), "results_schema_integrity")
  }
})

test_that("duplicate identities and unsupported schemas cannot be hidden by projection", {
  h <- create_test_handle(); on.exit(cleanup_handle(h))
  DBI::dbExecute(h$conn, "UPDATE cohort_count SET cohort_subjects = 41, cohort_entries = 43")
  DBI::dbExecute(h$conn, "INSERT INTO cohort_count SELECT * FROM cohort_count WHERE cohort_id = 2")
  expect_error(.ohdsiGetResults(h, "cohort_count", columns = "cohort_entries",
    filters = list(cohort_id = 1L), limit = 1L), "results_schema_integrity")
  DBI::dbExecute(h$conn, "DELETE FROM cohort_count")
  expect_named(.ohdsiGetResults(h, "cohort_count"), c("cohort_id", "cohort_entries", "cohort_subjects", "database_id"))
  DBI::dbExecute(h$conn, "ALTER TABLE cohort_count RENAME COLUMN cohort_id TO hidden_id")
  h$blueprint <- NULL
  expect_error(.ohdsiGetResults(h, "cohort_count", columns = "cohort_entries"), "unsupported_results_schema")
})

test_that("optional labels are completed with their declared type", {
  h <- create_test_handle(); on.exit(cleanup_handle(h))
  DBI::dbExecute(h$conn, "ALTER TABLE index_event_breakdown DROP COLUMN concept_name")
  DBI::dbExecute(h$conn, "UPDATE index_event_breakdown SET concept_count = 43, subject_count = 41")
  h$blueprint <- NULL
  out <- .ohdsiGetResults(h, "index_event_breakdown")
  expect_type(out$concept_name, "character")
  expect_true(all(is.na(out$concept_name)))
})
