test_that("negative-control definitions are closed and empty resolution stays empty", {
  h <- create_test_handle(); on.exit(cleanup_handle(h))
  expect_error(.omopControlOutcome(list(concepts = 1, sql = "private")), "Invalid")
  expect_error(.omopControlOutcome('{"cohort_id":1,"cohort_id":2}'), "Invalid")
  expect_error(.omopControlOutcome(list(cohort_id = 1, concepts = 2)), "Invalid")
  expect_error(.omopControlOutcome(list(concepts = 1.5)), "Invalid")
  expect_error(.omopControlOutcome(list(concepts = 1, domain = "person")), "Invalid")
  x <- .omopInteropOutcomeSource(h, list(outcome_definition = list(
    concepts = 201820L, exclude = 201820L, descendants = FALSE, exclude_descendants = FALSE)))
  expect_identical(x$id_list, "NULL")
  expect_error(.omopInteropOutcomeSource(h, list(outcome_definition = list(cohort_id = 9),
    outcome_concept_id = 1)), "not both")
})
