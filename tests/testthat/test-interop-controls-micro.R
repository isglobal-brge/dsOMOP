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

test_that("canonical outcome definitions share draws without an absence equality oracle", {
  .release_state()
  h <- create_test_handle(80); on.exit(cleanup_handle(h))
  DBI::dbExecute(h$conn, "UPDATE observation_period SET observation_period_start_date = '2019-01-01', observation_period_end_date = '2021-01-01'")
  DBI::dbExecute(h$conn, "DELETE FROM condition_occurrence")
  people <- c(1:10, 41:50)
  .release_add_condition(h, people, 201820L, "2020-01-15")
  .release_dated_cohort(h, "nc_target", 1:40, "2020-01-01", "2020-02-01")
  .release_dated_cohort(h, "nc_comparator", 41:80, "2020-01-01", "2020-02-01")
  DBI::dbWriteTable(h$conn, "cohort", data.frame(cohort_definition_id = rep(c(9L, 10L), each = 20),
    subject_id = rep(people, 2), cohort_start_date = "2020-01-15", cohort_end_date = "2020-01-15"), overwrite = TRUE)
  h$blueprint <- NULL
  run <- function(definition) .release_run(h, "dsomop:cm.effect_estimate",
    list(outcome_definition = definition, model_type = "poisson", tar_start_offset = 0L),
    scope = list("nc_target", "nc_comparator"))
  a <- run(list(concepts = 201820L, descendants = FALSE))
  b <- run(list(cohort_id = 9L)); c <- run(list(cohort_id = 10L))
  expect_false(identical(.release_values(a), .release_values(b)))
  expect_false(identical(.release_values(b), .release_values(c)))
  expect_identical(attr(a, "dsomop_protection")$protection, "realised_sticky")
  expect_false(any(grepl("person_id|subject_id|date|coefficient", names(a))))
  expect_true(all(c("log_estimate", "se_log_estimate") %in% names(a)))
  # An unused concept changes the public definition, so equality cannot test
  # its absence. Reordering and duplicate spellings remain one definition.
  d <- run(list(concepts = c(201820L, 4000002L), descendants = FALSE))
  expect_false(identical(.release_values(a), .release_values(d)))
  expect_equal(.release_values(d), .release_values(run(list(
    concepts = c(4000002L, 201820L, 201820L), descendants = FALSE))))
  DBI::dbExecute(h$conn, "DELETE FROM nc_target WHERE subject_id > 2")
  expect_error(run(list(cohort_id = 9L)), "[Dd]isclos|support|persons|small")
})
