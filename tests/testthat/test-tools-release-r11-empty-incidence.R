# R11: an empty eligible substrate must take the same complete protected
# release path as one or two eligible people under a supported cohort parent.
# These tests use the exported endpoint, production fingerprints and sampler.

test_that("R11: empty incidence keys are zero-row character columns", {
  expect_identical(.omopReleaseGenderKey(numeric(0)), character(0))
  expect_identical(.omopReleaseGenderKey(NULL), character(0))
  expected <- data.frame(gender = character(0), age5 = character(0),
                          year = character(0), stringsAsFactors = FALSE)
  expect_identical(.dsomopReleaseC6TreeKeys(numeric(0), numeric(0),
                                           numeric(0)), expected)
  expect_identical(.dsomopReleaseC6TreeKeys(NULL, NULL, NULL), expected)
  expect_length(.r11_incidence_views(), 16L)
})

# The 3 x 16 complete public views run in the default companion files: one
# inexpensive 10-view group and six full crossed grids for each eligible n.
test_that("R11: a small cohort parent still refuses and releases its resources", {
  f <- .r11_incidence_fixture(2L)
  h <- f$h
  .release_dated_cohort(h, "r11_small_parent", 1:2,
                        "2021-01-01", "2022-01-01")
  before_temps <- h$temp_tables
  before_objects <- .r11_temp_objects(h)
  expect_error(suppressWarnings(suppressMessages(omopAnalysisRunDS(
    "r11_incidence", "dsomop:incidence.rate",
    list(outcome_concept_id = "4000002"), "r11_small_parent"))),
    "insufficient individuals to meet disclosure threshold")
  expect_null(h$read_snapshot)
  expect_identical(h$temp_tables, before_temps)
  expect_identical(.r11_temp_objects(h), before_objects)
  expect_identical(DBI::dbReadTable(h$conn, "r11_parent"), f$before_parent)
})
