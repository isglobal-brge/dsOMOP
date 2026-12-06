# dsOMOP 2.10.9: drilldown missingness carries the exact counts behind each
# rate, so that clients pool it as a ratio of sums (as omopMissingnessDS).

test_that("drilldown missingness releases the exact counts behind each rate", {
  handle <- create_test_handle()
  on.exit(cleanup_handle(handle))
  .buildBlueprint(handle)
  result <- withr::with_options(list(nfilter.tab = 3, nfilter.subset = 3),
    .profileConceptDrilldown(handle, "condition_occurrence", 201820L))
  m <- result$missingness
  expect_true(all(c("column_name", "missing_rate", "n_total", "n_missing") %in% names(m)))
  expect_true(all(m$n_total == result$summary$n_records))
  expect_identical(is.na(m$n_missing), is.na(m$missing_rate))
  released <- !is.na(m$missing_rate)
  expect_true(any(released))
  rows <- DBI::dbGetQuery(handle$conn,
    "SELECT * FROM condition_occurrence WHERE condition_concept_id=201820")
  expected_missing <- vapply(m$column_name, function(n) sum(is.na(rows[[n]])), integer(1))
  expect_equal(m$n_missing[released], unname(as.numeric(expected_missing[released])))
  expect_equal(m$missing_rate[released], m$n_missing[released] / m$n_total[released])
})
