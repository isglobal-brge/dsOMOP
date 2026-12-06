# Cohort disclosure hardening: a cohort with < nfilter_subset distinct subjects
# is INVISIBLE + INACCESSIBLE (never listed, definition indistinguishable from a
# nonexistent id), and supported cohort sizes are exact.

.setup_cohorts <- function(handle) {
  mk <- function(id, n) data.frame(
    cohort_definition_id = rep(id, n), subject_id = seq_len(n) * 100L + id,
    cohort_start_date = rep("2020-01-01", n), cohort_end_date = rep("2020-12-31", n),
    stringsAsFactors = FALSE)
  DBI::dbWriteTable(handle$conn, "cohort",
    rbind(mk(101L, 2L), mk(102L, 8L), mk(103L, 40L), mk(104L, 3L)),
    overwrite = TRUE)
  DBI::dbWriteTable(handle$conn, "cohort_definition", data.frame(
    cohort_definition_id = c(101L, 102L, 103L, 104L),
    cohort_definition_name = c(
      "TINY rare-disease", "Medium", "Large", "At threshold"
    ),
    stringsAsFactors = FALSE), overwrite = TRUE)
}

test_that("cohort.list omits sub-threshold cohorts and reports exact admitted counts", {
  h <- create_test_handle(); .setup_cohorts(h)
  on.exit(cleanup_handle(h), add = TRUE)
  lst <- withr::with_options(
    list(nfilter.subset = 3),
    dsOMOP:::.cohortList(h)
  )
  expect_false(101L %in% lst$cohort_definition_id)              # tiny (2) invisible
  expect_true(all(c(102L, 103L, 104L) %in% lst$cohort_definition_id))
  expect_equal(lst$size[match(c(102L,103L,104L),lst$cohort_definition_id)],c(8,40,3))
  expect_setequal(names(lst), c("cohort_definition_id", "cohort_definition_name", "size"))
  expect_false(any(grepl("rare-disease", lst$cohort_definition_name))) # tiny name absent
})

test_that("stored cohort definitions always refuse, including permissive settings", {
  withr::local_options(list(nfilter.tab = 0, nfilter.subset = 0,
    dsomop.query_strict = FALSE, dsomop.allow_sensitive_columns = TRUE))
  for (id in c(1L,101L,103L,999L)) {
    expect_error(.cohortGetDefinition(NULL, id), "Closed: cohort definition")
    expect_error(omopCohortGetDefinitionDS("absent", id), "Closed: cohort definition")
  }
})
