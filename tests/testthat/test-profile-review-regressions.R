test_that("F1 signed numeric and text zero share the concept-zero key", {
  expect_identical(.conceptIdKey(c(-0, 0, NA_real_)), c("0", "0", NA_character_))
  zeros <- c("-0", "-0.0", "-00.", "-0e9999", "+00.000e-9999", "0")
  expect_identical(.conceptIdKey(zeros), rep("0", length(zeros)))
  expect_identical(.conceptIdKey(c("-1", "-0.1", "-1e-9999")),
                   c("-1", "-0.1", "-1e-9999"))
  handle <- create_test_handle()
  on.exit(cleanup_handle(handle))
  expect_identical(.crossTabLabels(handle, "concept_id", -0),
                   .crossTabLabels(handle, "concept_id", 0))
})

.review_profile_handle <- function(levels) {
  handle <- create_test_handle(n_persons = length(levels))
  persons <- DBI::dbReadTable(handle$conn, "person")
  persons$gender_concept_id <- rep(c(8507, 8507, 8532, 8532), length.out = nrow(persons))
  persons$ethnicity_concept_id <- rep(c(38003563, 38003564), length.out = nrow(persons))
  persons$race_concept_id <- levels
  DBI::dbWriteTable(handle$conn, "person", persons, overwrite = TRUE)
  handle
}

test_that("F2 released raw concept levels remain distinguishable after canonicalization", {
  handle <- .review_profile_handle(c(rep(c("8516", "08516", "8527"), each = 40),
                                    rep("8527.0", 2)))
  on.exit(cleanup_handle(handle))
  withr::local_options(list(nfilter.subset = 5, nfilter.tab = 3))
  expect_equal(nrow(.profileValueCounts(handle, "person", "race_concept_id")), 0L)
  DBI::dbExecute(handle$conn, "DELETE FROM person WHERE race_concept_id = '8527.0'")
  vc <- .profileValueCounts(handle, "person", "race_concept_id")
  expect_equal(sum(vc$value == "8516"), 2)
  expect_equal(vc$n, rep(40, 3))
  expect_equal(anyDuplicated(vc$concept_name), 0L)
  expect_setequal(vc$concept_name[vc$value == "8516"],
    c("Black or African American [8516]", "Black or African American [08516]"))
  # A below-gate spelling must not affect the visible label of 8527.
  expect_identical(vc$concept_name[vc$value == "8527"], "White")
  axis <- .profileCrossTab(handle, "person", "race_concept_id", "gender_concept_id")
  expect_equal(anyDuplicated(axis$row_levels), 0L)
  expect_equal(sum(axis$row_keys == "8516"), 2)
  strata <- .profileCrossTab(handle, "person", "gender_concept_id", "ethnicity_concept_id",
                             stratify_by = "race_concept_id")
  expect_equal(anyDuplicated(names(strata$strata)), 0L)
  expect_equal(sum(strata$strata_keys == "8516"), 2)
  expect_true(all(vapply(strata$strata, function(s) all(s$counts == 10), logical(1))))
  prevalence <- .profileConceptPrevalence(handle, "person", concept_col = "race_concept_id")
  expect_equal(anyDuplicated(prevalence$concept_name), 0L)
})

test_that("F3 concept values bypass lossy SQL text formatting", {
  handle <- .review_profile_handle(rep(c(4329847, 4329850), each = 40))
  on.exit(cleanup_handle(handle))
  withr::local_options(list(nfilter.subset = 5, nfilter.tab = 3))
  queries <- character()
  render <- .renderSql
  testthat::local_mocked_bindings(
    .renderSql = function(handle, sql, ...) {
      queries <<- c(queries, sql)
      render(handle, sql, ...)
    },
    .withDbReconnect = function(handle, fn) {
      out <- fn(handle$conn)
      # SQL Server's default FLOAT-to-VARCHAR conversion: six significant digits.
      if (is.data.frame(out) && is.character(out$value))
        out$value <- sprintf("%.5e", as.numeric(out$value))
      out
    }, .package = "dsOMOP")
  vc <- .profileValueCounts(handle, "person", "race_concept_id")
  expect_setequal(vc$value, c("4329847", "4329850"))
  expect_equal(vc$n, c(40, 40))
  expect_false(any(grepl("CAST\\(t.race_concept_id AS", queries)))
  value_sql <- queries[grepl(" AS value,", queries, fixed = TRUE)][[1L]]
  for (dialect in c("postgresql", "sql server", "oracle", "redshift", "bigquery",
                    "snowflake", "spark", "sqlite", "duckdb", "mysql")) {
    translated <- .sql_translate(value_sql, dialect)
    expect_match(translated, "^SELECT t[.]race_concept_id (AS )?value,")
  }
})

test_that("F4 fractional strata filter the exact population that passed the gate", {
  # The integral group fails the stratum gate but passes every in-slice cell
  # gate. Truncating either released fraction would disclose that wrong slice.
  # Each visible cell also satisfies the round-2 nfilter.subset requirement.
  levels <- rep(c(8532, 8532.5, 8532.500000000002), c(20, 120, 160))
  handle <- .review_profile_handle(levels)
  on.exit(cleanup_handle(handle))
  withr::local_options(list(nfilter.subset = 25, nfilter.tab = 3))
  result <- .profileCrossTab(handle, "person", "gender_concept_id", "ethnicity_concept_id",
                             stratify_by = "race_concept_id")
  expect_identical(result$strata_keys, .conceptIdKey(unique(levels)[-1]))
  expect_length(result$strata, 2)
  expect_equal(anyDuplicated(names(result$strata)), 0L)
  expect_equal(lapply(result$strata, function(s) unname(s$counts)),
    setNames(list(matrix(30, 2, 2), matrix(40, 2, 2)), names(result$strata)))
})
