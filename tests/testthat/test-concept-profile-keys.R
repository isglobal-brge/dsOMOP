test_that("integral database concept encodings have one exact decimal key", {
  expect_identical(.conceptIdKey(c("8532", "8532.0", "8.532e3", "0008532", NA)),
    c("8532", "8532", "8532", "8532", NA_character_))
  expect_identical(.conceptIdKey(c(8532, 1e7, NA)), c("8532", "10000000", NA_character_))
  invalid <- c("8532.5", "8532.0000000000001", "8.5320000000000001e3",
    "-1", "2147483648", "9007199254740993", "FEMALE", "Inf")
  expect_identical(.conceptIdKey(invalid), invalid)
  expect_identical(.conceptIdKey(c("853200e-2", "1.000e7", "00000.00", "1e9999")),
    c("8532", "10000000", "0", "1e9999"))
})

.real_profile_handle <- function() {
  handle <- create_test_handle(n_persons = 80)
  persons <- DBI::dbReadTable(handle$conn, "person")
  persons$gender_concept_id <- rep(c(8507, 8532), each = 40)
  persons$race_concept_id <- rep(rep(c(8516, 8527), each = 20), 2)
  persons$ethnicity_concept_id <- rep(c(8507, 8532), 40)
  DBI::dbWriteTable(handle$conn, "person", persons, overwrite = TRUE)
  # Both patient dimensions and vocabulary identifiers deliberately use REAL.
  concepts <- DBI::dbReadTable(handle$conn, "concept")
  concepts$concept_id <- as.numeric(concepts$concept_id)
  DBI::dbWriteTable(handle$conn, "concept", concepts, overwrite = TRUE)
  handle$blueprint <- NULL
  .buildBlueprint(handle)
  handle
}

test_that("REAL concept value counts retain gates and resolve vocabulary names", {
  handle <- .real_profile_handle()
  on.exit(cleanup_handle(handle))
  withr::local_options(list(nfilter.subset = 3, nfilter.tab = 3))
  # This is the driver representation that used to escape as concept_8532.0.
  cast <- DBI::dbGetQuery(handle$conn,
    "SELECT DISTINCT CAST(gender_concept_id AS VARCHAR) AS value FROM person")$value
  expect_true(all(grepl("[.]0$", cast)))
  result <- .profileValueCounts(handle, "person", "gender_concept_id")
  expect_setequal(result$value, c("8507", "8532"))
  expect_identical(result$concept_name[match(c("8507", "8532"), result$value)], c("MALE", "FEMALE"))
  expect_equal(result$n, c(40, 40))
  expect_equal(result$n_persons, c(40, 40))
  expect_identical(.crossTabLabels(handle, "race_concept_id", c("8516.0", "8527.0", "999999.0")),
    c("Black or African American", "White", "999999"))
})

test_that("cross-tabs label both axes and strata while preserving concept identity", {
  handle <- .real_profile_handle()
  on.exit(cleanup_handle(handle))
  withr::local_options(list(nfilter.subset = 3, nfilter.tab = 3))
  result <- .profileCrossTab(handle, "person", "gender_concept_id", "race_concept_id")
  expect_identical(result$row_keys, c("8507", "8532"))
  expect_identical(result$col_keys, c("8516", "8527"))
  expect_identical(rownames(result$counts), c("MALE", "FEMALE"))
  expect_identical(colnames(result$counts), c("Black or African American", "White"))
  expect_equal(unname(result$counts), matrix(20, 2, 2))
  strata <- .profileCrossTab(handle, "person", "gender_concept_id", "race_concept_id",
    stratify_by = "ethnicity_concept_id")
  expect_identical(strata$strata_keys, c("8507", "8532"))
  expect_identical(names(strata$strata), c("MALE", "FEMALE"))
  expect_true(all(vapply(strata$strata, function(s) all(s$counts == 10), logical(1))))
})
