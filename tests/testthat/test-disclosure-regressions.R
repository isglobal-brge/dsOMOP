
test_that("pathway windows cannot distinguish one person's exposure dates or crash empty", {
  .ohdsi_test_options()
  h <- create_test_handle(20); on.exit(cleanup_handle(h))
  expect_warning(.omopAnalysisRegistry(h), "resources not present")
  .release_cohort(h, "final_small", 7L)
  for (day in c("2018-07-14", "2018-07-15", "2024-12-31", "2025-01-01")) {
    expect_error(.omopAnalysisRun(h, "dsomop:derived.pathways",
      list(start_date = day, end_date = day), scope = "final_small"), "at least|Disclosive")
    expect_error(.omopAnalysisRun(h, "dsomop:derived.pathways",
      list(start_date = day, end_date = as.character(as.Date(day) + 60)), scope = "final_small"), "Disclosive")
  }
  expect_identical(.derivedPathCounts(NULL), .derivedPathCounts(character()))
  x <- data.frame(person_id = integer(), drug_concept_id = integer(),
    drug_exposure_start_date = character(), drug_exposure_end_date = character(), days_supply = numeric())
  mapping <- data.frame(descendant_concept_id = integer(), group_id = integer())
  expect_identical(.derivedPathSequences(x, mapping), character())
  expect_equal(nrow(.derivedPathCounts(.derivedPathSequences(x, mapping))), 0L)
})


test_that("malformed CDM dates cannot distinguish pathway scopes through an error", {
  .ohdsi_test_options()
  h <- create_test_handle(20); on.exit(cleanup_handle(h))
  expect_warning(.omopAnalysisRegistry(h), "resources not present")
  for (col in c("days_supply", "route_concept_id"))
    if (!col %in% DBI::dbListFields(h$conn, "drug_exposure"))
      DBI::dbExecute(h$conn, paste("ALTER TABLE drug_exposure ADD COLUMN", col, "INTEGER"))
  h$blueprint <- NULL
  .release_cohort(h, "final_clean", 1:3)
  .release_cohort(h, "final_invalid", c(1L, 2L, 7L))
  DBI::dbExecute(h$conn, "DELETE FROM drug_exposure WHERE person_id <> 7")
  DBI::dbExecute(h$conn, "UPDATE drug_exposure SET drug_exposure_start_date = 'not-a-date' WHERE person_id = 7")
  run <- function(scope) .release_values(.omopAnalysisRun(h, "dsomop:derived.pathways",
    list(start_date = "2020-01-01", end_date = "2020-12-31"), scope = scope))
  expect_equal(run("final_invalid"), run("final_clean"))
  expect_true(is.na(.derivedDate(c("not-a-date", "2020-01-01"))[1L]))
  expect_true(is.na(.derivedDate(c("2020-01-01", "not-a-date"))[2L]))
})


test_that("all DQD checks on source fields are withheld without reading data", {
  defs <- .dqdDefinitions()$checks
  for (d in defs) {
    fields <- c(d$field, unlist(d$parameters[grepl("FieldName$", names(d$parameters))], use.names = FALSE))
    if (!any(grepl("(^|_)source_value$", tolower(fields)) | .sourceConceptColumn(fields, d$table))) next
    read <- function(...) stop("SOURCE DATA READ")
    expect_identical(.dqdCheck(d, read, list())$status, "not_served_source_field", info = d$checkId)
    expect_identical(.dqdCheckSql(d, read, list(), NULL)$status, "not_served_source_field", info = d$checkId)
  }
})

test_that("every complete Achilles suppression route erases zero-small type differences", {
  .ohdsi_test_options()
  h <- create_test_handle(20); on.exit(cleanup_handle(h))
  entries <- suppressWarnings(.omopAnalysisRegistry(h))
  for (entry in entries) {
    if (!identical(entry$meta$adapter, "achilles_complete")) next
    empty <- .omopAchillesCompleteEmpty(identical(entry$disclosure$unit, "dist"))
    expect_identical(.omopAnalysisGate(h, empty, entry), empty, info = entry$name)
    for (n in 1:2) {
      # SQLite returns integer counts, other drivers return doubles. Both must
      # converge to the same typed empty result after the shared support gate.
      row <- empty[NA_integer_, , drop = FALSE]
      row$analysis_id <- as.integer(entry$meta$analysis_id)
      row$count_value <- as.integer(n); row$n_persons <- as.integer(n)
      expect_identical(.omopAnalysisGate(h, row, entry), empty, info = entry$name)
      row$count_value <- as.numeric(n); row$n_persons <- as.numeric(n)
      expect_identical(.omopAnalysisGate(h, row, entry), empty, info = entry$name)
    }
  }
})
