test_that("analysis schema admission is metadata-only and sees controller changes", {
  h <- create_test_handle()
  on.exit(DBI::dbDisconnect(h$conn))
  .buildBlueprint(h)
  entry <- list(dependencies = list(tables = c("person", "analysis_fixture")))
  message <- "This analysis requires CDM tables or columns unavailable on this connection."
  expect_error(.omopAnalysisCheckDependencies(h, entry), message, fixed = TRUE)
  DBI::dbExecute(h$conn, "CREATE TABLE analysis_fixture (person_id INTEGER)")
  local_mocked_bindings(.executeQuery = function(...) stop("Patient query reached"))
  expect_true(.omopAnalysisCheckDependencies(h, entry))
  expect_true(.omopAnalysisRequireColumns(h, list(analysis_fixture = "person_id")))
  expect_error(.omopAnalysisRequireColumns(h,
    list(analysis_fixture = "private_missing_column")), message, fixed = TRUE)
})

test_that("QueryLibrary optional columns are admitted before patient computation", {
  h <- create_test_handle()
  on.exit(DBI::dbDisconnect(h$conn))
  .buildBlueprint(h)
  local_mocked_bindings(.executeQuery = function(...) stop("Patient query reached"))
  specs <- .omopQueryLibraryPatientSpecs()
  for (id in c("CS02", "CO20", "DEX36", "DEX37", "DEX38", "PE08")) {
    expect_error(.omopQueryLibraryPatientRun(h, list(), list(), specs[[id]]),
      "This analysis requires CDM tables or columns unavailable on this connection.",
      fixed = TRUE, info = id)
  }
})

test_that("schema sanitizer hides only recognized missing-object diagnostics", {
  unavailable <- structure(list(message = "Required DQD schema is unavailable.",
    call = NULL), class = c("dsomop_dqd_unavailable", "error", "condition"))
  expect_error(.omopAnalysisSchemaError(unavailable),
    "This analysis requires CDM tables or columns unavailable on this connection.",
    fixed = TRUE)
  diagnostics <- c("no such table: private_table", "no such column: p.secret",
    'ERROR: relation "private_table" does not exist',
    'ERROR: column "p.secret" does not exist',
    "Table 'schema.private_table' doesn't exist", "Unknown column 'p.secret' in 'field list'",
    "Invalid object name 'private_table'.", "Invalid column name 'secret'.",
    "ORA-00942: table or view does not exist", "ORA-00904: invalid identifier",
    "Catalog Error: Table with name private_table does not exist!",
    'Binder Error: Referenced column "secret" not found in FROM clause!',
    'Binder Error: Table "p" does not have a column named "secret"',
    "Not found: Table dataset.private_table", "Unrecognized name: secret at [1:2]")
  for (diagnostic in diagnostics) expect_error(
    .omopAnalysisSchemaError(simpleError(diagnostic)),
    "This analysis requires CDM tables or columns unavailable on this connection.",
    fixed = TRUE)
  # In particular empty-input arithmetic/shape bugs remain errors for the
  # catalogue guardrail to find; they cannot be classified as schema absence.
  for (message in c("division by zero", "no rows to aggregate", "subscript out of bounds",
                    'syntax error at or near "FROM"', "cannot allocate vector", "Disclosive",
                    "Required DQD schema is unavailable.")) {
    original <- simpleError(message)
    caught <- tryCatch(.omopAnalysisSchemaError(original), error = identity)
    expect_identical(caught, original)
  }
})

test_that("catalogue missing tables and columns never expose raw SQL diagnostics", {
  h <- create_test_handle()
  on.exit(DBI::dbDisconnect(h$conn))
  suppressWarnings(.omopAnalysisRegistry(h))
  for (id in c("CS02", "DEX23", "DEX36", "G12", "PE08")) {
    expect_error(.omopAnalysisRun(h, paste0("dsomop:querylibrary.", id)),
      "This analysis requires CDM tables or columns unavailable on this connection.",
      fixed = TRUE, info = id)
  }
})
