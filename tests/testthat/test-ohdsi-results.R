# ==============================================================================
# Tests for OHDSI Results Consumer Framework
# ==============================================================================

# --- Registry Tests ---

test_that("ohdsi_tool_registry returns expected structure", {
  registry <- .ohdsi_tool_registry()
  expect_type(registry, "list")
  expect_true(all(c("cohort_diagnostics", "cohort_incidence",
                     "characterization", "cohort_method", "sccs",
                     "plp", "evidence_synthesis") %in% names(registry)))
  # DQD was removed from the registry: no dqd tool, no dqdashboard_results table.
  expect_false("dqd" %in% names(registry))

  for (tid in names(registry)) {
    tool <- registry[[tid]]
    expect_true("tool_name" %in% names(tool))
    expect_true("table_names" %in% names(tool))
    expect_true("count_columns" %in% names(tool))
    expect_true("sensitive_columns" %in% names(tool))
    expect_true("metadata_tables" %in% names(tool))
    expect_true("contracts" %in% names(tool))
    expect_type(tool$table_names, "character")
    expect_type(tool$metadata_tables, "character")
    expect_true(length(tool$table_names) > 0)
    expect_true(all(tool$metadata_tables %in% tool$table_names))
    expect_setequal(names(tool$contracts), tool$table_names)
  }
})

test_that("strict OHDSI contracts require an explicit same-row person basis", {
  registry <- .ohdsi_tool_registry()
  contracts <- unlist(lapply(registry, function(x) x[["contracts"]]),
                      recursive = FALSE)
  public <- Filter(function(x) identical(x$release, "public"), contracts)

  expect_gt(length(public), 0L)
  for (contract in public) {
    expect_true(contract$unit %in% c("person", "record", "dist"))
    expect_gt(length(contract$public_columns), 0L)
    expect_gt(length(contract$count_columns), 0L)
    expect_gt(length(contract$person_columns), 0L)
    expect_true(all(contract$person_columns %in% contract$count_columns))
  }
})

test_that("ohdsi_table_to_tool maps known tables correctly", {
  # DQD removed: dqdashboard_results no longer maps to any registered tool.
  expect_null(.ohdsi_table_to_tool("dqdashboard_results"))
  expect_equal(.ohdsi_table_to_tool("cohort_count"), "cohort_diagnostics")
  expect_equal(.ohdsi_table_to_tool("incidence_rate"), "cohort_diagnostics")
  expect_equal(.ohdsi_table_to_tool("incidence_summary"), "cohort_incidence")
  expect_equal(.ohdsi_table_to_tool("c_cohort_counts"), "characterization")
  expect_equal(.ohdsi_table_to_tool("c_covariates"), "characterization")
  expect_null(.ohdsi_table_to_tool("unknown_table"))
})

test_that("ohdsi_tool_registry includes CohortMethod with correct tables", {
  registry <- .ohdsi_tool_registry()
  cm <- registry$cohort_method
  expect_equal(cm$tool_name, "CohortMethod")
  expect_true("cm_result" %in% cm$table_names)
  expect_true("cm_diagnostics_summary" %in% cm$table_names)
  expect_equal(length(cm$table_names), 8)
  expect_true("target_subjects" %in% cm$count_columns)
})

test_that("ohdsi_tool_registry includes SCCS with correct tables", {
  registry <- .ohdsi_tool_registry()
  sccs <- registry$sccs
  expect_equal(sccs$tool_name, "Self-Controlled Case Series")
  expect_true("sccs_result" %in% sccs$table_names)
  expect_true("sccs_diagnostics_summary" %in% sccs$table_names)
  expect_equal(length(sccs$table_names), 4)
  expect_true("outcome_subjects" %in% sccs$count_columns)
})

test_that("ohdsi_tool_registry includes PLP with correct tables", {
  registry <- .ohdsi_tool_registry()
  plp <- registry$plp
  expect_equal(plp$tool_name, "Patient-Level Prediction")
  expect_true("plp_performances" %in% plp$table_names)
  expect_true("plp_model_design" %in% plp$table_names)
  expect_equal(length(plp$table_names), 7)
  expect_true("population_size" %in% plp$count_columns)
})

test_that("ohdsi_tool_registry includes EvidenceSynthesis with correct tables", {
  registry <- .ohdsi_tool_registry()
  es <- registry$evidence_synthesis
  expect_equal(es$tool_name, "Evidence Synthesis")
  expect_true("es_cm_result" %in% es$table_names)
  expect_true("es_sccs_result" %in% es$table_names)
  expect_equal(length(es$table_names), 4)
  expect_true("n_databases" %in% es$count_columns)
})

test_that("ohdsi_table_to_tool maps new tool tables correctly", {
  expect_equal(.ohdsi_table_to_tool("cm_result"), "cohort_method")
  expect_equal(.ohdsi_table_to_tool("cm_diagnostics_summary"), "cohort_method")
  expect_equal(.ohdsi_table_to_tool("sccs_result"), "sccs")
  expect_equal(.ohdsi_table_to_tool("sccs_diagnostics_summary"), "sccs")
  expect_equal(.ohdsi_table_to_tool("plp_performances"), "plp")
  expect_equal(.ohdsi_table_to_tool("plp_model_design"), "plp")
  expect_equal(.ohdsi_table_to_tool("es_cm_result"), "evidence_synthesis")
  expect_equal(.ohdsi_table_to_tool("es_sccs_result"), "evidence_synthesis")
})


.safe_physical_handle <- function() {
  h <- create_test_handle()
  DBI::dbExecute(h$conn, "UPDATE cohort_count SET cohort_subjects = 41, cohort_entries = 43")
  h
}

test_that("physical release applies the whole-table gate before projection, ordering or limits", {
  h <- .safe_physical_handle(); on.exit(cleanup_handle(h))
  withr::local_options(list(nfilter.tab = 3, nfilter.subset = 3))
  all <- .ohdsiGetResults(h, "cohort_count")
  expect_gt(nrow(all), 0L)
  expect_true(all(all$cohort_subjects == 41 & all$cohort_entries == 43))
  out <- .ohdsiGetResults(h, "cohort_count", columns = c("cohort_id", "cohort_entries"),
    filters = list(database_id = "test_db"), order_by = "cohort_id", limit = 1L)
  expect_named(out, c("cohort_id", "cohort_entries")); expect_equal(nrow(out), 1)
  expect_equal(out$cohort_entries, 43)
  DBI::dbExecute(h$conn, "UPDATE cohort_count SET cohort_subjects = 2 WHERE cohort_id = 2")
  for (columns in list(NULL, "cohort_id", "cohort_entries")) {
    out <- .ohdsiGetResults(h, "cohort_count", columns = columns, order_by = "cohort_id", limit = 1L)
    expect_equal(nrow(out), 0L)
  }
  DBI::dbExecute(h$conn, "UPDATE cohort_count SET cohort_subjects = 0, cohort_entries = 0 WHERE cohort_id = 2")
  out <- .ohdsiGetResults(h, "cohort_count")
  expect_equal(out$cohort_subjects[out$cohort_id == 2], 0)
})

test_that("public physical contracts disclose only the reviewed schema", {
  h <- .safe_physical_handle(); on.exit(cleanup_handle(h))
  symbol <- paste0("safe_physical_", Sys.getpid()); .setHandle(symbol, h)
  on.exit(.removeHandle(symbol), add = TRUE)
  result <- omopOhdsiResultContractDS(symbol, "cohort_count")
  expect_named(result, c("contract_version", "tool_id", "table_name", "pooling_contract"))
  expect_silent(.omopAnalysisValidatePoolingContract(result$pooling_contract))
  expect_named(.ohdsiGetResults(h, "cohort_count"), names(result$pooling_contract$columns))
  expect_error(.ohdsiGetResults(h, "person", tool_id = "cohort_diagnostics"), "registered|allowlist")
  expect_error(.ohdsiGetResults(h, "cohort_count", tool_id = "plp"), "registered")
  expect_error(.ohdsiGetResults(h, "cohort_count", columns = "private_value"), "contract|column")
  expect_error(.ohdsiGetResults(h, "cohort_count", filters = list(cohort_entries = 43)), "[Ff]ilter|reviewed")
  DBI::dbExecute(h$conn, "ALTER TABLE cohort_count ADD COLUMN private_value REAL")
  h$blueprint <- NULL
  expect_error(.ohdsiGetResults(h, "cohort_count", columns = "cohort_id"), "unsupported_results_schema")
})

test_that("exact registered prefixes work and discovery hides closed physical tables", {
  h <- .safe_physical_handle(); on.exit(cleanup_handle(h))
  DBI::dbExecute(h$conn, "CREATE TABLE cd_cohort_count AS SELECT * FROM cohort_count")
  contract <- .ohdsiResultPoolingContract(h, "cd_cohort_count", tool_id = "cohort_diagnostics")
  expect_identical(contract$table_name, "cohort_count")
  expect_gt(nrow(.ohdsiGetResults(h, "cd_cohort_count", tool_id = "cohort_diagnostics")), 0L)
  symbol <- paste0("physical_inventory_", Sys.getpid()); .setHandle(symbol, h)
  on.exit(.removeHandle(symbol), add = TRUE)
  tables <- omopOhdsiTablesDS(symbol)
  expect_true("cd_cohort_count" %in% tables$table_name)
  expect_false(any(c("cm_result", "sccs_result", "plp_performances", "incidence_rate") %in% tables$table_name))
  expect_false(any(c("n_rows", "qualified_name", "sql") %in% names(tables)))
  status <- .ohdsiStatus(h)
  expect_false(status$cohort_method$available)
  expect_false(status$sccs$available)
  expect_false(status$plp$available)
  expect_equal(nrow(status$cohort_method$schema_contracts), 0L)
  expect_false("n_rows" %in% names(.ohdsiGetSummary(h, "cohort_diagnostics")$tables))
  expect_error(.ohdsiGetSummary(h, "unknown_tool"), "Unknown|unknown")
})
