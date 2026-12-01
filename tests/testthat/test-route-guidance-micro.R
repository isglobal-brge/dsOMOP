test_that("every protected contract exports only its public declaration", {
  withr::local_options(list(dsomop.tools.mode = "auto", dsomop.dp.exclusive = FALSE))
  contracts <- .omopToolsReleaseContracts()
  expect_gt(length(contracts), 20L)
  inert <- function(x) {
    if (is.list(x)) return(all(vapply(x, inert, logical(1))))
    is.null(x) || is.atomic(x)
  }
  for (id in names(contracts)) {
    entry <- list(name = id, mode = "aggregate", meta = list(adapter = "ohdsi_live"),
                  scope = list(accepts_cohort = TRUE, accepts_tables = TRUE))
    declared <- .omopAnalysisRouteDeclaration(entry)
    expect_identical(declared$contract$name, id, info = id)
    expect_identical(declared$contract$fixed_basis, isTRUE(contracts[[id]]$fixed_basis), info = id)
    expect_identical(declared$contract$has_mechanism,
      is.function(contracts[[id]]$run) || isTRUE(contracts[[id]]$mixed), info = id)
    expect_identical(declared$contract$standard_compat, isTRUE(contracts[[id]]$compat), info = id)
    expect_true(inert(declared), info = id)
    expect_setequal(names(declared$contract), c("name", "class", "has_mechanism",
      "fixed_basis", "mixed", "protected_always", "standard_compat", "masked_scoped", "masked_always"))
  }
})

test_that("existing metadata endpoint adds guidance without reading private data or DP state", {
  withr::local_options(list(dsomop.tools.mode = "auto", dsomop.dp.exclusive = FALSE))
  handle <- create_test_handle(n_persons = 5L)
  on.exit(cleanup_handle(handle), add = TRUE)
  # This tiny CDM intentionally omits optional catalogue tables.
  registry <- suppressWarnings(.omopAnalysisRegistry(handle))
  expect_true("dsomop:achilles.3" %in% names(registry))
  old <- .omopAnalysisGet(handle, "achilles.3")
  forbidden <- function(...) stop("private read or DP-state access in guidance")
  local_mocked_bindings(.getHandle = function(...) handle, .executeQuery = forbidden,
    .metadataQuery = forbidden, .dsomopDpPolicy = forbidden,
    .dsomopDpDataGeneration = forbidden, .omopToolsReleaseRoute = forbidden,
    .dsomopToolsDpReady = forbidden)
  expect_identical(omopAnalysisGetDS("omop", "achilles.3"), old)
  result <- omopAnalysisGetDS("omop", "achilles.3", route_guidance = TRUE)
  expect_identical(result[names(old)], old)
  expect_identical(result$route_guidance$contract$name, "dsomop:achilles.3")
  expect_identical(result$route_guidance$version, 1L)
  expect_error(omopAnalysisGetDS("omop", "achilles.3", route_guidance = NA), "route_guidance")
  for (entry in registry) {
    declared <- .omopAnalysisRouteDeclaration(entry)
    expect_true(declared$entry_mode %in% c("assign", "aggregate"), info = entry$name)
  }
})
