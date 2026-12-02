test_that("every scoped catalogue entry crosses the same scope guard before computation", {
  .release_state(enabled = FALSE)
  h <- create_test_handle(20); on.exit(cleanup_handle(h))
  .release_cohort(h, "final_small", 7L)
  .release_cohort(h, "final_left", c(1L, 2L, 7L))
  .release_cohort(h, "final_right", c(3L, 4L, 7L))
  registry <- suppressWarnings(.omopAnalysisRegistry(h, force = TRUE))
  testthat::local_mocked_bindings(
    .omopAnalysisSanitizeParams = function(...) list(),
    .omopToolsReleaseContract = function(...) NULL,
    .dsomopToolsRoute = function(...) list(protection = "standard"))
  # Parameter validation is orthogonal: use empty parameter contracts to reach
  # the real dispatch for every scopable entry, and sentinel computations.
  for (name in names(registry)) {
    e <- registry[[name]]
    if (!isTRUE(e$scope$accepts_cohort)) next
    e$params <- list()
    e$compute$fn <- function(...) stop("COMPUTATION WAS REACHED")
    h$analysis_catalog[[name]] <- e
    scope <- if (e$compute$kind %in% c("sql", "sql+r") || e$scope$max_tables != 2L)
      "final_small" else list("final_small", "final_small")
    expect_error(.omopAnalysisRun(h, name, scope = scope, assign = identical(e$mode, "assign")),
      "Disclosive", info = name)
  }
  expect_error(.omopAnalysisResolveScope(h, list("final_left", "final_right"), "intersect"), "Disclosive")
  private <- .planContext(h, NULL); on.exit(.planContextClose(private), add = TRUE)
  expect_error(.omopAnalysisResolveScope(h, "final_small", ctx = private), "Disclosive")
  expect_error(.omopAnalysisResolveScope(h, list(NULL)), "contains no population")
  expect_error(.omopAnalysisResolveScope(h, list()), "contains no population")
})

test_that("pathway windows cannot distinguish one person's exposure dates or crash empty", {
  .release_state(enabled = FALSE)
  h <- create_test_handle(20); on.exit(cleanup_handle(h))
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

test_that("all new boundary parameters use public grids including nested attrition", {
  h <- create_test_handle(20); on.exit(cleanup_handle(h))
  registry <- suppressWarnings(.omopAnalysisRegistry(h, force = TRUE))
  for (entry in registry) for (p in entry$params %||% list())
    expect_false(is.null(.dsomopReleaseParamClass(p)), info = paste(entry$name, p$name))
  entry <- registry[["dsomop:querylibrary.DEX15"]]
  a <- .omopToolsSnapReleaseParams(entry, list(prior_days = "69"))
  b <- .omopToolsSnapReleaseParams(entry, list(prior_days = "70"))
  expect_identical(a$effective, b$effective)
  expect_identical(a$effective$prior_days, "60")
  entry <- registry[["dsomop:querylibrary.COC08"]]
  expect_identical(.omopToolsSnapReleaseParams(entry, list(measurement_upper = "3.141"))$effective,
                   .omopToolsSnapReleaseParams(entry, list(measurement_upper = "3.142"))$effective)
  entry <- registry[["dsomop:derived.pathways"]]
  s <- .omopToolsSnapReleaseParams(entry, list(start_date = "2020-03-11", end_date = "2020-05-20", gap_days = "69"))
  expect_identical(s$effective, list(start_date = "2020-03-01", end_date = "2020-05-31", gap_days = "60"))
  spec <- list(kind = "recipe", population = "p", plan = .ws6_plan(
    events = list(m = .ws6_event("measurement", c(201820L, 999999L),
      where = list(var = "value", op = "<=", value = 3.141))),
    populations = list(p = list(kind = "criteria", where = list(and = list(
      list(person = list(var = "year_of_birth", op = "==", value = 1980L)),
      list(has = list(source = list(event = "m"), window = list(start = -69L, end = 69L)))))))))
  s <- .dsomopReleaseSnapDefinition(spec)
  expect_identical(s$plan$events$m$concept_set, spec$plan$events$m$concept_set)
  expect_identical(s$plan$populations$p$where$and[[2L]]$has$window, list(start = -60L, end = 60L))
  expect_equal(s$plan$events$m$where$value, 2)
  expect_identical(s$plan$populations$p$where$and[[1L]]$person$value, 1980L)
  expect_identical(.dsomopReleaseSnapDefinition(list(observed = list(before = 69L, after = 7L),
    coverage = list(gap = 7L))), list(observed = list(before = 60L, after = 7L), coverage = list(gap = 7L)))
  unknown <- list(name = "probe", params = list(list(name = "new_patient_cutoff", type = "number")))
  expect_error(.omopToolsSnapReleaseParams(unknown, list(new_patient_cutoff = 1)), "Unclassified")
})

test_that("the review's day bisection evaluates the same public estimand within a grid cell", {
  .release_state(enabled = FALSE)
  h <- create_test_handle(20); on.exit(cleanup_handle(h))
  DBI::dbExecute(h$conn, "DELETE FROM drug_exposure")
  starts <- c("2020-03-11", "2020-05-20", "2020-08-08")
  DBI::dbWriteTable(h$conn, "drug_exposure", data.frame(drug_exposure_id = 1:3, person_id = 1:3,
    drug_concept_id = 1124300L, drug_exposure_start_date = starts, drug_exposure_end_date = starts,
    drug_type_concept_id = 44818518L, quantity = 1, visit_occurrence_id = NA_integer_), append = TRUE)
  DBI::dbWriteTable(h$conn, "concept_ancestor", data.frame(ancestor_concept_id = 1539403L,
    descendant_concept_id = 1124300L, min_levels_of_separation = 1L, max_levels_of_separation = 1L), append = TRUE)
  .release_cohort(h, "final_three", 1:3)
  run <- function(prior) .omopAnalysisRun(h, "dsomop:querylibrary.DEX15",
    list(prior_days = prior, followup_days = 0L), scope = "final_three")
  a <- run(69L); b <- run(70L)
  expect_gt(nrow(a), 0L)
  expect_equal(.release_values(a), .release_values(b))
  expect_equal(nrow(run(90L)), 0L)
  entry <- suppressWarnings(.omopAnalysisRegistry(h))[["dsomop:derived.attrition"]]
  spec <- list(kind = "recipe", population = "p", plan = .ws6_plan(
    populations = list(p = list(kind = "criteria", where = list(person =
      list(var = "year_of_birth", op = ">=", value = 1960L))))))
  # A real, validated recipe preserves calendar semantics through the snapper.
  sanitized <- .omopAnalysisSanitizeParams(entry, list(attrition_spec = spec))
  snapped <- .omopToolsSnapReleaseParams(entry, sanitized)$effective
  expect_equal(snapped$attrition_spec$plan$populations$p$where$person$value, 1960L)
  expect_s3_class(.omopAnalysisRun(h, entry$name, list(attrition_spec = spec)), "data.frame")
})

test_that("nested attrition strings cannot evade grids or rewrite cohort identities", {
  .release_state(enabled = FALSE)
  h <- create_test_handle(20); on.exit(cleanup_handle(h))
  DBI::dbExecute(h$conn, "DELETE FROM condition_occurrence")
  DBI::dbExecute(h$conn, "DELETE FROM measurement")
  .release_add_condition(h, 1:20, 201820L, "2020-01-01")
  DBI::dbWriteTable(h$conn, "measurement", data.frame(measurement_id = 1:20, person_id = 1:20,
    measurement_concept_id = 3004410L, measurement_date = "2020-03-11",
    measurement_type_concept_id = 44818702L, value_as_number = 1), append = TRUE)
  run <- function(value) .release_values(.omopAnalysisRun(h, "dsomop:derived.attrition",
    list(attrition_spec = list(kind = "cohort", cohort = list(type = "condition", concept_set = 201820L,
      inclusion_criteria = list(list(table = "measurement", concept_set = 3004410L,
        temporal = list(index_window = list(start = 0L, end = value)))))))))
  a <- run(69)
  for (v in list(70, "69", "70", "+7e1", "0x45", "0x46", "0x1.18p+6")) expect_equal(run(v), a)
  expect_identical(tail(a$status, 1L), "suppressed")
  ids <- list(kind = "recipe", population = "p", plan = .ws6_plan(
    populations = list(p = list(kind = "criteria", cohort_definition_id = 30L)),
    scope = list(cohort = 30L)))
  expect_identical(.dsomopReleaseSnapDefinition(ids), ids)
  spec <- list(kind = "recipe", population = "p", plan = .ws6_plan(
    populations = list(p = list(kind = "criteria", cohort_definition_id = 30L))))
  result <- .omopAnalysisRun(h, "dsomop:derived.attrition", list(attrition_spec = spec))
  expect_true(all(result$status == "suppressed"))
  spec$plan$populations$p <- list(kind = "criteria")
  spec$plan$scope <- list(cohort = 30L)
  expect_error(.omopAnalysisRun(h, "dsomop:derived.attrition", list(attrition_spec = spec)), "Disclosive")
  expect_error(.derivedAttritionSpec(list(kind = "recipe", population = "p",
    plan = list(populations = list(p = list(kind = "criteria")), outputs = list()))), "language-2.*re-export")
})

test_that("malformed CDM dates cannot distinguish pathway scopes through an error", {
  .release_state(enabled = FALSE)
  h <- create_test_handle(20); on.exit(cleanup_handle(h))
  for (col in c("days_supply", "route_concept_id"))
    if (!col %in% DBI::dbListFields(h$conn, "drug_exposure"))
      DBI::dbExecute(h$conn, paste("ALTER TABLE drug_exposure ADD COLUMN", col, "INTEGER"))
  h$blueprint <- NULL
  .release_cohort(h, "final_clean", 1:3)
  .release_cohort(h, "final_invalid", c(1L, 2L, 7L))
  DBI::dbExecute(h$conn, "DELETE FROM drug_exposure WHERE person_id <> 7")
  DBI::dbExecute(h$conn, "UPDATE drug_exposure SET drug_exposure_start_date = 'not-a-date' WHERE person_id = 7")
  run <- function(scope) .release_values(.omopAnalysisRun(h, "dsomop:derived.pathways",
    list(start_date = "2020-01-01", end_date = "2021-01-01"), scope = scope))
  expect_equal(run("final_invalid"), run("final_clean"))
  expect_true(is.na(.derivedDate(c("not-a-date", "2020-01-01"))[1L]))
  expect_true(is.na(.derivedDate(c("2020-01-01", "not-a-date"))[2L]))
})

test_that("every complete Achilles distribution treats zero and small contributors identically", {
  .release_state()
  h <- create_test_handle(20); on.exit(cleanup_handle(h))
  rows <- .omopAchillesUpstream()
  rows <- rows[rows$distribution == 1L, , drop = FALSE]
  current <- 0L
  route <- list(policy = .dsomopDpPolicy(), protection = "realised_sticky")
  testthat::local_mocked_bindings(.omopAchillesSql = function(...) paste0(
    "SELECT person_id, 1 AS value, NULL AS event_date, person_id AS record_id, ",
    paste0("NULL AS stratum_", 1:5, collapse = ", "), " FROM person WHERE person_id <= ", current))

  for (i in seq_len(nrow(rows))) {
    fn <- .omopAchillesCompleteRelease(rows[i, , drop = FALSE])
    current <- 0L; empty <- fn(h, list(), list(), route, list())
    for (n in 1:2) {
      current <- n
      expect_identical(fn(h, list(), list(), route, list()), empty, info = rows$analysis_id[i])
    }
  }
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
  .release_state(enabled = FALSE)
  h <- create_test_handle(20); on.exit(cleanup_handle(h))
  entries <- suppressWarnings(.omopAnalysisRegistry(h))
  for (entry in entries) {
    if (!identical(entry$meta$adapter, "achilles_complete")) next
    empty <- .omopAchillesCompleteEmpty(identical(entry$disclosure$unit, "dist"))
    expect_identical(.omopAnalysisGate(h, empty, entry), empty, info = entry$name)
    for (n in 0:2) {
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
