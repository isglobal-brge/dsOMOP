# Regressions from review2 probes p10, p12, p13, p14 and debug-snapdate.
.review2_spec <- function(name = "m", day = "2020-08-07", value = 7.3) {
  plan <- .ws6_plan(
    events = stats::setNames(list(.ws6_event("measurement", 3004410L,
      where = list(and = list(
        list(var = "measurement_date", op = "<=", value = day),
        list(var = "value", op = "<=", value = value))))), name),
    populations = stats::setNames(list(list(kind = "criteria", where = list(has = list(
      source = list(event = name), op = ">=", n = 7L)))), name))
  plan$variables <- stats::setNames(list(list(source = list(event = name),
    reducer = list(fn = "count", window = list(start = -69L, end = 69L)))), name)
  list(kind = "recipe", population = name, plan = plan)
}

test_that("N1: schema positions, never analyst map names, control snapping", {
  for (name in c("m", "x_concept_id", "ids", "include", "version", "cohorts")) {
    spec <- .review2_spec(name)
    spec$plan$intervals <- stats::setNames(list(list(source = list(event = name), gap = 69L)), name)
    spec$plan$outputs <- stats::setNames(list(list(rows = name, format = "wide",
      options = list(time_window = list(start = -69L, end = 69L)))), name)
    expect_no_error(.irPrepare(spec$plan))
    snapped <- .dsomopReleaseSnapDefinition(spec)
    ev <- snapped$plan$events[[name]]
    expect_identical(unname(ev$where$and[[1L]]$value), "2020-08-01", info = name)
    expect_equal(ev$where$and[[2L]]$value, 5, info = name)
    expect_identical(snapped$plan$populations[[name]]$where$has$n, 5L, info = name)
    expect_identical(snapped$plan$variables[[name]]$reducer$window,
      list(start = -60L, end = 60L), info = name)
    expect_identical(snapped$plan$intervals[[name]]$gap, 60L, info = name)
    expect_identical(snapped$plan$outputs[[name]]$options$time_window,
      list(start = -60L, end = 60L), info = name)
  }
})

test_that("N1: numeric-expression aliases cannot impersonate physical concept columns", {
  spec <- .review2_spec()
  for (name in c("x_concept_id", "year", "ids")) {
    spec$plan$variables$result <- list(derived = list(kind = "number_derive",
      inputs = list(list(alias = name, variable = spec$plan$variables$m, stage = "canonical")),
      exprs = list(version = 1L, assign = list(list(name = "answer", expr = list(ifelse = list(
        test = list(var = name, op = "<=", value = 7.3), yes = list(lit = 1L), no = list(lit = 0L)))))),
      unit = "count", result = "answer"))
    expect_no_error(.irPrepare(spec$plan))
    s <- .dsomopReleaseSnapDefinition(spec)
    expect_equal(s$plan$variables$result$derived$exprs$assign[[1L]]$expr$ifelse$test$value, 5)
    expect_no_error(.irPrepare(s$plan))
  }
})

test_that("N1 and N3: date attrition executes and bisection finds only the month boundary", {
  .release_state(enabled = FALSE)
  h <- create_test_handle(20); on.exit(cleanup_handle(h))
  DBI::dbExecute(h$conn, "DELETE FROM measurement")
  DBI::dbWriteTable(h$conn, "measurement", data.frame(measurement_id = 1:3, person_id = 1:3,
    measurement_concept_id = 3004410L, measurement_date = c("2020-03-11", "2020-05-20", "2020-08-08"),
    measurement_type_concept_id = 44818702L, value_as_number = c(5.1, 6.2, 7.3)), append = TRUE)
  run <- function(name, day) {
    spec <- .review2_spec(name, day, 100)
    spec$plan$populations[[name]]$where$has$n <- 1L
    .omopAnalysisRun(h, "dsomop:derived.attrition", list(attrition_spec = spec))
  }
  for (name in c("m", "m_concept_id")) {
    a <- run(name, "2020-08-07"); b <- run(name, "2020-08-08")
    expect_identical(.release_values(a), .release_values(b))
    expect_identical(tail(a$status, 1L), "suppressed")
    lo <- as.Date("2020-01-01"); hi <- as.Date("2020-12-31")
    while (as.numeric(hi - lo) > 1) {
      mid <- lo + floor(as.numeric(hi - lo) / 2)
      if (identical(tail(run(name, format(mid))$status, 1L), "released")) hi <- mid else lo <- mid
    }
    expect_identical(format(hi), "2020-09-01")
  }
})

test_that("N3: date wire types and all schema concept positions survive snapping", {
  spec <- .review2_spec()
  spec$plan$events$m$visit <- list(type = list(9201L, 9202L))
  spec$plan$events$m$circe <- list(gender = list(8507L, 8532L),
    visit_concepts = list(9201L), start_offset = 0L)
  spec$plan$events$m$where$and[[3L]] <- list(var = "measurement_concept_id", op = "in",
    value = list(3004410L, 3020891L))
  spec$plan$concept_sets <- list(version = list(concepts = list(201820L),
    exclude = list(concepts = list(4000002L))))
  expect_no_error(.irPrepare(spec$plan))
  s <- .dsomopReleaseSnapDefinition(spec)
  expect_identical(s$plan$events$m$where$and[[1L]]$value, "2020-08-01")
  expect_identical(s$plan$events$m$visit, spec$plan$events$m$visit)
  expect_identical(s$plan$events$m$circe$gender, spec$plan$events$m$circe$gender)
  expect_identical(s$plan$events$m$circe$visit_concepts, list(9201L))
  expect_identical(s$plan$events$m$circe$start_offset, 0L)
  expect_identical(s$plan$events$m$where$and[[3L]], spec$plan$events$m$where$and[[3L]])
  expect_identical(s$plan$concept_sets, spec$plan$concept_sets)
  expect_no_error(.irPrepare(s$plan))
  spec$plan$events$m$circe$start_offset <- 69L
  expect_error(.dsomopReleaseSnapDefinition(spec), "Aggregate recipe.*shifted event")
})

test_that("N2: vocabulary padding and no-op exclusions cannot mint outcome keys", {
  h <- create_test_handle(); on.exit(cleanup_handle(h))
  key <- function(def) .omopInteropOutcomeKey(.omopInteropOutcomeSource(h, list(outcome_definition = def)))
  for (desc in c(FALSE, TRUE)) {
    base <- list(concepts = 201820L, descendants = desc)
    for (junk in 2000000001:2000000020) {
      expect_identical(key(base), key(list(concepts = c(201820L, junk), descendants = desc)))
      expect_identical(key(base), key(list(concepts = 201820L, exclude = c(junk, 4000002L), descendants = desc)))
    }
    # A vocabulary-present but unused concept still changes the question.
    expect_false(identical(key(base), key(list(concepts = c(201820L, 4000002L), descendants = desc))))
    expect_identical(.omopOutcomeSource(h, "2000000001", "0")$id_list, "NULL")
  }
  expect_identical(key(list(concepts = 2000000001L)), key(list(concepts = 2000000002L)))
  expect_identical(key(list(concepts = 201820L, exclude = 201820L)), key(list(concepts = 2000000001L)))
  expect_error(.omopControlOutcome(list(concepts = rep(201820L, 10001L))), "10000")
  # Broken vocabulary links cannot rescue an absent root or keep an absent
  # descendant in a definition. These checks never inspect patient tables.
  DBI::dbWriteTable(h$conn, "concept_ancestor", data.frame(
    ancestor_concept_id = c(2000000001L, 201820L),
    descendant_concept_id = c(4000002L, 2000000002L),
    min_levels_of_separation = 1L, max_levels_of_separation = 1L), append = TRUE)
  expect_identical(key(list(concepts = 2000000001L)), key(list(concepts = 2000000002L)))
  expect_identical(key(list(concepts = 201820L)), key(list(concepts = 201820L, descendants = FALSE)))
})

test_that("N2: padded CohortMethod and negative-control releases replay one draw", {
  .release_state()
  h <- create_test_handle(80); on.exit(cleanup_handle(h))
  DBI::dbExecute(h$conn, "UPDATE observation_period SET observation_period_start_date = '2019-01-01', observation_period_end_date = '2021-01-01'")
  DBI::dbExecute(h$conn, "DELETE FROM condition_occurrence")
  .release_add_condition(h, c(1:10, 41:50), 201820L, "2020-01-15")
  .release_dated_cohort(h, "nc_target", 1:40, "2020-01-01", "2020-02-01")
  .release_dated_cohort(h, "nc_comparator", 41:80, "2020-01-01", "2020-02-01")
  run <- function(ids) .release_values(.release_run(h, "dsomop:cm.effect_estimate",
    list(outcome_definition = list(concepts = ids, descendants = FALSE), model_type = "poisson", tar_start_offset = 0L),
    scope = list("nc_target", "nc_comparator")))
  base <- run(201820L)
  for (junk in 2000000001:2000000020) expect_identical(run(c(junk, 201820L, 201820L)), base)
})

test_that("N2: all outcome-key callers use expanded vocabulary identities", {
  .release_state()
  h <- create_test_handle(40); on.exit(cleanup_handle(h))
  DBI::dbExecute(h$conn, "UPDATE observation_period SET observation_period_start_date = '2020-01-01', observation_period_end_date = '2021-12-31'")
  DBI::dbExecute(h$conn, "DELETE FROM condition_occurrence")
  DBI::dbExecute(h$conn, "DELETE FROM drug_exposure")
  .release_add_condition(h, 1:40, 201820L, "2020-06-10")
  .release_add_condition(h, 1:40, 201820L, "2021-06-01")
  DBI::dbWriteTable(h$conn, "drug_exposure", data.frame(drug_exposure_id = 1:40,
    person_id = 1:40, drug_concept_id = 1124300L, drug_exposure_start_date = "2020-06-01",
    drug_exposure_end_date = "2020-06-30", drug_type_concept_id = 38000177L), append = TRUE)
  # Synthetic vocabulary aliases: either root expands to the same pair.
  DBI::dbWriteTable(h$conn, "concept_ancestor", data.frame(
    ancestor_concept_id = c(201820L, 4000002L, 1124300L, 1154029L),
    descendant_concept_id = c(4000002L, 201820L, 1154029L, 1124300L),
    min_levels_of_separation = 1L, max_levels_of_separation = 1L), append = TRUE)
  .release_dated_cohort(h, "review2_alias", 1:40, "2020-01-01", "2021-12-31")
  run <- function(name, params) .release_values(.release_run(h, paste0("dsomop:", name), params, scope = "review2_alias"))
  a <- run("char.time_to_event", list(outcome_concept_id = 201820L))
  expect_gt(nrow(a), 0L)
  expect_identical(a, run("char.time_to_event", list(outcome_concept_id = 4000002L)))
  a <- run("txpath.duration_eras", list(filter_treatments = 1124300L))
  expect_gt(nrow(a), 0L)
  expect_identical(a, run("txpath.duration_eras", list(filter_treatments = 1154029L)))
  a <- run("sccs.incidence_rate_ratio", list(exposure_concept_id = 1124300L, outcome_concept_id = 201820L, window = 30L))
  expect_gt(nrow(a), 0L)
  expect_identical(a, run("sccs.incidence_rate_ratio", list(exposure_concept_id = 1154029L, outcome_concept_id = 4000002L, window = 30L)))
  expect_identical(.omopTxPathFilterPredicate(h, "drug_concept_id", 2000000001L), "1 = 0")
  expect_identical(.omopTxPathFilterPredicate(h, "drug_concept_id", NULL), "")
})
