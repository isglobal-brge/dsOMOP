test_that("every catalogue item has a definition, disclosure class and route", {
  h <- new.env(parent = emptyenv()); h$target_dialect <- "sqlite"
  registry <- suppressWarnings(.omopAnalysisRegistry(h))
  for (e in registry) {
    expect_true(length(e$meta$definition) > 0L, info = e$name)
    expect_true(nzchar(e$disclosure$class), info = e$name)
    expect_true(nzchar(e$disclosure$release_rule), info = e$name)
    expect_true(nzchar(e$disclosure$rationale), info = e$name)
    expect_true(is.logical(e$disclosure$potentially_disclosive), info = e$name)
  }
  source <- .omopAchillesUpstream()
  expect_equal(nrow(source), 294L)
  expect_setequal(names(registry)[grepl("^dsomop:achilles[.]", names(registry))],
                   paste0("dsomop:achilles.", source$analysis_id))
  expect_equal(nrow(.achillesListAnalyses(h)), 294L)
  models <- .omopHadesModels()
  expect_setequal(names(registry)[grepl("^dsomop:hades[.]", names(registry)) &
    !grepl("^dsomop:hades[.]featureextraction[.]", names(registry))],
    vapply(models, function(x) paste0("dsomop:hades.", tolower(x$package), ".", x$table), character(1)))
})

test_that("all new Achilles kernels execute on a complete tiny CDM", {
  withr::local_options(list(nfilter.subset = 3,
                            nfilter.tab = 3))
  h <- .catalogue_micro_handle(); on.exit(cleanup_handle(h))
  registry <- suppressWarnings(.omopAnalysisRegistry(h))
  entries <- Filter(function(e) identical(e$meta$adapter, "achilles_complete") &&
    grepl("^dsomop:achilles[.]", e$name), registry)
  expect_equal(length(entries), 224L)
  for (e in entries) {
    if (e$disclosure$classification == "DISCLOSIVE") {
      expect_error(e$compute$fn(NULL, NULL, list()), "Closed:", info = e$name)
      next
    }
    raw <- e$compute$fn(h, list(entry = e), list())
    out <- .omopAnalysisGate(h, raw, e)
    expect_identical(names(out), .omopAchillesCompleteColumns(e$disclosure$unit == "dist"), info = e$name)
    expect_false(any(grepl("person_id|source_value|min_value|max_value", names(out))), info = e$name)
    if (nrow(out)) {
      expect_true(all(out$count_value == 0 | out$count_value >= 3), info = e$name)
      expect_true(all(out$n_persons == 0 | out$n_persons >= 3), info = e$name)
    }
  }
})

test_that("every added count route rejects repeated records from too few persons", {
  withr::local_options(list(nfilter.subset = 5, nfilter.tab = 3))
  h <- new.env(parent = emptyenv()); h$target_dialect <- "sqlite"
  entries <- .omopAchillesCompleteEntries(h, list())
  for (e in entries) {
    if (e$meta$availability != "supported") next
    df <- .omopAchillesCompleteEmpty(e$disclosure$unit == "dist")
    df[1L, ] <- NA
    df$analysis_id <- e$meta$analysis_id
    df$count_value <- 1000
    df$n_persons <- 2
    expect_equal(nrow(.omopAnalysisGate(h, df, e)), 0L, info = e$name)
  }
})

test_that("state questions automatically use the declared fixed geography variant", {
  withr::local_options(list())
  h <- .catalogue_micro_handle(); on.exit(cleanup_handle(h))
  DBI::dbExecute(h$conn, "UPDATE location SET zip = '12345', state = 'private label'")
  # Forty people linked to one care site cannot supply forty entity counts.
  expect_equal(nrow(suppressWarnings(.omopAnalysisRun(h, "achilles.1102"))), 0L)
  DBI::dbExecute(h$conn, "UPDATE person SET care_site_id = person_id")
  for (ids in list(c(1100L, 1101L), c(1102L, 1103L))) {
    a <- suppressWarnings(.omopAnalysisRun(h, paste0("achilles.", ids[1L])))
    b <- suppressWarnings(.omopAnalysisRun(h, paste0("achilles.", ids[2L])))
    expect_true(nrow(b) > 0L)
    expect_identical(b$stratum_1, a$stratum_1)
    expect_true(all(b$stratum_1 %in% c(as.character(0:9), "Unknown")))
    expect_identical(b$count_value, a$count_value)
    expect_false(any(grepl("private label|12345", unlist(b))))
  }
})



test_that("pinned HADES counts require their own person support", {
  h <- create_test_handle(40); on.exit(cleanup_handle(h))
  DBI::dbWriteTable(h$conn, "target_counts", data.frame(characterization_target_id = 1:2,
    setting_id = 1L, n_events = c(1000L, 50L), n_people = c(2L, 40L)))
  e <- .omopHadesCatalogueEntries(h, list())[["dsomop:hades.characterization.target_counts"]]
  out <- .omopAnalysisGate(h, e$compute$fn(h, list(), list()), e)
  expect_equal(nrow(out), 0L)
  DBI::dbExecute(h$conn, "UPDATE target_counts SET n_people = 40")
  out <- .omopAnalysisGate(h, e$compute$fn(h, list(), list()), e)
  expect_equal(out$characterization_target_id, 1:2)
  expect_equal(out$n_events, c(1000, 50))
  expect_equal(out$n_people, c(40, 40))
})

test_that("co-occurrence counts, ranks and string strata share suppression and tabulation", {
  withr::local_options(list(nfilter.subset = 5, nfilter.tab = 3))
  h <- .catalogue_micro_handle(); on.exit(cleanup_handle(h))
  DBI::dbExecute(h$conn, "INSERT INTO condition_occurrence SELECT condition_occurrence_id + 100, person_id, 2, condition_start_date, condition_start_datetime, condition_end_date, condition_end_datetime, condition_type_concept_id, condition_status_concept_id, stop_reason, provider_id, visit_occurrence_id, visit_detail_id, condition_source_value, condition_source_concept_id, condition_status_source_value FROM condition_occurrence")
  DBI::dbExecute(h$conn, "UPDATE condition_occurrence SET condition_concept_id = 3 WHERE person_id <= 2 AND condition_concept_id = 2")
  row <- .omopAchillesUpstream(); row <- row[row$analysis_id == 424, , drop = FALSE]
  out <- .omopAchillesSqlPairs(h, list(), row)
  expect_equal(nrow(out), 0L)
  DBI::dbExecute(h$conn, "UPDATE condition_occurrence SET condition_concept_id = 2 WHERE condition_concept_id = 3")
  out <- .omopAchillesSqlPairs(h, list(), row)
  expect_setequal(paste(out$stratum_1, out$stratum_2), c("1 2", "2 1"))
  expect_true(all(out$count_value == 0 | out$count_value >= 3))
  expect_equal(as.numeric(out$stratum_4), out$count_value)
  expect_equal(as.numeric(out$stratum_5), c(40, 40))
  expect_true(all(out$stratum_3 == "1"))
})

test_that("HADES attrition withholds sequences with small residual losses", {
  h <- create_test_handle(40); on.exit(cleanup_handle(h))
  withr::local_options(list(nfilter.subset = 5, nfilter.tab = 3))
  DBI::dbWriteTable(h$conn, "target_attrition", data.frame(characterization_target_id = 1L,
    setting_id = 1L, attr_order = 1:4, n_events = c(100L, 99L, 80L, 70L),
    n_people = c(40L, 38L, 35L, 30L)))
  e <- .omopHadesCatalogueEntries(h, list())[["dsomop:hades.characterization.target_attrition"]]
  out <- .omopAnalysisGate(h, e$compute$fn(h, list(), list()), e)
  expect_equal(nrow(out), 0L)
  DBI::dbExecute(h$conn, "UPDATE target_attrition SET n_people = 45 - 5 * attr_order")
  out <- .omopAnalysisGate(h, e$compute$fn(h, list(), list()), e)
  expect_equal(out$attr_order, 1:4)
  expect_false("n_events" %in% names(out))
})

test_that("every new HADES count projection withholds unsupported event statistics", {
  h <- create_test_handle(40); on.exit(cleanup_handle(h))
  withr::local_options(list(nfilter.subset = 5, nfilter.tab = 3))
  models <- .omopHadesModels(); specs <- .omopHadesCountSpecs()
  for (model in models) {
    spec <- specs[[paste(model$package, model$table, sep = "/")]]
    if (is.null(spec)) next
    keys <- stats::setNames(rep(list(1L), length(spec$keys)), spec$keys)
    counts <- stats::setNames(rep(list(1000L), length(spec$counts)), spec$counts)
    small <- as.data.frame(c(keys, counts)); small[[spec$persons]] <- 4L
    small$outcomes <- 1000L; small$n_events <- 1000L
    DBI::dbWriteTable(h$conn, model$table, small, overwrite = TRUE)
    expect_equal(nrow(.omopHadesCountRun(model, spec)(h, list(), list())), 0L, info = model$table)
    small[[spec$persons]] <- 40L
    DBI::dbWriteTable(h$conn, model$table, small, overwrite = TRUE)
    out <- .omopHadesCountRun(model, spec)(h, list(), list())
    expect_identical(names(out), unique(c(spec$keys, spec$counts)), info = model$table)
    if (model$table == "sccs_time_to_event") expect_false("outcomes" %in% names(out))
    if (!is.null(spec$sequence)) expect_false("n_events" %in% names(out))
  }
})

test_that("all automatic QueryLibrary patient variants respect the person floor", {
  withr::local_options(list(nfilter.subset = 5, nfilter.tab = 3))
  h <- new.env(parent = emptyenv()); h$target_dialect <- "sqlite"
  entries <- suppressWarnings(.omopAnalysisRegistry(h))
  for (e in entries) {
    if (!identical(e$meta$adapter, "querylibrary_catalogue") ||
        !identical(e$meta$availability, "supported") ||
        !identical(e$disclosure$classification, "SAFE")) next
    df <- as.data.frame(stats::setNames(lapply(e$meta$output_fields, function(x)
      if (x == "n_persons") 4 else if (x %in% e$disclosure$count_cols) 1000 else "1"), e$meta$output_fields))
    expect_equal(nrow(.omopAnalysisGate(h, df, e)), 0L, info = e$name)
    df$unexpected <- "private"
    expect_error(.omopAnalysisGate(h, df, e), "schema", info = e$name)
  }
})

test_that("new QueryLibrary aliases cannot borrow support from orphan keys", {
  .ohdsi_test_options()
  h <- .catalogue_micro_handle(); on.exit(cleanup_handle(h))
  spec <- .dsomopToolsReviewedQueries()[["condition.duration_stats"]]
  record_spec <- .dsomopToolsReviewedQueries()[["condition_era.length_stats"]]
  expect_equal(sum(.dsomopToolsSummary(h, spec, NULL)$n_persons), 40)
  expect_equal(sum(.dsomopToolsSummary(h, record_spec, NULL)$n_persons), 40)
  DBI::dbExecute(h$conn, "UPDATE condition_occurrence SET condition_type_concept_id = 8507")
  DBI::dbExecute(h$conn, "UPDATE payer_plan_period SET plan_concept_id = 8507")
  for (id in c("CO14", "CO22")) {
    expect_true(nrow(suppressWarnings(.omopAnalysisRun(h, paste0("querylibrary.", id)))) > 0)
  }
  for (table in c("condition_occurrence", "condition_era", "payer_plan_period", "observation_period"))
    DBI::dbExecute(h$conn, paste0("UPDATE ", table, " SET person_id = person_id + 100000"))
  expect_equal(sum(.dsomopToolsSummary(h, spec, NULL)$n_persons), 0)
  expect_equal(sum(.dsomopToolsSummary(h, record_spec, NULL)$n_persons), 0)
  for (id in c("CO14", "CO22")) {
    expect_equal(nrow(suppressWarnings(.omopAnalysisRun(h, paste0("querylibrary.", id)))), 0L)
  }
  expect_error(.omopAnalysisRun(h, "querylibrary.PP02"), "Closed:")
  out <- .omopAnalysisRun(h, "querylibrary.OP01")
  expect_false(any(unlist(out[intersect(c("n_persons", "n_records"), names(out))]) > 0, na.rm = TRUE))
})

test_that("standard QueryLibrary aliases honour unequal person floors", {
  h <- new.env(parent = emptyenv()); h$target_dialect <- "sqlite"
  withr::local_options(list(nfilter.subset = 5, nfilter.tab = 3))
  registry <- suppressWarnings(.omopAnalysisRegistry(h))
  for (id in c("CO14", "CO22")) {
    entry <- registry[[paste0("dsomop:querylibrary.", id)]]
    raw <- data.frame(n_persons = 4, n_records = 1000)
    expect_equal(nrow(.omopAnalysisGate(h, raw, entry)), 0L, info = id)
  }
})
