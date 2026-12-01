# Exhaustive catalogue microchecks; one small synthetic CDM, no vendor suite.
.catalogue_micro_handle <- function() {
  h <- create_test_handle(40)
  fields <- utils::read.csv(system.file("ohdsi", "OMOP_CDMv5.4_Field_Level.csv",
    package = "dsOMOP"), stringsAsFactors = FALSE)
  tables <- c("person", "observation_period", "provider", "location", "care_site",
    "visit_occurrence", "visit_detail", "condition_occurrence", "drug_exposure",
    "drug_era", "condition_era", "procedure_occurrence", "observation",
    "measurement", "device_exposure", "payer_plan_period", "cost", "note", "death")
  for (table in tables) {
    f <- fields[fields$cdmTableName == table, ]
    x <- stats::setNames(lapply(seq_len(nrow(f)), function(i) {
      name <- f$cdmFieldName[i]; type <- f$cdmDatatype[i]
      if (name == "year_of_birth") return(rep(1980L, 40))
      if (name == "cost_domain_id") return(rep("Drug", 40))
      if (grepl("date", type)) return(rep(if (grepl("end", name)) "2022-12-31" else "2020-01-01", 40))
      if (grepl("integer|bigint|float", type)) return(if (name == "person_id" ||
        name == paste0(table, "_id")) 1:40 else rep(1L, 40))
      rep("", 40)
    }), f$cdmFieldName)
    DBI::dbWriteTable(h$conn, table, as.data.frame(x), overwrite = TRUE)
  }
  h$blueprint <- NULL
  h
}

test_that("every catalogue item has a definition, disclosure class and route", {
  h <- new.env(parent = emptyenv()); h$target_dialect <- "sqlite"
  registry <- suppressWarnings(.omopAnalysisRegistry(h))
  for (e in registry) {
    expect_true(length(e$meta$definition) > 0L, info = e$name)
    expect_true(nzchar(e$disclosure$class), info = e$name)
    expect_true(nzchar(e$disclosure$protection), info = e$name)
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
  withr::local_options(list(dsomop.tools.mode = "standard", nfilter.subset = 3,
                            nfilter.tab = 3, dsomop.nfilter.band = 5))
  h <- .catalogue_micro_handle(); on.exit(cleanup_handle(h))
  registry <- suppressWarnings(.omopAnalysisRegistry(h))
  entries <- Filter(function(e) identical(e$meta$adapter, "achilles_complete") &&
    grepl("^dsomop:achilles[.]", e$name), registry)
  expect_equal(length(entries), 224L)
  for (e in entries) {
    if (e$meta$availability == "private_only") {
      expect_error(e$compute$fn(NULL, NULL, list()), "private|custodian|Orphan|Local|Location|Source", info = e$name)
      next
    }
    raw <- e$compute$fn(h, list(entry = e), list())
    out <- .omopAnalysisGate(h, raw, e)
    expect_identical(names(out), .omopAchillesCompleteColumns(e$disclosure$unit == "dist"), info = e$name)
    expect_false(any(grepl("person_id|source_value|min_value|max_value", names(out))), info = e$name)
    if (nrow(out)) {
      expect_true(all(out$count_value %% 5 == 0), info = e$name)
      expect_true(all(out$n_persons %% 5 == 0), info = e$name)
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
  withr::local_options(list(dsomop.tools.mode = "standard"))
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

test_that("new distributions replay capped noisy histograms and mask exact fallback", {
  .release_state()
  h <- .catalogue_micro_handle(); on.exit(cleanup_handle(h))
  run <- function() suppressWarnings(.omopAnalysisRun(h, "achilles.1815"))
  first <- run(); second <- run()
  expect_identical(first, second)
  label <- attr(first, "dsomop_protection")
  expect_identical(label$protection, "realised_sticky")
  expect_true(is.data.frame(label$value_histograms))
  expect_true(nrow(label$value_histograms) > 0)
  expect_true(all(is.na(first$avg_value)))
  expect_false(any(grepl("person_id|min_value|max_value", names(first))))
  withr::with_options(list(dsomop.tools.mode = "standard"), {
    h$analysis_catalog <- NULL
    fallback <- run()
    expect_true(all(is.na(fallback$avg_value)))
    expect_true(all(is.na(fallback$median_value)))
  })
  DBI::dbExecute(h$conn, "DELETE FROM measurement WHERE person_id > 2")
  h$analysis_catalog <- NULL
  small <- run()
  fallback <- withr::with_options(list(dsomop.tools.mode = "standard"), run())
  expect_equal(nrow(small), 0L)
  expect_equal(nrow(fallback), 0L)
  for (n in 1:0) {
    DBI::dbExecute(h$conn, paste("DELETE FROM measurement WHERE person_id >", n))
    expect_identical(run(), small)
    expect_identical(withr::with_options(list(dsomop.tools.mode = "standard"), run()), fallback)
  }
})

test_that("existing standard and protected Achilles twins exclude outside-period records", {
  .release_state()
  h <- .catalogue_micro_handle(); on.exit(cleanup_handle(h))
  e <- .omopAchillesConceptCountEntries(h)[["dsomop:achilles.400"]]
  before <- e$compute$fn(h, list(), list())
  DBI::dbExecute(h$conn, "UPDATE condition_occurrence SET condition_start_date = '2010-01-01' WHERE person_id = 1")
  after <- e$compute$fn(h, list(), list())
  expect_equal(before$count_value - after$count_value, 1)
  # Adding overlapping observation periods cannot multiply the record basis.
  DBI::dbExecute(h$conn, "INSERT INTO observation_period SELECT observation_period_id + 100, person_id, observation_period_start_date, observation_period_end_date, period_type_concept_id FROM observation_period")
  expect_equal(e$compute$fn(h, list(), list()), after)
  protected <- .omopReleaseRunDistinctConcepts("condition")
  policy <- .omopToolsReleaseRoute(h, list(run = protected, fixed_basis = FALSE), FALSE)
  expect_true(is.data.frame(protected(h, list(), list(), policy, list())$df))
})

test_that("pinned HADES counts require their own person support", {
  h <- create_test_handle(40); on.exit(cleanup_handle(h))
  DBI::dbWriteTable(h$conn, "target_counts", data.frame(characterization_target_id = 1:2,
    setting_id = 1L, n_events = c(1000L, 50L), n_people = c(2L, 40L)))
  e <- .omopHadesCatalogueEntries(h, list())[["dsomop:hades.characterization.target_counts"]]
  out <- .omopAnalysisGate(h, e$compute$fn(h, list(), list()), e)
  expect_equal(out$characterization_target_id, 2L)
  expect_equal(out$n_events, 50)
  expect_equal(out$n_people, 40)
})

test_that("co-occurrence counts, ranks and string strata share suppression and banding", {
  withr::local_options(list(nfilter.subset = 5, nfilter.tab = 3, dsomop.nfilter.band = 5))
  h <- .catalogue_micro_handle(); on.exit(cleanup_handle(h))
  DBI::dbExecute(h$conn, "INSERT INTO condition_occurrence SELECT condition_occurrence_id + 100, person_id, 2, condition_start_date, condition_start_datetime, condition_end_date, condition_end_datetime, condition_type_concept_id, condition_status_concept_id, stop_reason, provider_id, visit_occurrence_id, visit_detail_id, condition_source_value, condition_source_concept_id, condition_status_source_value FROM condition_occurrence")
  DBI::dbExecute(h$conn, "UPDATE condition_occurrence SET condition_concept_id = 3 WHERE person_id <= 2 AND condition_concept_id = 2")
  row <- .omopAchillesUpstream(); row <- row[row$analysis_id == 424, , drop = FALSE]
  out <- .omopAchillesSqlPairs(h, list(), row)
  expect_setequal(paste(out$stratum_1, out$stratum_2), c("1 2", "2 1"))
  expect_true(all(out$count_value %% 5 == 0))
  expect_equal(as.numeric(out$stratum_4), out$count_value)
  expect_true(all(as.numeric(out$stratum_5) %% 5 == 0))
  expect_true(all(out$stratum_3 == "1"))
})

test_that("HADES attrition coalesces small residual losses", {
  h <- create_test_handle(40); on.exit(cleanup_handle(h))
  withr::local_options(list(nfilter.subset = 5, nfilter.tab = 3))
  DBI::dbWriteTable(h$conn, "target_attrition", data.frame(characterization_target_id = 1L,
    setting_id = 1L, attr_order = 1:4, n_events = c(100L, 99L, 80L, 70L),
    n_people = c(40L, 38L, 35L, 30L)))
  e <- .omopHadesCatalogueEntries(h, list())[["dsomop:hades.characterization.target_attrition"]]
  out <- .omopAnalysisGate(h, e$compute$fn(h, list(), list()), e)
  expect_identical(out$attr_order, c(1L, 3L, 4L))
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
  withr::local_options(list(nfilter.subset = 5, nfilter.tab = 3, dsomop.nfilter.band = 5))
  h <- new.env(parent = emptyenv()); h$target_dialect <- "sqlite"
  entries <- suppressWarnings(.omopAnalysisRegistry(h))
  for (e in entries) {
    if (!identical(e$meta$adapter, "querylibrary_catalogue") ||
        !identical(e$meta$availability, "supported")) next
    df <- as.data.frame(stats::setNames(lapply(e$meta$output_fields, function(x)
      if (x == "n_persons") 4 else if (x == "n_records") 1000 else "1"), e$meta$output_fields))
    expect_equal(nrow(.omopAnalysisGate(h, df, e)), 0L, info = e$name)
    df$unexpected <- "private"
    expect_error(.omopAnalysisGate(h, df, e), "schema", info = e$name)
  }
})

test_that("new QueryLibrary aliases cannot borrow support from orphan keys", {
  .release_state()
  h <- .catalogue_micro_handle(); on.exit(cleanup_handle(h))
  spec <- .dsomopToolsReviewedQueries()[["condition.duration_stats"]]
  record_spec <- .dsomopToolsReviewedQueries()[["condition_era.length_stats"]]
  expect_equal(nrow(.dsomopToolsPersonValues(h, spec, NULL)), 40L)
  expect_equal(nrow(.omopReleaseRecordSubstrate(h, record_spec, NULL, "concept")), 40L)
  DBI::dbExecute(h$conn, "UPDATE condition_occurrence SET condition_type_concept_id = 8507")
  DBI::dbExecute(h$conn, "UPDATE payer_plan_period SET plan_concept_id = 8507")
  for (id in c("PP02", "CO14", "CO22")) {
    expect_true(nrow(suppressWarnings(.omopAnalysisRun(h, paste0("querylibrary.", id)))) > 0)
  }
  for (table in c("condition_occurrence", "condition_era", "payer_plan_period", "observation_period"))
    DBI::dbExecute(h$conn, paste0("UPDATE ", table, " SET person_id = person_id + 100000"))
  expect_equal(nrow(.dsomopToolsPersonValues(h, spec, NULL)), 0L)
  expect_equal(nrow(.omopReleaseRecordSubstrate(h, record_spec, NULL, "concept")), 0L)
  for (id in c("PP02", "CO14", "CO22")) {
    expect_equal(nrow(suppressWarnings(.omopAnalysisRun(h, paste0("querylibrary.", id)))), 0L)
  }
  expect_error(.omopReleaseUnavailableLongPeriod(h, list()), "[Dd]isclos")
  expect_error(suppressWarnings(.omopAnalysisRun(h, "querylibrary.OP01")), "[Dd]isclos")
})

test_that("standard QueryLibrary aliases honour unequal person floors", {
  h <- new.env(parent = emptyenv()); h$target_dialect <- "sqlite"
  withr::local_options(list(dsomop.tools.mode = "standard", nfilter.subset = 5, nfilter.tab = 3))
  registry <- suppressWarnings(.omopAnalysisRegistry(h))
  for (id in c("PP02", "CO14", "CO22")) {
    entry <- registry[[paste0("dsomop:querylibrary.", id)]]
    raw <- data.frame(n_persons = 4, n_records = 1000)
    expect_equal(nrow(.omopAnalysisGate(h, raw, entry)), 0L, info = id)
  }
})
