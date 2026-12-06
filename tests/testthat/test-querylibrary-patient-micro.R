# Each code-owned patient port is exercised on a tiny complete-column fixture.
# This file is independent of the full analysis-catalog smoke suite.
test_that("automatic QueryLibrary ports retain person support in every released cell", {
  source(test_path("helper-db.R"), local = TRUE)
  h <- create_test_handle(n_persons = 18)
  on.exit(cleanup_handle(h))
  con <- h$conn
  add <- function(table, column, type = "INTEGER") {
    if (!column %in% DBI::dbListFields(con, table)) DBI::dbExecute(con,
      paste("ALTER TABLE", table, "ADD COLUMN", column, type))
  }
  for (field in c("care_site_id", "location_id")) add("person", field)
  for (table in c("condition_occurrence", "drug_exposure")) {
    add(table, "stop_reason", "TEXT"); add(table, "provider_id")
  }
  add("drug_exposure", "refills")
  add("drug_exposure", "days_supply")
  add("visit_occurrence", "care_site_id")
  DBI::dbExecute(con, "CREATE TABLE care_site (care_site_id INTEGER, place_of_service_concept_id INTEGER)")
  DBI::dbExecute(con, "CREATE TABLE location (location_id INTEGER, zip TEXT)")
  DBI::dbExecute(con, "CREATE TABLE provider (provider_id INTEGER, specialty_concept_id INTEGER)")
  DBI::dbExecute(con, "INSERT INTO care_site VALUES (1, 8507)")
  DBI::dbExecute(con, "INSERT INTO location VALUES (1, '12345')")
  DBI::dbExecute(con, "INSERT INTO provider VALUES (1, 8507)")
  DBI::dbExecute(con, "UPDATE person SET care_site_id=1, location_id=1")
  DBI::dbExecute(con, "UPDATE visit_occurrence SET care_site_id=1")
  for (table in c("condition_occurrence", "drug_exposure")) {
    DBI::dbExecute(con, paste0("UPDATE ", table, " SET provider_id=1, stop_reason=CASE WHEN person_id=1 THEN 'INVALID' ELSE 'uncontrolled-private-label' END"))
  }
  DBI::dbExecute(con, "UPDATE drug_exposure SET refills=1")
  for (domain in c("condition", "drug")) {
    table <- paste0(domain, "_era")
    start <- paste0(domain, "_era_start_date"); end <- paste0(domain, "_era_end_date")
    value <- if (domain == "condition") "condition_occurrence_count" else "drug_exposure_count"
    DBI::dbExecute(con, paste0("CREATE TABLE ", table, " (", domain, "_era_id INTEGER, person_id INTEGER, ", domain, "_concept_id INTEGER, ", start, " DATE, ", end, " DATE, ", value, " INTEGER)"))
    data <- data.frame(id=1:18, person_id=1:18, concept_id=if(domain=="condition")201820L else 1127433L,
                      start=as.Date("2020-01-01"), end=as.Date("2020-02-01"), value=1L)
    names(data) <- c(paste0(domain,"_era_id"), "person_id", paste0(domain,"_concept_id"), start, end, value)
    data[[start]] <- as.character(data[[start]]); data[[end]] <- as.character(data[[end]])
    DBI::dbWriteTable(con, table, data, append=TRUE)
  }
  DBI::dbExecute(con, "CREATE TABLE payer_plan_period (person_id INTEGER, payer_plan_period_start_date DATE, payer_plan_period_end_date DATE, plan_concept_id INTEGER)")
  DBI::dbExecute(con, "INSERT INTO payer_plan_period SELECT person_id, '2020-01-01', '2021-01-01', 0 FROM person")
  dsOMOP:::.buildBlueprint(h, force=TRUE)
  entries <- suppressWarnings(dsOMOP:::.omopAnalysisRegistry(h))
  specs <- dsOMOP:::.omopQueryLibraryPatientSpecs()
  threshold <- dsOMOP:::.omopDisclosureSettings()$nfilter_count
  for (id in names(specs)) {
    entry <- entries[[paste0("dsomop:querylibrary.", id)]]
    if (entry$disclosure$classification == "DISCLOSIVE") {
      expect_error(dsOMOP:::.omopAnalysisRun(h, entry$name), "Closed:", info = id)
      next
    }
    out <- dsOMOP:::.omopAnalysisRun(h, entry$name)
    expect_true(is.data.frame(out), info=id)
    expect_identical(names(out), entry$meta$output_fields, info=id)
    expect_false(any(grepl("person_id|stop_reason|(^|_)zip$", names(out))), info=id)
    expect_false(any(vapply(out, function(x) any(as.character(x) == "uncontrolled-private-label", na.rm=TRUE), logical(1))), info=id)
    if (nrow(out)) {
      expect_true(all(out$n_persons >= 0), info=id)
      expect_false(any(out$n_persons > 0 & out$n_persons < min(3L, threshold)), info=id)
      expect_true(all(out$n_persons %% 1L == 0), info=id)
    }
  }
  # One person can have many records: record multiplicity never becomes support.
  expect_error(dsOMOP:::.omopAnalysisRun(h, "dsomop:querylibrary.CO20"), "Closed:")
  expect_true("concept_id" %in% names(dsOMOP:::.omopAnalysisRun(h, "dsomop:querylibrary.CO25")))
  # A 2020-Feb through 2021-Mar period touches February and March twice,
  # each other calendar month once. The month domain is independent of data.
  DBI::dbExecute(con, "UPDATE observation_period SET observation_period_start_date='2020-02-01', observation_period_end_date='2021-03-01'")
  periods <- DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM observation_period")$n
  coverage <- entries[["dsomop:querylibrary.OP10"]]$compute$fn(h, list(), list())
  expect_setequal(coverage$calendar_month, 1:12)
  expect_equal(coverage$n_records, ifelse(coverage$calendar_month %in% 2:3, 2, 1) * periods)
  DBI::dbExecute(con, "INSERT INTO drug_era SELECT drug_era_id+100, person_id, drug_concept_id, '2020-03-01', '2020-03-31', drug_exposure_count FROM drug_era")
  gaps <- entries[["dsomop:querylibrary.DER07"]]$compute$fn(h, list(), list())
  expect_equal(gaps$median_value, 29)
  expect_equal(gaps$n_persons, 18)
  DBI::dbExecute(con, "DELETE FROM death")
  DBI::dbExecute(con, "INSERT INTO death (person_id, death_date) SELECT person_id, '2020-02-15' FROM person")
  DBI::dbExecute(con, "INSERT INTO condition_era SELECT condition_era_id+100, person_id, condition_concept_id, '2020-03-01', '2020-04-01', condition_occurrence_count FROM condition_era")
  before_death <- entries[["dsomop:querylibrary.CE06"]]$compute$fn(h, list(), list())
  expect_equal(before_death$n_persons, 18)
  expect_equal(before_death$n_records, 18)
  # Dangling event keys cannot create phantom people or provide cell support.
  DBI::dbExecute(con, "UPDATE condition_occurrence SET person_id=person_id+100000")
  orphan <- dsOMOP:::.omopAnalysisRun(h, "dsomop:querylibrary.CO10")
  expect_true(nrow(orphan) == 0L || all(orphan$n_persons == 0 & orphan$n_records == 0))
})
