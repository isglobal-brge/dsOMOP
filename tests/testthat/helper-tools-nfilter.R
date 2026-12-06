tools_handle <- function(n_persons = 60) {
  h <- create_test_handle(n_persons = n_persons)
  conn <- h$conn
  DBI::dbExecute(conn, "ALTER TABLE drug_exposure ADD COLUMN days_supply INTEGER")
  DBI::dbExecute(conn, paste(
    "UPDATE drug_exposure SET days_supply = 30 * (drug_exposure_id % 4 + 1)"))
  DBI::dbExecute(conn, paste(
    "CREATE TABLE condition_era (condition_era_id INTEGER, person_id INTEGER,",
    "condition_concept_id INTEGER, condition_era_start_date TEXT,",
    "condition_era_end_date TEXT, condition_occurrence_count INTEGER)"))
  persons <- rep(seq_len(n_persons), times = rep_len(c(1L, 2L, 3L), n_persons))
  DBI::dbWriteTable(conn, "condition_era", data.frame(
    condition_era_id = seq_along(persons), person_id = persons,
    condition_concept_id = 201820L, condition_era_start_date = "2020-01-01",
    condition_era_end_date = as.character(
      as.Date("2020-01-01") + (seq_along(persons) * 37L) %% 900L),
    condition_occurrence_count = 1L), append = TRUE)
  DBI::dbExecute(conn, paste(
    "CREATE TABLE drug_era (drug_era_id INTEGER, person_id INTEGER,",
    "drug_concept_id INTEGER, drug_era_start_date TEXT,",
    "drug_era_end_date TEXT, drug_exposure_count INTEGER, gap_days INTEGER)"))
  DBI::dbWriteTable(conn, "drug_era", data.frame(
    drug_era_id = seq_len(n_persons), person_id = seq_len(n_persons),
    drug_concept_id = rep(c(1124300L, 1154029L), length.out = n_persons),
    drug_era_start_date = "2021-01-01",
    drug_era_end_date = as.character(
      as.Date("2021-01-01") + 10L + seq_len(n_persons) * 5L),
    drug_exposure_count = rep_len(1:12, n_persons), gap_days = 0L),
    append = TRUE)
  DBI::dbExecute(conn, paste(
    "CREATE TABLE cost (cost_id INTEGER, cost_event_id INTEGER,",
    "cost_domain_id TEXT, currency_concept_id INTEGER, total_paid REAL,",
    "paid_by_patient REAL)"))
  DBI::dbWriteTable(conn, "cost", data.frame(
    cost_id = 1:6, cost_event_id = 1:6, cost_domain_id = "Drug",
    currency_concept_id = 44818668L, total_paid = c(10, 20, 30, 40, 5, 6),
    paid_by_patient = c(1, 2, 3, 4, 1, 1)), append = TRUE)
  h
}

tools_run <- function(h, id, params = list()) {
  suppressWarnings(.omopAnalysisRun(h, paste0("dsomop:", id), params))
}
