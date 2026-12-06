.release_run <- function(h, id, params = list(), scope = NULL) {
  suppressWarnings(.omopAnalysisRun(h, id, params, scope = scope))
}

.release_cohort <- function(h, name, person_ids) {
  # Production-created temporaries carry a whole-source SQLite type
  # certificate, even when their initial contents are empty.
  .createTempTable(h, name, paste0(
    "SELECT 1 AS cohort_definition_id, 0 AS subject_id, ",
    "'2015-01-01' AS cohort_start_date, '2016-01-01' AS cohort_end_date ",
    "WHERE 0 = 1"))
  DBI::dbWriteTable(h$conn, name, data.frame(
    cohort_definition_id = 1L, subject_id = as.integer(person_ids),
    cohort_start_date = "2015-01-01", cohort_end_date = "2016-01-01"),
    append = TRUE)
  name
}

.release_dated_cohort <- function(h, name, person_ids, start = "2020-06-01",
                                  end = "2023-12-31") {
  .createTempTable(h, name, sprintf(paste0(
    "SELECT person_id AS subject_id, '%s' AS ",
    "cohort_start_date, '%s' AS cohort_end_date FROM person WHERE ",
    "person_id IN (%s)"), start, end,
    paste(as.integer(person_ids), collapse = ",")))
  name
}

.release_values <- function(df) {
  attributes(df) <- attributes(df)[c("names", "row.names", "class")]
  df
}
.ohdsi_test_options <- function(.local_envir = parent.frame()) {
  withr::local_options(list(nfilter.subset = 3, nfilter.tab = 3,
    dsomop.reference_year = 2026L), .local_envir = .local_envir)
}
