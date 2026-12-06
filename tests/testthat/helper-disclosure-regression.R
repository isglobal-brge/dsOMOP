# Disclosure regression tests: within-result differences, model designs and dates.
.dr2111_handle <- function() {
  h <- create_test_handle(40)
  .setLegacyTestPersonKey(h, "disclosure-2-11-1", .local_envir = parent.frame())
  .buildBlueprint(h)
  suppressWarnings(.omopAnalysisRegistry(h))
  h
}
.dr2111_scope <- function(h, ids = 1:40, name = "disclosure_scope") {
  DBI::dbExecute(h$conn, paste0("DROP TABLE IF EXISTS ", name))
  DBI::dbWriteTable(h$conn, name, data.frame(subject_id = ids,
    cohort_start_date = "2020-01-01", cohort_end_date = "2020-12-31"), temporary = TRUE)
  register_test_temp(h, name)
  name
}
.dr2111_conditions <- function(h, ids, concepts = 4000002L, dates = "2020-02-14") {
  DBI::dbExecute(h$conn, "DELETE FROM condition_occurrence")
  DBI::dbWriteTable(h$conn, "condition_occurrence", data.frame(
    condition_occurrence_id = seq_along(ids), person_id = ids,
    condition_concept_id = concepts, condition_start_date = dates,
    condition_end_date = dates, condition_type_concept_id = 44818518L), append = TRUE)
}
.dr2111_run <- function(h, id, scope = NULL, params = list())
  .omopAnalysisRun(h, id, scope = scope, params = params)

