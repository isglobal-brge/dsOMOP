test_that("FE range, care-site, sequence and hash semantics match pinned SQL", {
  expect_equal(.fe_range_group(c(NA, 0, 5, 10, 5), c(1, 1, 1, 1, 9),
    c(9, 9, 9, 9, 1)), c(2L, 1L, 2L, 3L, 1L))
  expect_true(is.na(.fe_range_group(5, NA_real_, 9)))
  visits <- data.frame(care_site_id = c(NA_real_, 20),
    visit_end_date = as.Date(c("2020-01-02", "2020-01-03")))
  details <- data.frame(care_site_id = NA_real_,
    visit_detail_end_date = as.Date("2020-01-01"))
  expect_equal(.fe_care_site(NA_real_, visits, details), 20)
  expect_equal(.fe_care_site(30, visits, details), 30)
  details$care_site_id <- 40
  expect_equal(.fe_care_site(30, visits, details), 40)
  expect_equal(.fe_sequence_id(as.Date(c("2019-12-31", "2020-02-01")),
    as.Date(c("2020-01-01", "2020-01-31")), list(timePart = "month", timeInterval = 1)), c(1, -1))
  expect_equal(.fe_sequence_id(as.Date("2019-12-31"), as.Date("2020-01-01"),
    list(timePart = "year", timeInterval = 2)), 0)
  # Independent integer oracle: both concepts hash to the 20-bit value 648055.
  expect_equal(floor(.fe_hash32(c(1, 732540)) / 4096), c(648055, 648055))
  id <- .fe_id(714, 1, "value_concept", value_as_concept_id = 1)
  expect_equal(.fe_id(714, 732540, "value_concept", value_as_concept_id = 1), id)
})

test_that("FE score vocabulary semantics are independent of native score adapters", {
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con))
  concept <- data.frame(concept_id = c(316139,314378,318773,321319,317305),
    concept_code = "x", vocabulary_id = "SNOMED", standard_concept = NA_character_,
    invalid_reason = c(NA,NA,"D",NA,NA))
  sources <- data.frame(concept_id = 10001:10010,
    concept_code = c("250.4","250.40","362.1","362.10","354","355.999","354.0","355.99","F00","F00"),
    vocabulary_id = c(rep("ICD9CM", 8), "ICD10", "ICD10CM"),
    standard_concept = NA_character_, invalid_reason = "D")
  target <- data.frame(concept_id = 600:609, concept_code = "x", vocabulary_id = "SNOMED",
    standard_concept = NA_character_, invalid_reason = "D")
  DBI::dbWriteTable(con, "concept", rbind(concept, sources, target))
  DBI::dbWriteTable(con, "concept_ancestor", data.frame(
    ancestor_concept_id = c(316139,318773,321319,320128,197930,320128,201820,195771,201820,4043731,312327,317305),
    descendant_concept_id = c(101,102,103,201,201,202,301,301,302,401,501,502)))
  DBI::dbWriteTable(con, "concept_relationship", data.frame(concept_id_1 = sources$concept_id,
    concept_id_2 = target$concept_id, relationship_id = "Maps to", invalid_reason = "D"))
  local_mocked_bindings(.fe_vocabulary_table = function(handle, table) table,
    .executeQuery = function(handle, sql) DBI::dbGetQuery(con, sql))
  def <- .fe_score_definition(NULL, "chadsvasc")
  expect_setequal(def$entries[[1]]$concepts, c(316139,314378,321319,101))
  expect_equal(def$entries[[2]]$concepts, 202)
  expect_equal(def$entries[[3]]$concepts, 302)
  expect_equal(def$entries[[4]]$concepts, 401)
  expect_setequal(def$entries[[5]]$concepts, c(317305,501))
  dcsi <- .fe_score_definition(NULL, "dcsi")
  expect_equal(.comorbidityScoreRows(dcsi, as.character(600:607), 600:607,
    as.character(600:607)), c(1,0,1,0,0,0,1,1))
  hfrs <- .fe_score_definition(NULL, "hfrs")
  expect_equal(.comorbidityScoreRows(hfrs, c("icd10", "icd10cm"), c(608,609),
    c("icd10", "icd10cm")), c(7.1,0))
  expect_equal(.fe_descendants(NULL, 320128), c(201,202))
  expect_equal(.fe_allowed_concepts(NULL, list(included = 320128, excluded = numeric(),
    include_descendants = TRUE, exclude_descendants = FALSE), c(320128,201)), c(FALSE,TRUE))
})

test_that("FE imported detailed and annual modes refuse semantic ambiguity", {
  expect_error(.fe_settings(list(temporalAnnual = TRUE, DemographicsAge = TRUE)), "DomainConcept")
  expect_error(.fe_settings(list(temporalAnnual = TRUE, temporal = TRUE, ConditionOccurrence = TRUE)), "combined")
  expect_error(.fe_settings(list(analyses = list(list(analysisId = 40,
    sqlFileName = "DomainConcept.sql", parameters = list(analysisId = 40,
      analysisName = "Condition", domainId = "Condition"))))), "all pinned")
  seq <- .fe_settings(list(temporalSequence = TRUE, ConditionOccurrence = TRUE,
    timePart = "year", timeInterval = 2, sequenceStartDay = -730, sequenceEndDay = -1))
  expect_equal(seq$timeRef, data.frame(timePart = "year", timeInterval = 2,
    sequenceStartDay = -730, sequenceEndDay = -1))
  seq$analyses[[1]]$domainTable <- "person"
  expect_equal(.fe_settings(seq)$analyses[[1]]$domainTable, "condition_occurrence")
})

test_that("FE temporal scores use index date and declared pairs stay independent", {
  roster <- data.frame(cohort_row_id = 1L, cohort_start_date = as.Date("2020-01-01"))
  local_mocked_bindings(.reduceRosterFrame = function(...) roster,
    .reducePersonFrame = function(...) data.frame(row_key = 1L, year_of_birth = 2000L, gender_concept_id = 8507L),
    .fe_score_definition = function(...) list(mode = "simple_weighted",
      entries = list(list(category = "example", weight = 1, concepts = 7))),
    .fe_rows = function(ctx, cons, table, columns, ...) {
      if (table == "condition_era") return(data.frame(row_key = 1L, condition_concept_id = 7L,
        condition_era_start_date = as.Date("2020-01-02")))
      data.frame(row_key = c(1L,1L), measurement_concept_id = c(1L,732540L),
        measurement_date = as.Date(c("2019-12-23","2019-12-30")), value_as_concept_id = c(1L,1L))
    })
  s <- list(temporal = TRUE, temporalStartDays = -10, temporalEndDays = -1,
    analyses = list(list(analysisId = 901, sqlFileName = "CharlsonIndex.sql", parameters = list(
      analysisId = 901, analysisName = "Charlson", domainId = "Condition", endDay = 30))))
  node <- list(derived = list(settings = s, analysis_id = 901, concept_id = 0))
  expect_equal(.fe_record(list(handle = NULL), node, "score", list(roster = list()))$evaluate()$score, 0)
  node$derived <- list(settings = list(temporal = TRUE, MeasurementValueAsConcept = TRUE,
    temporalStartDays = c(-10,-5), temporalEndDays = c(-6,-1)),
    analysis_id = 704, concept_id = 732540, value_as_concept_id = 1, time_id = 2)
  settings <- .fe_settings(node$derived$settings)
  node$derived$analysis_id <- settings$analyses[[1]]$analysisId
  expect_equal(.fe_record(list(handle = NULL), node, "value", list(roster = list()))$evaluate()$value, 1L)
})

test_that("one colliding person cannot change other FE contributions", {
  roster <- data.frame(cohort_row_id = 1:6, cohort_start_date = as.Date("2020-01-01"))
  rows <- data.frame(row_key = 1:6, measurement_concept_id = 732540L,
    measurement_date = as.Date("2019-12-30"), value_as_concept_id = 1L)
  local_mocked_bindings(.reduceRosterFrame = function(...) roster,
    .fe_rows = function(...) rows)
  settings <- .fe_settings(list(MeasurementValueAsConceptLongTerm = TRUE))
  node <- list(derived = list(settings = settings$source,
    analysis_id = settings$analyses[[1]]$analysisId, concept_id = 732540,
    value_as_concept_id = 1))
  values <- function() .fe_record(list(handle = NULL), node, "value", list(roster = list()))$evaluate()$value
  expect_equal(values(), rep(1L, 6))
  roster <- rbind(roster, data.frame(cohort_row_id = 7L, cohort_start_date = as.Date("2020-01-01")))
  rows <- rbind(rows, data.frame(row_key = 7L, measurement_concept_id = 1L,
    measurement_date = as.Date("2019-12-30"), value_as_concept_id = 1L))
  expect_equal(values(), c(rep(1L, 6), 0L))
})

test_that("FE data ambiguity stays private and never changes the error path", {
  roster <- data.frame(cohort_row_id = 1L, cohort_start_date = as.Date("2020-01-01"))
  local_mocked_bindings(.reduceRosterFrame = function(...) roster,
    .reducePersonFrame = function(...) data.frame(row_key = 1L, year_of_birth = 2000L),
    .reducePeriodFrame = function(...) data.frame(row_key = c(1L, 1L),
      start_date = as.Date(c("2019-01-01", "2019-02-01")),
      end_date = as.Date(c("2020-02-01", "2020-03-01"))),
    .fe_rows = function(...) data.frame(row_key = c(1L,1L), measurement_concept_id = 3004249L,
      measurement_date = as.Date("2019-12-31"), value_as_number = c(110, 999),
      unit_concept_id = c(8876L, 9876L)))
  settings <- .fe_settings(list(DemographicsPriorObservationTime = TRUE))
  node <- list(derived = list(settings = settings$source,
    analysis_id = settings$analyses[[1]]$analysisId, concept_id = 0))
  expect_true(is.na(.fe_record(list(handle = NULL), node, "op", list(roster = list()))$evaluate()$op))
  node$derived <- list(settings = list(MeasurementValueLongTerm = TRUE),
    analysis_id = 706, concept_id = 3004249, unit_concept_id = 8876)
  expect_equal(.fe_record(list(handle = NULL), node, "value", list(roster = list()))$evaluate()$value, 110)
})
