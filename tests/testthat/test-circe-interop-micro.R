# Small private compiler oracle for the documented Circe-BE SQL semantics.
# No patient rows or private failure lists leave an aggregate endpoint.
test_that("Circe phases, windows, date adjustment, censoring and collapse execute", {
  h <- create_test_handle(40L)
  on.exit(cleanup_handle(h))
  .ws7_keys(list(h))
  DBI::dbExecute(h$conn, "DELETE FROM observation_period")
  DBI::dbWriteTable(h$conn, "observation_period", data.frame(observation_period_id = 1:40,
    person_id = 1:40, observation_period_start_date = "2020-01-01",
    observation_period_end_date = "2020-12-31", period_type_concept_id = 0L), append = TRUE)
  DBI::dbExecute(h$conn, "DELETE FROM condition_occurrence")
  DBI::dbWriteTable(h$conn, "condition_occurrence", data.frame(condition_occurrence_id = 1:5,
    person_id = c(1L, 1L, 1L, 1L, 2L), condition_concept_id = 201820L,
    condition_start_date = c("2020-01-01", "2020-01-10", "2020-01-12", "2020-02-01", "2020-01-01")), append = TRUE)
  DBI::dbExecute(h$conn, "DELETE FROM measurement")
  DBI::dbWriteTable(h$conn, "measurement", data.frame(measurement_id = 1:2, person_id = 1L,
    measurement_concept_id = 3004249L, measurement_date = c("2020-01-10", "2020-02-01"), value_as_number = 12), append = TRUE)
  DBI::dbExecute(h$conn, "DELETE FROM death")
  DBI::dbWriteTable(h$conn, "death", data.frame(person_id = 1L, death_date = "2020-01-15"), append = TRUE)
  definition <- list(PrimaryCriteria = list(CriteriaList = list(list(ConditionOccurrence = list())),
    PrimaryCriteriaLimit = list(Type = "All"), ObservationWindow = list(PriorDays = 0L, PostDays = 0L)),
    QualifiedLimit = list(Type = "All"), ExpressionLimit = list(Type = "All"),
    EndStrategy = list(DateOffset = list(DateField = "EndDate", Offset = 0L)),
    CollapseSettings = list(CollapseType = "ERA", EraPad = 1L))
  rows <- function(x) {
    pop <- dsOMOPClient::recipe_import_circe(x, id = "p")
    recipe <- dsOMOPClient::omop_recipe(populations = pop,
      outputs = dsOMOPClient::omop_output("o", rows = "p", format = "membership"))
    run <- .ws7_ctx(h, dsOMOPClient::recipe_to_plan(recipe))
    on.exit(.ws7_close(run))
    f <- .compilePopulationByName(run$cctx, "p")$roster
    result <- .fetchFragment(run$cctx, f, c("subject_id", "cohort_start_date"))
    result <- result[, c("subject_id", "cohort_start_date", "cohort_end_date")]
    result[] <- lapply(result, as.character)
    result
  }
  a <- rows(definition)
  expect_equal(a$cohort_start_date, c("2020-01-01", "2020-01-10", "2020-02-01", "2020-01-01"))
  expect_equal(a$cohort_end_date, c("2020-01-02", "2020-01-13", "2020-02-02", "2020-01-02"))
  x <- definition
  x$PrimaryCriteria$ObservationWindow$PriorDays <- 5L
  x$CensorWindow <- list(StartDate = "2020-01-11", EndDate = "2020-02-01")
  expect_equal(rows(x)$cohort_start_date, c("2020-01-11", "2020-02-01"))
  expect_equal(rows(x)$cohort_end_date, c("2020-01-13", "2020-02-01"))
  x <- definition
  x$AdditionalCriteria <- list(Type = "ALL", CriteriaList = list(list(
    Criteria = list(Measurement = list(ValueAsNumber = list(Op = "gte", Value = 10))),
    StartWindow = list(Start = list(Days = 0L, Coeff = -1L), End = list(Days = 0L, Coeff = 1L)),
    Occurrence = list(Type = 2L, Count = 1L))))
  x$QualifiedLimit <- list(Type = "Last")
  expect_equal(rows(x)$cohort_start_date, "2020-02-01")
  x$PrimaryCriteria$PrimaryCriteriaLimit <- list(Type = "First")
  expect_equal(nrow(rows(x)), 0L)
  x$PrimaryCriteria$ObservationWindow$PriorDays <- 5L
  expect_equal(rows(x)$cohort_start_date, "2020-01-10")
  x <- definition
  x$EndStrategy$DateOffset <- list(DateField = "StartDate", Offset = 10L)
  x$CensoringCriteria <- rep(list(list(Death = list())), 12L)
  a <- rows(x)
  expect_equal(a$cohort_start_date, c("2020-01-01", "2020-02-01", "2020-01-01"))
  expect_equal(a$cohort_end_date, c("2020-01-15", "2020-02-11", "2020-01-11"))
  x <- definition
  x$PrimaryCriteria$CriteriaList[[1L]]$ConditionOccurrence <- list(
    DateAdjustment = list(StartOffset = 2L, EndWith = "START_DATE", EndOffset = 5L),
    OccurrenceStartDate = list(Op = "bt", Value = "2020-01-10", Extent = "2020-01-15"))
  expect_equal(rows(x)$cohort_start_date, "2020-01-12")
  expect_equal(rows(x)$cohort_end_date, "2020-01-17")
  x$PrimaryCriteria$CriteriaList[[1L]]$ConditionOccurrence$First <- TRUE
  expect_equal(nrow(rows(x)), 0L)
  DBI::dbExecute(h$conn, "UPDATE person SET year_of_birth = CASE WHEN person_id = 1 THEN 1960 ELSE 2010 END, gender_concept_id = 8507")
  x <- definition
  x$AdditionalCriteria <- list(Type = "AT_LEAST", Count = 2L, DemographicCriteriaList = list(
    list(Age = list(Op = "gte", Value = 50L)), list(Gender = list(list(CONCEPT_ID = 8507L)))))
  expect_equal(unique(rows(x)$subject_id), "1")
  x$AdditionalCriteria$Type <- "AT_MOST"
  x$AdditionalCriteria$Count <- 1L
  expect_equal(unique(rows(x)$subject_id), "2")
  x <- definition
  x$AdditionalCriteria <- list(Type = "ALL", CriteriaList = list(list(Criteria = list(Measurement = list()),
    Occurrence = list(Type = 2L, Count = 1L), EndWindow = list(
      Start = list(Days = 0L, Coeff = 1L), End = list(Days = 0L, Coeff = 1L), UseIndexEnd = TRUE))))
  expect_equal(rows(x)$cohort_start_date, c("2020-01-10", "2020-02-01"))

  DBI::dbExecute(h$conn, "DELETE FROM visit_occurrence")
  DBI::dbWriteTable(h$conn, "visit_occurrence", data.frame(visit_occurrence_id = 1:3,
    person_id = 1L, visit_concept_id = c(9201L, 9202L, 9202L),
    visit_start_date = c("2020-01-01", "2020-01-10", "2020-01-10"),
    visit_end_date = c("2020-01-02", "2020-01-11", "2020-01-11")), append = TRUE)
  DBI::dbExecute(h$conn, "UPDATE condition_occurrence SET visit_occurrence_id = CASE condition_occurrence_id WHEN 1 THEN 1 WHEN 2 THEN 2 END")
  DBI::dbExecute(h$conn, "UPDATE measurement SET visit_occurrence_id = CASE measurement_id WHEN 1 THEN 2 END")
  x <- definition
  x$ConceptSets <- list(list(id = 0L, expression = list(items = list(list(concept = list(CONCEPT_ID = 9201L))))))
  selectors <- list(VisitType = list(list(CONCEPT_ID = 9201L), list(CONCEPT_ID = 9202L)),
    VisitTypeCS = list(CodesetId = 0L, IsExclusion = TRUE))
  x$PrimaryCriteria$CriteriaList <- list(list(ConditionOccurrence = selectors))
  expect_equal(rows(x)$cohort_start_date, "2020-01-10")
  x$AdditionalCriteria <- list(Type = "ALL", CriteriaList = list(list(
    Criteria = list(Measurement = c(selectors, list(ValueAsNumber = list(Op = "gte", Value = 11.99995),
      Age = list(Op = "gte", Value = 50.9)))), RestrictVisit = TRUE,
    Occurrence = list(Type = 2L, Count = 1L))))
  expect_equal(rows(x)$cohort_start_date, "2020-01-10")
  DBI::dbExecute(h$conn, "UPDATE measurement SET visit_occurrence_id = 3 WHERE measurement_id = 1")
  expect_equal(nrow(rows(x)), 0L)
  x$AdditionalCriteria <- NULL
  x$PrimaryCriteria$CriteriaList[[1L]]$ConditionOccurrence$VisitType <- list(list(CONCEPT_ID = 9201L))
  expect_equal(nrow(rows(x)), 0L)

  DBI::dbExecute(h$conn, "UPDATE observation_period SET observation_period_end_date = '2021-12-31' WHERE person_id = 1")
  x <- definition
  x$PrimaryCriteria$CriteriaList <- list(list(ObservationPeriod = list(AgeAtEnd = list(Op = "eq", Value = 61.9))))
  expect_equal(rows(x)$subject_id, "1")
  x$ConceptSets <- list(list(id = 0L, expression = list(items = list(list(concept = list(CONCEPT_ID = 8507L))))))
  x$PrimaryCriteria$CriteriaList <- list(list(ConditionOccurrence = list(GenderCS = list(CodesetId = 0L))))
  expect_equal(nrow(rows(x)), 4L)
})

test_that("Circe additions retain structural caps and typed demographic admission", {
  group <- list(circe_group = list(type = "AT_LEAST", count = 1L,
    criteria = rep(list(list(person = list(var = "gender_concept_id", op = "==", value = 8507L))), 1025L)))
  expect_gt(.irTreeStats(group)$nodes, 1024L)
  expect_gt(.irTreeStats(group)$values, 1024L)
  trees <- .irPredicateTrees(list(populations = list(p = list(index = list(circe = list(additional = group))))))
  expect_length(trees, 1L)
  expect_true(grepl("/index/circe/additional", trees[[1L]]$path, fixed = TRUE))
  expect_true("population.circe" %in% .irOperations(list(populations = list(p = list(kind = "index", index = list(circe = list()))))))
})


test_that("mixed concept expansion branches subtract global exclusions", {
  h <- create_test_handle(10L)
  on.exit(cleanup_handle(h))
  DBI::dbExecute(h$conn, "INSERT INTO concept_relationship (concept_id_1, concept_id_2, relationship_id, valid_start_date, valid_end_date) VALUES (44000001, 201820, 'Maps to', '1970-01-01', '2099-12-31')")
  mixed <- list(concepts = list(201820L), include_descendants = TRUE,
    union = list(list(concepts = list(201820L), include_mapped = TRUE)),
    exclude = list(concepts = list(201821L, 201822L)))
  expect_equal(.resolveConceptSetNode(h, mixed)$ids, c(201820L, 44000001L))
  mixed$exclude <- list(concepts = list(201820L), include_descendants = TRUE, include_mapped = TRUE)
  expect_identical(.resolveConceptSetNode(h, mixed)$state, "none")
})

test_that("Circe eras retain actual observed days across gaps, children and set operations", {
  h <- create_test_handle(10L)
  on.exit(cleanup_handle(h))
  .ws7_keys(list(h))
  DBI::dbExecute(h$conn, "DELETE FROM observation_period")
  DBI::dbWriteTable(h$conn, "observation_period", data.frame(observation_period_id = 1:2,
    person_id = 1L, observation_period_start_date = c("2020-01-01", "2020-02-01"),
    observation_period_end_date = c("2020-01-10", "2020-02-10"), period_type_concept_id = 0L), append = TRUE)
  DBI::dbExecute(h$conn, "DELETE FROM condition_occurrence")
  DBI::dbWriteTable(h$conn, "condition_occurrence", data.frame(condition_occurrence_id = 1:2,
    person_id = 1L, condition_concept_id = 201820L,
    condition_start_date = c("2020-01-05", "2020-02-05")), append = TRUE)
  x <- list(PrimaryCriteria = list(CriteriaList = list(list(ConditionOccurrence = list())),
    PrimaryCriteriaLimit = list(Type = "All")), QualifiedLimit = list(Type = "All"),
    ExpressionLimit = list(Type = "All"), CollapseSettings = list(CollapseType = "ERA", EraPad = 30L))
  for (crop in c(FALSE, TRUE)) {
    if (crop) x$CensorWindow <- list(StartDate = "2020-01-15")
    p <- dsOMOPClient::recipe_import_circe(x, id = "p")
    native <- dsOMOPClient::omop_population("native", index = dsOMOPClient::omop_index(dsOMOPClient::omop_event("condition_occurrence")))
    empty <- dsOMOPClient::omop_population("empty", index = dsOMOPClient::omop_index(dsOMOPClient::omop_event("condition_occurrence", 0L)))
    child <- dsOMOPClient::omop_population("child", parent_id = "p")
    changed <- dsOMOPClient::omop_population("changed", parent_id = "p", coverage = dsOMOPClient::omop_coverage("earliest"))
    mixed <- dsOMOPClient::omop_population("mixed", union = c("p", "native"))
    both <- dsOMOPClient::omop_population("both", intersect = c("p", "native"))
    diff <- dsOMOPClient::omop_population("diff", setdiff = c("p", "empty"))
    recipe <- dsOMOPClient::omop_recipe(populations = list(p, native, empty, child, changed, mixed, both, diff),
      outputs = dsOMOPClient::omop_output("o", rows = "p", format = "membership"))
    run <- .ws7_ctx(h, dsOMOPClient::recipe_to_plan(recipe))
    tryCatch({
      days <- function(id) {
        pop <- .compilePopulationByName(run$cctx, id)
        .intervalReducerValues(run$cctx, "observed_days", pop$roster, "final",
          window = list(start = 0L, end = 60L, anchor = "index"), cov = pop$coverage,
          names = list(bounds = paste0("circe_bounds_", id), stream = paste0("circe_stream_", id)))$value
      }
      expected <- if (crop) 10L else 16L
      for (id in c("p", "child", "both", "diff")) expect_equal(days(id), expected, info = id)
      expect_equal(sort(days("mixed")), sort(c(6L, expected)))
      expect_equal(days("changed"), if (crop) integer() else 6L)
    }, finally = .ws7_close(run))
  }
})
