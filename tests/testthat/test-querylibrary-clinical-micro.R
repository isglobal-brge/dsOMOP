# Small semantic fixtures for the closed clinical-selection path. All release
# calls still use AnalysisRun; private compute checks assert boundary selection.
.ql_clinical_fixture <- function() {
  source(test_path("helper-db.R"), local = TRUE)
  h <- create_test_handle(n_persons = 18)
  con <- h$conn
  for (table in c("condition_occurrence", "drug_exposure", "measurement",
                  "procedure_occurrence", "death", "concept_ancestor", "concept_relationship", "observation_period")) {
    DBI::dbExecute(con, paste("DELETE FROM", table))
  }
  DBI::dbExecute(con, "ALTER TABLE drug_exposure ADD COLUMN days_supply INTEGER")
  DBI::dbExecute(con, "ALTER TABLE person ADD COLUMN location_id INTEGER")
  DBI::dbExecute(con, "CREATE TABLE location (location_id INTEGER, zip TEXT)")
  DBI::dbExecute(con, "INSERT INTO location VALUES(1,'12345')")
  DBI::dbExecute(con, "UPDATE person SET location_id=1")
  for (domain in c("condition", "drug")) {
    DBI::dbExecute(con, paste0("CREATE TABLE ", domain, "_era (", domain,
      "_era_id INTEGER, person_id INTEGER, ", domain, "_concept_id INTEGER, ",
      domain, "_era_start_date TEXT, ", domain, "_era_end_date TEXT)"))
  }
  DBI::dbExecute(con, "INSERT INTO observation_period SELECT person_id,person_id,'2019-12-01','2022-01-01',0 FROM person")
  dsOMOP:::.buildBlueprint(h, force=TRUE)
  h
}
.ql_clinical_run <- function(h, id, params=list(), protected=FALSE) {
  if (protected) return(dsOMOP:::.omopAnalysisRun(h, paste0("dsomop:querylibrary.", id), params=params))
  suppressWarnings(dsOMOP:::.omopAnalysisRegistry(h))[[paste0("dsomop:querylibrary.", id)]]$compute$fn(h,list(),params)
}
.ql_clinical_ancestor <- function(con, parent, child) {
  DBI::dbWriteTable(con,"concept_ancestor",data.frame(ancestor_concept_id=parent,
    descendant_concept_id=child,min_levels_of_separation=0L,max_levels_of_separation=1L),append=TRUE)
}
.ql_clinical_concept <- function(con, id, vocabulary, code, class="Clinical Finding", standard="S", name="Public test concept") {
  DBI::dbWriteTable(con,"concept",data.frame(concept_id=id,concept_name=name,
    domain_id=if(class=="Ingredient") "Drug" else "Condition",vocabulary_id=vocabulary,
    concept_class_id=class,standard_concept=standard,concept_code=code),append=TRUE)
}
.ql_clinical_relationship <- function(con, from, to, relationship) {
  DBI::dbWriteTable(con,"concept_relationship",data.frame(concept_id_1=from,
    concept_id_2=to,relationship_id=relationship),append=TRUE)
}

test_that("clinical outcomes suppress singleton cases and use first eligible dates", {
  h <- .ql_clinical_fixture(); con <- h$conn
  on.exit(DBI::dbDisconnect(con))
  .ql_clinical_ancestor(con, 900001, 900002)
  DBI::dbExecute(con,"INSERT INTO condition_era SELECT person_id,person_id,900002,'2020-07-01','2020-08-01' FROM person")
  # Earlier diagnosis lacks180 prior days; first-eligible must remain July.
  DBI::dbExecute(con,"INSERT INTO condition_era SELECT person_id+100,person_id,900002,'2020-01-01','2020-01-31' FROM person")
  DBI::dbExecute(con,"INSERT INTO death(person_id,death_date) VALUES(1,'2020-07-02'),(2,'2020-02-01')")
  args <- list(phenotype_ancestor_id=900001L)
  raw <- .ql_clinical_run(h,"COC05",args)
  expect_equal(raw$n_persons[raw$case_status==1],1)
  expect_equal(raw$n_persons[raw$case_status==0],17)
  expect_equal(nrow(.ql_clinical_run(h,"COC05",args,TRUE)),0L)
  survival <- .ql_clinical_run(h,"COC06",args)
  expect_equal(survival$n_persons,1)
  expect_true(is.na(survival$median_value))
  DBI::dbExecute(con,"UPDATE death SET death_date='2021-06-26' WHERE person_id=1")
  DBI::dbExecute(con,"INSERT INTO death(person_id,death_date) VALUES(3,'2021-06-27')")
  expect_equal(.ql_clinical_run(h,"COC05",args),raw) #360 included;361 excluded.
  # Duplicate observation/vocabulary rows and orphan clinical keys cannot add
  # people to either status or alter the selected index.
  DBI::dbExecute(con,"INSERT INTO observation_period SELECT observation_period_id+100,person_id,observation_period_start_date,observation_period_end_date,period_type_concept_id FROM observation_period")
  .ql_clinical_ancestor(con,900001,900002)
  DBI::dbExecute(con,"INSERT INTO condition_era VALUES(1001,100001,900002,'2020-07-01','2020-08-01')")
  DBI::dbExecute(con,"INSERT INTO observation_period VALUES(1001,100001,'2019-01-01','2022-01-01',0)")
  DBI::dbExecute(con,"INSERT INTO death(person_id,death_date) VALUES(100001,'2020-07-02')")
  expect_equal(.ql_clinical_run(h,"COC05",args),raw)
  expect_error(.ql_clinical_run(h,"COC05",list(phenotype_ancestor_id="900001 OR 1=1")),"Invalid")
  expect_error(.ql_clinical_run(h,"COC05",list(unreviewed=1)),"Unknown")
  expect_error(.ql_clinical_run(h,"COC05",list(outcome_days=-1)),"Invalid")

  .ql_clinical_ancestor(con,900010,900011); .ql_clinical_ancestor(con,900020,900021)
  DBI::dbExecute(con,"INSERT INTO drug_exposure(drug_exposure_id,person_id,drug_concept_id,drug_exposure_start_date,drug_exposure_end_date) SELECT person_id,person_id,900011,'2020-01-01','2020-02-01' FROM person")
  DBI::dbExecute(con,"INSERT INTO drug_exposure(drug_exposure_id,person_id,drug_concept_id,drug_exposure_start_date,drug_exposure_end_date) VALUES(101,1,900021,'2020-01-15','2020-02-15'),(102,2,900021,'2020-02-01','2020-03-01'),(103,3,900099,'2020-01-15','2020-02-15')")
  overlap_args <- list(first_ancestor_id=900010L,second_ancestor_id=900020L)
  overlap <- .ql_clinical_run(h,"DEX14",overlap_args)
  expect_equal(overlap$n_persons[overlap$case_status==1],1)
  expect_equal(overlap$n_persons[overlap$case_status==0],17)
  expect_equal(nrow(.ql_clinical_run(h,"DEX14",overlap_args,TRUE)),0L)

  .ql_clinical_concept(con,900030,"ICD9CM","088.81",standard=NA_character_)
  .ql_clinical_relationship(con,900031,900030,"Mapped from")
  DBI::dbExecute(con,"INSERT INTO condition_era VALUES(2001,1,900031,'2020-01-01','2020-02-01')")
  geography <- .ql_clinical_run(h,"COC09",protected=TRUE)
  expect_equal(nrow(geography),0L)
  expect_false(any(as.character(unlist(geography))=="12345"))
})

test_that("clinical windows retain exact boundaries and bounded person reductions", {
  h <- .ql_clinical_fixture(); con <- h$conn
  on.exit(DBI::dbDisconnect(con))
  .ql_clinical_ancestor(con,900001,900002)
  for (values in list(c(0,"2007-12-01",900002),c(100,"2008-01-10",900002),
                      c(200,"2008-01-05",900003),c(300,"2008-01-11",900004),c(400,"2008-01-10",900005))) {
    DBI::dbExecute(con,paste0("INSERT INTO condition_era SELECT person_id+",values[1],",person_id,",values[3],",'",values[2],"','2008-02-01' FROM person"))
  }
  expect_setequal(.ql_clinical_run(h,"CE07",list(index_ancestor_id=900001L))$concept_id,c(900003,900004,900005))
  monthly <- .ql_clinical_run(h,"CE08",list(index_ancestor_id=900001L))
  expect_true(all(is.finite(monthly$median_value))); expect_equal(monthly$n_persons,18)
  DBI::dbExecute(con,"DELETE FROM condition_era")
  DBI::dbExecute(con,"INSERT INTO condition_era SELECT person_id,person_id,900002,'2020-07-01','2020-07-31' FROM person")
  DBI::dbExecute(con,"INSERT INTO procedure_occurrence(procedure_occurrence_id,person_id,procedure_concept_id,procedure_date) SELECT person_id,person_id,2002382,CASE WHEN person_id<=6 THEN '2020-05-02' WHEN person_id<=12 THEN '2020-05-01' ELSE '2020-07-02' END FROM person")
  expect_error(.ql_clinical_run(h,"COC07",list(phenotype_ancestor_id=900001L)), "Closed:")
  DBI::dbExecute(con,"INSERT INTO measurement(measurement_id,person_id,measurement_concept_id,measurement_date,value_as_number,unit_concept_id) SELECT person_id,person_id,3000905,CASE WHEN person_id<=6 THEN '2020-06-24' WHEN person_id<=12 THEN '2020-06-23' ELSE '2020-07-08' END,3.5,CASE WHEN person_id<=12 THEN 8961 ELSE 999 END FROM person")
  expect_error(.ql_clinical_run(h,"COC08",list(phenotype_ancestor_id=900001L)), "Closed:")

  .ql_clinical_concept(con,900010,"RxNorm","ingredient",class="Ingredient")
  .ql_clinical_ancestor(con,900011,900010)
  DBI::dbExecute(con,"INSERT INTO drug_era SELECT person_id,person_id,900010,CASE WHEN person_id<=6 THEN '2020-07-01' WHEN person_id<=12 THEN '2020-07-31' ELSE '2020-08-01' END,'2021-01-01' FROM person")
  therapy_args <- list(condition_ancestor_id=900001L,indication_ancestor_id=900011L)
  therapy <- .ql_clinical_run(h,"COC01",therapy_args)
  expect_equal(therapy$n_persons,12); expect_equal(therapy$n_records,12)
  DBI::dbExecute(con,"INSERT INTO condition_era SELECT condition_era_id+100,person_id,condition_concept_id,condition_era_start_date,condition_era_end_date FROM condition_era")
  DBI::dbExecute(con,"INSERT INTO observation_period SELECT observation_period_id+100,person_id,observation_period_start_date,observation_period_end_date,period_type_concept_id FROM observation_period")
  expect_equal(.ql_clinical_run(h,"COC01",therapy_args),therapy)

  DBI::dbExecute(con,"DELETE FROM drug_era")
  DBI::dbExecute(con,"INSERT INTO drug_era SELECT person_id,person_id,900010,'2020-01-01','2020-07-19' FROM person")
  .ql_clinical_ancestor(con,900010,900012)
  # Two exposures sum to 100 days over a 200-day era.
  DBI::dbExecute(con,"INSERT INTO drug_exposure(drug_exposure_id,person_id,drug_concept_id,drug_exposure_start_date,drug_exposure_end_date,days_supply) SELECT person_id,person_id,900012,'2020-02-01','2020-03-01',50 FROM person")
  DBI::dbExecute(con,"INSERT INTO drug_exposure(drug_exposure_id,person_id,drug_concept_id,drug_exposure_start_date,drug_exposure_end_date,days_supply) SELECT person_id+100,person_id,900012,'2020-04-01','2020-05-01',50 FROM person")
  adherence <- .ql_clinical_run(h,"DEX16",list(ingredient_concept_id=900010L))
  expect_equal(adherence$median_value[adherence$measure_code==1], .5)
  expect_equal(adherence$median_value[adherence$measure_code==2], 200)
  expect_equal(adherence$n_persons,c(18,18))
  .ql_clinical_ancestor(con,900010,900012)
  expect_equal(.ql_clinical_run(h,"DEX16",list(ingredient_concept_id=900010L)),adherence)
})

test_that("treatment classes use same-person windows and explicit priority", {
  h <- .ql_clinical_fixture(); con <- h$conn
  on.exit(DBI::dbDisconnect(con))
  .ql_clinical_concept(con,900001,"ICD9CM","724.1",standard=NA_character_)
  .ql_clinical_concept(con,900002,"SNOMED","public-back-pain")
  .ql_clinical_relationship(con,900001,900002,"Maps to")
  .ql_clinical_ancestor(con,900002,900003)
  for (row in list(c(900010,"CPT4","22614"),c(900011,"CPT4","97001"),c(900012,"HCPCS","G0283"))) {
    .ql_clinical_concept(con,as.integer(row[1]),row[2],row[3],class="Procedure")
  }
  DBI::dbExecute(con,"INSERT INTO condition_era SELECT person_id,person_id,900003,'2020-07-01','2020-07-31' FROM person")
  DBI::dbExecute(con,"INSERT INTO procedure_occurrence(procedure_occurrence_id,person_id,procedure_concept_id,procedure_date) SELECT person_id,person_id,900010,'2020-08-30' FROM person WHERE person_id<=6")
  DBI::dbExecute(con,"INSERT INTO procedure_occurrence(procedure_occurrence_id,person_id,procedure_concept_id,procedure_date) SELECT person_id+100,person_id,900011,'2020-07-01' FROM person WHERE person_id BETWEEN 7 AND 12")
  DBI::dbExecute(con,"INSERT INTO drug_era SELECT person_id,person_id,1125315,'2020-08-30','2020-09-01' FROM person WHERE person_id<=12")
  # A nontherapy procedure must not become therapy merely because HCPCS G0283
  # exists in the vocabulary. One out-of-window surgery is also ignored.
  DBI::dbExecute(con,"INSERT INTO procedure_occurrence(procedure_occurrence_id,person_id,procedure_concept_id,procedure_date) VALUES(1000,13,999,'2020-07-01'),(1001,14,900010,'2020-08-31')")
  DBI::dbExecute(con,"INSERT INTO drug_era VALUES(1001,13,1125315,'2020-07-01','2020-08-01')")
  classes <- .ql_clinical_run(h,"COC11")
  expect_setequal(classes$treatment_class,c(0,1,2,3))
  expect_equal(classes$n_persons[classes$treatment_class==1],1)
  expect_equal(classes$n_persons,c(5,1,6,6)); expect_equal(classes$n_records,c(5,1,6,6))
  durations <- .ql_clinical_run(h,"COC10")
  expect_equal(durations$median_value[durations$n_persons >= 3], rep(30, 3))
  expect_true(all(is.na(durations$median_value[durations$n_persons < 3])))
  expect_equal(nrow(.ql_clinical_run(h,"COC10",protected=TRUE)), 0L)
  DBI::dbExecute(con,"INSERT INTO procedure_occurrence(procedure_occurrence_id,person_id,procedure_concept_id,procedure_date,procedure_type_concept_id,visit_occurrence_id) SELECT procedure_occurrence_id+10000,person_id,procedure_concept_id,procedure_date,procedure_type_concept_id,visit_occurrence_id FROM procedure_occurrence")
  expect_equal(.ql_clinical_run(h,"COC11"),classes)
  protected <- .ql_clinical_run(h,"COC11",protected=TRUE)
  expect_equal(nrow(protected), 0L)
  expect_false(any(grepl("person_id|date|concept_name",names(protected))))
})
