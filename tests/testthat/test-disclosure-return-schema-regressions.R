test_that("disclosure regression: every aggregate has an actual-return check and reviewed schema", {
  methods <- trimws(strsplit(utils::packageDescription("dsOMOP")$AggregateMethods, ",")[[1L]])
  contracts <- .omopCoreCountContracts()
  expect_silent(.omopValidateCoreRegistry(methods, asNamespace("dsOMOP")))
  expect_error(.omopValidateCoreRegistry(c(methods, "futureCoreDS"), asNamespace("dsOMOP")), "Unreviewed core")
  expect_true(all(methods %in% names(contracts)))
  for (method in methods) {
    code <- paste(deparse(body(get(method, asNamespace("dsOMOP")))), collapse = " ")
    expect_match(code, ".omopCoreValidateOutput", fixed = TRUE, info = method)
    schema <- contracts[[method]]$output_schema
    expect_true(is.list(schema), info = method)
    expect_true(length(schema$count) > 0L || !is.null(schema$no_patient_counts) ||
      !is.null(schema$delegate), info = method)
    if (is.null(schema$delegate)) expect_error(.omopCoreValidateOutput(method, list(undeclared_person_count = 39),
      new.env(parent = emptyenv())), info = method)
  }
})

test_that("disclosure regression: actual numeric fields cannot escape declared counts", {
  entry <- list(name = "future.kernel", meta = list(),
    disclosure = .omopAnalysisDisclosure(count_cols = "persons"))
  expect_silent(.omopAnalysisGate(NULL, data.frame(persons = 40), entry))
  for (column in c("outcome_persons", "ratio", "anything_new")) {
    frame <- data.frame(persons = 40); frame[[column]] <- 39
    expect_error(.omopAnalysisGate(NULL, frame, entry), "Undeclared numeric output")
    entry$disclosure$independent_counts <- "Reviewed independent populations."
    expect_error(.omopAnalysisGate(NULL, frame, entry), "Undeclared numeric output")
    entry$disclosure$independent_counts <- NULL
  }
  entry$meta$pooling_contract <- .omopPoolingTabular(c("persons", "outcome_persons"),
    sum_cols = c("persons", "outcome_persons"))
  expect_error(.omopValidateCountRelations(entry), "requires declared count relations")
  entry$disclosure$partitions <- list(c("persons", "outcome_persons"))
  for (loss in 0:3) {
    out <- .omopAnalysisGate(NULL, data.frame(persons = 40, outcome_persons = 40 - loss), entry)
    expect_equal(nrow(out), as.integer(loss %in% c(0, 3)))
  }
})

test_that("disclosure regression: physical and core returns reject added numeric fields", {
  contract <- .ohdsi_tool_registry()$cohort_incidence$contracts$incidence_summary
  frame <- data.frame(target_cohort_definition_id = 1, outcome_id = 2,
    persons_at_risk = 40, person_outcomes = 37, outcomes = 37)
  expect_equal(nrow(.ohdsiPersonGate(frame, "cohort_incidence", contract$count_columns,
    "incidence_summary", contract)), 1L)
  frame$undeclared_persons <- 39
  expect_error(.ohdsiPersonGate(frame, "cohort_incidence", contract$count_columns,
    "incidence_summary", contract), "Undeclared numeric output")
  expect_error(.omopCoreValidateOutput("omopGetCapabilitiesDS",
    list(total_persons = 40, outcome_persons = 39), new.env()), "Undeclared numeric output")
  expect_error(.omopCoreValidateOutput("omopListTablesDS",
    list(extra = list(persons = 40)), new.env()), "Undeclared numeric output")
  expect_error(.omopCoreValidateOutput("futureCoreDS", data.frame(n = 40), new.env()), "Unreviewed core")
})

test_that("disclosure regression: native and catalogue return guards inspect the actual frame", {
  h <- .dr2111_handle(); on.exit(cleanup_handle(h))
  id <- "dsomop:demo.return_schema"
  h$analysis_catalog[[id]] <- list(name=id,meta=list(),
    disclosure=.omopAnalysisDisclosure(count_cols="persons"))
  env <- list2env(list(handle=h,name=id,query_id="demo.return_schema"))
  for(method in c("omopAnalysisRunDS","omopQueryExecDS")) {
    expect_silent(.omopCoreValidateOutput(method,data.frame(persons=40),env))
    expect_error(.omopCoreValidateOutput(method,data.frame(persons=40,undocumented=39),env),
      "Undeclared numeric output")
  }
  unguarded <- new.env(parent=asNamespace("dsOMOP"))
  unguarded$omopListTablesDS <- function(...) data.frame(extra_persons=39)
  expect_error(.omopValidateCoreRegistry("omopListTablesDS",unguarded),"lacks an actual-return check")
  unguarded$omopListTablesDS <- function(...) {
    return(data.frame(extra_persons=39))
    on.exit(.omopCoreValidateOutput("omopListTablesDS", returnValue(), environment()), add=TRUE)
  }
  expect_error(.omopValidateCoreRegistry("omopListTablesDS",unguarded),"lacks an actual-return check")
})

test_that("disclosure regression: reviewed core metadata remains available and extra counts refuse", {
  h <- .dr2111_handle(); on.exit(cleanup_handle(h))
  local_mocked_bindings(.getHandle=function(...) h)
  expect_silent(.omopCoreValidateOutput("omopGetCapabilitiesDS",omopGetCapabilitiesDS("verify"),new.env()))
  expect_type(omopDisclosureSettingsDS(),"list")
  expect_s3_class(omopQueryListDS("verify"),"data.frame")
  expect_type(omopListConceptsDS("verify"),"list")
  expect_s3_class(omopConceptRelationshipsDS("verify",201820L),"data.frame")
  expect_type(omopOhdsiResultContractDS("verify","incidence_summary",tool_id="cohort_incidence"),"list")
  local_mocked_bindings(.getCapabilities=function(...) list(total_persons=40,unreviewed_subset=39))
  expect_error(omopGetCapabilitiesDS("verify"),"Undeclared numeric output")
})


test_that("disclosure regression: absent private core bases cannot disable declared relations", {
  disclosure <- .omopAnalysisDisclosure(count_cols="persons",private_cols="cases",
    partitions=list(c("persons","cases")))
  expect_error(.omopCoreCheckRelations("futureCoreDS", data.frame(persons=40),disclosure),
    "Missing declared core count relation basis")
  for(loss in 0:3) {
    value <- list(summary=list(n_persons=40,pct_persons_multi=(40-loss)/40*100),missingness=NULL)
    d <- .omopCoreCountContracts()$omopConceptDrilldownDS
    if(loss %in% 1:2) expect_error(.omopCoreCheckRelations("omopConceptDrilldownDS",value,d),"unsupported count relation")
    else expect_silent(.omopCoreCheckRelations("omopConceptDrilldownDS",value,d))
  }
})


test_that("disclosure regression: future core sequence contracts run at the return boundary", {
  d <- .omopAnalysisDisclosure(count_cols="persons",sequences=list(list(cols="persons",order_by="step")))
  for(loss in 0:3) {
    out <- data.frame(step=1:2,persons=c(40,40-loss))
    if(loss %in% 1:2) expect_error(.omopCoreCheckRelations("futureAttritionDS",out,d),"unsupported count relation")
    else expect_silent(.omopCoreCheckRelations("futureAttritionDS",out,d))
  }
  expect_error(.omopCoreCheckRelations("futureAttritionDS",data.frame(step=1:2),d),"Missing declared core count relation basis")
})

test_that("disclosure regression: codebook specifications are metadata but added record counts refuse", {
  number <- list(pipeline = list(list(breaks = list(0, 5, Inf))),
    reducer = list(n = 1L), privacy_class = 3L)
  record <- list(concept_id = 1L, order = 1L,
    calendar = list(category = "age_band", width = 5L),
    number = number, category = list(spec = list(rollup = list(level = 4L)),
      producer = list(number = number)))
  for (shape in c("concepts", "records")) {
    out <- if (shape == "concepts") list(concepts = list(age = list(record))) else list(records = list(record))
    expect_silent(.omopCoreValidateOutput("omopFactorLevelsDS", out, new.env()))
    if (shape == "concepts") out$concepts$age[[1L]]$unreviewed_person_count <- 39L
    else out$records[[1L]]$unreviewed_person_count <- 39L
    expect_error(.omopCoreValidateOutput("omopFactorLevelsDS", out, new.env()), "Undeclared numeric output")
  }
})


test_that("disclosure regression: typed public vocabulary and CDM dates retain their metadata role", {
  vocabulary <- data.frame(concept_id = 1L, valid_start_date = as.Date("2000-01-01"),
    valid_end_date = as.Date("2099-12-31"))
  for (method in c("omopSearchConceptsDS", "omopLookupConceptsDS"))
    expect_silent(.omopCoreValidateOutput(method, vocabulary, new.env()))
  expect_silent(.omopCoreValidateOutput("omopListConceptsDS", list(rows = vocabulary,
    total_count = 1L, offset = 0L, limit = 100L), new.env()))
  source <- data.frame(cdm_version_concept_id = 1L, source_release_date = as.Date("2020-01-15"),
    cdm_release_date = as.Date("2020-02-20"))
  expect_silent(.omopCoreValidateOutput("omopCdmSourceDS", source, new.env()))
  source$unreviewed_person_count <- 39L
  expect_error(.omopCoreValidateOutput("omopCdmSourceDS", source, new.env()), "Undeclared numeric output")
})


test_that("disclosure regression: schema refusals do not echo patient-derived field names", {
  entry <- list(name = "future.kernel", meta = list(),
    disclosure = .omopAnalysisDisclosure(count_cols = "persons"))
  out <- data.frame(persons = 40, private_observed_category = 39)
  for (kind in c("catalogue", "core")) {
    error <- tryCatch({
      if (kind == "catalogue") .omopAnalysisGate(NULL, out, entry)
      else .omopCoreValidateOutput("omopGetCapabilitiesDS",
        list(total_persons = 40, private_observed_category = 39), new.env())
      NULL
    }, error = identity)
    expect_true(inherits(error, "error"), info = kind)
    if (inherits(error, "error")) {
      expect_match(conditionMessage(error), "Undeclared numeric output")
      expect_false(grepl("private_observed_category", conditionMessage(error), fixed = TRUE), info = kind)
    }
  }
})
