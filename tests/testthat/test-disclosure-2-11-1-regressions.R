test_that("disclosure regression: declared partitions, sequences and references use the exact boundary", {
  withr::local_options(list(nfilter.tab = 3))
  for (loss in 0:3) {
    expected <- if (loss %in% 1:2) 0L else 2L
    d <- data.frame(step = 1:2, n = c(40, 40-loss), total = 40,
                    key = c("person", "death"))
    for (spec in list(
      .omopAnalysisDisclosure(partitions = list(c("total", "n"))),
      .omopAnalysisDisclosure(sequences = list(list(order_by = "step", cols = "n"))),
      .omopAnalysisDisclosure(references = list(list(key = "key", value = "person", col = "n")))))
      expect_equal(nrow(.omopCountRelations(d, spec)), expected)
    ratio <- data.frame(num = 40-loss, den = 40, rate = NA_real_)
    expect_equal(nrow(.omopAnalysisReconcileRatio(ratio, "num", "den", "rate")), as.integer(!loss %in% 1:2))
    expect_equal(nrow(.ohdsiPersonGate(data.frame(target_cohort_definition_id = 1,
      outcome_id = 2, persons_at_risk = 40, person_outcomes = 40-loss, outcomes = 40-loss),
      "cohort_incidence", c("persons_at_risk", "person_outcomes", "outcomes"), "incidence_summary")),
      as.integer(!loss %in% 1:2))
  }
  expect_error(.omopCountRelations(data.frame(n=40),
    .omopAnalysisDisclosure(partitions=list(c("total","n")))), "declared count relation")
  for (bad in c(NA_real_, Inf, -1)) expect_equal(nrow(.omopCountRelations(
    data.frame(total=40, n=bad), .omopAnalysisDisclosure(partitions=list(c("total","n"))))), 0L)
})

test_that("disclosure regression: registry construction refuses undeclared multi-count and ratio outputs", {
  entry <- list(name = "new.safe", disclosure = .omopAnalysisDisclosure(count_cols=c("total","part")))
  expect_error(.omopValidateCountRelations(entry), "requires declared")
  entry$disclosure <- .omopAnalysisDisclosure(count_cols="n", ratio_cols="rate")
  expect_error(.omopValidateCountRelations(entry), "requires declared")
  entry$disclosure$independent_counts <- ""
  expect_error(.omopValidateCountRelations(entry), "requires declared")
  entry$disclosure$independent_counts <- "Recurrent events per unit of person-time; not a person subset."
  expect_silent(.omopValidateCountRelations(entry))
  h <- .dr2111_handle(); on.exit(cleanup_handle(h))
  entries <- .omopAnalysisRegistry(h)
  for (entry in entries) if (identical(entry$disclosure$classification,"SAFE")) {
    expect_silent(.omopValidateCountRelations(entry))
    # Every declared pair is tested independently: a different rule cannot mask its removal.
    for (pair in entry$disclosure$partitions) {
      df <- as.data.frame(setNames(list(40, 38), pair))
      expect_equal(nrow(.omopCountRelations(df, list(partitions=list(pair)))), 0L, info=entry$name)
      df[[pair[2]]] <- 37
      expect_equal(nrow(.omopCountRelations(df, list(partitions=list(pair)))), 1L, info=entry$name)
    }
    for (sequence in entry$disclosure$sequences) for (col in sequence$cols) {
      fields<-unique(c(sequence$cols,sequence$order_by,sequence$group_by,
        sequence$optional_group_by,sequence$total))
      df<-as.data.frame(setNames(rep(list(c(40,40)),length(fields)),fields))
      if(length(sequence$order_by)) df[[sequence$order_by]]<-1:2
      for(key in c(sequence$group_by,sequence$optional_group_by)) df[[key]]<-rep(1,2)
      df[[col]][2]<-38
      expect_equal(nrow(.omopCountRelations(df,list(sequences=list(sequence)))),0L,info=paste(entry$name,col))
      df[[col]][2]<-37
      expect_equal(nrow(.omopCountRelations(df,list(sequences=list(sequence)))),2L,info=paste(entry$name,col))
    }
  }
  for (tool in .ohdsi_tool_registry()) for (contract in tool$contracts)
    if (identical(contract$release,"public")) expect_silent(.omopValidateCountRelations(list(
      name="physical", disclosure=.omopAnalysisDisclosure(count_cols=contract$count_columns,
        partitions=contract$partitions, independent_counts=contract$independent_counts))))
})

test_that("disclosure regression R1 R2: arbitrary exclusion and outcome complements protect every alias", {
  withr::local_options(list(nfilter.tab=3, nfilter.subset=3))
  h <- .dr2111_handle(); on.exit(cleanup_handle(h)); scope <- .dr2111_scope(h)
  for (loss in 0:3) {
    .dr2111_conditions(h, 1:40, c(rep(4000002L,40-loss),rep(201820L,loss)))
    for (id in c("cm.attrition","ohdsi.cohort_method.cm_attrition","hades.cohortmethod.cm_attrition")) {
      got <- .dr2111_run(h,id,scope,list(exclude_concept_id="201820"))
      expect_equal(nrow(got)>0, !loss %in% 1:2, info=paste(id,loss))
    }
    for (id in c("plp.attrition","ohdsi.plp.plp_attrition","hades.patientlevelprediction.attrition","incidence.rate")) {
      got <- .dr2111_run(h,id,scope,list(outcome_concept_id="4000002",tar_start_offset="0",tar_end_offset="365"))
      expect_equal(nrow(got)>0, !loss %in% 1:2, info=paste(id,loss))
    }
  }
})

test_that("disclosure regression R3: no SCCS observation length escapes a small removed step", {
  h <- .dr2111_handle(); on.exit(cleanup_handle(h))
  DBI::dbExecute(h$conn,"UPDATE observation_period SET observation_period_end_date='2021-12-31'")
  for (loss in 0:3) {
    .dr2111_conditions(h,1:40,dates=c(rep("2021-02-14",40-loss),rep("2019-02-14",loss)))
    for (id in c("sccs.attrition","ohdsi.sccs.sccs_attrition","hades.selfcontrolledcaseseries.sccs_attrition")) {
      got <- .dr2111_run(h,id,params=list(outcome_concept_id="4000002"))
      expect_equal(nrow(got)>0,!loss %in% 1:2,info=paste(id,loss))
    }
  }
})

test_that("disclosure regression R4 R9: mortality and domain coverage cannot reveal few survivors", {
  h <- .dr2111_handle(); on.exit(cleanup_handle(h))
  .dr2111_conditions(h,1:40,201820L)
  for (loss in 0:3) {
    DBI::dbExecute(h$conn,"DELETE FROM death")
    DBI::dbWriteTable(h$conn,"death",data.frame(person_id=seq_len(40-loss),death_date="2021-03-15",
      death_type_concept_id=32817L,cause_concept_id=4000002L,cause_source_value="x",cause_source_concept_id=0L),append=TRUE)
    for (route in c("analysis","native")) {
      got <- if(route=="analysis") .dr2111_run(h,"condition.mortality_rate",params=list(concept_id="201820")) else
        .query_exec(h,"condition.mortality_rate",list(concept_id=201820L),mode="aggregate")
      expect_equal(nrow(got)>0,!loss %in% 1:2,info=paste(route,loss))
    }
    expect_equal(nrow(.profileDomainCoverage(h))>0,!loss %in% 1:2,info=paste("coverage",loss))
  }
})

test_that("disclosure regression R5 R6: two-arm outputs protect both non-holder and non-case cells", {
  h <- .dr2111_handle(); on.exit(cleanup_handle(h))
  a <- .dr2111_scope(h,1:20,"disclosure_a"); b <- .dr2111_scope(h,21:40,"disclosure_b")
  for(loss in 0:3) {
    .dr2111_conditions(h,c(seq_len(20-loss),21:30),4000002L)
    for(id in c("cm.covariate_balance","char.risk_factor_smd","ohdsi.cohort_method.cm_shared_covariate_balance",
                "cm.effect_estimate","ohdsi.evidence_synthesis.es_cm_result")) {
      params <- if(grepl("effect_estimate|es_cm_result",id)) list(outcome_concept_id="4000002",model_type="poisson") else list()
      got <- .dr2111_run(h,id,list(a,b),params)
      expect_equal(nrow(got)>0,!loss %in% 1:2,info=paste(id,loss))
    }
  }
})

test_that("disclosure regression R7: the re-exposure complement is checked independently of success", {
  h <- .dr2111_handle(); on.exit(cleanup_handle(h))
  .dr2111_conditions(h,c(1:20,18:20),dates=c(rep("2020-01-20",20),rep("2020-02-10",3)))
  for(loss in 0:3) {
    DBI::dbExecute(h$conn,"DROP TABLE IF EXISTS disclosure_exposure")
    DBI::dbWriteTable(h$conn,"disclosure_exposure",data.frame(subject_id=c(1:20,seq_len(20-loss)),
      cohort_start_date=c(rep("2020-01-01",20),rep("2020-06-01",20-loss)),
      cohort_end_date=c(rep("2020-01-31",20),rep("2020-06-30",20-loss))),temporary=TRUE)
    register_test_temp(h,"disclosure_exposure")
    got <- .dr2111_run(h,"char.dechallenge_rechallenge","disclosure_exposure",list(outcome_cohort="4000002"))
    expect_equal(nrow(got)>0,!loss %in% 1:2,info=as.character(loss))
  }
})

test_that("disclosure regression R8: whole treatment layers precede top-N and include untreated persons", {
  h <- .dr2111_handle(); on.exit(cleanup_handle(h)); scope <- .dr2111_scope(h)
  for(loss in 0:3) {
    DBI::dbExecute(h$conn,"DELETE FROM drug_exposure")
    n <- 20-loss
    ids <- c(1:20,1:20,21:40,seq.int(21,40-loss))
    dates <- c(rep("2020-01-01",20),rep("2020-03-01",20),rep("2020-01-01",20),rep("2020-03-01",n))
    DBI::dbWriteTable(h$conn,"drug_exposure",data.frame(drug_exposure_id=seq_along(ids),person_id=ids,
      drug_concept_id=c(rep(1L,20),rep(3L,20),rep(2L,20),rep(4L,n)),drug_exposure_start_date=dates,
      drug_exposure_end_date=dates,drug_type_concept_id=38000177L),append=TRUE)
    for(top in c(1,50)) {
      got <- .dr2111_run(h,"txpath.percentage_treated",scope,list(top_n=as.character(top)))
      expect_equal(nrow(got)>0,!loss %in% 1:2,info=paste(loss,top))
    }
  }
})

test_that("disclosure regression R12: mixed covariates protect persons without a measurement", {
  h <- .dr2111_handle(); on.exit(cleanup_handle(h)); scope <- .dr2111_scope(h)
  .dr2111_conditions(h,1:20,201820L)
  for(loss in 0:3) {
    DBI::dbExecute(h$conn,"DELETE FROM measurement"); ids<-seq_len(40-loss)
    DBI::dbWriteTable(h$conn,"measurement",data.frame(measurement_id=ids,person_id=ids,
      measurement_concept_id=3025315L,measurement_date="2020-03-01",measurement_type_concept_id=44818702L,
      value_as_number=60+ids/2,value_as_concept_id=NA_integer_,unit_concept_id=9529L,
      range_low=NA_real_,range_high=NA_real_,visit_occurrence_id=NA_integer_),append=TRUE)
    for(id in c("char.target_covariates","ohdsi.characterization.c_covariates")) {
      got <- .dr2111_run(h,id,scope)
      expect_equal(nrow(got)>0,!loss %in% 1:2,info=paste(id,loss))
    }
  }
})

test_that("disclosure regression S2: SCCS rare-outcome check A has a supported non-case cell", {
  h <- .dr2111_handle(); on.exit(cleanup_handle(h))
  DBI::dbExecute(h$conn,"UPDATE observation_period SET observation_period_end_date='2021-12-31'")
  for(loss in 0:3) {
    ids <- seq_len(40-loss)
    .dr2111_conditions(h,rep(ids,2),dates=rep(c("2020-06-01","2021-06-01"),each=length(ids)))
    got <- .dr2111_run(h,"sccs.assumption_checks",params=list(outcome_concept_id="4000002"))
    expect_equal(nrow(got)>0,!loss %in% 1:2,info=as.character(loss))
  }
})
