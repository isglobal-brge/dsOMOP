# Small, independent fixtures isolate the enforcement rule; no neighbouring
# small cell can hide a disabled check during the namespace mutation run.
test_that("disclosure regression: every affected count declaration enforces its own difference", {
  withr::local_options(list(nfilter.tab=3,nfilter.subset=3))
  fixtures <- list(
    mortality = list(.omopAnalysisQueryEntries(list(target_dialect="sqlite"))[["dsomop:condition.mortality_rate"]],
      data.frame(n_total=40,n_deaths=38)),
    cm = list(.omopCmAttritionEntry(),data.frame(step_order=1:2,persons=c(40,38),exposures=c(40,38))),
    plp = list(.omopPlpAttrition(),data.frame(step_order=1:2,n_persons=40,n_outcomes=38)),
    plp_steps = list(.omopPlpAttrition(),data.frame(step_order=1:2,n_persons=c(40,38),n_outcomes=20)),
    sccs = list(.omopSccsAttrition(),data.frame(step=c("all","observed"),outcome_subjects=c(40,38),
      outcome_events=c(40,38),outcome_observation_periods=c(40,38),observed_days=c(30000,28540))),
    incidence = list(.omopDiagIncidenceRate(),data.frame(outcomes=38,persons_at_risk=40,person_outcomes=38,person_days=4000)),
    cm_effect = list(.omopCmEffectEstimateEntry(),data.frame(persons=c(20,20),outcomes=c(18,10),person_days=2000)),
    dechallenge = list(list(name="dechallenge",meta=list(),disclosure=.omopCharDechallengeDisclosure()),
      data.frame(num_dechallenge_attempt=20,num_dechallenge_success=17,num_rechallenge_attempt=18,num_rechallenge_success=18)),
    layers = list(.omopTxPathPercentageTreatedEntry(),data.frame(treatment_layer=c(1,1,2,2),n_treated=c(20,20,20,18),cohort_size=40)),
    untreated = list(.omopTxPathPercentageTreatedEntry(),data.frame(treatment_layer=c(1,1),n_treated=c(20,18),cohort_size=40)),
    mixed = list(.omopCharTargetCovariates(),data.frame(.cohort_size=40,sum_value=c(20,38))),
    table1 = list(.omopFeTable1(),data.frame(.cohort_size=40,sum_value=c(20,38))),
    balance = list(.omopCmCovariateBalance(),data.frame(.a_n=20,.b_n=20,target_sum_value=18,comparator_sum_value=10)),
    risk = list(.omopCharRiskFactorSmd(),data.frame(.a_n=20,.b_n=20,case_sum_value=18,non_case_sum_value=10)))
  for(name in names(fixtures)) {
    x<-fixtures[[name]]
    expect_equal(nrow(.omopAnalysisGate(NULL,x[[2]],x[[1]])),0L,info=name)
  }
  # The private bases must be projected out, even after whole-table refusal.
  expect_false(".cohort_size" %in% names(.omopAnalysisGate(NULL,fixtures$mixed[[2]],fixtures$mixed[[1]])))
})

test_that("disclosure regression: response, predictor and offset classes are independent fit guards", {
  withr::local_options(list(nfilter.tab=3,nfilter.glm=0.33))
  for(rare in 1:2) {
    y<-c(rep(0,rare),rep(1,40-rare)); arm<-rep(0:1,each=20)
    expect_false(.omopModelBinaryClasses(y,data.frame(arm=arm)))
    expect_false(.omopModelBinaryClasses(rep(0:1,20),data.frame(arm=y)))
    df<-data.frame(event=y,arm=arm,tar_days=rep(101:120,2))
    expect_true(is.na(.omopCmEffectFit(df,"poisson")$log_estimate))
    a<-data.frame(events=y[1:20],person_days=101:120)
    b<-data.frame(events=y[21:40],person_days=101:120)
    expect_true(is.na(.omopCmFitSubgroupEffect(a,b,"poisson")$log_estimate))
    sccs<-data.frame(events=y,case_id=rep(1:20,each=2),exposed=rep(0:1,20),person_time=100)
    expect_true(is.na(.omopSccsIrrFit(sccs)$log_irr))
    df$event<-rep(0:1,20);df$tar_days<-ifelse(y==0,100,200)
    expect_true(is.na(.omopCmEffectFit(df,"poisson")$log_estimate))
  }
  df<-data.frame(event=rep(0:1,20),arm=rep(0:1,each=20),tar_days=rep(101:120,2))
  withr::with_options(list(nfilter.glm=.01),expect_true(is.na(.omopCmEffectFit(df,"cox")$log_estimate)))
  small<-data.frame(event=rep(0:1,3),arm=rep(0:1,each=3),tar_days=101:106)
  expect_true(is.na(.omopCmEffectFit(small,"poisson")$log_estimate))
  sub<-data.frame(events=c(0,1,2),person_days=100)
  expect_true(is.na(.omopCmFitSubgroupEffect(sub,sub,"poisson")$log_estimate))
  sccs<-data.frame(case_id=rep(1:4,each=2),exposed=rep(0:1,4),events=rep(c(0,1,2,1),2),person_time=100)
  withr::with_options(list(nfilter.glm=.1),expect_true(is.na(.omopSccsIrrFit(sccs)$log_irr)))
  expect_null(.omopModelAdmitBinaryDesign(matrix(c(0,1),ncol=1)))
})

test_that("disclosure regression: SCCS fallback checks its fitted case indicators", {
  withr::local_options(list(nfilter.tab=3,nfilter.glm=0.33))
  two <- data.frame(case_id=rep(1:20,each=2),exposed=rep(0:1,20),
    events=rep(c(0,1,2,1),10),person_time=100)
  expect_true(is.na(.omopSccsIrrFit(two,use_gnm=FALSE)$log_irr))
  three <- data.frame(case_id=rep(1:20,each=3),exposed=rep(c(0,0,1),20),
    events=rep(0:2,20),person_time=100)
  expect_true(is.finite(.omopSccsIrrFit(three,use_gnm=FALSE)$log_irr))
})

test_that("disclosure regression: date rules cannot be relaxed by statistics or options", {
  for(value in list(as.Date("2020-01-02"),as.POSIXct("2020-01-02",tz="UTC")))
    for(stat in c("categorical_histogram","binary_rate","distinct","mean","quantiles","range"))
      expect_error(.omopDateRelease(value,statistic=stat),"calendar month")
  for(grain in c("day","iso_week","cdc_week","epi_week","custom"))
    expect_error(.omopDateRelease("label",grain),"calendar month")
  expect_error(.omopSummaryBreaks(c("2020-01-01","2020-01-02"),"date",list(max_levels=10)),"calendar month")
  expect_error(.omopSummaryBreaks(c("2020-01-01T00:00:00Z","2020-01-02T00:00:00Z"),"datetime_utc",list(max_levels=10)),"calendar month")
  expect_error(.validateAggregateDateBounds("2020-01-31","2020-02-29","test"),"whole calendar")
  withr::with_options(list(nfilter.subset=0),expect_error(.validateAggregateDateBounds("2020-01-31","2020-02-29","test"),"whole calendar"))
  expect_false(.conceptAssessIds(list(kind="date",calendar=list(precision="day")),"2020-01-02",40)$safe)
})

test_that("disclosure regression: central, physical, core and ratio gates preserve complement two", {
  withr::local_options(list(nfilter.tab=3,nfilter.subset=3))
  df<-data.frame(num=38,den=40,rate=NA_real_)
  expect_equal(nrow(.omopAnalysisReconcileRatio(df,"num","den","rate")),0L)
  df$num<-37;expect_equal(nrow(.omopAnalysisReconcileRatio(df,"num","den","rate")),1L)
  expect_equal(nrow(.ohdsiPersonGate(data.frame(persons_at_risk=40,person_outcomes=38,outcomes=38),
    "cohort_incidence",c("persons_at_risk","person_outcomes","outcomes"),"incidence_summary")),0L)
  core<-.omopCoreCountContracts()
  expect_equal(nrow(.omopCountRelations(data.frame(table_name=c("person","death"),n_persons=c(40,38)),
    core$omopDomainCoverageDS)),0L)
  expect_equal(nrow(.omopCountRelations(data.frame(numerator=38,denominator=40,n_persons=40),
    core$omopTableSummaryDS.binary_rate)),0L)
  expect_error(.omopValidateCountRelations(list(name="new",disclosure=.omopAnalysisDisclosure(count_cols=c("a","b")))),"requires declared")
  expect_error(.omopValidateCountRelations(list(name="new",disclosure=.omopAnalysisDisclosure(ratio_cols="ratio"))),"requires declared")
  for (declaration in list(
    list(sequences=list(list(cols=character()))),
    list(sequences=list(list(cols="n",order_by=c("a","b")))),
    list(references=list(list(key="table",col="n"))),
    list(partitions=list("n")))) {
    d<-do.call(.omopAnalysisDisclosure,c(list(count_cols=c("a","b")),declaration))
    expect_error(.omopValidateCountRelations(list(name="malformed",disclosure=d)),"Invalid count")
  }
})
