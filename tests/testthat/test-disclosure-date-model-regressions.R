test_that("disclosure regression R6: binary classes are checked on each fitted design", {
  withr::local_options(list(nfilter.tab=3,nfilter.glm=0.33))
  for (rare in 1:3) {
    df <- data.frame(arm=rep(0:1,each=20),tar_days=seq_len(40)+100,
      event=c(rep(0,rare),rep(1,40-rare)))
    expect_equal(is.finite(.omopCmEffectFit(df,"poisson")$log_estimate),rare==3)
    expect_equal(.omopModelBinaryClasses(df$event,data.frame(arm=df$arm)),rare==3)
    # Binary responses are detected for every family, including two values other than 0/1.
    expect_equal(.omopModelBinaryClasses(df$event+4,data.frame(arm=df$arm)),rare==3)
    df$event <- rep(c(0,1,2,3),10)
    df$arm <- c(rep(0,rare),rep(1,40-rare))
    expect_equal(.omopModelBinaryClasses(df$event,data.frame(arm=df$arm)),rare==3)
    if(rare<3) expect_true(is.na(.omopCmEffectFit(df,"poisson")$log_estimate))
    subgroup <- function(events) data.frame(events=events,person_days=seq_along(events)+100)
    a <- subgroup(c(rep(0,rare),rep(1,20-rare))); b<-subgroup(rep(1,20))
    if(rare<3) expect_true(is.na(.omopCmFitSubgroupEffect(a,b,"poisson")$log_estimate))
    sccs <- data.frame(case_id=rep(1:20,each=2),exposed=rep(0:1,20),
      events=c(rep(0,rare),rep(1,40-rare)),person_time=rep(c(100,50),20))
    if(rare<3) expect_true(is.na(.omopSccsIrrFit(sccs)$log_irr))
  }
  df <- data.frame(arm=rep(0:1,each=20),event=rep(0:1,20),tar_days=rep(101:120,2))
  withr::with_options(list(nfilter.glm=0.01), {
    expect_true(is.na(.omopCmEffectFit(df,"cox")$log_estimate))
    expect_true(is.na(.omopCmFitSubgroupEffect(
      data.frame(events=df$event[1:20],person_days=df$tar_days[1:20]),
      data.frame(events=df$event[21:40],person_days=df$tar_days[21:40]),"cox")$log_estimate))
  })
  withr::with_options(list(nfilter.glm=0.025),
    expect_true(is.finite(.omopCmEffectFit(df,"cox")$log_estimate)))
  small <- data.frame(arm=rep(0:1,each=3),event=rep(0:1,3),tar_days=101:106)
  expect_true(is.na(.omopCmEffectFit(small,"poisson")$log_estimate))
  sccs <- data.frame(case_id=rep(1:4,each=2),exposed=rep(0:1,4),
    events=rep(c(0,1,2,1),2),person_time=rep(c(100,50),4))
  withr::with_options(list(nfilter.glm=0.1),expect_true(is.na(.omopSccsIrrFit(sccs)$log_irr)))
})

test_that("disclosure regression R10: every typed date statistic and daily datetime grid is closed", {
  withr::local_options(list(nfilter.tab=3,nfilter.subset=3,nfilter.levels.density=1))
  x <- .testPseudonymize(data.frame(person_id=1:40,
    day=as.Date("2020-01-01")+rep(0:1,each=20),
    instant=as.POSIXct("2020-01-01",tz="UTC")+rep(0:1,each=20)))
  class(x)<-c("omop.table","data.frame")
  for(col in c("day","instant")) for(stat in c("categorical_histogram","binary_rate","distinct","mean","quantiles","range")) {
    spec <- list(statistic=stat,variable=col,levels=as.character(unique(x[[col]])),positive=as.character(x[[col]][1]))
    expect_error(omopTableSummaryDS(x,spec),"calendar month",info=paste(col,stat))
  }
  for(stat in c("count","record_count")) expect_equal(omopTableSummaryDS(x,list(statistic=stat))$count,40)
  for(col in c("day","instant")) {
    monthly <- if(col=="day") c("2020-01-01","2020-02-01","2020-03-01") else
      c("2020-01-01T00:00:00Z","2020-02-01T00:00:00Z","2020-03-01T00:00:00Z")
    expect_equal(omopTableSummaryDS(x,list(statistic="numeric_histogram",variable=col,breaks=monthly))$count,c(40,0))
  }
  expect_error(omopTableSummaryDS(x,list(statistic="numeric_histogram",variable="instant",
    breaks=c("2020-01-01T00:00:00Z","2020-01-02T00:00:00Z","2020-02-01T00:00:00Z"))),"calendar month")
  withr::with_options(list(nfilter.tab=0,nfilter.subset=0),
    expect_error(omopTableSummaryDS(x,list(statistic="binary_rate",variable="day",positive="2020-01-02")),"calendar month"))
})

test_that("disclosure regression R10: date-derived labels and numeric parts keep precision provenance", {
  x <- .testPseudonymize(data.frame(person_id=1:40,label=rep(c("2020-01-01","2020-01-02"),each=20)))
  class(x)<-c("omop.table","data.frame")
  for(grain in c("day","iso_week","cdc_week","epi_week","custom")) {
    col <- .fragmentColumn("text",TRUE,"measure"); attr(col,"date_spec")<-list(precision=grain)
    dated <- .omopTagDateGrains(x,list(label=col))
    expect_equal(attr(dated,"dsomop_date_grains")$label,grain)
    for(stat in c("categorical_histogram","distinct","binary_rate","mean","numeric_histogram","quantiles","range"))
      expect_error(omopTableSummaryDS(dated,list(statistic=stat,variable="label")),"calendar month")
    copied <- .retagOmopTable(as.data.frame(dated),dated)
    expect_error(omopTableSummaryDS(copied,list(statistic="distinct",variable="label")),"calendar month")
  }
  for(grain in c("month","quarter","year")) {
    col <- .fragmentColumn("text",TRUE,"measure"); attr(col,"date_spec")<-list(precision=grain)
    # The producer determines labels from the declared calendar precision.
    x$label<-rep(c("2020-01","2020-02"),each=20)
    dated <- .omopTagDateGrains(x,list(label=col))
    expect_equal(omopTableSummaryDS(dated,list(statistic="distinct",variable="label"))$count,2)
  }
})

test_that("disclosure regression R11: categorical CDM dates and partial calendar windows are closed", {
  h <- .dr2111_handle(); on.exit(cleanup_handle(h))
  .dr2111_conditions(h,1:40,dates=rep(c("2020-01-31","2020-02-10"),each=20))
  for(col in c("condition_start_date","condition_end_date")) {
    expect_error(.profileValueCounts(h,"condition_occurrence",col),"calendar month")
    expect_error(.profileCrossTab(h,"condition_occurrence",col,"condition_concept_id"),"calendar month")
    expect_error(.profileCrossTab(h,"condition_occurrence","condition_concept_id",col),"calendar month")
    expect_error(.profileCrossTab(h,"condition_occurrence","condition_concept_id","condition_type_concept_id",stratify_by=col),"calendar month")
  }
  for(thr in c(0,3)) withr::with_options(list(nfilter.subset=thr), {
    for(bounds in list(c("2020-01-31","2020-02-29"),c("2020-01-01","2020-01-30")))
      expect_error(.profileDateCounts(h,"condition_occurrence",date_col="condition_start_date",granularity="month",
        window=list(start=bounds[1],end=bounds[2])),"whole calendar")
  })
  expect_true(nrow(.profileDateCounts(h,"condition_occurrence",date_col="condition_start_date",granularity="month",
    window=list(start="2020-01-01",end="2020-02-29")))>0)
  for(grain in c("month","quarter","year")) {
    expect_error(.validateAggregateDateBounds("2020-01-02","2020-12-31","test",grain),"whole calendar")
    expect_silent(.validateAggregateDateBounds("2020-01-01","2020-12-31","test",grain))
  }
})

test_that("disclosure regression: numeric calendar parts survive staged transport and date level reporting", {
  x<-data.frame(day=rep(1:2,each=20))
  column<-.fragmentColumn("integer",TRUE,"measure")
  attr(column,"date_spec")<-list(representation="number")
  attr(column,"date_operation")<-list(kind="date_part",part="day")
  x<-.omopTagDateGrains(x,list(day=column))
  descriptor<-.conceptStageCapture(x,list(metadata=list()))
  restored<-.publishRestoreTypes(data.frame(day=x$day),descriptor)
  expect_equal(attr(restored,"dsomop_date_grains")$day,"day")
  expect_error(.omopDateRelease(restored$day,attr(restored,"dsomop_date_grains")$day),"calendar month")
  for(precision in c("day","iso_week","cdc_week","epi_week","custom")) {
    assessment<-.conceptAssessIds(list(kind="date",calendar=list(precision=precision)),"label",40)
    expect_false(assessment$safe)
    expect_length(assessment$levels,0L)
    # Declaring the level publicly cannot release its site's daily occupancy.
    expect_false(.conceptAssessIds(list(kind="date",calendar=list(precision=precision),declared="label"),
      "label",40,discover=FALSE)$safe)
  }
})

test_that("disclosure regression: generated column names preserve numeric date provenance", {
  x<-.testPseudonymize(data.frame(person_id=1:40,day_part=rep(1:2,each=20)))
  class(x)<-c("omop.table","data.frame")
  attr(x,"dsomop_date_grains")<-list(day_part="day")
  attr(x,"omop_generated_columns")<-list(day_part=list(id="123",declared=TRUE))
  mapping<-stats::setNames(names(x),names(x));mapping['day_part']<-'calendar_part'
  out<-.conceptRelevel(x,list(concept_protocol=1L,columns=list(),names=as.list(mapping)))
  expect_error(omopTableSummaryDS(out,list(statistic="distinct",variable="calendar_part")),"calendar month")
  mapping['day_part']<-'renamed_part'
  out<-.conceptRelevel(out,list(concept_protocol=1L,columns=list(),names=as.list(mapping)))
  expect_error(omopTableSummaryDS(out,list(statistic="mean",variable="renamed_part")),"calendar month")
  descriptor<-.conceptStageCapture(out,list(metadata=list()))
  restored<-.publishRestoreTypes(as.data.frame(out),descriptor)
  expect_error(.omopDateRelease(restored$renamed_part,attr(restored,"dsomop_date_grains")$renamed_part),"calendar month")
})

test_that("disclosure regression: table verbs and legacy level reports retain calendar grain", {
  x<-.testPseudonymize(data.frame(person_id=1:40,label=rep(1:2,each=20)))
  class(x)<-c("omop.table","data.frame")
  attr(x,"dsomop_date_grains")<-list(label="day")
  request<-list(version=1L,assign=list(list(name="copy",expr=list(col="label"))))
  out<-omopMutateDS(x,request)
  expect_error(omopTableSummaryDS(out,list(statistic="distinct",variable="copy")),"calendar month")
  out<-omopSelectDS(out,"copy")
  expect_error(omopTableSummaryDS(out,list(statistic="distinct",variable="copy")),"calendar month")
  out<-omopBindRowsDS(out,out)
  expect_error(omopTableSummaryDS(out,list(statistic="distinct",variable="copy")),"calendar month")
  x$label<-factor(x$label)
  expect_error(.factorLevelsInUse(x,"label"),"calendar month")
  expect_error(.omopConceptLevelAssessment(x,"label"),"calendar month")
  # Numeric/category presentation must not disguise a date-derived factor.
  attr(x,"omop_concepts")<-list(label=list(kind="number",ids=as.character(x$label)))
  attr(x,"omop_codebook_schema")<-list(labels=c("2020-01-01","2020-01-02"))
  expect_error(.conceptLevelReport(x),"calendar month")
  descriptor<-.conceptStageCapture(x,list(metadata=list()))
  contract<-.ds_arg(descriptor$metadata$concept_presentation)$contracts$label
  expect_false(.conceptAssessIds(contract,c("1","2"),40)$safe)
})

test_that("disclosure regression: fixed-anchor fine durations cannot encode calendar dates", {
  ctx<-list(ir=list(options=list()));cons<-list()
  for(unit in c("days","weeks","decimal_years")) {
    node<-list(derived=list(kind="time_between",from=list(date="2020-01-01"),to="index",unit=unit))
    column<-.reduceDateVariable(ctx,node,"elapsed",cons)$columns$elapsed
    expect_identical(.omopCalendarGrain(column),"day")
    expect_error(.omopDateRelease(1:40,.omopCalendarGrain(column),"distinct"),"calendar month")
    node$derived$from<-"obs_start"
    column<-.reduceDateVariable(ctx,node,"elapsed",cons)$columns$elapsed
    expect_null(.omopCalendarGrain(column))
  }
  column<-.fragmentColumn("numeric",TRUE,"measure")
  for(anchor in list("index",list(source=list(event="e"),which="first"))) {
    attr(column,"date_spec")<-list(precision="relative_days",anchor=anchor)
    expect_null(.omopCalendarGrain(column))
  }
  attr(column,"date_spec")<-list(precision="relative_days",anchor=list(date="2020-01-01"))
  expect_identical(.omopCalendarGrain(column),"day")
  expect_silent(.omopDateRelease(1:40,"duration","mean"))
})

test_that("disclosure regression: nested numeric formulas and category indicators inherit date grain", {
  ctx<-list(ir=list(options=list(),variables=list()));cons<-list(roster=list(name="roster"))
  source<-list(derived=list(kind="date_part",reference="index",part="day"))
  expression<-list(version=1L,assign=list(list(name="answer",expr=list(col="x"))))
  derived<-list(kind="number_derive",inputs=list(list(alias="x",variable=source,stage="presented")),
    exprs=expression,result="answer",unit="1")
  numeric<-.numberDerivedRecord(ctx,list(derived=derived),"copy",cons)
  expect_identical(.omopCalendarGrain(numeric$columns$copy),"day")
  indicator<-.categoryIndicatorRecord(ctx,list(derived=list(kind="category_indicators",variable=source,
    key="1",missing="propagate")),"flag",cons)
  expect_identical(.omopCalendarGrain(indicator$columns$flag),"day")
  x<-.testPseudonymize(data.frame(person_id=1:40,day_part=rep(1:2,each=20)))
  column<-.fragmentColumn("integer",TRUE,"measure")
  attr(column,"date_operation")<-list(kind="date_part",part="day")
  derived$inputs[[1]]$variable<-list(derived=list(kind="number_column",column="day_part"))
  node<-list(format="wide",number_columns=list(copy=list(derived=derived)))
  out<-.numberOutputColumns(x,list(day_part=column),node,"result","result")
  frame<-.omopTagDateGrains(out$frame,out$columns)
  class(frame)<-c("omop.table","data.frame")
  expect_error(omopTableSummaryDS(frame,list(statistic="distinct",variable="copy")),"calendar month")
})

test_that("disclosure regression: generated calendar domains preserve coarse periods and ages", {
  withr::local_options(list(nfilter.tab=3,nfilter.subset=3,nfilter.levels.max=40,nfilter.levels.density=1))
  domains <- c(calendar_year="year",month_of_year="month",birth_year_band="year",
    age_band="duration",age_band_index="duration",unknown_calendar="day")
  for(category in names(domains)) {
    column <- .fragmentColumn("integer",TRUE,"measure")
    attr(column,"category_domain") <- list(calendar=list(category=category))
    expect_identical(.omopCalendarGrain(column),unname(domains[[category]]))
    x <- .testPseudonymize(data.frame(person_id=1:40,label=rep(c("1","2"),each=20)))
    class(x) <- c("omop.table","data.frame")
    x$label <- .dateFactor(x$label,c("1","2"),list(category=category))
    x <- .omopTagDateGrains(.dateCapture(x,list(label=column)),list(label=column))
    if(category=="unknown_calendar") expect_error(.conceptLevelReport(x),"calendar month") else
      expect_silent(.conceptLevelReport(x))
    if(domains[[category]]=="duration") {
      derived <- .omopInheritDateGrain(.fragmentColumn("numeric",TRUE,"measure"),list(column))
      expect_null(.omopCalendarGrain(derived))
    }
  }
  expect_error(.omopDateRelease(.dateFactor(c("1","2"),c("1","2"),list(category="unknown_calendar"))),"calendar month")
  expect_silent(.omopDateRelease(.dateFactor(c("2020","2021"),c("2020","2021"),list(category="calendar_year"))))
  x <- .testPseudonymize(data.frame(person_id=1:40,age=50:89))
  class(x) <- c("omop.table","data.frame");attr(x,"dsomop_date_grains") <- list(age="duration")
  out <- omopMutateDS(x,list(version=1L,assign=list(list(name="copy",expr=list(col="age")))))
  expect_null(attr(out,"dsomop_date_grains")$copy)
  expect_equal(omopTableSummaryDS(out,list(statistic="mean",variable="copy"))$mean,69.5)
})
