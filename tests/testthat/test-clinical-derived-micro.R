test_that("WHO results match pinned official anthro and anthroplus implementations", {
  skip_if_not_installed("anthro", "1.1.0")
  skip_if_not_installed("anthroplus", "1.1.0")
  reference<-read.csv(testthat::test_path("..","fixtures","who-growth-reference.csv"))
  for(i in seq_len(nrow(reference))) {
    x<-reference[i,]
    d<-as.list(x[c("reference","indicator","age_unit","measure")])
    frame<-x[c("age","sex","height","weight")]
    for(output in c("zscore","flag")) {
      d$output<-output
      expect_equal(.growthValues(d,frame),x[[output]],info=paste(i,output))
    }
  }
  for(indices in split(seq_len(nrow(reference)),interaction(reference$reference,reference$indicator,reference$measure,drop=TRUE))) {
    x<-reference[indices,];d<-as.list(x[1,c("reference","indicator","age_unit","measure")])
    d$output<-"zscore"
    expect_equal(.growthValues(d,x[c("age","sex","height","weight")]),x$zscore)
  }
  d<-list(reference="who2006",indicator="weight_for_age",age_unit="days",measure="height",output="zscore")
  f<-data.frame(age=c(-1,30,30,30),sex=c(1,0,1,1),height=60,weight=c(3,3,0,3),oedema=c(0,0,0,1))
  expect_true(all(is.na(.growthValues(d,f))))
})

test_that("KDIGO Table 10 A-E and exact lookback boundaries are reproduced", {
  # Published baseline/day 1/2/3/7 examples; no retrospective future minimum.
  cases<-list(c(1,1.3,1.5,2,1),c(1,1.1,1.2,1.4,1),c(.4,.5,.6,.7,.4),
              c(1,1.1,1.2,1.3,1.5),c(1,1.3,1.5,1.8,2.2))
  expect_equal(vapply(cases,function(x)max(.akiStages(x,c(0,1,2,3,7)*86400),na.rm=TRUE),0),c(2,1,1,1,2))
  expect_identical(.akiStages(c(1,1.3),c(0,48*3600)),c(NA_integer_,1L))
  expect_identical(.akiStages(c(1,1.3),c(0,48*3600+1)),c(NA_integer_,0L))
  expect_identical(.akiStages(c(1,1.5),c(0,7*86400)),c(NA_integer_,1L))
  expect_true(all(is.na(.akiStages(c(1,1.5),c(0,7*86400+1)))))
  expect_true(all(is.na(.akiStages(c(1,2),c(0,0)))))
  expect_equal(.akiStages(c(1,2,3),c(0,1,2)),c(NA,2,3))
  expect_equal(.akiStages(c(3.8,4,4.1),c(0,1,2)),c(NA,0,3))
  expect_equal(.akiStages(c(2,1.5,1),c(0,1,2)),c(NA,0,0))
  expect_true(all(is.na(.akiTime(c("2020-01-01","2020-02-30 01:00:00","not a date")))))
  expect_equal(diff(.akiTime(c("2020-01-01T12:00:00Z","2020-01-03 12:00:00"))),172800)
  stamp<-.fragmentColumn("text",TRUE,"private");attr(stamp,"private_datetime")<-TRUE
  raw<-data.frame(t=as.POSIXct("2020-01-03 00:00:00.1",tz="UTC"))
  transported<-.reduceTypeFrame(raw,list(columns=list(t=stamp)))$t
  expect_gt(.akiTime(transported),.akiTime("2020-01-03 00:00:00"))
  expect_identical(.akiStages(c(1,1.3),c(.akiTime("2020-01-01 00:00:00"),.akiTime(transported))),c(NA_integer_,0L))
  # Unsorted rows, invalid values, and an older low outside 48h/7d.
  expect_equal(.akiStages(c(1.3,1,NA,0),c(100,0,50,20)),c(1,NA,NA,NA))
  expect_equal(.akiPriorMin(c(0,1,2,10,11),c(1,3,2,4,5),3),c(NA,1,1,NA,4))
})

test_that("van Walraven weights, negative points and tumour exclusion are retained", {
  codes<-.elixhauserCodes()
  weights<-setNames(vapply(codes$categories,function(x)x$weight,0L),vapply(codes$categories,function(x)x$category,""))
  expect_equal(unname(weights[c("chf","carit","ld","lymph","metacanc","obes","drug","depre")]),c(7,5,11,9,12,-4,-7,-3))
  entries<-lapply(seq_along(weights),function(i)list(category=names(weights)[i],concepts=i,weight=weights[i],excluded_by=if(names(weights)[i]=="solidtum")"metacanc" else NULL))
  index<-function(...)match(c(...),names(weights))
  def<-list(mode="simple_weighted",entries=entries)
  expect_equal(.comorbidityScoreRows(def,rep(1,3),index("chf","obes","depre"),1:2),c(0,0))
  expect_equal(.comorbidityScoreRows(def,rep(1,3),index("solidtum","metacanc","lymph"),1),21)
  expect_equal(.comorbidityScoreRows(def,c(1,1),index("drug","drug"),1),-7)
})

test_that("private integer64 growth operands are converted before the WHO calculation", {
  skip_if_not_installed("anthro", "1.1.0")
  d<-list(reference="who2006",indicator="height_for_age",age_unit="days",measure="length",output="zscore")
  f<-data.frame(age=c(731,731),sex=c(1,2),height=c(86,86))
  expected<-.growthValues(d,f)
  f[]<-lapply(f,bit64::as.integer64)
  expect_warning(actual<-.growthValues(d,f),NA)
  expect_equal(actual,expected)
  d$age_unit<-"months"
  f$age<-bit64::as.integer64(c("1","9223372036854775807"))
  expect_warning(actual<-.growthValues(d,f),NA)
  expect_true(is.na(actual[2]))
})

test_that("private integer64 clinical operands are checked before fractional arithmetic", {
  expect_warning(converted<-.clinicalDouble(bit64::as.integer64(c("9007199254740992","9007199254740993",NA))),NA)
  expect_equal(converted,c(2^53,NA,NA))
  expect_warning(large<-.clinicalDouble(bit64::as.integer64("1152921504606846976")),NA)
  expect_equal(large,2^60)
  expect_identical(.akiStages(bit64::as.integer64(1:3),bit64::as.integer64(0:2)),c(NA_integer_,2L,3L))
  expect_equal(.akiPriorMin(bit64::as.integer64(0:2),bit64::as.integer64(1:3),3),c(NA,1,1))
  expect_warning(stages<-.akiStages(bit64::as.integer64(c("1","9223372036854775807")),0:1),NA)
  expect_true(all(is.na(stages)))
})

test_that("growth numbers are refused, with a named reason, when the WHO packages are missing", {
  local_mocked_bindings(.growthPackageAvailable=function(pkg) FALSE)
  for(reference in c("who2006","who2007")) {
    err<-tryCatch(.growthPackageCheck(reference),error=function(e)e)
    expect_s3_class(err,"dsomop_plan_rejection")
    expect_identical(err$reason,"number_dependency_unavailable")
    expect_match(conditionMessage(err),if(reference=="who2006")"anthro " else "anthroplus ")
  }
  expect_true("number_dependency_unavailable" %in% .REJECTION_REASONS)
})
