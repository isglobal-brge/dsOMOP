test_that("WHO adapters keep invalid private inputs missing and quiet", {
  for(reference in c("who2006","who2007")) {
    age<-if(reference=="who2006")24 else 120
    for(indicator in c("height_for_age","weight_for_age","bmi_for_age")) {
      d<-list(reference=reference,indicator=indicator,age_unit="months",measure="height",output="zscore")
      f<-data.frame(age=c(-1,Inf,NA,age,age,age,age,age,age),
        sex=c(1,1,1,0,NA,1,1,1,1),height=c(rep(100,5),0,-1,Inf,NA),
        weight=c(rep(15,5),0,-1,Inf,NA))
      expect_no_condition(z<-.growthValues(d,f))
      expect_true(all(is.na(z)))
      d$output<-"flag"
      expect_identical(.growthValues(d,f),rep(NA_integer_,nrow(f)))
      expect_identical(.growthValues(d,f[FALSE,]),integer())
    }
  }
  d<-list(reference="who2006",indicator="weight_for_height",age_unit="months",measure="height",output="zscore")
  f<-data.frame(age=24,sex=1,height=90,weight=12,oedema=c(1,NA,-1,2))
  expect_no_condition(z<-.growthValues(d,f))
  expect_true(all(is.na(z)))
  d$output<-"position_flag"
  f<-data.frame(age=c(-1,NA,8.999,9,60),sex=NA,height=NA,weight=NA)
  expect_identical(.growthValues(d,f),c(NA_integer_,NA_integer_,1L,0L,0L))
  # A non-required operand cannot affect its indicator (or cause an upstream
  # assertion). The public constructor normally omits these unused columns.
  d<-list(reference="who2007",indicator="height_for_age",age_unit="months",measure="height",output="zscore")
  f<-data.frame(age=120,sex=1,height=140,weight=c(-1,NA,20))
  expect_no_condition(z<-.growthValues(d,f))
  expect_equal(z,rep(z[1L],3L))
})
