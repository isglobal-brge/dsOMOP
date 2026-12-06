# The exact caller decisions are an executable review list. In particular, a
# mutant passing complement=FALSE at a single share caller must fail this test.
.disclosure_ratio_calls <- function(expr) {
  if (!is.call(expr) && !is.expression(expr) && !is.pairlist(expr)) return(list())
  if (is.call(expr) && identical(expr[[1L]], as.name(".omopAnalysisReconcileRatio"))) return(list(expr))
  parts <- as.list(expr)
  unlist(lapply(parts, .disclosure_ratio_calls), recursive=FALSE)
}
test_that("disclosure regression S2: every ratio caller declares the reviewed complement choice", {
  expect_true(formals(.omopAnalysisReconcileRatio)$complement)
  expect_true(formals(omopAnalysisReconcileRatio)$complement)
  expected <- c(.omopTxPathPercentageTreatedFn=TRUE, .omopCharDechallengeFn=TRUE,
    .omopPlpCalibrationRelease=TRUE, .omopPlpThreshold=TRUE, .omopPlpDiagnostic=TRUE,
    .omopSccsOutcomeRatePerMonth=FALSE, .omopSccsAssumptionChecks=FALSE,
    .omopCovariatePrevalence=TRUE, .omopDemographicPrevalence=TRUE,
    .omopPlpCovariateSummary=TRUE, .ohdsiCohortDxTemporalPrevalenceFn=TRUE,
    .omopCmDiagnosticsSummaryFn=TRUE)
  ns <- asNamespace("dsOMOP"); found <- character()
  for (name in ls(ns,all.names=TRUE)) {
    fn<-get(name,ns)
    if (!is.function(fn) || name=="omopAnalysisReconcileRatio") next
    calls<-.disclosure_ratio_calls(body(fn))
    if (!length(calls)) next
    found<-c(found,name)
    expect_true(name %in% names(expected),info=name)
    for (call in calls) {
      matched<-match.call(.omopAnalysisReconcileRatio,call)
      choice<-matched$complement %||% TRUE
      expect_identical(choice,unname(expected[[name]]),info=paste(name,deparse(call)))
    }
  }
  expect_setequal(found,names(expected))
})

