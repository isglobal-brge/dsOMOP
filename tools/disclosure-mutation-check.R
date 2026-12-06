# Namespace-only disclosure regression mutations. Each invocation is disposable:
# Rscript tools/disclosure-mutation-check.R <mutant>; "list" prints the suite.
# A nonzero exit from the regression tests kills a mutant; baseline must pass.
args <- commandArgs(TRUE)
mutants <- c("baseline", "partitions_off", "sequences_off", "references_off", "complement_two",
  "ratio_default_off", "ratio_gate_off", "registry_off", "physical_partition_off",
  "cm_attrition_off", "plp_partition_off", "plp_sequence_off", "sccs_sequence_off",
  "incidence_off", "effect_partition_off", "dechallenge_off", "layers_off", "mixed_off",
  "balance_off", "risk_off", "table1_off", "mortality_off",
  "cm_limit_off", "subgroup_limit_off", "intercept_off", "core_reference_off", "typed_partition_off",
  "glm_limit_off", "binary_classes_off", "cm_fit_classes_off", "subgroup_classes_off",
  "sccs_classes_off", "sccs_case_classes_off", "poisson_one_parameter", "cox_zero_parameters", "sccs_limit_off",
  "month_grid_off", "datetime_daily", "date_release_off", "calendar_bounds_off",
  "date_level_report_off", "date_provenance_off", "categorical_dates_off", "sccs_rare_outcome_off",
  "date_rename_off", "staged_grains_off", "mutate_grains_off", "factor_occurrence_off", "legacy_levels_off", "date_contract_grains_off", "date_report_refusal_off", "fixed_anchor_off", "derived_grains_off", "calendar_domain_off",
  paste0("caller_", seq_len(12)))
if (!length(args) || args[1]=="list") { cat(paste(mutants,collapse="\n"),"\n"); quit(status=0) }
mutant<-args[1];stopifnot(mutant %in% mutants)
pkgload::load_all('.',quiet=TRUE)
ns<-asNamespace('dsOMOP')
replace_function<-function(name,fun) assignInNamespace(name,fun,'dsOMOP')
rewrite<-function(name,from,to) {
  fn<-get(name,ns);txt<-paste(deparse(fn,width.cutoff=500L),collapse='\n')
  stopifnot(grepl(from,txt,fixed=TRUE));txt<-sub(from,to,txt,fixed=TRUE)
  replace_function(name,eval(parse(text=txt),envir=environment(fn)))
}
remove_decl<-function(name,field) {
  original<-get(name,ns)
  replace_function(name,local({old<-original;key<-field;function(...) {e<-old(...);e$disclosure[[key]]<-list();e}}))
}
rewrite_expression<-function(name,from,to) {
  fn<-get(name,ns);found<-FALSE
  alter<-function(x) {
    if(identical(x,from)) {found<<-TRUE;return(to)}
    if(is.call(x)||is.pairlist(x)||is.expression(x))
      for(i in seq_along(x)) if(!identical(x[[i]],quote(expr=))) x[i]<-list(alter(x[[i]]))
    x
  }
  body(fn)<-alter(body(fn));stopifnot(found);replace_function(name,fn)
}
filter<-"disclosure-(rule|caller)-regressions"
if(mutant=="partitions_off") rewrite('.omopCountRelations','for (pair in disclosure$partitions)','for (pair in list())')
if(mutant=="sequences_off") rewrite('.omopCountRelations','for (sequence in disclosure$sequences)','for (sequence in list())')
if(mutant=="references_off") rewrite('.omopCountRelations','for (reference in disclosure$references)','for (reference in list())')
if(mutant=="complement_two") rewrite('.omopCountRelations','threshold <- .omopDisclosureSettings()$nfilter_tab','threshold <- .omopDisclosureSettings()$nfilter_tab - 1')
if(mutant=="ratio_default_off") {fn<-get('.omopAnalysisReconcileRatio',ns);formals(fn)$complement<-FALSE;replace_function('.omopAnalysisReconcileRatio',fn)}
if(mutant=="ratio_gate_off") rewrite('.omopAnalysisReconcileRatio','if (isTRUE(complement))','if (FALSE)')
if(mutant=="registry_off") replace_function('.omopValidateCountRelations',function(entry, output = NULL) invisible(TRUE))
if(mutant=="physical_partition_off") {
  original<-get('.ohdsiReviewedContracts',ns)
  replace_function('.ohdsiReviewedContracts',local({old<-original;function() {x<-old();x$cohort_incidence$incidence_summary$partitions<-list();x$cohort_incidence$incidence_summary$independent_counts<-'Mutant';x}}))
}
declarations<-list(cm_attrition_off=c('.omopCmAttritionEntry','sequences'),
  plp_partition_off=c('.omopPlpAttrition','partitions'),plp_sequence_off=c('.omopPlpAttrition','sequences'),
  sccs_sequence_off=c('.omopSccsAttrition','sequences'),incidence_off=c('.omopDiagIncidenceRate','partitions'),
  effect_partition_off=c('.omopCmEffectEstimateEntry','partitions'),dechallenge_off=c('.omopCharDechallengeDisclosure','partitions'),
  layers_off=c('.omopTxPathPercentageTreatedEntry','sequences'),mixed_off=c('.omopCharTargetCovariates','partitions'),
  balance_off=c('.omopCmCovariateBalance','partitions'),risk_off=c('.omopCharRiskFactorSmd','partitions'),
  table1_off=c('.omopFeTable1','partitions'))
if(mutant %in% names(declarations)) {
  d<-declarations[[mutant]]
  if(mutant=='dechallenge_off') {original<-get(d[1],ns);replace_function(d[1],local({old<-original;function() {x<-old();x$partitions<-list();x}}))} else remove_decl(d[1],d[2])
}
if(mutant %in% c('core_reference_off','typed_partition_off')) {
  original<-get('.omopCoreCountContracts',ns)
  replace_function('.omopCoreCountContracts',local({old<-original;which<-mutant;function() {
    x<-old();if(which=='core_reference_off') x$omopDomainCoverageDS$references<-list() else x$omopTableSummaryDS.binary_rate$partitions<-list();x}}))
}
if(mutant=='mortality_off') {
  original<-get('.omopAnalysisQueryEntries',ns)
  replace_function('.omopAnalysisQueryEntries',local({old<-original;function(...) {x<-old(...);x[['dsomop:condition.mortality_rate']]$disclosure$partitions<-list();x}}))
}
if(mutant=='cm_limit_off') rewrite('.omopCmEffectFit','if (!.omopModelWithinGlmLimit(', 'if (FALSE && !.omopModelWithinGlmLimit(')
if(mutant=='subgroup_limit_off') rewrite('.omopCmFitSubgroupEffect','if (!.omopModelWithinGlmLimit(', 'if (FALSE && !.omopModelWithinGlmLimit(')
if(mutant=='intercept_off') rewrite('.omopModelAdmitBinaryDesign','if (n > 0L && !.omopModelWithinGlmLimit(', 'if (FALSE && !.omopModelWithinGlmLimit(')
if(mutant=='glm_limit_off') replace_function('.omopModelWithinGlmLimit',function(...) TRUE)
if(mutant=='binary_classes_off') replace_function('.omopModelBinaryClasses',function(...) TRUE)
for(pair in list(c('cm_fit_classes_off','.omopCmEffectFit'),c('subgroup_classes_off','.omopCmFitSubgroupEffect'),c('sccs_classes_off','.omopSccsIrrFit')))
  if(mutant==pair[1]) rewrite(pair[2],'if (!.omopModelBinaryClasses(', 'if (FALSE && !.omopModelBinaryClasses(')
if(mutant=='poisson_one_parameter') rewrite_expression('.omopCmEffectFit',quote(if(use_cox) 1L else 2L),quote(if(use_cox) 1L else 1L))
if(mutant=='cox_zero_parameters') rewrite_expression('.omopCmEffectFit',quote(if(use_cox) 1L else 2L),quote(if(use_cox) 0L else 2L))
if(mutant=='sccs_limit_off') rewrite('.omopSccsIrrFit','if (!.omopModelWithinGlmLimit(', 'if (FALSE && !.omopModelWithinGlmLimit(')
if(mutant=='sccs_case_classes_off') rewrite_expression('.omopSccsIrrFit',quote(stats::model.matrix(~ exposed + case_id, data = df)),quote(stats::model.matrix(~ exposed, data = df)))
if(mutant=='month_grid_off') replace_function('.omopSummaryMonthGrid',function(...) invisible(TRUE))
if(mutant=='datetime_daily') rewrite('.omopSummaryBreaks','"%d %H:%M:%S", tz = "UTC") == "01 00:00:00"','"%H:%M:%S", tz = "UTC") == "00:00:00"')
if(mutant=='date_release_off') replace_function('.omopDateRelease',function(...) invisible(TRUE))
if(mutant=='calendar_bounds_off') replace_function('.omopCalendarBounds',function(bounds,...) bounds)
if(mutant=='date_level_report_off') rewrite('.conceptAssessIds','if (identical(contract$kind, "date") || !is.null(contract$date_grain))','if (FALSE)')
if(mutant=='date_provenance_off') {replace_function('.omopTagDateGrains',function(frame,columns) frame);filter<-'disclosure-date-model'}
if(mutant=='categorical_dates_off') {rewrite('.profilerColumnInfo','if (isTRUE(categorical) && is_date)','if (FALSE)');filter<-'disclosure-date-model'}
if(mutant=='date_rename_off') {replace_function('.omopRenameDateGrains',function(grains,mapping) grains);filter<-'disclosure-date-model'}
if(mutant=='date_contract_grains_off') {replace_function('.omopDateContractGrains',function(contracts,grains,mapping=NULL) contracts);filter<-'disclosure-date-model'}
if(mutant=='date_report_refusal_off') {replace_function('.omopDateLevelVerdict',function(assessment) invisible(TRUE));filter<-'disclosure-date-model'}
if(mutant=='fixed_anchor_off') {replace_function('.omopFixedDateSource',function(source) FALSE);filter<-'disclosure-date-model'}
if(mutant=='calendar_domain_off') {rewrite_expression('.omopCalendarDomainGrain',quote("day"),quote("month"));filter<-'disclosure-date-model'}
if(mutant=='derived_grains_off') {replace_function('.omopInheritDateGrain',function(column,sources) column);filter<-'disclosure-date-model'}
if(mutant=='staged_grains_off') {rewrite('.conceptStageCapture','if (length(attr(df, "dsomop_date_grains")))','if (FALSE)');filter<-'disclosure-date-model'}
if(mutant=='mutate_grains_off') {rewrite('omopMutateDS','if (any(refs %in% calendar_columns))','if (FALSE)');filter<-'disclosure-date-model'}
if(mutant %in% c('factor_occurrence_off','legacy_levels_off')) {
  name<-if(mutant=='factor_occurrence_off') '.factorLevelsInUse' else '.omopConceptLevelAssessment'
  fn<-get(name,ns);parts<-as.list(body(fn));parts<-Filter(function(x) !(is.call(x)&&identical(x[[1]],as.name('.omopDateRelease'))),parts)
  body(fn)<-as.call(parts);replace_function(name,fn);filter<-'disclosure-date-model'
}
if(mutant=='sccs_rare_outcome_off') {rewrite('.omopSccsAssumptionChecks','if (!.omopNonzeroSupport(nz(a_den) - nz(a_num),','if (FALSE && !.omopNonzeroSupport(nz(a_den) - nz(a_num),');filter<-'disclosure-2-11-1'}
if(startsWith(mutant,'caller_')) {
  callers<-c('.omopTxPathPercentageTreatedFn','.omopCharDechallengeFn','.omopPlpCalibrationRelease',
    '.omopPlpThreshold','.omopPlpDiagnostic','.omopSccsOutcomeRatePerMonth','.omopSccsAssumptionChecks',
    '.omopCovariatePrevalence','.omopDemographicPrevalence','.omopPlpCovariateSummary',
    '.ohdsiCohortDxTemporalPrevalenceFn','.omopCmDiagnosticsSummaryFn')
  index<-as.integer(sub('caller_','',mutant));name<-callers[index];fn<-get(name,ns)
  alter<-function(x) {
    if(!is.call(x)&&!is.pairlist(x)&&!is.expression(x)) return(x)
    if(is.call(x)&&identical(x[[1]],as.name('.omopAnalysisReconcileRatio'))) {x$complement<-index %in% c(6,7);return(x)}
    for(i in seq_along(x)) if(!identical(x[[i]],quote(expr=))) x[i]<-list(alter(x[[i]]))
    x
  }
  body(fn)<-alter(body(fn));replace_function(name,fn)
}
cat('MUTANT',mutant,'\n')
# load_all would replace the mutant; test_dir uses the already loaded namespace.
testthat::test_dir('tests/testthat',filter=filter,package='dsOMOP',load_package='installed',
  reporter='summary',stop_on_failure=TRUE)
