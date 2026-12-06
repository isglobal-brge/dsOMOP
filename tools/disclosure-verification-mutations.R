# Namespace-only mutations of the verification regressions. Run one disposable
# process per mutant; exit 0 means baseline passes / mutant survives.
args <- commandArgs(TRUE)
mutants <- c("baseline", "actual_catalogue", "actual_core", "actual_physical", "core_registry", "core_missing_basis", "core_sequence", "catalogue_diagnostic", "core_diagnostic",
  "assign_grain", "legacy_domain", "mdrr_partition", "achilles_reference", "preview_reference",
  "typed_binary", "missingness", "drilldown", "subgroup", "distinct_day")
if (!length(args) || args[1] == "list") { cat(paste(mutants, collapse="\n"),"\n"); quit(status=0) }
mutant <- args[1]; stopifnot(mutant %in% mutants)
pkgload::load_all('.', quiet=TRUE)
ns <- asNamespace('dsOMOP')
replace <- function(name, fn) assignInNamespace(name, fn, 'dsOMOP')
rewrite <- function(name, from, to) {
  fn <- get(name,ns); txt <- paste(deparse(fn,width.cutoff=500L),collapse='\n')
  stopifnot(grepl(from,txt,fixed=TRUE))
  replace(name,eval(parse(text=sub(from,to,txt,fixed=TRUE)),envir=environment(fn)))
}
file <- 'test-disclosure-verification-regressions.R'; desc <- NULL
if (mutant %in% c('actual_catalogue','actual_core','actual_physical','core_registry','core_missing_basis','core_sequence','catalogue_diagnostic','core_diagnostic'))
  file <- 'test-disclosure-return-schema-regressions.R'
if(mutant=='actual_catalogue') rewrite('.omopValidateCountRelations','if (length(unknown))','if (FALSE)')
if(mutant=='actual_core') rewrite('.omopCoreValidateOutput','if (length(unknown))','if (FALSE)')
if(mutant=='actual_physical') rewrite('.ohdsiPersonGate','.omopValidateCountRelations(', '(function(...) invisible(TRUE))(')
if(mutant=='core_sequence') rewrite('.omopCoreCheckRelations',
  'unlist(lapply(disclosure$sequences, function(x) c(x$cols, x$total)), use.names = FALSE)', 'NULL')
if(mutant=='core_missing_basis') rewrite('.omopCoreCheckRelations',
  'stop("Missing declared core count relation basis in ", method, ".", call. = FALSE)',
  'return(invisible(TRUE))')
if(mutant=='core_registry') replace('.omopValidateCoreRegistry',function(...) invisible(TRUE))
if(mutant=='assign_grain') { replace('.applyDateHandling',get('.applyDateHandlingValues',ns)); desc<-'all nine assign' }
if(mutant=='legacy_domain') { rewrite('.omopFrameDateGrain', 'if (!is.null(domain)) .omopCalendarDomainGrain(domain)', 'NULL'); desc<-'untyped legacy' }
if(mutant %in% c('mdrr_partition','achilles_reference','preview_reference')) {
  if(mutant=='mdrr_partition') {
    original <- get('.omopCmResultEntry',ns)
    replace('.omopCmResultEntry',local({ old<-original; function(...) {x<-old(...);x$disclosure$partitions<-list();x} }))
    desc<-'all MDRR aliases'
  } else {
    original <- get('.omopCoreCountContracts',ns)
    key <- if(mutant=='achilles_reference') 'omopAchillesResultsDS' else 'omopPlanPreviewDS'
    replace('.omopCoreCountContracts',local({ old<-original; method<-key; function() {x<-old();x[[method]]$references<-list();x} }))
    desc<-if(mutant=='achilles_reference') 'mixed Achilles' else 'plan preview compares'
  }
}
if(mutant %in% c('typed_binary','missingness','drilldown','subgroup')) {
  pair <- switch(mutant, typed_binary=c('denominator','numerator'),missingness=c('n_total','n_missing'),
    drilldown=c('n_persons','n_multi'),subgroup=c('target_persons','.target_outcome_persons'))
  original <- get('.omopCountRelations',ns)
  replace('.omopCountRelations',local({ old<-original; omit<-pair; function(df,disclosure) {
    disclosure$partitions <- Filter(function(x) !identical(x,omit),disclosure$partitions)
    old(df,disclosure)
  }}))
  desc<-switch(mutant,typed_binary='typed binary-rate',missingness='missingness refuses',
    drilldown='drilldown withholds',subgroup='subgroup partition gate')
}
if(mutant=='distinct_day') {
  rewrite('.profileColumnStats','if (isTRUE(column_info$is_date)) NA_real_ else stats_result$n_distinct[1]', 'stats_result$n_distinct[1]')
  desc<-'distinct calendar-day'
}
if(mutant=='catalogue_diagnostic') {
  rewrite('.omopValidateCountRelations', 'entry$name,', 'entry$name, paste(unknown, collapse = ", "),')
  desc <- 'schema refusals do not echo'
}
if(mutant=='core_diagnostic') {
  rewrite('.omopCoreValidateOutput', "stop(\"Undeclared numeric output in '\", method,", "stop(\"Undeclared numeric output in '\", method, paste(unknown, collapse = \", \"),")
  desc <- 'schema refusals do not echo'
}
if (!is.null(desc)) {
  expressions <- parse(file.path('tests/testthat',file))
  descriptions <- vapply(Filter(function(x) is.call(x) && identical(x[[1L]],as.name('test_that')),as.list(expressions)),
    function(x) as.character(x[[2L]]), character(1))
  desc <- descriptions[grepl(desc,descriptions,fixed=TRUE)]
  stopifnot(length(desc)==1L)
}
cat('MUTANT',mutant,'\n')
# Use the loaded namespace; loading source again would erase the mutation.
if(mutant=='baseline') {
  testthat::test_dir('tests/testthat',filter='^disclosure-(verification|return-schema)-regressions$',
    package='dsOMOP',load_package='installed',reporter='summary',stop_on_failure=TRUE,stop_on_warning=TRUE)
} else testthat::test_file(file.path('tests/testthat',file),package='dsOMOP',load_package='installed',desc=desc,
  reporter='summary',stop_on_failure=TRUE,stop_on_warning=TRUE)
