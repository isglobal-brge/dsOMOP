# Run from the dsOMOP source root with pkgload and dsBase installed.
pkgload::load_all('.', quiet=TRUE)
source('tests/testthat/helper-db.R')
h <- create_test_handle(n_persons=60)
entries <- suppressWarnings(.omopAnalysisRegistry(h))
rows <- list()
line <- function(file, pattern) {
  hit <- grep(pattern, readLines(file), fixed=TRUE)
  paste0(file, ':', if(length(hit)) hit[1L] else 1L)
}
entry_ref <- line('R/disclosure_admission.R', '.omopAssertCatalogueRelease <-')
gate_ref <- line('R/analysis_catalog.R', '.omopAnalysisGate <-')
add <- function(tool,id,name,returns,classification,reason,action,reference,equivalent='', relations=NULL) {
  rows[[length(rows)+1L]] <<- data.frame(tool=tool, `item id`=as.character(id),name=name,
    returns=paste(returns,collapse='; '),classification=classification,reason=reason,
    action=action,`server file:line`=reference,dsbase_equivalent=equivalent,
    count_relations=if(is.null(relations)) '' else as.character(jsonlite::toJSON(.omopCountRelationSpec(relations), auto_unbox=TRUE, null='null')),
    check.names=FALSE,stringsAsFactors=FALSE)
}
entry_row <- function(tool,id,e,name=e$description,returns=NULL) {
  d <- .omopCatalogueDecision(e$name)
  if (grepl('sccs.incidence_rate_ratio|es_sccs_result', e$name, fixed=FALSE))
    d$reason <- paste(d$reason, 'SCCS parameter count exception: one exposure coefficient against case-period rows, following dsSurvival coxphSLMADS conditioned strata; not glmDS1 counting fallback case indicators. The fallback still checks binary classes in its explicit case-indicator design.')
  if(is.null(returns)) returns <- e$meta$output_fields %||% names(e$meta$pooling_contract$columns) %||%
    (if(is.list(e$meta$definition)) e$meta$definition$released_columns else NULL) %||% e$disclosure$count_cols
  if(!length(returns) && is.list(e$meta$definition)) {
    columns <- e$meta$definition$columns %||% e$meta$definition$upstream$columns
    if(length(columns)) returns <- vapply(columns, `[[`, '', 'column_name')
  }
  if(!length(returns) && grepl('^dsomop:hades[.]featureextraction[.]', e$name))
    returns <- paste('Private rowId; covariateId; covariateValue; optional timeId:', e$description)
  if(!length(returns)) returns <- paste('Original output:', e$description)
  add(tool,id,name,returns,d$classification,d$reason,
    if(d$classification=='SAFE') 'RETAIN: whole-result non-zero small-cell suppression; exact admitted counts; fixed dsBase statistics' else
      if(e$mode=='assign') 'CLOSE aggregate: private assignment only' else 'CLOSE: unconditional refusal; catalogue marked unavailable',
    paste(line('R/disclosure_policy.R', paste0('`',e$name,'`')),entry_ref,gate_ref,sep='; '), d$dsbase_equivalent, relations=e$disclosure)
}
for(e in entries) entry_row('analysis_catalog',e$name,e)
up <- .omopAchillesUpstream()
for(i in seq_len(nrow(up))) {
  r <- up[i,]; e <- entries[[paste0('dsomop:achilles.',r$analysis_id)]]
  ret <- c(paste0('strata: ',paste(na.omit(unlist(r[grep('^stratum_',names(r))])),collapse=', ')),
    if(r$distribution==1) 'count_value; n_persons; avg_value; stdev_value; median_value; p10_value; p25_value; p75_value; p90_value; exact extrema excluded' else 'count_value; n_persons where required')
  entry_row('Achilles',r$analysis_id,e,r$analysis_name,ret)
}
audit <- .omopQueryLibraryRead('upstream_querylibrary_audit.json')
for(q in audit$queries) {
  e <- entries[[paste0('dsomop:querylibrary.',q$upstream_id)]]
  entry_row('QueryLibrary',q$upstream_id,e,q$title,
    c(paste0('upstream: ',paste(unlist(q$output_fields),collapse=', ')),
      paste0('released adapter: ',paste(e$meta$output_fields %||% names(e$meta$pooling_contract$columns),collapse=', '))))
}
for(q in .ql_load_queries()) {
  e <- entries[[paste0('dsomop:',q$id)]]
  if(!is.null(e)) entry_row('native_query',q$id,e,q$name) else
    add('native_query',q$id,q$name,paste(unlist(q$outputs),collapse='; '),'DISCLOSIVE',
      'No immutable dsBase-equivalent aggregate contract; raw SQL is blocked.',
      'CLOSE: unconditional refusal',line('R/queries.R','.query_exec <-'))
}
registry <- .ohdsi_tool_registry()
for(tid in names(registry)) for(tbl in registry[[tid]]$table_names) {
  c <- registry[[tid]]$contracts[[tbl]]
  safe <- identical(c$release,'public')
  add('OHDSI_physical',paste(tid,tbl,sep='/'),paste(registry[[tid]]$tool_name,tbl),
    c$public_columns %||% 'Uncontracted physical columns',if(safe)'SAFE' else 'DISCLOSIVE',
    if(safe)'Closed field schema with count/person bases; gate precedes output projection and limit.' else
      'No verified dsBase-equivalent physical output contract; model internals, private labels, rows or missing support cannot be released.',
    if(safe)'RETAIN: whole-table small-cell suppression' else 'CLOSE: unconditional refusal including registered prefixes',
    line('R/ohdsi_results.R','.ohdsiResolveResultContract <-'),
    if(safe)'ds.table / tableDS (nfilter.tab)' else '', relations=.omopAnalysisDisclosure(
      count_cols=c$count_columns, partitions=c$partitions, independent_counts=c$independent_counts))
}
# Pinned HADES physical result models are distinct from native live aliases.
for(model in .omopHadesModels()) {
  key <- paste(model$package,model$table,sep='/')
  spec <- .omopHadesCountSpecs()[[key]]
  # Only the physical projections implemented by HadesCountRun are served.
  safe <- !is.null(spec)
  add('HADES_physical',key,key,vapply(model$columns,`[[`,'','column_name'),
    if(safe)'SAFE' else 'DISCLOSIVE',
    if(safe)'The named count projection has explicit person support; other source columns are withheld.' else
      'The original physical schema has no verified dsBase-equivalent release basis. A separate native analysis, where listed, is a different executable item.',
    if(safe)'RETAIN only the count projection' else 'CLOSE physical release; native aliases are separately inventoried',
    line('R/hades_catalogue.R','.omopHadesCountRun <-'),
    if(safe)'ds.table / tableDS (nfilter.tab); ds.dim / dimDS (study dimensions)' else '',
    relations=if(safe) entries[[paste0('dsomop:hades.',tolower(model$package),'.',model$table)]]$disclosure else NULL)
}
stat <- c('count','record_count','categorical_histogram','numeric_histogram','distinct','mean','quantiles','binary_rate','range',
          'min','max','rows','identifiers','exact_dates','arbitrary_quantiles')
for(s in stat) {
  safe <- s %in% head(stat,9L)
  eq <- switch(s,range='ds.range / rangeDS (seeded minimum x U(0.95,1), maximum x U(1,1.05); datashield.seed)',mean='ds.mean / meanDS and ds.var / varDS (nfilter.tab)',
    quantiles='ds.quantileMean / quantileMeanDS (fixed probabilities, type 7, nfilter.tab)',
    numeric_histogram='ds.histogram / histogramDS1+histogramDS2 (smallCellsRule, deterministic, probabilistic; nfilter.tab/kNN/noise/levels.density; datashield.seed)',
    distinct='ds.levels / levelsDS and ds.table / tableDS (supported categorical levels)',
    'ds.table / tableDS (nfilter.tab); ds.length / lengthDS (dimensions)')
  add('typed_summary',s,paste('omopTableSummaryDS',s),s,if(safe)'SAFE' else 'DISCLOSIVE',
    if(safe)'Private person keys are excluded. Calendar-derived values require month or coarser grain; exact Date/datetime values allow only numeric_histogram with calendar-month breaks. Other date statistics refuse. The named dsBase method follows a per-person reducer.' else 'No exact individual, row-level or arbitrary-tail output is admitted.',
    if(safe)'RETAIN with dsBase controls' else 'CLOSE: statistic allowlist is fixed in code',
    line('R/typed_summary.R','omopTableSummaryDS <-'),if(safe)eq else '',
    relations=.omopCoreCountContracts()[[if(s=='binary_rate') 'omopTableSummaryDS.binary_rate' else 'omopTableSummaryDS']])
}
for(d in .dqdDefinitions()$checks) {
  unavailable <- .dqdAdmission(d)
  safe <- is.null(unavailable)
  structural <- d$checkName %in% c('cdmTable','cdmField')
  add('DQD_check', d$checkId, paste(d$checkName, d$table, d$field),
    if(structural) 'Schema presence decision; no patient counts' else
      'violated; compliant; denominator; percent; decision; public check metadata',
    if(safe)'SAFE' else 'DISCLOSIVE',
    if(!safe) unavailable else if(structural) 'Standard schema metadata.' else
      if(d$checkLevel=='CONCEPT') 'Pinned two-cell check; zero and small concept strata are indistinguishable; positive cells require row and person support.' else
        'Pinned two-cell check; each nonzero cell requires row and person support. Clean checks release zero and pass.',
    if(safe)'RETAIN: fixed definition and threshold; whole-check suppression; restrict-only institutional switch' else
      'CLOSE: deterministic refusal status before any query; no server override',
    paste(line('R/dqd.R','.dqdAdmission <-'),line('R/dqd.R','.dqdGate <-'),sep='; '),
    if(safe) if(structural)'ds.colnames / colnamesDS (schema metadata)' else
      'ds.table / tableDS (nfilter.tab; two cells); ratio and decision post-processing' else '')
}
core <- read.csv('tools/core-disclosure-contracts.csv', stringsAsFactors=FALSE)
stopifnot(!anyDuplicated(core$item_id))
desc <- read.dcf('DESCRIPTION')[1,]
methods <- trimws(strsplit(desc[['AggregateMethods']],',')[[1]])
assign_methods <- trimws(strsplit(desc[['AssignMethods']],',')[[1]])
for(id in c(methods,'omopAchillesHeelDS','omopCohortGetDefinitionDS')) {
  files <- list.files('R',pattern='[.]R$',full.names=TRUE)
  found <- Filter(function(f)any(grepl(paste0(id,' <- function'),readLines(f),fixed=TRUE)),files)
  ref <- if(length(found))line(found[1],paste0(id,' <- function')) else 'R/interface.R:1'
  closed <- id %in% c('omopAchillesHeelDS','omopCohortGetDefinitionDS')
  institutional <- id=='omopCdmSourceDS'
  contract <- core[core$item_id==id, , drop=FALSE]
  stopifnot(nrow(contract)==1L)
  eq <- contract$dsbase_equivalent
  add('core',id,id,contract$returns,
    if(closed)'DISCLOSIVE' else 'SAFE',if(closed)'Free text and record totals do not establish person support.' else if(institutional)'Institutional metadata without patient gating; custom fields excluded.' else 'Reviewed core output contract; identifiers and individual values stay server-side.',
    if(closed)'CLOSE: unconditional server and client refusal' else 'RETAIN with the stated dsBase controls',ref,if(closed)'' else eq, relations=.omopCoreCountContracts()[[id]])
}
for(id in assign_methods) {
  files <- list.files('R',pattern='[.]R$',full.names=TRUE)
  found <- Filter(function(f)any(grepl(paste0(id,' <- function'),readLines(f),fixed=TRUE)),files)
  stopifnot(length(found) >= 1L)
  contract <- core[core$item_id==id, , drop=FALSE]
  stopifnot(nrow(contract)==1L)
  add('core',id,id,contract$returns,'SAFE',
    'Private server-side assignment: nothing is returned to the analyst; subsets and cohorts need nfilter.subset persons, and any later release passes the aggregate gates.',
    'RETAIN: private assignment only',line(found[1],paste0(id,' <- function')),contract$dsbase_equivalent)
}
result <- do.call(rbind,rows)
stopifnot(!anyDuplicated(paste(result$tool,result[['item id']])),
  all(nzchar(result$dsbase_equivalent[result$classification=='SAFE'])))
write.csv(result,'inst/disclosure-inventory.csv',row.names=FALSE,na='')
args <- commandArgs(TRUE)
if(length(args)) file.copy('inst/disclosure-inventory.csv',args[1],overwrite=TRUE)
print(table(result$tool,result$classification))
cleanup_handle(h)
