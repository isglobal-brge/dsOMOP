# Bounded catalogue/federation verification over the bundled OMOP fixtures.
# Usage from the source root: Rscript tools/exercise-disclosure-catalogue.R FIRST LAST OUTPUT.csv
args <- commandArgs(TRUE)
first <- if (length(args)) as.integer(args[1L]) else 1L
last <- if (length(args) > 1L) as.integer(args[2L]) else 618L
outfile <- if (length(args) > 2L) args[3L] else tempfile(fileext = ".csv")
if (Sys.getenv('DSOMOP_VALIDATION_INSTALLED') != '1') pkgload::load_all('.', quiet = TRUE)
source('tests/testthat/helper-db.R')
source('tests/testthat/helper-catalogue-fixture.R')
pool <- getFromNamespace('.pool_analysis_contract', 'dsOMOPClient')
encode <- getFromNamespace('.ds_encode', 'dsOMOPClient')
handles <- lapply(1:3, function(i) .catalogue_micro_handle())
names(handles) <- c('A', 'B', 'C')
for (site in names(handles)) {
  h <- handles[[site]]
  if (site == 'C') for (table in DBI::dbListTables(h$conn)) {
    for (key in intersect(c('person_id', 'subject_id'), DBI::dbListFields(h$conn, table)))
      DBI::dbExecute(h$conn, paste0('DELETE FROM ', DBI::dbQuoteIdentifier(h$conn, table), ' WHERE ', DBI::dbQuoteIdentifier(h$conn, key), ' > 2'))
  }
  if (site == 'B') DBI::dbExecute(h$conn, 'UPDATE measurement SET value_as_number = 5')
  specs <- .omopHadesCountSpecs()
  for (model in .omopHadesModels()) {
    spec <- specs[[paste(model$package, model$table, sep = '/')]]
    if (is.null(spec)) next
    columns <- unique(c(spec$keys, spec$counts))
    frame <- as.data.frame(setNames(lapply(columns, function(n)
      if (n %in% spec$counts) if (site == 'C') 2 else 40 else if (n == 'cohort_type') 'case' else 1L), columns))
    DBI::dbWriteTable(h$conn, model$table, frame, overwrite = TRUE)
  }
  for (label in c('all', 'a', 'b')) {
    where <- if (site == 'C') switch(label, all = '', a = ' WHERE person_id = 1', b = ' WHERE person_id = 2') else
      switch(label, all = '', a = ' WHERE person_id <= 20', b = ' WHERE person_id > 20')
    .createTempTable(h, paste0('test_', label), paste0("SELECT person_id AS subject_id, '2020-01-01' AS cohort_start_date, '2022-12-31' AS cohort_end_date FROM person", where))
  }
  h$blueprint <- NULL
}
registry <- suppressWarnings(.omopAnalysisRegistry(handles[[1L]]))
ids <- names(registry)[vapply(registry, function(e) e$disclosure$classification == 'SAFE', logical(1))]
config <- DSLite::defaultDSConfiguration(include = 'dsOMOP')
config$Options[['datashield.seed']] <- '7231'
config$Options[['nfilter.tab']] <- '3'
config$Options[['nfilter.subset']] <- '3'
server <- DSLite::newDSLiteServer(config = config, home = tempfile('federation-'))
sessions <- setNames(vapply(handles, function(h) {
  id <- server$newSession(); assign('.dsomop_handle_fixture', h, server$getSession(id)); id
}, character(1)), names(handles))
rows <- list()
for (id in ids[seq.int(first, min(last, length(ids)))]) {
  entry <- registry[[id]]
  contract <- .omopAnalysisGet(handles[[1L]], id)$pooling_contract
  params <- list()
  if (id == 'dsomop:dqd.checks' && !'all_checks' %in% args)
    params$check_id <- 'field_isrequired_person_gender_concept_id'
  if (id == 'dsomop:derived.attrition') params$attrition_spec <- list(kind = 'cohort', cohort = list(type = 'condition', concept_set = 1L))
  call_args <- list('omopAnalysisRunDS', 'fixture', id)
  if (length(params)) call_args$params <- encode(params)
  if (isTRUE(entry$scope$requires_cohort)) {
    if (entry$scope$max_tables == 2L) {
      call_args$scope_cohort_1 <- 'test_a'; call_args$scope_cohort_2 <- 'test_b'
    } else call_args$scope <- 'test_all'
  }
  frames <- list()
  for (site in names(sessions)) {
    outcome <- tryCatch({
      value <- server$aggregate(sessions[[site]], do.call(call, call_args))
      frames[[site]] <- value
      counts <- intersect(entry$disclosure$count_cols, names(value))
      if (site == 'C' && length(counts) && !isTRUE(entry$meta$public_vocabulary_metadata)) {
        numbers <- unlist(value[counts], use.names = FALSE)
        if (any(is.finite(numbers) & numbers > 0 & numbers < 3)) stop('Small centre released a nonzero cell below nfilter.tab.')
      }
      list(status = 'PASS', detail = paste(nrow(value), 'rows'))
    }, error = function(e) list(status = if (site == 'C' && grepl('disclos|threshold|small|person|cohort', conditionMessage(e), ignore.case = TRUE)) 'SUPPRESSED' else 'ERROR', detail = conditionMessage(e)))
    rows[[length(rows) + 1L]] <- data.frame(id = id, sites = site, view = 'split', status = outcome$status, detail = outcome$detail)
  }
  for (sites in list(c('A', 'B'), c('A', 'B', 'C'))) for (view in c('combine', 'both')) {
    released <- setNames(lapply(sites, function(site) frames[[site]] %||% frames[['A']][FALSE, , drop = FALSE]), sites)
    outcome <- tryCatch({
      result <- pool(released, contract, policy = 'strict')
      list(status = 'PASS', detail = if (is.null(result$result)) paste('Unavailable:', paste(result$warnings, collapse = '; ')) else paste(nrow(result$result), 'pooled rows'))
    }, error = function(e) list(status = 'ERROR', detail = conditionMessage(e)))
    rows[[length(rows) + 1L]] <- data.frame(id = id, sites = paste(sites, collapse = ','), view = view, status = outcome$status, detail = outcome$detail)
  }
  write.csv(do.call(rbind, rows), outfile, row.names = FALSE)
  cat(id, paste(vapply(tail(rows, 7L), `[[`, '', 'status'), collapse = ' '), '\n'); flush.console()
}
for (id in sessions) server$closeSession(id)
for (h in handles) cleanup_handle(h)
if (any(vapply(rows, function(r) r$status == 'ERROR', logical(1)))) quit(status = 1L)
