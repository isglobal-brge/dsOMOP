# Verify every pinned DQD check in a real three-centre DSLite federation.
# Run from the package root. The optional argument is an output CSV path.
if (!exists('.dqdDefinitions', mode='function')) pkgload::load_all('.', quiet=TRUE)
args <- commandArgs(TRUE)
output <- if (length(args)) args[1L] else tempfile(fileext = '.csv')
source('tests/testthat/helper-db.R')
source('tests/testthat/helper-catalogue-fixture.R')
handles <- setNames(lapply(1:3, function(i) .catalogue_micro_handle()), c('A','B','C'))
for (table in DBI::dbListTables(handles$C$conn)) {
  for (key in intersect(c('person_id','subject_id'), DBI::dbListFields(handles$C$conn,table)))
    DBI::dbExecute(handles$C$conn,paste0('DELETE FROM ',DBI::dbQuoteIdentifier(handles$C$conn,table),
      ' WHERE ',DBI::dbQuoteIdentifier(handles$C$conn,key),' > 2'))
}
DBI::dbExecute(handles$B$conn,'UPDATE person SET gender_concept_id = NULL WHERE person_id <= 4')
config <- DSLite::defaultDSConfiguration(include='dsOMOP')
config$Options[['nfilter.tab']] <- '3'; config$Options[['nfilter.subset']] <- '3'
server <- DSLite::newDSLiteServer(config=config,home=tempfile('dqd-federation-'))
sessions <- setNames(vapply(handles,function(h) {
  id<-server$newSession();assign('.dsomop_handle_fixture',h,server$getSession(id));id
},character(1)),names(handles))
frames <- list()
for (site in names(sessions)) {
  cat('BEGIN',site,'\n');flush.console()
  frames[[site]] <- server$aggregate(sessions[[site]],quote(omopAnalysisRunDS('fixture','dsomop:dqd.checks')))
  stopifnot(nrow(frames[[site]])==2545L,!anyDuplicated(frames[[site]]$check_id))
  saveRDS(frames,paste0(output,'.rds'))
  cat('COMPLETE',site,'\n');flush.console()
}
pool <- getFromNamespace('.pool_dqd_network','dsOMOPClient')
rows <- lapply(list(c('A','B'),c('A','B','C')),function(sites) {
  network <- pool(frames[sites])$result
  stopifnot(nrow(network)==2545L)
  for (i in seq_len(nrow(network))) {
    records <- lapply(frames[sites],function(f) f[match(network$check_id[i],f$check_id),])
    released <- vapply(records,function(r) r$status=='released',logical(1))
    if(any(released)) {
      numerator <- sum(vapply(records[released],function(r) r$violated,numeric(1)))
      denominator <- sum(vapply(records[released],function(r) r$denominator,numeric(1)))
      expected <- if(denominator==0)0 else 100*numerator/denominator
      stopifnot(isTRUE(all.equal(network$pooled_percent[i],expected)),
        network$pooled_sites[i]==paste(sites[released],collapse=', '),
        network$pooling_status[i]==if(all(released))'complete' else 'partial')
    } else stopifnot(is.na(network$pooled_percent[i]),network$pooling_status[i]=='unavailable')
  }
  cbind(sites=paste(sites,collapse=','),network)
})
write.csv(do.call(rbind,rows),output,row.names=FALSE)
for (id in sessions) server$closeSession(id)
for (h in handles) cleanup_handle(h)
cat('VERIFIED',2*2545L,'network rows\n')
