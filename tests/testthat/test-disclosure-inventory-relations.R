test_that("disclosure regression: every SAFE output's count relations match the reviewed inventory", {
  h <- .dr2111_handle(); on.exit(cleanup_handle(h))
  path <- system.file("disclosure-inventory.csv", package="dsOMOP")
  inv <- utils::read.csv(path,check.names=FALSE,stringsAsFactors=FALSE)
  for(entry in .omopAnalysisRegistry(h)) if(identical(entry$disclosure$classification,"SAFE")) {
    row <- inv[inv$tool=="analysis_catalog" & inv[["item id"]]==entry$name,,drop=FALSE]
    expect_equal(nrow(row),1L,info=entry$name)
    expected <- as.character(jsonlite::toJSON(.omopCountRelationSpec(entry$disclosure),auto_unbox=TRUE,null="null"))
    expect_identical(row$count_relations,expected,info=entry$name)
  }
  for(name in names(.omopCoreCountContracts())) {
    spec <- .omopCoreCountContracts()[[name]]
    expect_silent(.omopValidateCountRelations(list(name=name,disclosure=spec)))
    row<-if(name=="omopTableSummaryDS.binary_rate") inv[inv$tool=="typed_summary" & inv[["item id"]]=="binary_rate",,drop=FALSE] else
      inv[inv$tool=="core" & inv[["item id"]]==name,,drop=FALSE]
    expect_equal(nrow(row),1L,info=name)
    expect_identical(row$count_relations,as.character(jsonlite::toJSON(.omopCountRelationSpec(spec),auto_unbox=TRUE,null="null")),info=name)
  }
  registry<-.ohdsi_tool_registry()
  for(tool in names(registry)) for(table in names(registry[[tool]]$contracts)) {
    contract<-registry[[tool]]$contracts[[table]]
    if(!identical(contract$release,"public")) next
    spec<-.omopAnalysisDisclosure(count_cols=contract$count_columns,partitions=contract$partitions,
      independent_counts=contract$independent_counts)
    row<-inv[inv$tool=="OHDSI_physical" & inv[["item id"]]==paste(tool,table,sep="/"),,drop=FALSE]
    expect_equal(nrow(row),1L)
    expect_identical(row$count_relations,as.character(jsonlite::toJSON(.omopCountRelationSpec(spec),auto_unbox=TRUE,null="null")))
  }
})
