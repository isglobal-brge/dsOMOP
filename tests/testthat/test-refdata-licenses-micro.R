test_that("installed resources have complete reviewed permissive provenance", {
  root<-system.file(package="dsOMOP")
  manifest<-"REFERENCE_DATA_LICENSES.csv"
  inventory<-utils::read.csv(file.path(root,manifest),stringsAsFactors=FALSE)
  expect_named(inventory,c("path","license","provenance","sha256"))
  expect_false(anyDuplicated(inventory$path)>0L)
  expect_true(all(inventory$license %in% c("MIT","Apache-2.0")))
  expect_true(all(nzchar(inventory$provenance)))
  expect_identical(inventory$path[inventory$sha256==""],manifest)
  # Installed R metadata is generated during installation, outside inst/.
  generated<-c("DESCRIPTION","INDEX","LICENSE","Meta","NAMESPACE","NEWS.md","R","help","html","libs")
  files<-list.files(root,recursive=TRUE,all.files=TRUE,no..=TRUE)
  assets<-files[!sub("/.*$","",files) %in% generated]
  expect_setequal(assets,inventory$path)
  source<-testthat::test_path("..","..","inst")
  if(dir.exists(source))expect_setequal(list.files(source,recursive=TRUE,all.files=TRUE,no..=TRUE),inventory$path)
  expect_false(dir.exists(file.path(root,"growth")))
  expect_false(any(grepl("(^|/)([AL]?GPL)([-.]|$)",assets,ignore.case=TRUE)))
  checked<-inventory[inventory$path!=manifest,]
  digest<-vapply(checked$path,function(path) {
    con<-file(file.path(root,path),"rb");on.exit(close(con))
    as.character(openssl::sha256(con))
  },"")
  expect_equal(unname(digest),checked$sha256)
  # The manifest is a reviewed allowlist, not a way to relabel an unreviewed
  # file. Also reject contradictory copyleft grants in installed text files.
  text_paths<-checked$path[!grepl("\\.(png|jpg|rds|rda)$",checked$path,ignore.case=TRUE)]
  grants<-vapply(text_paths,function(path)any(grepl(
    "GNU (AFFERO |LESSER )?GENERAL PUBLIC LICENSE|SPDX-License-Identifier:.*\\b[AL]?GPL|licensed under.*\\b[AL]?GPL",
    readLines(file.path(root,path),warn=FALSE),ignore.case=TRUE,useBytes=TRUE)),FALSE)
  expect_false(any(grants),info=paste(names(grants)[grants],collapse=", "))
})
