test_that("independent Quan prefixes and van Walraven weights agree with the optional oracle", {
  skip_if_not_installed("comorbidity")
  # Exhaust the three/four-character ICD-10 space, including absent codes, then
  # exercise dotted codes and longer descendants. No oracle data are vendored.
  stems<-paste0(rep(LETTERS,each=100L),sprintf("%02d",0:99))
  grid<-as.vector(outer(stems,c("",as.character(0:9)),paste0))
  grid<-unique(c(grid,paste0(grid,"01"),paste0(substr(grid,1,3),".",substring(grid,4))))
  input<-data.frame(id=seq_along(grid),code=grid)
  oracle<-comorbidity::comorbidity(input,id="id",code="code",
    map="elixhauser_icd10_quan",assign0=FALSE,labelled=FALSE)
  oracle<-oracle[match(input$id,oracle$id),]
  codes<-.elixhauserCodes()$categories
  expect_setequal(names(oracle),c("id",vapply(codes,`[[`,"","category")))
  for(category in codes) {
    prefixes<-sub("%$","",category$patterns)
    present<-Reduce(`|`,lapply(prefixes,function(prefix)startsWith(grid,prefix)))
    expect_equal(as.integer(present),oracle[[category$category]],info=category$category)
  }
  # Isolate all 31 categories, including zero and negative points, while keeping
  # the class/attributes needed by the oracle's exported score() function.
  isolated<-oracle[seq_along(codes),]
  isolated[-1L]<-0L
  for(i in seq_along(codes))isolated[i,codes[[i]]$category]<-1L
  points<-comorbidity::score(isolated,weights="vw",assign0=TRUE)
  expect_equal(as.numeric(points),vapply(codes,`[[`,0L,"weight"))
})
