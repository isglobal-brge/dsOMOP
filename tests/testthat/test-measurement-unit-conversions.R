test_that("public unit conversion preserves values and keeps unrelated units", {
  withr::local_options(list(dsomop.measurement_conversions = list(list(
    concept_id = 100, unit_concept_id = 200,
    convert = list(list(unit_concept_id = 201, factor = 2, offset = 1))))))
  registry <- .omopMeasurementConversions()
  db <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(db))
  DBI::dbWriteTable(db, "measurement", data.frame(measurement_concept_id=c(100,100,101),
    unit_concept_id=c(201,200,201),value_as_number=c(3,5,7)))
  expr <- .omopUnitConversionSql(list(concept_col="measurement_concept_id",
    value_col="value_as_number"), registry)
  out <- DBI::dbGetQuery(db, paste0("SELECT ", expr$value," AS value, ",expr$unit,
    " AS unit FROM measurement e"))
  expect_equal(out$value,c(7,5,7))
  expect_equal(out$unit,c(200,200,201))
  expr <- .omopUnitConversionSql(list(value_col="value_as_number"), registry, has_unit=FALSE)
  expect_equal(expr$unit,"0")
})

test_that("invalid public conversion metadata is rejected", {
  for (conversion in list(list(factor=0),list(factor=Inf),list(offset=NA_real_),
                          list(unit_concept_id=200))) {
    cv <- utils::modifyList(list(unit_concept_id=201,factor=2,offset=0),conversion)
    withr::with_options(list(dsomop.measurement_conversions=list(list(concept_id=100,
      unit_concept_id=200,convert=list(cv)))),
      expect_error(.omopMeasurementConversions(),"conversion"))
  }
})
