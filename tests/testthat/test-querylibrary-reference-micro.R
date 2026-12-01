test_that("all reviewed public reference ports execute with their declared schemas", {
  source(test_path("helper-db.R"), local=TRUE)
  h <- create_test_handle(n_persons=6)
  on.exit(cleanup_handle(h))
  con <- h$conn
  if (!"vocabulary" %in% DBI::dbListTables(con)) DBI::dbExecute(con,
    "CREATE TABLE vocabulary (vocabulary_id TEXT, vocabulary_name TEXT, vocabulary_version TEXT)")
  if (!"relationship" %in% DBI::dbListTables(con)) DBI::dbExecute(con,
    "CREATE TABLE relationship (relationship_id TEXT, relationship_name TEXT)")
  entries <- dsOMOP:::.omopQueryLibraryCompleteEntries(h)
  ports <- dsOMOP:::.omopQueryLibraryRead("querylibrary_reference_ports.json")$ports
  for (port in ports) {
    out <- dsOMOP:::.omopQueryLibraryReferenceRun(h, port$upstream_id, list())
    expect_identical(names(out), unlist(port$output_fields, use.names=FALSE), info=port$upstream_id)
    expect_equal(dsOMOP:::.omopQueryLibraryReferenceGate(out,
      entries[[paste0("dsomop:querylibrary.",port$upstream_id)]]), out, info=port$upstream_id)
  }
  expect_error(dsOMOP:::.omopQueryLibraryReferenceRun(h, "G01", list(concept_id="1 OR 1=1")), "integers")
  expect_error(dsOMOP:::.omopQueryLibraryReferenceRun(h, "G01", list(sql="SELECT person_id FROM person")), "Unknown")
  # The public keyword is one quoted literal even when it contains SQL syntax.
  injected <- dsOMOP:::.omopQueryLibraryReferenceRun(h,"C02",list(keyword="%' OR 1=1 --"))
  expect_equal(nrow(injected),0L)
  expect_true("person" %in% DBI::dbListTables(con))
})
