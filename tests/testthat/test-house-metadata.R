test_that("codebook semantic types follow R classes before broad measure roles", {
  frame <- data.frame(text = "label", day = as.Date("2020-01-01"),
                      count = 1L, flag = TRUE)
  columns <- lapply(frame, function(x) list(role = "measure"))
  schema <- .categoryReleaseSchema(list(ir = list()), frame, columns)
  expect_identical(vapply(schema$columns, `[[`, "", "semantic_type"),
                   c("character", "date", "numeric", "logical"))
  expect_identical(vapply(schema$columns[1:2], `[[`, "", "unit"),
                   rep("not_applicable", 2))
})

test_that("non-calendar ordered domains preserve levels without a date class", {
  for (kind in list(NULL, "number")) {
    x <- .presentationOrdered("low", c("low", "high"), kind)
    expect_true(is.ordered(x))
    expect_false(inherits(x, "dsomop_date_factor"))
    expect_identical(levels(x[1, drop = TRUE]), c("low", "high"))
  }
  expect_s3_class(.presentationOrdered("Jan", "Jan", "date"), "dsomop_date_factor")
})

test_that("reviewed Visit attributes are standard concepts in both CDM versions", {
  for (table in c("visit_occurrence", "visit_detail")) {
    for (column in .standardVisitConceptColumns()) {
      expect_identical(.classifyConceptRole(table, column, "visit", "Visit", TRUE, "CONCEPT"), "attribute_concept")
      expect_identical(.classifyConceptRoleHeuristic(table, column), "attribute_concept")
      expect_false(.detectSensitiveColumns(column))
      expect_false(.assignmentBlockedColumn(column))
    }
  }
  for (column in c("visit_source_concept_id", "unit_source_concept_id",
                   "local_source_concept_id", "note_nlp_source_concept_id")) {
    expect_true(.sourceConceptColumn(column))
    expect_true(.detectSensitiveColumns(column))
    expect_true(.assignmentBlockedColumn(column))
  }
  expect_true(.detectSensitiveColumns("admitting_source_value"))
})

test_that("source-named concept roles agree with both vendored CDM specifications", {
  for (version in c("5.3", "5.4")) {
    fields <- .loadCdmSpec(version)$field_level
    fields <- fields[grepl("source", fields$cdmFieldName) &
                       fields$fkTableName %in% "CONCEPT", , drop = FALSE]
    for (i in seq_len(nrow(fields))) {
      f <- fields[i, ]
      standard <- f$fkDomain %in% "Visit"
      expect_identical(.sourceConceptColumn(f$cdmFieldName), !standard,
                       info = paste(version, f$cdmTableName, f$cdmFieldName))
      expect_identical(.classifyConceptRole(f$cdmTableName, f$cdmFieldName,
        "", f$fkDomain, TRUE, "CONCEPT"),
        if (standard) "attribute_concept" else "source_concept")
    }
  }
})
