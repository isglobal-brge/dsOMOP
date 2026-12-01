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
      expect_false(.detectSensitiveColumns(column, table))
      columns <- data.frame(column_name = column, is_blocked = FALSE)
      attr(columns, "cdm_table") <- table
      expect_false(.assignmentBlockedColumn(column, columns))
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
      expect_identical(.sourceConceptColumn(f$cdmFieldName, f$cdmTableName), !standard,
                       info = paste(version, f$cdmTableName, f$cdmFieldName))
      expect_identical(.classifyConceptRole(f$cdmTableName, f$cdmFieldName,
        "", f$fkDomain, TRUE, "CONCEPT"),
        if (standard) "attribute_concept" else "source_concept")
    }
  }
})


test_that("standard Visit exceptions cannot authorize same-named foreign sources", {
  column <- "admitting_source_concept_id"
  for (table in c("observation", "local_events")) {
    expect_true(.detectSensitiveColumns(column, table))
    columns <- data.frame(column_name = column, is_blocked = FALSE)
    attr(columns, "cdm_table") <- table
    expect_true(.assignmentBlockedColumn(column, columns))
    expect_identical(.classifyConceptRoleHeuristic(table, column), "source_concept")
  }
  expect_true(.detectSensitiveColumns(column))
  expect_true(.assignmentBlockedColumn(column))
})

test_that("unavailable Visit sources retain the reviewed standard concept contract", {
  local_mocked_bindings(.buildBlueprint = function(...) list(spec_version = "5.3"))
  ctx <- list(handle = NULL, ir = list(events = list()))
  for (table in c("visit_occurrence", "visit_detail")) {
    catalogue <- .eventUnavailableCatalogue(ctx, "visits", table, "table", list())
    expect_true("admitting_source_concept_id" %in% names(catalogue$columns))
    expect_true("visit_source_concept_id" %in% names(catalogue$refused) ||
                  "visit_detail_source_concept_id" %in% names(catalogue$refused))
  }
})
