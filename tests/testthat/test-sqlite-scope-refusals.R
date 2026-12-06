.scope_refusal <- function(expr) {
  tryCatch({ force(expr); "<allowed>" }, error = conditionMessage)
}

test_that("R4-1 tiny cohorts cannot reveal whether they contain a junk subject", {
  withr::local_options(list(nfilter.subset = 5, nfilter.tab = 3))
  h <- create_test_handle()
  on.exit(cleanup_handle(h))
  DBI::dbExecute(h$conn, "DELETE FROM cohort")
  for (cid in c(97L, 98L)) DBI::dbExecute(h$conn, paste0(
    "INSERT INTO cohort SELECT ", cid,
    ", person_id, '2000-01-01', '2020-12-31' FROM person WHERE person_id <= 3"))
  DBI::dbExecute(h$conn, "INSERT INTO cohort VALUES (97, 'X1', '2000-01-01', '2020-12-31')")
  expect_warning(.omopAnalysisRegistry(h), "resources not present")
  routes <- list(
    resolve = function(cid) .resolveCohortTable(h, cid),
    values = function(cid) .profileValueCounts(h, "person", "gender_concept_id",
      cohort_table = .resolveCohortTable(h, cid)),
    catalog = function(cid) .omopAnalysisRun(h,
      "dsomop:condition.prevalence_by_concept", scope = cid),
    union = function(cid) .omopAnalysisResolveScope(h, list(cid, 98L), "union"),
    intersect = function(cid) .omopAnalysisResolveScope(h, list(cid, 98L), "intersect"))
  for (route in routes) {
    junk <- .scope_refusal(route(97L))
    clean <- .scope_refusal(route(98L))
    expect_match(junk, "mixed SQLite storage")
    expect_identical(junk, clean)
    expect_length(h$temp_tables, 0L)
  }
  # With normalized source storage both scopes reach the population gate.
  DBI::dbExecute(h$conn, "DELETE FROM cohort WHERE subject_id = 'X1'")
  for (route in routes) {
    a <- .scope_refusal(route(97L)); b <- .scope_refusal(route(98L))
    expect_match(a, "insufficient individuals")
    expect_identical(a, b)
    .dropTempTablesCreatedSince(h, character())
  }
})

test_that("random small scopes have invariant storage and type refusals", {
  withr::local_options(list(nfilter.subset = 5))
  withr::local_seed(413)
  h <- create_test_handle(n_persons = 40)
  on.exit(cleanup_handle(h))
  DBI::dbExecute(h$conn, "CREATE TABLE mixed_source (id INTEGER, payload, wide, blob, label TEXT)")
  DBI::dbExecute(h$conn, paste0("INSERT INTO mixed_source SELECT person_id, ",
    "CASE WHEN person_id = 1 THEN 'X1' ELSE person_id END, ",
    "CASE WHEN person_id = 1 THEN 9007199254740993 ELSE 1.5 END, ",
    "CASE WHEN person_id = 1 THEN x'00' ELSE 'ok' END, 'ok' FROM person"))
  scopes <- c(list(integer(), 1L), replicate(20L, sample(2:40, sample(1:3, 1)), simplify = FALSE))
  for (projection in c("payload", "wide", "blob", "LENGTH(payload)",
      "CASE WHEN id = 1 THEN label ELSE id END")) {
    expected <- NULL
    for (ids in scopes) for (include in c(FALSE, TRUE)) {
      selected <- if (include) union(ids, 1L) else setdiff(ids, 1L)
      predicate <- if (length(selected)) paste0("id IN (", paste(selected, collapse = ","), ")") else "1 = 0"
      sql <- paste("SELECT", projection, "AS value FROM mixed_source WHERE", predicate)
      for (action in list(
        function() .executeQuery(h, sql),
        function() .createTempTable(h, "scope_copy", sql),
        function() .assertMinPersons(h, paste0("SELECT COUNT(DISTINCT value) FROM (", sql, ") x")))) {
        message <- .scope_refusal(action())
        expect_match(message, "mixed SQLite storage|incompatible SQLite category representations")
        if (is.null(expected)) expected <- message
        expect_identical(message, expected)
      }
    }
  }
  expect_length(h$temp_tables, 0L)
  # A zero-row copy must still certify its source, even with LIMIT 0.
  expect_error(.createTempTable(h, "empty_copy", "SELECT payload FROM mixed_source LIMIT 0"),
    "mixed SQLite storage")
})

test_that("temporary copies inherit source kinds across empty and narrow scopes", {
  h <- create_test_handle()
  on.exit(cleanup_handle(h))
  DBI::dbExecute(h$conn, "CREATE TABLE source_kinds (id INTEGER, wide, label TEXT)")
  DBI::dbExecute(h$conn, "INSERT INTO source_kinds VALUES (1, 9007199254740993, 'ok'), (2, 1, 'ok'), (3, NULL, NULL)")
  for (predicate in c("1 = 1", "id = 2", "id = 3", "1 = 0")) {
    .createTempTable(h, "first_copy", paste("SELECT wide AS renamed, label FROM source_kinds WHERE", predicate))
    .createTempTable(h, "second_copy", "SELECT renamed, label FROM first_copy")
    .dropTempTable(h, "first_copy")
    for (table in c("second_copy", "temp.second_copy")) {
      result <- .executeQuery(h, paste("SELECT * FROM", table))
      expect_type(result$renamed, "character")
      expect_type(result$label, "character")
      expect_true(all(na.omit(result$renamed) %in% c("1", "9007199254740993")))
      expect_identical(.sqliteCategoryKind(h, table, "renamed"), "integer64")
    }
    .dropTempTable(h, "second_copy")
    expect_length(h$sqlite_temp_kinds, 0L)
  }
  # Reusing a name must use the new source certificate, not a snapshot memo.
  .dsomopWithReadSnapshot(h, {
    .createTempTable(h, "reused", "SELECT wide FROM source_kinds WHERE id = 2")
    expect_type(.executeQuery(h, "SELECT wide FROM reused")$wide, "character")
    .dropTempTable(h, "reused")
    .createTempTable(h, "reused", "SELECT id AS wide FROM source_kinds WHERE id = 2")
    expect_type(.executeQuery(h, "SELECT wide FROM reused")$wide, "double")
  })
})

test_that("uncertified temporary tables refuse independently of their contents", {
  h <- create_test_handle()
  on.exit(cleanup_handle(h))
  messages <- character()
  for (sql in c("SELECT 1 AS id WHERE 1 = 0", "SELECT 1 AS id",
                "SELECT 1 AS id UNION ALL SELECT 'junk'")) {
    DBI::dbExecute(h$conn, paste("CREATE TEMP TABLE untrusted AS", sql))
    messages <- c(messages, .scope_refusal(.assertMinPersons(h,
      "SELECT COUNT(DISTINCT id) AS n FROM untrusted")))
    DBI::dbExecute(h$conn, "DROP TABLE temp.untrusted")
  }
  expect_length(unique(messages), 1L)
  expect_match(messages[1L], "Cannot certify SQLite temporary source-column types")
})
