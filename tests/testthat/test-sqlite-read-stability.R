# R3-1: the raw birth-month template must have exactly the same protection as
# category readers, even when neither the source nor the output looks like an ID.
.r3_handle <- function(mixed = TRUE, affinity = "") {
  h <- create_test_handle(n_persons = 320)
  DBI::dbExecute(h$conn, "ALTER TABLE person RENAME COLUMN month_of_birth TO old_month")
  DBI::dbExecute(h$conn, paste("ALTER TABLE person ADD COLUMN month_of_birth", affinity))
  DBI::dbExecute(h$conn, paste0("UPDATE person SET month_of_birth = ",
    "CASE WHEN person_id % 2 = 0 THEN '' ELSE 'UNK' END"))
  if (mixed) DBI::dbExecute(h$conn,
    "UPDATE person SET month_of_birth = 7 WHERE person_id IN (1, 2)")
  h
}

test_that("R3-1 catalogue raw columns are guarded before small groups disappear", {
  withr::local_options(list(nfilter.subset = 5, nfilter.tab = 3))
  for (affinity in c("", "INTEGER")) {
    h <- .r3_handle(affinity = affinity)
    control <- .r3_handle(mixed = FALSE, affinity = affinity)
    tryCatch({
      entries <- .omopAnalysisQueryEntries(h)
      entry <- Filter(function(e) identical(e$meta$query_id,
        "person.birth_month_distribution"), entries)[[1L]]
      # Exercise the stored raw SQL through the catalogue SQL adapter. The
      # default tools adapter may replace this entry with its native port.
      entry$compute <- list(kind = "sql", sql =
        .ql_load_queries()[["person.birth_month_distribution"]]$sql)
      entry$disclosure <- list(unit = "person", count_cols = "n_persons")
      release <- function(handle, spec = entry) .omopAnalysisGate(handle,
        .omopAnalysisRunSql(handle, spec, list()), spec)
      expect_error(release(h), "mixed SQLite storage")
      expect_setequal(release(control)$month_of_birth, c("", "UNK"))
      # Repeat the exact template with scopes excluding the two-person group,
      # including an empty scope. No scope may bypass the whole-column decision.
      for (predicate in c("p.person_id > 2", "p.person_id <= 160", "1 = 0")) {
        scoped <- entry
        scoped$compute$sql <- sub("WHERE ", paste0("WHERE ", predicate, " AND "),
                                  entry$compute$sql, fixed = TRUE)
        expect_error(release(h, scoped), "mixed SQLite storage")
        expected <- if (predicate == "1 = 0") character() else c("", "UNK")
        expect_setequal(release(control, scoped)$month_of_birth, expected)
      }
    }, finally = { cleanup_handle(h); cleanup_handle(control) })
  }
})

test_that("SQLite checks raw inputs independent of column, alias and object names", {
  h <- .r3_handle()
  on.exit(cleanup_handle(h))
  DBI::dbExecute(h$conn, "ALTER TABLE person RENAME COLUMN month_of_birth TO payload")
  DBI::dbExecute(h$conn, "CREATE VIEW arbitrary_view AS SELECT payload FROM person")
  queries <- c(
    "SELECT payload FROM person WHERE person_id > 2",
    "SELECT payload AS UnusualLabel FROM person WHERE person_id > 2",
    "SELECT payload unusual_label FROM person WHERE person_id > 2",
    "SELECT * FROM arbitrary_view WHERE 1 = 0",
    "SELECT DISTINCT * FROM arbitrary_view",
    "SELECT 1, p.* FROM person p WHERE person_id > 2",
    "WITH x(renamed) AS (SELECT payload FROM person WHERE person_id > 2) SELECT renamed FROM x",
    "SELECT middle AS final FROM (SELECT payload AS middle FROM person WHERE person_id > 2) x",
    # Inputs to a release decision require the same check, even if not selected.
    "SELECT COUNT(*) AS n FROM person WHERE payload = 'UNK'",
    "SELECT COUNT(DISTINCT payload) AS n FROM person")
  for (sql in queries) expect_error(.executeQuery(h, sql), "mixed SQLite storage", info = sql)
  sql <- queries[[2L]]
  expect_error(.querySql(h, sql), "mixed SQLite storage")
  expect_error(.fetchBounded(h, sql, 400, function() stop("cap")), "mixed SQLite storage")
  expect_error(.readCategoryQuery(.categoryConnectionHandle(h$conn), sql), "mixed SQLite storage")
  expect_error(.dsomopStreamQuery(h, sql, function(x) stop("callback ran")), "mixed SQLite storage")
  expect_error(.assertMinPersons(h, queries[[9L]]), "mixed SQLite storage")
  expect_error(.assertFilterSafe(h, queries[[9L]]), "mixed SQLite storage")
  # An unrelated mixed field must not be checked just because an analyst uses
  # its spelling for a harmless output alias (including ORDER BY that alias).
  for (label in c("payload", "person", "arbitrary")) {
    out <- .executeQuery(h, paste0("SELECT person_id AS ", label,
      " FROM person ORDER BY ", label, " LIMIT 3"))
    expect_identical(out[[1L]], c(1, 2, 3))
  }
  expect_error(.executeQuery(h, "SELECT main.person.payload FROM main.person WHERE person_id > 2"),
    "mixed SQLite storage")
  expect_error(.executeQuery(h, "SELECT COUNT(*) AS n FROM person p WHERE EXISTS (SELECT 1 FROM arbitrary_view v WHERE v.payload = p.payload)"),
    "mixed SQLite storage")
  expect_error(.executeQuery(h, "SELECT payload FROM (person) WHERE person_id > 2"),
    "Cannot certify SQLite source-column bindings")
})

test_that("arbitrary raw columns keep whole-column types in empty and bounded reads", {
  h <- .r3_handle(mixed = FALSE)
  on.exit(cleanup_handle(h))
  DBI::dbExecute(h$conn, "UPDATE person SET month_of_birth = CASE WHEN person_id <= 160 THEN 9007199254740993 ELSE 1 END")
  for (predicate in c("1 = 1", "person_id > 160", "1 = 0")) {
    for (projection in c("month_of_birth AS Arbitrary", "month_of_birth Arbitrary",
        "COALESCE(month_of_birth, NULL) AS Arbitrary",
        "CASE WHEN person_id > 160 THEN month_of_birth ELSE month_of_birth END AS Arbitrary")) {
      sql <- paste("SELECT", projection, "FROM person WHERE", predicate)
      out <- .querySql(h, sql)
      expect_identical(names(out), "Arbitrary")
      expect_type(out$Arbitrary, "character")
      expect_true(all(out$Arbitrary %in% c("1", "9007199254740993")))
    }
    sql <- paste0("WITH x(renamed) AS (SELECT month_of_birth FROM person WHERE ", predicate,
      ") SELECT renamed AS final FROM x")
    expect_type(.executeQuery(h, sql)$final, "character")
  }
  for (size in c(1L, 200L, 400L)) {
    chunks <- list()
    .dsomopStreamQuery(h, "SELECT month_of_birth AS payload FROM person ORDER BY person_id",
      function(x) chunks[[length(chunks) + 1L]] <<- x$payload, size = size)
    expect_identical(unlist(chunks), c(rep("9007199254740993", 160), rep("1", 160)))
  }
  DBI::dbExecute(h$conn, "UPDATE person SET month_of_birth = 1.5 WHERE person_id = 320")
  expect_error(.executeQuery(h, "SELECT month_of_birth FROM person WHERE person_id < 320"),
    "mixed SQLite storage")
  DBI::dbExecute(h$conn, "UPDATE person SET month_of_birth = x'00' WHERE person_id = 320")
  expect_error(.executeQuery(h, "SELECT month_of_birth FROM person WHERE person_id < 320"),
    "mixed SQLite storage")
})

test_that("projection provenance handles UNION positions and unrelated names", {
  h <- .r3_handle(mixed = FALSE)
  on.exit(cleanup_handle(h))
  # A numeric count beside a text raw key is a valid multi-column UNION.
  sql <- paste0("SELECT month_of_birth AS label, COUNT(*) AS n FROM person GROUP BY month_of_birth ",
    "UNION ALL SELECT month_of_birth AS renamed, COUNT(*) AS other FROM person WHERE 1 = 0 GROUP BY month_of_birth")
  out <- .executeQuery(h, sql)
  expect_setequal(out$label, c("", "UNK"))
  expect_equal(out$n, c(160, 160))
  for (predicate in c("1 = 1", "1 = 0")) {
    sql <- paste0("SELECT month_of_birth FROM person WHERE ", predicate,
      " UNION ALL SELECT person_id FROM person")
    expect_error(.executeQuery(h, sql), "incompatible SQLite category representations")
  }
  DBI::dbWriteTable(h$conn, "other", data.frame(month_of_birth = 1:3))
  # Same-named source columns are separate bindings, not a global type union.
  sql <- "SELECT p.month_of_birth AS text, o.month_of_birth AS number FROM person p CROSS JOIN other o LIMIT 3"
  out <- .executeQuery(h, sql)
  expect_type(out$text, "character")
  expect_type(out$number, "double")
  # Reusing a raw field's name on a computed count cannot change its type.
  out <- .executeQuery(h, "SELECT COUNT(*) AS month_of_birth FROM person")
  expect_type(out$month_of_birth, "double")
  expect_equal(out$month_of_birth, 320)
  expect_error(.executeQuery(h, "SELECT COALESCE(month_of_birth, person_id) AS arbitrary FROM person"),
    "incompatible SQLite category representations")
  expect_error(.executeQuery(h, "SELECT CASE WHEN person_id < 3 THEN 7 ELSE month_of_birth END AS arbitrary FROM person"),
    "incompatible SQLite category representations")
  for (label in c("id", "payload")) {
    chunks <- list()
    .dsomopStreamQuery(h, paste0("SELECT CAST(1 AS INTEGER) AS ", label,
      " UNION ALL SELECT CAST(3000000000 AS INTEGER)"),
      function(x) chunks[[length(chunks) + 1L]] <<- x[[1L]], size = 1L)
    expect_identical(unlist(chunks), c("1", "3000000000"))
  }
})

test_that("stable integer conversion is independent of output names", {
  x <- data.frame(id = 1:3, arbitrary = 1:3)
  out <- .coerce_integer64(x, stable = TRUE)
  expect_identical(out$id, out$arbitrary)
  y <- data.frame(id = bit64::as.integer64(c("1", "9007199254740993")))
  y$arbitrary <- y$id
  out <- .coerce_integer64(y, stable = TRUE)
  expect_identical(out$id, out$arbitrary)
  expect_identical(out$arbitrary, c("1", "9007199254740993"))
})
