# Round-2 privacy probes: the type decision belongs to the whole column,
# including rows outside the scope and groups that will be suppressed.
.r2_handle <- function(affinity = "", mixed = TRUE) {
  h <- create_test_handle(n_persons = 320)
  DBI::dbExecute(h$conn, "ALTER TABLE person RENAME TO person_old")
  DBI::dbExecute(h$conn, paste0("CREATE TABLE person (person_id INTEGER, ",
    "gender_concept_id INTEGER, ethnicity_concept_id INTEGER, race_concept_id ", affinity, ")"))
  DBI::dbExecute(h$conn, paste0("INSERT INTO person SELECT person_id, ",
    "CASE WHEN person_id % 4 < 2 THEN 8507 ELSE 8532 END, ",
    "CASE WHEN person_id % 2 = 0 THEN 38003563 ELSE 38003564 END, ",
    "CASE WHEN person_id % 8 < 4 THEN '' ELSE 'UNK' END FROM person_old"))
  DBI::dbExecute(h$conn, "DROP TABLE person_old")
  if (mixed) DBI::dbExecute(h$conn,
    "UPDATE person SET race_concept_id = 8527 WHERE person_id IN (2, 3)")
  h
}

test_that("R2-1 mixed SQLite categories are refused independently of scope", {
  withr::local_options(list(nfilter.subset = 5, nfilter.tab = 3))
  for (affinity in c("", "INTEGER")) {
    h <- .r2_handle(affinity)
    tryCatch({
      for (scope in list(NULL, 8507L, 8532L)) {
        expect_error(.profileValueCounts(h, "person", "race_concept_id",
          concept_id = scope, concept_col = "gender_concept_id"), "mixed SQLite storage")
      }
    }, finally = cleanup_handle(h))
  }
  h <- .r2_handle(mixed = FALSE)
  on.exit(cleanup_handle(h))
  expect_setequal(.profileValueCounts(h, "person", "race_concept_id")$value,
                  c("", "UNK"))
})

test_that("R2-2 a gated text stratum cannot select an ungated numeric population", {
  h <- .r2_handle()
  on.exit(cleanup_handle(h))
  DBI::dbExecute(h$conn, "UPDATE person SET race_concept_id = CASE WHEN person_id <= 260 THEN 8527 WHEN person_id <= 300 THEN 'UNK' ELSE 0 END")
  withr::local_options(list(nfilter.subset = 25, nfilter.tab = 3))
  expect_error(.profileCrossTab(h, "person", "gender_concept_id", "ethnicity_concept_id",
    stratify_by = "race_concept_id", include_margins = TRUE), "mixed SQLite storage")
})

test_that("R2-3 cross-tab refusal is column-wide, never stratum-dependent", {
  h <- .r2_handle()
  on.exit(cleanup_handle(h))
  withr::local_options(list(nfilter.subset = 5, nfilter.tab = 3))
  expect_error(.profileCrossTab(h, "person", "race_concept_id", "ethnicity_concept_id",
    stratify_by = "gender_concept_id"), "mixed SQLite storage")
  control <- .r2_handle(mixed = FALSE)
  on.exit(cleanup_handle(control), add = TRUE)
  out <- .profileCrossTab(control, "person", "race_concept_id", "ethnicity_concept_id",
                          stratify_by = "gender_concept_id")
  expect_setequal(out$strata_keys, c("8507", "8532"))
})

test_that("every reconstructed cross-tab slice checks its own population", {
  h <- .r2_handle(mixed = FALSE)
  on.exit(cleanup_handle(h))
  withr::local_options(list(nfilter.subset = 25, nfilter.tab = 3))
  expect_error(.crossTabOneSlice(h, "person AS t", " WHERE t.person_id <= 20",
    "gender_concept_id", "ethnicity_concept_id", "COUNT(DISTINCT t.person_id)",
    "persons", 3, TRUE, .buildBlueprint(h), "person"), "Disclosive")
})

test_that("value and cross-tab cell populations independently meet nfilter.subset", {
  h <- .r2_handle(mixed = FALSE)
  on.exit(cleanup_handle(h))
  DBI::dbExecute(h$conn, "UPDATE person SET race_concept_id = CASE WHEN person_id <= 20 THEN 'small' ELSE 'large' END")
  withr::local_options(list(nfilter.subset = 25, nfilter.tab = 3))
  vc <- .profileValueCounts(h, "person", "race_concept_id")
  expect_equal(nrow(vc), 0L)
  # Every marginal has enough support, but each cell has only 20 people.
  slice <- .crossTabOneSlice(h, "person AS t", " WHERE t.person_id <= 80",
    "gender_concept_id", "ethnicity_concept_id", "COUNT(DISTINCT t.person_id)",
    "persons", 3, TRUE, .buildBlueprint(h), "person")
  expect_length(slice$counts, 0L)
  expect_null(slice$grand_total)
})

test_that("filtered cross-tab margins recheck people, not record or cell sums", {
  h <- .r2_handle(mixed = FALSE)
  on.exit(cleanup_handle(h))
  people <- data.frame(person_id = 1:110,
    race_concept_id = rep(c("A", "B"), c(30, 80)),
    ethnicity_concept_id = rep(c(101, 103, 101, 102), c(20, 10, 40, 40)))
  DBI::dbWriteTable(h$conn, "person", people, overwrite = TRUE)
  withr::local_options(list(nfilter.subset = 25, nfilter.tab = 3))
  for (mode in c("persons", "records")) {
    if (mode == "records") DBI::dbAppendTable(h$conn, "person", people[rep(1:20, 2), ])
    out <- .profileCrossTab(h, "person", "race_concept_id", "ethnicity_concept_id",
                            count_mode = mode, include_margins = TRUE)
    expect_null(out$row_margins)
    expect_length(out$counts, 0L)
    expect_false("103" %in% out$col_keys)
  }
})

test_that("subset suppression precedes prevalence pagination", {
  h <- .r2_handle(mixed = FALSE)
  on.exit(cleanup_handle(h))
  people <- data.frame(person_id = c(rep(1:20, 100), 21:120),
                       race_concept_id = c(rep(8516, 2000), rep(8527, 100)))
  DBI::dbWriteTable(h$conn, "person", people, overwrite = TRUE)
  withr::local_options(list(nfilter.subset = 25, nfilter.tab = 3))
  out <- .profileConceptPrevalence(h, "person", concept_col = "race_concept_id",
                                  metric = "records", top_n = 1)
  expect_equal(nrow(out), 0L)
})

test_that("SQLite categories retain exact numeric identities in every result scope", {
  h <- .r2_handle(mixed = FALSE)
  on.exit(cleanup_handle(h))
  DBI::dbExecute(h$conn, "UPDATE person SET race_concept_id = CASE WHEN person_id <= 100 THEN 4329847 WHEN person_id <= 200 THEN 4329850 ELSE 8532.500000000002 END")
  all <- .executeQuery(h, "SELECT race_concept_id FROM person")$race_concept_id
  for (predicate in c("person_id <= 100", "person_id > 100 AND person_id <= 200", "person_id > 200")) {
    subset <- .executeQuery(h, paste("SELECT race_concept_id FROM person WHERE", predicate))$race_concept_id
    expect_type(subset, "double")
    expect_true(all(unique(subset) %in% unique(all)))
  }
  expect_setequal(.conceptIdKey(unique(all)), c("4329847", "4329850", "8532.5000000000018"))
  # int64 must never pass through double, including when a scope contains only
  # the small integer. Incompatible REAL/int64 storage is refused table-wide.
  DBI::dbExecute(h$conn, "UPDATE person SET race_concept_id = CASE WHEN person_id <= 100 THEN 9007199254740993 ELSE 1 END")
  out <- .executeQuery(h, "SELECT DISTINCT race_concept_id FROM person")$race_concept_id
  expect_setequal(out, c("1", "9007199254740993"))
  expect_identical(.executeQuery(h, "SELECT DISTINCT race_concept_id FROM person WHERE person_id > 100")$race_concept_id, "1")
  DBI::dbExecute(h$conn, "UPDATE person SET race_concept_id = 1.5 WHERE person_id = 320")
  expect_error(.executeQuery(h, "SELECT race_concept_id FROM person WHERE person_id > 100 AND person_id < 320"), "mixed SQLite storage")
  DBI::dbExecute(h$conn, "UPDATE person SET race_concept_id = -2147483648 WHERE person_id <= 100")
  expect_error(.executeQuery(h, "SELECT race_concept_id FROM person WHERE person_id > 100"), "mixed SQLite storage")
})

test_that("catalogue and streamed category reads share whole-column checks", {
  h <- .r2_handle()
  on.exit(cleanup_handle(h))
  expect_error(.profileConceptPrevalence(h, "person", concept_col = "race_concept_id"),
               "mixed SQLite storage")
  sql <- "WITH categories AS (SELECT race_concept_id AS stratum_id FROM person WHERE person_id > 3) SELECT stratum_id, COUNT(*) AS count_value FROM categories GROUP BY stratum_id"
  expect_error(.executeQuery(h, sql), "mixed SQLite storage")
  expect_error(.querySql(h, sql), "mixed SQLite storage")
  expect_error(.dsomopStreamQuery(h, sql, function(x) stop("callback must not run")),
               "mixed SQLite storage")
  # A live catalogue adapter and its final per-cell person gate.
  DBI::dbExecute(h$conn, "UPDATE person SET gender_concept_id = 'UNK' WHERE person_id > 20")
  entry <- .omopAnalysisDemoEntries(h)[[1L]]
  expect_error(entry$compute$fn(h, list(scoped_cohort = NULL), list()), "mixed SQLite storage")
  withr::local_options(list(nfilter.subset = 25, nfilter.tab = 3))
  result <- .omopAnalysisGate(h, data.frame(gender_concept_id = c("0", "UNK"),
    gender_name = c("zero", "unknown"), n_persons = c(20, 300)), entry)
  expect_equal(nrow(result), 0L)
})

test_that("nested category aliases and empty UNION arms cannot change result types", {
  h <- .r2_handle(mixed = FALSE)
  on.exit(cleanup_handle(h))
  for (predicate in c("1 = 1", "1 = 0", "gender_concept_id = 8507")) {
    sql <- paste0("SELECT middle AS final FROM (SELECT gender_concept_id AS middle FROM person WHERE ", predicate, ") x")
    expect_type(.executeQuery(h, sql)$final, "double")
    named <- .querySql(h, paste0("SELECT gender_concept_id AS Gender FROM person WHERE ", predicate))
    expect_identical(names(named), "Gender")
    expect_type(named$Gender, "double")
  }
  for (predicate in c("1 = 1", "1 = 0")) {
    sql <- paste0("SELECT gender_concept_id AS category FROM person WHERE ", predicate,
      " UNION ALL SELECT race_concept_id AS category FROM person")
    expect_error(.executeQuery(h, sql), "incompatible SQLite category representations")
    expect_error(.executeQuery(h, gsub(" AS category", "", sql, fixed = TRUE)),
                 "incompatible SQLite category representations")
  }
})

test_that("bounded, connection-only and streamed reads guard before returning categories", {
  h <- .r2_handle()
  on.exit(cleanup_handle(h))
  sql <- "SELECT race_concept_id AS Race FROM person WHERE person_id > 3"
  expect_error(.fetchBounded(h, sql, 400, function() stop("row cap")), "mixed SQLite storage")
  expect_error(.readCategoryQuery(.categoryConnectionHandle(h$conn), sql), "mixed SQLite storage")
  # Category aliases can originate in ordinary columns, including nested aliases.
  DBI::dbExecute(h$conn, "ALTER TABLE person RENAME COLUMN race_concept_id TO raw_code")
  expect_error(.querySql(h, "SELECT raw_code AS stratum_id FROM person WHERE person_id > 3"),
               "mixed SQLite storage")
  expect_error(.executeQuery(h, "SELECT middle AS value FROM (SELECT raw_code AS middle FROM person WHERE person_id > 3) x",
    category_columns = "value"), "mixed SQLite storage")
  DBI::dbExecute(h$conn, "UPDATE person SET raw_code = 'UNK' WHERE person_id IN (2, 3)")
  out <- .executeQuery(h, "SELECT raw_code AS value FROM person WHERE person_id > 3", category_columns = "value")
  expect_setequal(out$value, c("", "UNK"))

  # Changing the cursor batch cannot change integer64 or fractional identities.
  DBI::dbExecute(h$conn, "ALTER TABLE person RENAME COLUMN raw_code TO race_concept_id")
  DBI::dbExecute(h$conn, "UPDATE person SET race_concept_id = CASE WHEN person_id <= 160 THEN 9007199254740993 ELSE 1 END")
  expected <- .executeQuery(h, "SELECT race_concept_id FROM person ORDER BY person_id")$race_concept_id
  for (size in c(1L, 200L, 400L)) {
    chunks <- list()
    .dsomopStreamQuery(h, "SELECT race_concept_id FROM person ORDER BY person_id",
      function(x) chunks[[length(chunks) + 1L]] <<- x$race_concept_id, size = size)
    expect_identical(unlist(chunks), expected)
  }
})

test_that("read-only OHDSI templates use the same category boundary", {
  skip_if_not_installed("SqlRender")
  h <- .r2_handle()
  on.exit(cleanup_handle(h))
  expect_error(.queryOhdsiSql(h,
    "SELECT race_concept_id AS Race FROM person WHERE person_id > 3;"), "mixed SQLite storage")
  DBI::dbExecute(h$conn, "UPDATE person SET race_concept_id = 'UNK' WHERE person_id IN (2, 3)")
  out <- .queryOhdsiSql(h, "SELECT race_concept_id AS Race FROM person WHERE person_id > 3;")
  expect_setequal(out$Race, c("", "UNK"))
})

test_that("staged category reads guard even empty scopes before invoking transforms", {
  h <- .r2_handle()
  on.exit(cleanup_handle(h))
  base <- tempfile("category-staging-")
  withr::local_options(list(dsstaging.base_dir = base))
  on.exit(unlink(base, recursive = TRUE), add = TRUE)
  directory <- .createStagingDir(.generateStagingToken())
  output <- file.path(directory, "categories.parquet")
  for (predicate in c("person_id > 3", "1 = 0")) {
    expect_error(.executeQueryToParquet(h$conn,
      paste("SELECT race_concept_id FROM person WHERE", predicate), output,
      chunk_fn = function(x) stop("transform must not run")), "mixed SQLite storage")
    expect_length(list.files(directory, all.files = TRUE, no.. = TRUE), 0)
  }
  DBI::dbExecute(h$conn, "UPDATE person SET race_concept_id = CASE WHEN person_id <= 160 THEN 9007199254740993 ELSE 1 END")
  info <- .executeQueryToParquet(h$conn,
    "SELECT race_concept_id FROM person ORDER BY person_id", output, chunk_size = 100L)
  chunks <- list()
  .publishReadChunks(list(metadata = info), function(x) chunks[[length(chunks) + 1L]] <<- x$race_concept_id)
  expect_identical(unlist(chunks), c(rep("9007199254740993", 160), rep("1", 160)))
})

test_that("text numeric spellings remain separate raw SQLite categories", {
  h <- .r2_handle(mixed = FALSE)
  on.exit(cleanup_handle(h))
  DBI::dbExecute(h$conn, "UPDATE person SET race_concept_id = CASE WHEN person_id <= 160 THEN '8516' ELSE '08516' END")
  withr::local_options(list(nfilter.subset = 25, nfilter.tab = 3))
  out <- .profileCrossTab(h, "person", "gender_concept_id", "ethnicity_concept_id",
                          stratify_by = "race_concept_id", include_margins = TRUE)
  expect_length(out$strata, 2)
  expect_identical(out$strata_keys, c("8516", "8516"))
  expect_equal(vapply(out$strata, function(x) x$grand_total, 0),
               setNames(c(160, 160), names(out$strata)))
  expect_false(anyDuplicated(names(out$strata)) > 0)
})

test_that("SQLite SQL text formatting never rounds a concept into another ID", {
  h <- .r2_handle(mixed = FALSE)
  on.exit(cleanup_handle(h))
  DBI::dbExecute(h$conn, "UPDATE person SET race_concept_id = CASE WHEN person_id <= 160 THEN 4329847.0 ELSE 4329847.000000001 END")
  sql <- paste0("SELECT DISTINCT ", .omopTextCastSql(h, "race_concept_id"), " AS value FROM person")
  out <- .executeQuery(h, sql)$value
  expect_length(unique(out), 2)
  expect_equal(sum(.conceptIdKey(out) == "4329847"), 1)
  expect_false(any(.conceptIdKey(out) == "4329850"))
  DBI::dbExecute(h$conn, "UPDATE person SET race_concept_id = 4329847 WHERE person_id = 1")
  expect_identical(.executeQuery(h, paste0("SELECT ", .omopTextCastSql(h, "race_concept_id"),
    " AS value FROM person WHERE person_id <= 2"))$value, rep("4329847", 2))
  DBI::dbExecute(h$conn, "UPDATE person SET race_concept_id = x'554e4b' WHERE person_id = 320")
  expect_error(.executeQuery(h, "SELECT race_concept_id FROM person WHERE person_id < 160"),
               "mixed SQLite storage")
})

test_that("the round-2 populations remain exact on the live DuckDB driver", {
  skip_if_not_installed("duckdb")
  source <- .r2_handle(mixed = FALSE)
  on.exit(cleanup_handle(source))
  conn <- DBI::dbConnect(duckdb::duckdb(), dbdir = ":memory:")
  on.exit(DBI::dbDisconnect(conn, shutdown = TRUE), add = TRUE)
  for (table in DBI::dbListTables(source$conn))
    DBI::dbWriteTable(conn, table, DBI::dbReadTable(source$conn, table))
  h <- .ws4_handle_on(conn, "duckdb", "duckdb", "main")
  withr::local_options(list(nfilter.subset = 5, nfilter.tab = 3))
  # A static TEXT column represents all codes as text. The hidden code must
  # have no influence on the identity of the two released junk categories.
  DBI::dbExecute(conn, "UPDATE person SET race_concept_id = '8527' WHERE person_id IN (2, 3)")
  for (scope in list(NULL, 8507L, 8532L)) {
    out <- .profileValueCounts(h, "person", "race_concept_id", concept_id = scope,
                               concept_col = "gender_concept_id")
    expect_setequal(out$value, c("", "UNK"))
  }
  out <- .profileCrossTab(h, "person", "race_concept_id", "ethnicity_concept_id",
                          stratify_by = "gender_concept_id")
  expect_setequal(out$strata_keys, c("8507", "8532"))

  options(nfilter.subset = 25)
  DBI::dbExecute(conn, "UPDATE person SET race_concept_id = CASE WHEN person_id <= 240 THEN '8527' WHEN person_id <= 300 THEN 'UNK' ELSE '0' END")
  out <- .profileCrossTab(h, "person", "gender_concept_id", "ethnicity_concept_id",
                          stratify_by = "race_concept_id", include_margins = TRUE)
  expect_setequal(out$strata_keys, c("8527", "UNK"))
  expect_equal(out$strata[[match("UNK", out$strata_keys)]]$grand_total, 60)
  expect_true(all(is.na(out$strata[[match("UNK", out$strata_keys)]]$counts)))
  # REAL identities bypass SQL text formatting on static-type drivers too.
  DBI::dbExecute(conn, "UPDATE person SET race_concept_id = '8532'")
  DBI::dbExecute(conn, "ALTER TABLE person ALTER COLUMN race_concept_id TYPE DOUBLE")
  DBI::dbExecute(conn, "UPDATE person SET race_concept_id = CASE WHEN person_id <= 20 THEN 8532 WHEN person_id <= 140 THEN 8532.5 ELSE 8532.500000000002 END")
  h$blueprint <- NULL
  out <- .profileCrossTab(h, "person", "gender_concept_id", "ethnicity_concept_id",
                          stratify_by = "race_concept_id", include_margins = TRUE)
  expect_identical(out$strata_keys, c("8532.5", "8532.5000000000018"))
  expect_equal(vapply(out$strata, function(s) s$grand_total, 0),
               setNames(c(120, 180), names(out$strata)))
  expect_equal(lapply(out$strata, function(s) unname(s$counts)),
               setNames(list(matrix(30, 2, 2), matrix(45, 2, 2)), names(out$strata)))
  DBI::dbExecute(conn, "UPDATE person SET race_concept_id = CASE WHEN person_id <= 160 THEN 4329847.0 ELSE 4329850.0 END")
  expect_setequal(.profileValueCounts(h, "person", "race_concept_id")$value,
                  c("4329847", "4329850"))
})


test_that("typed NULLs do not change a UNION's numeric representation", {
  h <- create_test_handle(); on.exit(cleanup_handle(h))
  sql <- "SELECT person_id AS value FROM person UNION ALL SELECT CAST(NULL AS BIGINT) AS value"
  out <- .querySql(h, sql)
  expect_type(out$value, "double")
  expect_equal(sum(is.na(out$value)), 1L)
})
