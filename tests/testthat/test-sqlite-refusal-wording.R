.wording_handle <- function() {
  h <- create_test_handle()
  DBI::dbExecute(h$conn, "CREATE TABLE wording_source (id INTEGER, n_amount INTEGER, t_label TEXT)")
  DBI::dbExecute(h$conn, "INSERT INTO wording_source VALUES (1, 7, 'private-alpha'), (2, 8, 'private-beta')")
  h
}

.wording_message <- function(expr) tryCatch({ force(expr); "<allowed>" }, error = conditionMessage)

test_that("SQLite expression incompatibilities name their construct and source columns", {
  h <- .wording_handle()
  on.exit(cleanup_handle(h))
  expressions <- c(
    CASE = "CASE WHEN id = 1 THEN n_amount ELSE t_label END",
    COALESCE = "COALESCE(n_amount, t_label)",
    IFNULL = "IFNULL(n_amount, t_label)",
    IIF = "IIF(id = 1, n_amount, t_label)")
  for (construct in names(expressions)) {
    messages <- vapply(c("1 = 1", "id = 1", "id = 2", "1 = 0"), function(predicate) {
      sql <- paste("SELECT", expressions[[construct]], "AS arbitrary FROM wording_source WHERE", predicate)
      .wording_message(.executeQuery(h, sql))
    }, "")
    expect_length(unique(messages), 1L)
    expect_match(messages[[1L]], paste0("^", construct, " has incompatible SQLite category representations"))
    expect_match(messages[[1L]], "n_amount", fixed = TRUE)
    expect_match(messages[[1L]], "t_label", fixed = TRUE)
    expect_false(grepl("UNION|private-alpha|private-beta", messages[[1L]]))
  }
  # The innermost incompatible constructor owns the refusal, even when wrapped.
  expect_match(.wording_message(.executeQuery(h, paste0(
    "SELECT NULLIF(COALESCE(w.n_amount, w.t_label), NULL) FROM wording_source w"))),
    "^COALESCE .*w.n_amount.*w.t_label")
  expect_match(.wording_message(.executeQuery(h, paste0(
    "WITH x(a, b) AS (SELECT n_amount, t_label FROM wording_source) ",
    "SELECT CASE WHEN 1 = 1 THEN x.a ELSE x.b END FROM x"))), "^CASE .*x.a.*x.b")
  # NULLIF compares its second input but only returns the first: unchanged gate.
  expect_identical(.executeQuery(h, "SELECT NULLIF(n_amount, t_label) AS value FROM wording_source")$value,
                   c(7, 8))
})

test_that("SQLite set incompatibilities name the actual set construct", {
  h <- .wording_handle()
  on.exit(cleanup_handle(h))
  for (construct in c("UNION", "EXCEPT", "INTERSECT")) {
    messages <- vapply(c("1 = 1", "1 = 0"), function(predicate) {
      .wording_message(.executeQuery(h, paste(
        "SELECT n_amount AS first FROM wording_source WHERE", predicate,
        construct, "SELECT t_label AS second FROM wording_source WHERE", predicate)))
    }, "")
    expect_length(unique(messages), 1L)
    expect_match(messages[[1L]], paste0("^", construct, " has incompatible SQLite category representations"))
    expect_match(messages[[1L]], "n_amount", fixed = TRUE)
    expect_match(messages[[1L]], "t_label", fixed = TRUE)
  }
  expect_match(.wording_message(.executeQuery(h, paste0(
    "WITH x(a, b) AS (SELECT n_amount, t_label FROM wording_source) ",
    "SELECT x.a FROM x EXCEPT SELECT x.b FROM x"))), "^EXCEPT .*x.a.*x.b")
})

test_that("SQLite incompatibility diagnostics precede reads, streams and materialization", {
  h <- .wording_handle()
  on.exit(cleanup_handle(h))
  sql <- "SELECT COALESCE(n_amount, t_label) AS value FROM wording_source WHERE 1 = 0"
  original <- DBI::dbGetQuery
  read_result <- FALSE
  testthat::local_mocked_bindings(dbGetQuery = function(conn, statement, ...) {
    if (identical(statement, sql)) read_result <<- TRUE
    original(conn, statement, ...)
  }, .package = "DBI")
  expected <- .wording_message(.executeQuery(h, sql))
  expect_match(expected, "^COALESCE has incompatible SQLite category representations")
  callback <- FALSE
  for (read in list(
    function() .fetchBounded(h, sql, 100, function() stop("cap")),
    function() .dsomopStreamQuery(h, sql, function(x) callback <<- TRUE),
    function() .readCategoryQuery(.categoryConnectionHandle(h$conn), sql),
    function() .createTempTable(h, "wording_copy", sql),
    function() .assertMinPersons(h, paste0("SELECT COUNT(DISTINCT value) AS n FROM (", sql, ") x")))) {
    expect_identical(.wording_message(read()), expected)
  }
  expect_false(read_result)
  expect_false(callback)
  expect_false(DBI::dbExistsTable(h$conn, "wording_copy"))
  expect_length(h$temp_tables, 0L)
})
