# R09: actual external-schema sources, with the normal restricted connection.
# Privilege changes below belong only to these disposable integration fixtures;
# production never grants privileges or requires an owner configuration step.
.snapshotViewFixture <- function(dbms, engine = "InnoDB", nested = FALSE) {
  config <- .dsomopVendorTestConfig(dbms)
  skip_if(is.null(config), "Vendor host not configured")
  f <- .dsomopVendorCreateFixture(config)
  prepared <- FALSE
  on.exit(if (!prepared) f$cleanup(), add = TRUE)
  f$external <- paste0(f$schemas[["cdm"]], "_external")
  f$declared <- .qualifyTable(f$handle, "person")
  f$physical <- paste0(f$external, ".person")
  original_cleanup <- f$cleanup
  f$cleanup <- function() {
    if (!is.null(f$handle$read_snapshot)) stop("Request snapshot leaked into cleanup.")
    try(DBI::dbExecute(f$admin, paste("DROP DATABASE IF EXISTS", f$external)), silent = TRUE)
    original_cleanup()
  }
  DBI::dbExecute(f$admin, paste("CREATE DATABASE", f$external))
  DBI::dbExecute(f$admin, paste0("CREATE TABLE ", f$physical,
    " ENGINE=", engine, " AS SELECT * FROM ", f$declared))
  DBI::dbExecute(f$admin, paste("DROP TABLE", f$declared))
  source <- f$physical
  if (nested) {
    source <- paste0(f$external, ".inner_person")
    DBI::dbExecute(f$admin, paste("CREATE SQL SECURITY DEFINER VIEW", source,
      "AS SELECT * FROM", f$physical))
  }
  DBI::dbExecute(f$admin, paste("CREATE SQL SECURITY DEFINER VIEW", f$declared,
    "AS SELECT * FROM", source))
  f$grant_metadata <- function() {
    DBI::dbExecute(f$admin, paste("GRANT SHOW VIEW ON", f$declared, "TO", f$runtime_principal))
    # MySQL exposes SHOW CREATE through REFERENCES alone. MariaDB documents
    # SELECT as necessary for SHOW CREATE; these grants are fixture setup only.
    privilege <- if (identical(dbms, "mariadb")) "SELECT" else "REFERENCES"
    DBI::dbExecute(f$admin, paste("GRANT", privilege, "ON", f$physical, "TO", f$runtime_principal))
    if (nested) DBI::dbExecute(f$admin, paste("GRANT SELECT, SHOW VIEW ON", source,
      "TO", f$runtime_principal))
  }
  prepared <- TRUE
  f
}


test_that("snapshot dependency parser follows scoped relational sources", {
  sources <- .dsomopSnapshotSqlSources(paste(
    "WITH q AS (SELECT * FROM one.base) SELECT p.x FROM (two.person p",
    "JOIN three.visit v ON p.x=v.x), q WHERE EXISTS (SELECT 1 FROM four.other)",
    "UNION ALL SELECT * FROM five.last"), "default")
  expect_setequal(paste(sources$schema, sources$table),
    c("one base", "two person", "three visit", "four other", "five last"))
  expect_equal(.dsomopSnapshotSqlSources(
    "WITH person AS (SELECT * FROM person) SELECT * FROM person", "main"),
    data.frame(schema = "main", table = "person"))
  expect_equal(.dsomopSnapshotSqlSources(
    "SELECT 'FROM secret.hidden' AS x FROM `odd`.`JOIN` JOIN `odd`.`(` ON 1=1", "main"),
    data.frame(schema = c("odd", "odd"), table = c("JOIN", "(")))
  expect_equal(.dsomopSnapshotSqlSources(
    "CREATE VIEW db.v AS SELECT * FROM db.person WITH CASCADED CHECK OPTION", "main", view = TRUE),
    data.frame(schema = "db", table = "person"))
  expect_equal(nrow(.dsomopSnapshotSqlSources("SELECT 1 FROM DUAL", "main")), 0L)
  expect_equal(.dsomopSnapshotSqlSources("SELECT * FROM `DUAL`", "main"),
    data.frame(schema = "main", table = "DUAL"))
  expect_equal(.dsomopSnapshotSqlSources(
    "SELECT * FROM JSON_TABLE((SELECT j FROM db.person), '$[*]' COLUMNS(id INT PATH '$')) t", "main"),
    data.frame(schema = "db", table = "person"))
  expect_error(.dsomopSnapshotSqlSources("SELECT * FROM other.TABLE_FN()", "main"), "Stored-routine")
  expect_equal(.dsomopSnapshotSqlSources(
    "WITH q AS (TABLE external.person) SELECT * FROM q", "main"),
    data.frame(schema = "external", table = "person"))
  for (f in c("RAND()", "LOAD_FILE('/unread')", "CURRENT_DATE")) {
    expect_error(.dsomopSnapshotSqlSources(paste("SELECT * FROM db.person WHERE", f),
      "main", view = TRUE), "Volatile or external")
  }
  expect_error(.dsomopSnapshotSqlSources("SELECT hidden_udf(id) FROM db.person", "main", view = TRUE),
    "unknown or stateful")
  expect_error(.dsomopSnapshotSqlSources("SELECT UNIX_TIMESTAMP() FROM db.person", "main", view = TRUE),
    "unknown or stateful")
  expect_equal(.dsomopSnapshotSqlSources(paste(
    "WITH q(id) AS (SELECT CAST(COALESCE(id, 0) AS SIGNED) FROM db.person)",
    "SELECT SUM(ABS(id)) OVER () FROM q WHERE id IN (1, 2)"), "main", view = TRUE),
    data.frame(schema = "db", table = "person"))
  expect_error(.dsomopSnapshotSqlSources("SELECT hidden_udf()", "main"), "unknown or stateful")
  expect_equal(.dsomopSnapshotSqlSources("SELECT NOW(), COUNT(*) FROM db.person", "main"),
    data.frame(schema = "db", table = "person"))
  expect_equal(.dsomopSnapshotSqlSources("INSERT INTO db.target(id) SELECT id FROM db.person", "main"),
    data.frame(schema = "db", table = "person"))
  ambiguous <- paste0("SELECT '", intToUtf8(92L), "' FROM hidden.person # ' FROM safe.person")
  expect_equal(.dsomopSnapshotSqlSources(ambiguous, "main", sql_mode = "NO_BACKSLASH_ESCAPES"),
    data.frame(schema = "hidden", table = "person"))
  expect_equal(.dsomopSnapshotSqlSources(ambiguous, "main"),
    data.frame(schema = "safe", table = "person"))
  expect_equal(.dsomopSnapshotSqlSources('SELECT "FROM secret.fake" FROM actual.person', "main"),
    data.frame(schema = "actual", table = "person"))
  expect_equal(.dsomopSnapshotSqlSources('SELECT * FROM "odd"."JOIN"', "main", sql_mode = "ANSI_QUOTES"),
    data.frame(schema = "odd", table = "JOIN"))
  expect_error(.dsomopSnapshotSqlSources("SELECT db.hidden_reader() FROM db.person", "main", view = TRUE),
    "Stored-routine")
  expect_error(.dsomopSnapshotSqlSources("SELECT 1 /*! FROM hidden.data */", "main"), "Executable")
})



for (engine in c("mariadb", "mysql")) local({
  dbms <- engine
  test_that(paste(dbms, "certifies sources of WS6 bounded matching and population freezing"), {
    f <- .snapshotViewFixture(dbms, "MyISAM", nested = TRUE)
    on.exit(f$cleanup(), add = TRUE)
    f$grant_metadata()
    h <- f$handle
    ctx <- .ws4_ctx(h, .ws6_plan(populations = list(p = list(kind = "criteria"))))
    on.exit(.planContextClose(ctx), add = TRUE, after = FALSE)
    source <- .fragment("snapshot_ws6_source", "candidates", "person",
      paste("SELECT person_id AS subject_id FROM", f$declared),
      columns = list(subject_id = .fragmentColumn("bigint", FALSE, "person_key")),
      unique_key = "subject_id", person_lineage = list(person_col = "subject_id", via_roster = NULL))
    # .matchFetchBounded directly streams DBI results; its own certification
    # must reject even when no earlier population materialisation read them.
    expect_error(.dsomopWithReadSnapshot(h, .matchFetchBounded(ctx, source,
      "SELECT subject_id FROM snapshot_ws6_source", cap = 10L)), class = "dsomop_snapshot_unavailable")
    expect_null(h$read_snapshot)
    expect_error(.dsomopWithReadSnapshot(h, .populationFreezeFragment(ctx, source)),
      class = "dsomop_snapshot_unavailable")
    expect_null(h$read_snapshot)
    expect_length(ctx$compile_temp_tables, 0L)
    expect_length(h$temp_tables, 0L)
    lateral <- paste("SELECT p.subject_id FROM (SELECT 1 AS seed) x JOIN LATERAL",
      "(SELECT person_id AS subject_id FROM", f$declared, ") p ON TRUE")
    if (identical(dbms, "mysql")) {
      expect_error(.dsomopWithReadSnapshot(h, .executeQuery(h, lateral)),
        class = "dsomop_snapshot_unavailable")
      expect_null(h$read_snapshot)
    }
    # Restoring a certifiable dependency restores both protected routes.
    DBI::dbExecute(f$admin, paste("ALTER TABLE", f$physical, "ENGINE=InnoDB"))
    .dsomopWithReadSnapshot(h, {
      if (identical(dbms, "mysql")) {
        expect_identical(as.character(.executeQuery(h, lateral)$subject_id), as.character(1:3))
      }
      rows <- .matchFetchBounded(ctx, source, "SELECT subject_id FROM snapshot_ws6_source", cap = 10L)
      expect_identical(as.character(rows$subject_id), as.character(1:3))
      frozen <- .populationFreezeFragment(ctx, source)
      .fragmentRegister(ctx, frozen)
      expect_identical(as.character(.executeQuery(h, .buildStatement(ctx, frozen, dialect = ctx))$subject_id),
        as.character(1:3))
      .compileReleaseTempTables(ctx)
      TRUE
    })
    expect_null(h$read_snapshot)
    expect_length(h$temp_tables, 0L)
  })
})


test_that("snapshot source certification descends into MySQL lateral population reads", {
  expect_equal(.dsomopSnapshotSqlSources(paste(
    "SELECT * FROM db.outer_source a JOIN LATERAL (",
    "WITH q AS (SELECT * FROM hidden.inner_source)",
    "SELECT * FROM q JOIN hidden.second_source s ON 1=1) b ON TRUE"), "main"),
    data.frame(schema = c("db", "hidden", "hidden"),
      table = c("outer_source", "inner_source", "second_source")))
  expect_equal(.dsomopSnapshotSqlSources(
    "SELECT * FROM LATERAL (SELECT * FROM hidden.inner_source) q", "main"),
    data.frame(schema = "hidden", table = "inner_source"))
  expect_error(.dsomopSnapshotSqlSources("SELECT `LATERAL`() FROM db.person", "main"),
    "unknown or stateful")
})
