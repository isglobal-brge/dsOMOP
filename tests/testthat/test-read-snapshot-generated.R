# R12: generated expressions are part of the transitive source certificate.
test_that("generated source expressions have a closed deterministic dependency contract", {
  ddl <- function(expr, extra = "") paste0("CREATE TABLE `person` (\n",
    "`person_id` bigint NOT NULL,\n",
    "`created` timestamp DEFAULT CURRENT_TIMESTAMP ON UPDATE CURRENT_TIMESTAMP,\n",
    "`note` varchar(100) DEFAULT 'AS (RAND()) VIRTUAL',\n",
    "`year_of_birth` int GENERATED ALWAYS AS (", expr, ") VIRTUAL", extra,
    "\n) ENGINE=InnoDB AUTO_INCREMENT=4 DEFAULT CHARSET=utf8mb4")
  safe <- ddl("1960 + MOD(`person_id`, 50)")
  cert <- .dsomopSnapshotTableDefinition(safe)
  expect_identical(cert$dependencies$year_of_birth, "person_id")
  expect_identical(cert, .dsomopSnapshotTableDefinition(sub("AUTO_INCREMENT=4", "AUTO_INCREMENT=99", safe)))
  expect_false(identical(cert, .dsomopSnapshotTableDefinition(sub("1960", "1970", safe))))
  expect_false(identical(cert, .dsomopSnapshotTableDefinition(sub("VIRTUAL\\n", "STORED\n", safe))))
  expect_identical(.dsomopSnapshotTableDefinition(ddl(
    "CASE WHEN `person_id` > 1 THEN ABS(`person_id`) + 1.5 ELSE 0 END"))$dependencies$year_of_birth,
    "person_id")
  for (expr in c("RAND()", "NOW()", "CURRENT_TIMESTAMP", "UUID()", "LAST_INSERT_ID()",
                 "@@session.time_zone", "@pick", "hidden_udf(person_id)",
                 "db.ABS(person_id)", "(SELECT person_id FROM secret)", "missing + 1")) {
    expect_error(.dsomopSnapshotTableDefinition(ddl(expr)), "generated source")
  }
  expect_error(.dsomopSnapshotTableDefinition(ddl("CURRENT_TIMESTAMP",
    ",\n`current_timestamp` bigint")), "Stateful")
  expect_identical(.dsomopSnapshotTableDefinition(ddl("`current_timestamp`",
    ",\n`current_timestamp` bigint"))$dependencies$year_of_birth, "current_timestamp")
  expect_error(.dsomopSnapshotTableDefinition(ddl("year_of_birth + 1")), "Cyclic")
  expect_error(.dsomopSnapshotTableDefinition(ddl("next_year", ",\n`next_year` int AS (year_of_birth + 1) VIRTUAL")), "Cyclic")
  expect_length(.dsomopSnapshotTableDefinition(ddl("person_id", ",\n`next_year` int AS (year_of_birth + 1) STORED"))$generated, 2L)
})



test_that("MariaDB stable keys refuse volatile virtual clinical fields and recover", {
  config <- .dsomopVendorTestConfig("mariadb")
  skip_if(is.null(config), "Vendor host not configured")
  f <- .dsomopVendorCreateFixture(config)
  on.exit(f$cleanup(), add = TRUE)
  h <- f$handle; p <- .qualifyTable(h, "person")
  DBI::dbExecute(f$admin, paste("ALTER TABLE", p,
    "DROP COLUMN year_of_birth, ADD COLUMN year_of_birth INTEGER AS (1900+FLOOR(RAND()*100)) VIRTUAL"))
  read <- function() .executeQuery(h, paste("SELECT person_id,year_of_birth FROM", p, "ORDER BY person_id"))
  expect_error(suppressMessages(.dsomopWithReadSnapshot(h, read())), class = "dsomop_snapshot_unavailable")
  expect_null(h$read_snapshot)
  expect_length(h$temp_tables, 0L)
  DBI::dbExecute(f$admin, paste("ALTER TABLE", p,
    "MODIFY year_of_birth INTEGER AS (1960+person_id) VIRTUAL"))
  expect_equal(as.numeric(.dsomopWithReadSnapshot(h, read())$year_of_birth), 1961:1963)
  expect_null(h$read_snapshot)
})
