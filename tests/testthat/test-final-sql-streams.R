test_that("DQD SQL reductions preserve all available pinned check denominators", {
  h <- create_test_handle(40); on.exit(cleanup_handle(h))
  bp <- .buildBlueprint(h); relation <- .dqdReader(h)
  # This deliberately small test-only reference reader is never a release path.
  read <- function(table, columns) {
    sql <- paste0("SELECT * FROM ", relation(table, columns), " x")
    DBI::dbGetQuery(h$conn, sql)
  }
  checked <- character()
  for (d in .dqdDefinitions()$checks) {
    expected <- tryCatch(.dqdCheck(d, read, bp), dsomop_dqd_unavailable = function(e) NULL)
    actual <- tryCatch(.dqdCheckSql(d, relation, bp, h), dsomop_dqd_unavailable = function(e) NULL)
    expect_equal(actual, expected, info = d$checkId)
    if (!is.null(actual) && identical(actual$status, "computed")) checked <- c(checked, d$checkName)
  }
  expect_true(all(c("isRequired", "isForeignKey", "withinVisitDates",
    "plausibleGenderUseDescendants", "measurePersonCompleteness") %in% checked))
})

test_that("disk-backed record releases preserve the contribution fingerprint protocol", {
  .release_state()
  policy <- .dsomopDpPolicy(); keys <- .dsomopReleaseKeys(policy)
  owner <- .dsomopReleaseRecordOwner("stream-parity/v1", "synthetic parity", function(...) NULL)
  sub <- data.frame(person_id = rep(1:60, each = 3), stratum = rep(c("a", "b", "b"), 60),
    v = rep(c(-2, 0, 3.14, 7, 100, -500), 30))
  sub$stratum_order <- match(sub$stratum, sort(unique(sub$stratum)))
  expected <- .dsomopReleaseBuildRecordMoments(policy, "realised_sticky", owner, sub)
  actual <- .dsomopPrivateSpool(function(conn) {
    rows <- data.frame(token = .dsomopReleasePersonTokens(keys, policy, sub$person_id),
      stratum = sub$stratum, bin = .dsomopReleaseBinIndex(sub$v, owner$value_grid))
    # Input order and input chunk boundaries have no effect on fingerprints.
    DBI::dbWriteTable(conn, "contributions", rows[rev(seq_len(nrow(rows))), ])
    .dsomopReleaseRecordSql(conn, policy, "realised_sticky", owner)
  })
  expect_equal(actual, expected)
})

test_that("medicine streaming preserves overlapping intervals, missing doses and empty windows", {
  h <- create_test_handle(20); on.exit(cleanup_handle(h))
  x <- data.frame(person_id = rep(1:4, each = 4), drug_concept_id = rep(c(101, 101, 102, 103), 4),
    drug_exposure_start_date = rep(c("2020-01-01", "2020-01-06", "2020-01-03", "2020-01-20"), 4),
    drug_exposure_end_date = rep(c("2020-01-10", "2020-01-15", NA, "2020-01-21"), 4),
    quantity = rep(c(20, 10, 2, NA), 4), days_supply = rep(c(10, 10, 5, 2), 4), route_concept_id = 1L)
  strengths <- data.frame(drug_concept_id = 101:103, ingredient_concept_id = c(11L, 12L, 13L),
    amount_value = c(.5, NA, 10), amount_unit_concept_id = c(2L, NA, 1L),
    numerator_value = c(NA, 1250, NA), numerator_unit_concept_id = c(NA, 1L, NA),
    denominator_value = c(NA, 5, NA), denominator_unit_concept_id = c(NA, 3L, NA), invalid_reason = NA_character_)
  units <- data.frame(concept_id = 1:3, concept_code = c("mg", "g", "mL"))
  map <- data.frame(descendant_concept_id = 101:103, group_id = 11:13)
  DBI::dbWriteTable(h$conn, "drug_exposure", x, overwrite = TRUE)
  DBI::dbWriteTable(h$conn, "drug_strength", strengths, overwrite = TRUE)
  DBI::dbWriteTable(h$conn, "concept", units, overwrite = TRUE)
  h$blueprint <- NULL
  testthat::local_mocked_bindings(.derivedDrugMap = function(handle, x, ...)
    map[map$descendant_concept_id %in% x$drug_concept_id, , drop = FALSE])
  normalize <- function(x) {
    if ("person_id" %in% names(x)) x$person_id <- as.character(x$person_id)
    rownames(x) <- NULL; x
  }
  for (window in list(list(), list(start_date = "2020-01-06", end_date = "2020-01-10"),
                     list(start_date = "2030-01-01", end_date = "2030-02-01"))) {
    expected <- .derivedDose(x, strengths, units, window$start_date, window$end_date)
    actual <- .derivedDoseRead(h, list(), window)
    expect_equal(normalize(actual), normalize(expected))
    expected <- .derivedPolypharmacy(x, map, 1:20, window$start_date, window$end_date)
    actual <- .derivedPolypharmacyRead(h, list(), window)
    actual <- actual[match(as.character(expected$person_id), actual$person_id), ]
    expect_equal(normalize(actual), normalize(expected))
    for (gap in c(0, 7)) {
      expected <- .derivedPathCounts(.derivedPathSequences(x, map, window$start_date, window$end_date, gap))
      actual <- .derivedMappedStream(h, list(), c(window, list(gap_days = gap)), pathways = TRUE)
      expect_equal(normalize(actual), normalize(expected))
    }
  }
})

test_that("CDM cursors fetch bounded chunks and close after failures", {
  h <- create_test_handle(5000); on.exit(cleanup_handle(h))
  sizes <- integer()
  .dsomopStreamQuery(h, "SELECT person_id FROM person", function(x) sizes <<- c(sizes, nrow(x)))
  expect_equal(sum(sizes), 5000)
  expect_lte(max(sizes), 2048L)
  expect_error(.dsomopStreamQuery(h, "SELECT person_id FROM person", function(x) stop("sentinel")), "sentinel")
  expect_equal(DBI::dbGetQuery(h$conn, "SELECT COUNT(*) AS n FROM person")$n, 5000)
})

test_that("Achilles finite eligibility and per-person caps survive cursor boundaries", {
  .release_state()
  h <- create_test_handle(5); on.exit(cleanup_handle(h))
  x <- data.frame(person_id = c(rep(1L, 2060), rep(2L, 12), rep(3L, 12)),
    value = c(rep(Inf, 2050), 1:10, 1:12, 1:12), event_date = seq_len(2084),
    record_id = seq_len(2084), stratum_1 = "a", stratum_2 = NA_character_,
    stratum_3 = NA_character_, stratum_4 = NA_character_, stratum_5 = NA_character_)
  DBI::dbWriteTable(h$conn, "final_stream_probe", x)
  row <- .omopAchillesUpstream(); row <- row[row$analysis_id == 1815, , drop = FALSE]
  testthat::local_mocked_bindings(.omopAchillesSql = function(...) "SELECT * FROM final_stream_probe")
  route <- list(policy = .dsomopDpPolicy(), protection = "realised_sticky")
  actual <- .omopAchillesStreamRelease(h, list(), row, route)
  eligible <- x[is.finite(x$value), ]
  eligible <- eligible[ave(seq_len(nrow(eligible)), eligible$person_id, FUN = seq_along) <= 10, ]
  expect_equal(as.vector(table(eligible$person_id)), rep(10L, 3))
  strata <- vapply(seq_len(nrow(eligible)), function(i)
    .dsomopFrame(as.character(eligible[i, paste0("stratum_", 1:5)])), "")
  owner <- .dsomopReleaseRecordOwner(paste0("achilles/", row$analysis_id, "/release-1.7.2/records-v1"),
    paste0(row$analysis_name, "; first 10 eligible records per person; signed 1-2-5 value histogram"),
    function(...) NULL, record_order = c("event_date", "record_id"),
    domain = list(kind = "reviewed Achilles strata"))
  expected <- .dsomopReleaseBuildRecordMoments(route$policy, route$protection, owner,
    data.frame(person_id = eligible$person_id, stratum = strata, stratum_order = 1, v = eligible$value))
  # Function environments differ, but every released component and fingerprint
  # must agree with the independently bounded in-memory reference.
  actual$built[[1]]$owner$scale_of <- expected$owner$scale_of
  expect_equal(actual$built[[1]], expected)
})
