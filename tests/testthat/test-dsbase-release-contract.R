test_that("every closed catalogue item refuses regardless of server policy metadata", {
  withr::local_options(list(nfilter.tab = 0, nfilter.subset = 0,
    nfilter.levels.max = 1000000, nfilter.levels.density = 1,
    dsomop.query_strict = FALSE, default.dsomop.query_strict = FALSE,
    dsomop.allow_sensitive_columns = TRUE, dsomop.allow_absolute_dates = TRUE))
  h <- create_test_handle(40)
  on.exit(cleanup_handle(h))
  registry <- suppressWarnings(.omopAnalysisRegistry(h))
  decisions <- .omopCatalogueDisclosurePolicy()
  closed <- names(registry)[vapply(names(registry), function(id)
    decisions[[id]]$classification == "DISCLOSIVE", logical(1))]
  expect_gt(length(closed), 0L)
  for (id in closed) {
    if (registry[[id]]$mode != "assign")
      expect_error(registry[[id]]$compute$fn(NULL, NULL, list()), "Closed:", info = id)
    # A cached entry's configurable-looking fields are not an authority.
    h$analysis_catalog[[id]]$meta$availability <- "supported"
    h$analysis_catalog[[id]]$disclosure$classification <- "SAFE"
    h$analysis_catalog[[id]]$compute <- list(kind = "r", fn = function(...) stop("BYPASS"))
    expect_error(.omopAnalysisRun(h, id), "Closed:", info = id)
  }
  expect_true(.omopDisclosureSettings()$query_strict)
  expect_error(omopAchillesHeelDS("nonexistent"), "Closed:")
  expect_error(.achillesGetHeelResults(NULL), "Closed:")
})

test_that("every closed physical table refuses before database access", {
  withr::local_options(list(nfilter.tab = 0, nfilter.subset = 0,
    dsomop.query_strict = FALSE, default.dsomop.query_strict = FALSE))
  registry <- .ohdsi_tool_registry()
  for (tool in names(registry)) for (table in registry[[tool]]$table_names) {
    if (registry[[tool]]$contracts[[table]]$release == "public") next
    expect_error(.ohdsiGetResults(NULL, table, tool_id = tool), "closed", info = paste(tool, table))
    for (prefix in registry[[tool]]$prefix_patterns) {
      alias <- paste0(sub("^\\^", "", prefix), table)
      expect_error(.ohdsiGetResults(NULL, alias, tool_id = tool), "closed", info = alias)
    }
  }
})

test_that("whole-table suppression preserves zeros and the threshold boundary", {
  withr::local_options(list(nfilter.tab = 3, nfilter.subset = 3))
  expect_equal(.suppressSmallCounts(data.frame(n = c(0, 3, 11)))$n, c(0, 3, 11))
  expect_equal(nrow(.suppressSmallCounts(data.frame(n = c(0, 2, 11)))), 0L)
  expect_equal(nrow(.suppressSmallCounts(data.frame(n = c(NA, 11)))), 0L)
  expect_equal(.omopDisclosureSettings()$nfilter_tab, 3)
  M <- matrix(c(10, 0, 3, 8), 2)
  expect_equal(.crossTabSuppress(M, 3, TRUE)$matrix, M)
  M[2, 1] <- 1
  expect_length(.crossTabSuppress(M, 3, TRUE)$matrix, 0L)
  expect_null(.crossTabSuppress(M, 3, TRUE)$grand_total)
})

test_that("quantiles and all histogram methods agree with dsBase", {
  withr::local_options(list(nfilter.tab = 3, nfilter.subset = 3,
    nfilter.kNN = 3, nfilter.noise = .25, nfilter.levels.density = .33,
    datashield.seed = 1234))
  x <- seq(-10, 20, length.out = 120)
  expect_equal(.omopDsBaseQuantiles(x), unname(dsBase::quantileMeanDS(x)[1:7]))
  expect_true(all(is.na(.omopDsBaseQuantiles(c(1, 2)))))
  expect_error(.omopDsBaseQuantiles(x, .123), "Closed")
  expect_error(.omopDsBaseQuantiles(x, 0), "Closed")
  expect_error(.omopDsBaseQuantiles(x, 1), "Closed")
  set.seed(765)
  before <- .Random.seed
  for (method in c("smallCellsRule", "deterministic", "probabilistic")) {
    indicator <- match(method, c("smallCellsRule", "deterministic", "probabilistic"))
    range <- dsBase::histogramDS1(x, indicator, 3, .25)
    expected <- dsBase::histogramDS2(x, 5, range[1], range[2], indicator, 3, .25)
    got <- .omopDsBaseHistogram(x, bins = 5, method = method)
    if (expected$invalidcells) expect_equal(nrow(got), 0L) else {
      expect_equal(got$count, as.numeric(expected$histobject$counts), info = method)
      expect_equal(got$bin_start, head(expected$histobject$breaks, -1), info = method)
      expect_equal(got$bin_end, tail(expected$histobject$breaks, -1), info = method)
    }
    shared <- c(min(range[1], dsBase::histogramDS1(x + 5, indicator, 3, .25)[1]),
      max(range[2], dsBase::histogramDS1(x + 5, indicator, 3, .25)[2]))
    expected_shared <- dsBase::histogramDS2(x, 5, shared[1], shared[2], indicator, 3, .25)
    got_shared <- .omopDsBaseHistogram(x, bins = 5, method = method, shared_range = shared)
    if (expected_shared$invalidcells) expect_equal(nrow(got_shared), 0L) else
      expect_equal(got_shared$count, as.numeric(expected_shared$histobject$counts), info = method)
    expect_identical(.Random.seed, before)
  }
  private <- .testPseudonymize(data.frame(person_id = seq_along(x), value = x))
  class(private) <- c("omop.table", "data.frame")
  # Seeded pointwise anonymisation uses the reduced vector in person-key order.
  ordered_values <- private$value[order(private$person_id, method = "radix")]
  for (method in c("smallCellsRule", "deterministic", "probabilistic")) {
    specification <- list(statistic = "numeric_histogram", variable = "value",
      method = method, bins = 5L, phase = "range")
    first <- omopTableSummaryDS(private, specification)
    expected <- dsBase::histogramDS1(ordered_values, match(method,
      c("smallCellsRule", "deterministic", "probabilistic")), 3, .25)
    expect_equal(c(first$lower, first$upper), expected)
    specification$phase <- "histogram"
    specification$shared_range <- expected
    got <- omopTableSummaryDS(private, specification)
    expected <- .omopDsBaseHistogram(ordered_values, bins = 5, method = method, shared_range = expected)
    expect_equal(got[c("bin_start", "bin_end", "count")], expected)
  }
  expect_error(.omopDsBaseHistogram(x, method = "deterministic", k = 2), "k must")
  expect_error(.omopDsBaseHistogram(x, method = "probabilistic", noise = .1), "noise")
  expect_equal(nrow(.omopDsBaseHistogram(c(1, rep(5, 30)), breaks = c(0, 2, 10))), 0L)
  options(datashield.seed = NULL)
  expect_error(.omopDsBaseHistogram(x), "datashield.seed")
})

test_that("SQL Achilles moments and type-7 quantiles match dsBase", {
  withr::local_options(list(nfilter.tab = 3, nfilter.subset = 3))
  h <- create_test_handle(40)
  on.exit(cleanup_handle(h))
  DBI::dbExecute(h$conn, "DELETE FROM measurement")
  DBI::dbExecute(h$conn, paste("INSERT INTO measurement (measurement_id, person_id,",
    "measurement_concept_id, measurement_date, unit_concept_id, value_as_number)",
    "SELECT person_id, person_id, 3004410, '2021-01-01', 8554, person_id * person_id FROM person"))
  out <- suppressWarnings(.omopAnalysisRun(h, "achilles.1815"))
  expected <- dsBase::quantileMeanDS((1:40)^2)
  expect_equal(out$avg_value, unname(expected[8L]))
  expect_equal(out$median_value, unname(expected[4L]))
  expect_equal(out$p10_value, unname(expected[2L]))
  expect_equal(out$p25_value, unname(expected[3L]))
  expect_equal(out$p75_value, unname(expected[5L]))
  expect_equal(out$p90_value, unname(expected[6L]))
  expect_equal(out$stdev_value, sd((1:40)^2))
  expect_false(any(c("min_value", "max_value") %in% names(out)))
})


test_that("a single supported row with several count bases ranks correctly", {
  withr::local_options(list(nfilter.tab = 3))
  x <- data.frame(key = "A", target = 20, comparator = 20)
  expect_equal(.omopCountTopN(x, c("target", "comparator"), 1, "key"), x)
})


test_that("anonymised numeric ranges call rangeDS exactly and preserve the RNG", {
  withr::local_options(list(nfilter.tab = 3, nfilter.subset = 3, datashield.seed = 941L))
  x <- seq(-10, 30, length.out = 40)
  set.seed(193L); before <- .Random.seed
  expect_identical(.omopDsBaseRange(x), dsBase::rangeDS(x))
  expect_identical(.Random.seed, before)
  expect_error(.omopDsBaseRange(c(1,2)), "Disclosive")
  withr::local_options(list(datashield.seed = NULL))
  expect_error(.omopDsBaseRange(x), "datashield.seed")
})
