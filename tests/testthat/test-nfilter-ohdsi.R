test_that("the package exposes only nfilter community routes", {
  ns <- getNamespaceExports("dsOMOP")
  expect_false(any(grepl(paste0("D", "p|S", "ticky|ReleaseStore"), ns)))
  desc <- utils::packageDescription("dsOMOP")
  expect_false(grepl(paste0("dsomop.d", "p|tools.mode|omopD", "p"), paste(desc$Options, desc$AggregateMethods, desc$AssignMethods)))
  expect_true("omopTableSummaryDS" %in% ns)
})

.summary_fixture <- function() {
  x <- data.frame(person_id = c(1:20, rep(1:2, each = 30)),
    value = c(1:20, rep(100, 60)),
    category = c(rep("rare", 2), rep("boundary", 3), rep("common", 15), rep("rare", 60)),
    day = seq_len(80))
  x <- .testPseudonymize(x)
  class(x) <- c("omop.table", "data.frame")
  x
}

test_that("typed cells use distinct people and the strict-less-than nfilter boundary", {
  withr::local_options(list(nfilter.subset = 3, nfilter.tab = 3,
    nfilter.levels.max = 40, nfilter.levels.density = 1))
  x <- .summary_fixture()
  spec <- list(statistic = "categorical_histogram", variable = "category",
    levels = c("absent", "rare", "boundary", "common"), reducer = "records")
  got <- omopTableSummaryDS(x, spec)
  expect_length(got$level, 0L)
  expect_length(got$count, 0L)
  expect_length(got$n_persons, 0L)
  # The same standard gate decides the same supported cells.
  raw <- data.frame(level = spec$levels, count = c(0, 62, 3, 15), n_persons = c(0, 2, 3, 15))
  entry <- list(name = "oracle", meta = list(), disclosure = list(unit = "record",
    count_cols = c("count", "n_persons"), person_id_col = "n_persons",
    independent_counts = "Record frequencies and distinct-person support use different units."))
  expect_equal(got, .omopAnalysisGate(NULL, raw, entry), ignore_attr = TRUE)
  withr::local_options(list(nfilter.tab = 4))
  expect_length(omopTableSummaryDS(x, spec)$level, 0L)
  expect_error(omopTableSummaryDS(x, list(statistic = "mean", variable = "person_id")), "identifier")
})

test_that("all seven typed statistics retain their nfilter workflow", {
  withr::local_options(list(nfilter.subset = 3, nfilter.tab = 3,
    nfilter.levels.density = 1))
  x <- .summary_fixture()
  expect_equal(omopTableSummaryDS(x, list(statistic = "count"))$count, 20)
  expect_equal(omopTableSummaryDS(x, list(statistic = "record_count"))$count, 80)
  for (statistic in c("count", "record_count"))
    expect_equal(omopTableSummaryDS(x[FALSE, ], list(statistic = statistic))$count, 0)
  mean <- omopTableSummaryDS(x, list(statistic = "mean", variable = "value"))
  oracle <- tapply(x$value, x$person_id, base::mean)
  expect_equal(mean$mean, base::mean(oracle))
  expect_equal(mean$sd, stats::sd(oracle))
  histogram <- omopTableSummaryDS(x, list(statistic = "numeric_histogram", variable = "value",
    reducer = "first", order_by = "day", breaks = c(0, 5, 10, 20)))
  expect_equal(histogram$count, c(5, 5, 10))
  rate <- omopTableSummaryDS(x, list(statistic = "binary_rate", variable = "category",
    positive = "common"))
  expect_equal(rate$rate, 15/20)
  expect_equal(nrow(omopTableSummaryDS(x, list(statistic = "binary_rate", variable = "category", positive = "rare"))), 0)
  # Supported categories; rare labels cannot inflate cardinality.
  x$category <- rep(c("a", "b", "c", "d"), length.out = nrow(x))
  expect_equal(omopTableSummaryDS(x, list(statistic = "distinct", variable = "category"))$count, 4)
  x$category <- rep(c("a", "b"), length.out = nrow(x))
  expect_equal(omopTableSummaryDS(x, list(statistic = "distinct", variable = "category"))$count, 2)
  withr::local_options(list(nfilter.tab = 21))
  expect_error(omopTableSummaryDS(x, list(statistic = "mean", variable = "value")), "insufficient")
})

test_that("reviewed QueryLibrary questions retain the standard schema", {
  h <- tools_handle(60)
  on.exit(cleanup_handle(h), add = TRUE)
  entries <- suppressWarnings(.omopAnalysisRegistry(h))
  for (id in names(.dsomopToolsReviewedQueries())) {
    entry <- entries[[paste0("dsomop:", id)]]
    expect_true(is.list(entry$meta$pooling_contract), info = id)
  }
  got <- tools_run(h, "condition.duration_stats", list(concept_id = 201820))
  expect_true(nrow(got) > 0)
  expect_true("avg_days" %in% names(got))
})


test_that("typed anonymised ranges reject dates and retain dsBase values", {
  withr::local_options(list(nfilter.tab = 3, nfilter.subset = 3, datashield.seed = 94L))
  x <- .summary_fixture()
  oracle <- as.numeric(tapply(x$value, x$person_id, base::mean))
  actual <- omopTableSummaryDS(x, list(statistic = "range", variable = "value"))
  expect_equal(unname(unlist(actual[c("minimum", "maximum")])), dsBase::rangeDS(oracle))
  x$value <- as.Date("2020-01-01") + seq_len(nrow(x))
  expect_error(omopTableSummaryDS(x, list(statistic = "range", variable = "value")), "calendar month")
})
