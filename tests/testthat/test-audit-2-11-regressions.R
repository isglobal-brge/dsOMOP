# Regressions for the independent 2.11.0 release audit: a two-cell table needs both
# cells supported, fitted models obey nfilter.glm, and dated cells are at least a month.

audit_handle <- function(n_persons = 40) {
  h <- create_test_handle(n_persons = n_persons)
  .setLegacyTestPersonKey(h, "audit-2-11", .local_envir = parent.frame())
  .buildBlueprint(h)
  suppressWarnings(.omopAnalysisRegistry(h))
  h
}

audit_incidence_fixture <- function(h, with_outcome) {
  DBI::dbExecute(h$conn, "DELETE FROM condition_occurrence")
  n <- 40L
  DBI::dbWriteTable(h$conn, "condition_occurrence", data.frame(
    condition_occurrence_id = seq_len(n), person_id = seq_len(n),
    condition_concept_id = c(rep(4000002, with_outcome), rep(4000001, n - with_outcome)),
    condition_start_date = "2020-02-14", condition_end_date = "2020-02-14",
    condition_type_concept_id = 44818518), append = TRUE)
  DBI::dbExecute(h$conn, "DELETE FROM concept_ancestor WHERE ancestor_concept_id IN (4000001, 4000002)")
  DBI::dbWriteTable(h$conn, "concept_ancestor", data.frame(
    ancestor_concept_id = c(4000001, 4000001, 4000002),
    descendant_concept_id = c(4000001, 4000002, 4000002),
    min_levels_of_separation = c(0, 1, 0), max_levels_of_separation = c(0, 1, 0)), append = TRUE)
  DBI::dbExecute(h$conn, "DROP TABLE IF EXISTS audit_inc_scope")
  DBI::dbExecute(h$conn, paste0(
    "CREATE TEMP TABLE audit_inc_scope AS SELECT person_id AS subject_id, ",
    "'2020-01-01' AS cohort_start_date, '2020-12-31' AS cohort_end_date FROM person ",
    "WHERE person_id <= 40"))
  register_test_temp(h, "audit_inc_scope")
  "audit_inc_scope"
}

audit_incidence <- function(h, scope) {
  .omopAnalysisRun(h, "dsomop:incidence.rate", scope = scope, params = list(
    outcome_concept_id = "4000002", tar_start_offset = "0", tar_end_offset = "365",
    tar_anchor_end = "start"))
}

test_that("incidence withholds the result when persons without the outcome are few", {
  h <- audit_handle(); on.exit(cleanup_handle(h))
  withr::with_options(list(nfilter.tab = 3, nfilter.subset = 3), {
    scope <- audit_incidence_fixture(h, with_outcome = 39L)   # 1 person without
    expect_equal(nrow(audit_incidence(h, scope)), 0L)
    scope <- audit_incidence_fixture(h, with_outcome = 37L)   # 3 persons without
    released <- audit_incidence(h, scope)
    expect_equal(nrow(released), 1L)
    expect_equal(released$persons_at_risk, 40)
    expect_equal(released$person_outcomes, 37)
  })
})

test_that("a share of persons needs its complement; a rate does not", {
  withr::with_options(list(nfilter.tab = 3), {
    share <- function(num, den) data.frame(num = num, den = den, ratio = NA_real_)
    expect_equal(nrow(.omopAnalysisReconcileRatio(share(39, 40), "num", "den", "ratio")), 0L)
    expect_equal(nrow(.omopAnalysisReconcileRatio(share(c(10, 39), c(20, 40)), "num", "den", "ratio")), 0L)
    kept <- .omopAnalysisReconcileRatio(share(37, 40), "num", "den", "ratio")
    expect_equal(kept$ratio, 37 / 40)
    expect_equal(nrow(.omopAnalysisReconcileRatio(share(40, 40), "num", "den", "ratio")), 1L)
    rate <- .omopAnalysisReconcileRatio(data.frame(num = 45, den = 40, ratio = NA_real_),
                                        "num", "den", "ratio", complement = FALSE)
    expect_equal(rate$ratio, 45 / 40)
  })
})

test_that("site-produced incidence results need supported persons without the outcome", {
  withr::with_options(list(nfilter.tab = 3, nfilter.subset = 3), {
    result <- function(at_risk, with_outcome) data.frame(
      target_cohort_definition_id = 1, outcome_id = 2, persons_at_risk = at_risk,
      person_outcomes = with_outcome, outcomes = with_outcome)
    gate <- function(df) .ohdsiPersonGate(df, "cohort_incidence",
      c("persons_at_risk", "person_outcomes", "outcomes"), table_name = "incidence_summary")
    expect_equal(nrow(gate(result(40, 39))), 0L)
    expect_equal(nrow(gate(result(40, 37))), 1L)
  })
})

test_that("fitted models obey dsBase's nfilter.glm saturation rule", {
  withr::with_options(list(nfilter.glm = 0.33), {
    expect_false(.omopModelWithinGlmLimit(2L, 6L))   # 2 > 0.33 * 6
    expect_true(.omopModelWithinGlmLimit(2L, 7L))
    expect_false(.omopModelWithinGlmLimit(1L, 0L))
    expect_null(.omopModelAdmitBinaryDesign(matrix(c(0, 1), ncol = 1L)))   # intercept > 0.66
  })
  withr::with_options(list(nfilter.glm = 0.01), expect_false(.omopModelWithinGlmLimit(2L, 40L)))
  arms <- function(n) data.frame(arm = rep(c(1L, 0L), each = n),
    tar_days = rep(c(100, 200), length.out = 2L * n), event = rep(c(1L, 0L, 1L), length.out = 2L * n))
  withr::with_options(list(nfilter.glm = 0.33), {
    small <- .omopCmEffectFit(arms(3L), "poisson")   # six rows, two parameters
    expect_true(is.na(small$log_estimate))
    large <- .omopCmEffectFit(arms(20L), "poisson")
    expect_true(is.finite(large$log_estimate))
  })
  withr::with_options(list(nfilter.glm = 0.01), {
    expect_true(is.na(.omopCmEffectFit(arms(20L), "poisson")$log_estimate))   # 2 > 0.4
  })
  sub <- function(n) data.frame(events = rep(c(1, 0, 2), length.out = n), person_days = 100)
  withr::with_options(list(nfilter.glm = 0.33), {
    expect_true(is.na(.omopCmFitSubgroupEffect(sub(3L), sub(3L), "poisson")$log_estimate))
    expect_true(is.finite(.omopCmFitSubgroupEffect(sub(20L), sub(20L), "poisson")$log_estimate))
  })
  sccs <- data.frame(case_id = rep(1:2, each = 2L), exposed = rep(0:1, 2L),
                     events = c(1, 2, 0, 1), person_time = c(100, 50, 100, 50))
  withr::with_options(list(nfilter.glm = 0.2), {
    expect_true(is.na(.omopSccsIrrFit(sccs)$log_irr))   # 1 > 0.2 * 4
  })
})

test_that("dated histogram cells are calendar months or coarser", {
  policy <- list(max_levels = 100L)
  ok <- .omopSummaryBreaks(c("2020-01-01", "2020-02-01", "2021-01-01"), "date", policy)
  expect_equal(ok$public, c("2020-01-01", "2020-02-01", "2021-01-01"))
  expect_error(.omopSummaryBreaks(c("2020-01-01", "2020-01-02"), "date", policy),
               "first day of a calendar month")
  expect_error(.omopSummaryBreaks(c("2020-01-15", "2020-02-15"), "date", policy),
               "first day of a calendar month")
  expect_silent(.omopSummaryBreaks(c("2020-01-01T00:00:00Z", "2020-02-01T00:00:00Z"),
                                   "datetime_utc", policy))
  expect_error(.omopSummaryBreaks(c("2020-01-01T00:00:00Z", "2020-01-01T00:00:01Z"),
                                  "datetime_utc", policy), "first day of a calendar month")
  withr::with_options(list(nfilter.tab = 0, nfilter.subset = 0), {
    expect_error(.omopSummaryBreaks(c("2020-03-01", "2020-03-02"), "date", policy),
                 "first day of a calendar month")
  })
})
