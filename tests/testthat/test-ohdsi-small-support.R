# Regression tests for whole-table suppression and rigid physical-table closures.
ss_opts <- function(...) utils::modifyList(list(nfilter.subset = 3, nfilter.tab = 3), list(...))

test_that("physical fitted-model tables refuse every projection and permissive option", {
  h <- create_test_handle(); on.exit(cleanup_handle(h))
  .buildBlueprint(h)
  withr::local_options(ss_opts(nfilter.subset = 0, nfilter.tab = 0,
    dsomop.query_strict = FALSE))
  for (table in c("sccs_result", "sccs_sccs_result", "cm_result", "plp_performances"))
    for (columns in list(NULL, "rr", "auc", "outcome_subjects"))
      expect_error(.ohdsiGetResults(h, table, columns = columns), "closed")
})

# --- G-05: cohort overlap -------------------------------------------------------------

ss_overlap_handle <- function(n_persons = 200) {
  h <- create_test_handle(n_persons = n_persons)
  .buildBlueprint(h)
  suppressWarnings(.omopAnalysisRegistry(h))
  h
}

ss_temp_cohort <- function(h, name, ids, start = "2020-01-01",
                           end = "2023-12-31") {
  DBI::dbExecute(h$conn, sprintf(paste(
    "CREATE TEMP TABLE %s AS SELECT person_id AS subject_id,",
    "'%s' AS cohort_start_date, '%s' AS cohort_end_date",
    "FROM person WHERE person_id IN (%s)"),
    name, start, end, paste(ids, collapse = ",")))
  register_test_temp(h, name)
  name
}

test_that("G-05: a small overlap withholds every region and marginal", {
  h <- ss_overlap_handle(); on.exit(cleanup_handle(h))
  withr::local_options(ss_opts())
  a <- ss_temp_cohort(h, "ss_ov_a", 1:56)
  b <- ss_temp_cohort(h, "ss_ov_b", c(55:56, 57:110))
  r <- .omopAnalysisRun(h, "dsomop:cohortdx.cohort_overlap", scope = list(a, b))
  expect_equal(nrow(r), 0L)
})


test_that("G-05: overlap edge cases 0/1/2, permutations and full support", {
  h <- ss_overlap_handle()
  on.exit(cleanup_handle(h))
  withr::with_options(ss_opts(), {
    run <- function(a_ids, b_ids, tag) {
      a <- ss_temp_cohort(h, paste0("ss_e_a_", tag), a_ids)
      b <- ss_temp_cohort(h, paste0("ss_e_b_", tag), b_ids)
      .omopAnalysisRun(h, "dsomop:cohortdx.cohort_overlap", scope = list(a, b))
    }
    for (k in 0:2) {
      shared <- seq_len(k)
      r <- run(c(shared, 101:120), c(shared, 121:140), paste0("k", k))
      if (k == 0L) {
        expect_setequal(r$category, c("both", "a_only", "b_only"))
        expect_equal(r$n[match("both", r$category)], 0)
      } else expect_equal(nrow(r), 0L)
      expect_false("either" %in% r$category)
    }
    # Swapping the arms swaps the one-sided regions, nothing else.
    r1 <- run(c(1:30), c(21:50, 151:155), "p1")
    r2 <- run(c(21:50, 151:155), c(1:30), "p2")
    g1 <- stats::setNames(r1$n, r1$category)
    g2 <- stats::setNames(r2$n, r2$category)
    expect_equal(g1[["a_only"]], g2[["b_only"]])
    expect_equal(g1[["b_only"]], g2[["a_only"]])
    expect_equal(g1[["both"]], g2[["both"]])
    # All three regions supported: exactly three disjoint rows, no union.
    r <- run(1:40, 21:60, "full")
    expect_setequal(r$category, c("both", "a_only", "b_only"))
    expect_true(all(r$n == floor(r$n)))
  })
})

# --- G-05: MDRR ----------------------------------------------------------------------

ss_mdrr_handle <- function(target_cases, comparator_cases,
                           events_per_case = 1L) {
  h <- ss_overlap_handle(n_persons = 200)
  DBI::dbExecute(h$conn,
                 "DELETE FROM condition_occurrence WHERE condition_concept_id = 4000002")
  ss_temp_cohort(h, "ss_m_t", 1:100)
  ss_temp_cohort(h, "ss_m_c", 101:200)
  id <- 900000L
  for (person in c(target_cases, comparator_cases)) {
    for (k in seq_len(events_per_case)) {
      id <- id + 1L
      day <- sprintf("2021-03-%02d", k)
      DBI::dbExecute(h$conn, sprintf(paste(
        "INSERT INTO condition_occurrence (condition_occurrence_id, person_id,",
        "condition_concept_id, condition_start_date, condition_end_date,",
        "condition_type_concept_id) VALUES (%d, %d, 4000002, '%s', '%s',",
        "44818518)"), id, person, day, day))
    }
  }
  h
}

ss_mdrr_formula <- function(D, td, cd, alpha = 0.05, power = 0.8) {
  p <- td / (td + cd)
  exp((stats::qnorm(1 - alpha / 2) + stats::qnorm(power)) *
        sqrt(1 / (D * p * (1 - p))))
}

ss_mdrr_params <- list(outcome_concept_id = "4000002")

test_that("G-05: an arm with 2 outcome persons leaves no MDRR behind", {
  h <- ss_mdrr_handle(1:13, c(150, 160))
  on.exit(cleanup_handle(h))
  withr::with_options(ss_opts(), {
    for (id in c("dsomop:cm.mdrr", "dsomop:ohdsi.cohort_method.cm_result")) {
      r <- .omopAnalysisRun(h, id, ss_mdrr_params,
                            scope = list("ss_m_t", "ss_m_c"))
      # The comparator arm (2 outcome persons) is suppressed...
      expect_equal(nrow(r), 0L, info = id)
      # ...and the surviving target row no longer carries an MDRR built from
      # the total (which bounded the hidden arm to 1-2 outcome persons).
      expect_true(all(is.na(r$mdrr)), info = id)
    }
    diag <- .omopAnalysisRun(h, "dsomop:cm.diagnostics_summary",
                             ss_mdrr_params, scope = list("ss_m_t", "ss_m_c"))
    expect_equal(nrow(diag), 1L)
    expect_true(is.na(diag$mdrr))
  })
})

test_that("G-05: recurrent events of 2 comparator persons give no MDRR", {
  h <- ss_mdrr_handle(1:13, c(150, 160), events_per_case = 10L)
  on.exit(cleanup_handle(h))
  withr::with_options(ss_opts(), {
    r <- .omopAnalysisRun(h, "dsomop:cm.mdrr", ss_mdrr_params,
                          scope = list("ss_m_t", "ss_m_c"))
    expect_equal(nrow(r), 0L)
    expect_true(all(is.na(r$mdrr)))
  })
})


test_that("G-05: each arm's bases are checked separately", {
  withr::local_options(ss_opts())
  arm <- function(persons = 100, person_days = 145900, outcomes = 13,
                  outcome_persons = 13) {
    list(persons = persons, person_days = person_days, outcomes = outcomes,
         outcome_persons = outcome_persons)
  }
  ok <- .omopCmReleasableArmStats(arm())
  expect_true(ok$releasable)
  expect_equal(c(ok$persons, ok$person_days, ok$outcomes), c(100, 145900, 13))
  for (bad in list(arm(persons = 2), arm(person_days = NA), arm(person_days = 0),
                   arm(person_days = 2), arm(outcomes = NA),
                   arm(outcome_persons = 2), arm(outcome_persons = NA),
                   arm(persons = Inf), arm(outcomes = -1), list())) {
    stats <- .omopCmReleasableArmStats(bad)
    expect_false(stats$releasable)
    expect_true(all(is.na(c(stats$persons, stats$person_days,
                            stats$outcomes))))
  }
  expect_true(is.na(.omopCmReleasedMdrr(arm(), arm(outcome_persons = 2))))
  expect_true(is.na(.omopCmReleasedMdrr(arm(), arm(outcomes = 1,
                                                   outcome_persons = 1))))
  expect_true(is.na(.omopCmReleasedMdrr(arm(), arm(outcomes = 0,
                                                   outcome_persons = 0))))
  expect_true(is.na(.omopCmReleasedMdrr(arm(persons = 1), arm())))
  expect_equal(.omopCmReleasedMdrr(arm(), arm(outcomes = 7, outcome_persons = 7)),
               ss_mdrr_formula(20, 145900, 145900))
  # A small arm population under a custodian subset threshold above
  # nfilter.tab fails the MDRR although its row may still clear nfilter.tab.
  withr::local_options(list(nfilter.subset = 5))
  expect_false(.omopCmReleasableArmStats(arm(persons = 4))$releasable)
})
