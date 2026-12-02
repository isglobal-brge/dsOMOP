# Projection, recurrent-count, first-observation and interaction regressions.
# The complete incidence-view lattice is in the three default
# test-tools-release-hierarchy-incidence*.R files. Shared fixture helpers are
# in helper-tools-release-hierarchy.R; all original sampler coverage remains.

test_that("the bounded simplex is the exact constrained projection", {
  y <- c(3.2, -1, 0.5, 7, 2)
  x <- .dsomopReleaseBoundedSimplex(y, 6)
  expect_equal(sum(x), 6, tolerance = 1e-12)
  expect_equal(x, .dsomopReleaseSimplex(y, 6), tolerance = 1e-12)
  lo <- c(0, 0, 1, 0, 0.5)
  up <- c(2, 1, 3, 2.5, 4)
  x <- .dsomopReleaseBoundedSimplex(y, 7, lo, up)
  expect_equal(sum(x), 7, tolerance = 1e-12)
  expect_true(all(x >= lo - 1e-12 & x <= up + 1e-12))
  # KKT: free entries share one shift.
  free <- x > lo + 1e-9 & x < up - 1e-9
  expect_lte(diff(range((y - x)[free])), 1e-9)
  # Infeasible totals clamp into [sum(lower), sum(upper)].
  expect_equal(sum(.dsomopReleaseBoundedSimplex(y, 100, lo, up)), sum(up))
  expect_equal(sum(.dsomopReleaseBoundedSimplex(y, -5, lo, up)), sum(lo))
})

test_that("the transportation projection meets both displayed margins", {
  set.seed(7)
  Y <- matrix(stats::rnorm(24 * 59, 2, 40), 24, 59)
  rows <- .dsomopReleaseSimplex(stats::rnorm(24, 30, 50), 400)
  cols <- .dsomopReleaseSimplex(stats::rnorm(59, 7, 30), 400)
  X <- .dsomopReleaseTransport(Y, rows, cols)
  expect_true(all(X >= 0))
  expect_equal(rowSums(X), rows, tolerance = 1e-8)
  expect_equal(colSums(X), cols, tolerance = 1e-8)
  # A feasible target is its own projection.
  F <- outer(rows, cols) / 400
  expect_equal(.dsomopReleaseTransport(F, rows, cols), F, tolerance = 1e-8)
  # Row and column effects of the target do not change the projection.
  expect_equal(.dsomopReleaseTransport(Y + outer(seq_len(24), rep(1, 59)) +
                                         outer(rep(1, 24), seq_len(59)),
                                       rows, cols), X, tolerance = 1e-6)
})

test_that("the two-way adjustment meets consistent signed margins", {
  X <- matrix(c(1, -2, 4, 0.5, 3, -1), 2, 3)
  r <- c(5, -1)
  cc <- c(2, 1, 1)
  Z <- .dsomopReleaseReconcileTwoWay(X, r, cc)
  expect_equal(rowSums(Z), r, tolerance = 1e-12)
  expect_equal(colSums(Z), cc, tolerance = 1e-12)
})

test_that("regression B03: adding a public age dimension preserves gender margins", {
  # Exercise the same release with and without an extra public dimension.
  .release_state()
  h <- create_test_handle(n_persons = 2000)
  on.exit(cleanup_handle(h), add = TRUE)
  .release_dated_cohort(h, "regression_inc", 1:1500, start = "2021-01-01",
                        end = "2023-12-31")
  p <- list(outcome_concept_id = "4000002", tar_end_offset = "365",
            strat_by_gender = "1")
  g <- .release_run(h, "dsomop:incidence.rate", p, scope = "regression_inc")
  ga <- .release_run(h, "dsomop:incidence.rate",
                     c(p, list(strat_by_age = "1")), scope = "regression_inc")
  og <- attr(g, "dsomop_release")$owners[[1]]
  oga <- attr(ga, "dsomop_release")$owners[[1]]
  getn <- function(o) stats::setNames(
    vapply(o$components, `[[`, numeric(1), "n"),
    vapply(o$components, `[[`, character(1), "stratum"))
  ng <- getn(og)
  nga <- getn(oga)
  recombined <- vapply(names(ng), function(s) {
    sum(nga[startsWith(names(nga), paste0(s, "|"))])
  }, numeric(1))
  expect_equal(recombined, ng, tolerance = 1e-9)
  expect_equal(vapply(g$stratum, function(s) {
    sum(ga$persons_at_risk[startsWith(ga$stratum, paste0(s, "|"))])
  }, numeric(1)), stats::setNames(g$persons_at_risk, g$stratum),
  tolerance = 1e-6)
})

test_that("incidence outcomes are the capped recurrent events (first 10 per person)", {
  .release_state()
  h <- .h_incidence_handle()
  on.exit(cleanup_handle(h), add = TRUE)
  # Exact capped count of the window: min(events, 10) per person.
  exact <- vapply(seq_len(60L), function(p) min(1L + p %% 14L, 10L),
                  numeric(1L))
  # Bootstrap the exact sampler before replacing its draws for sufficiency.
  expect_true(suppressMessages(.dsomopToolsDpReady(h))$ready)
  zero <- function(...) .dsomopBigInteger(0L)
  testthat::local_mocked_bindings(.dsomopDpDiscreteLaplace = zero)
  all <- .h_run(h)
  expect_equal(all$outcomes, sum(exact))
  expect_equal(all$person_outcomes, 60)
  g <- .h_run(h, strat_by_gender = "1")
  genders <- DBI::dbGetQuery(h$conn, "SELECT person_id, gender_concept_id
                                      FROM person WHERE person_id <= 60")
  by_g <- tapply(exact[genders$person_id], genders$gender_concept_id, sum)
  male <- g$outcomes[g$stratum == "MALE"]
  female <- g$outcomes[g$stratum == "FEMALE"]
  expect_equal(c(male, female), unname(c(by_g[["8507"]], by_g[["8532"]])))
  label <- attr(all, "dsomop_protection")
  comp <- label$components[[1L]]
  expect_identical(comp$recurrent_estimand,
                   "capped recurrent outcome events (first 10 per person)")
  expect_identical(comp$recurrent_cap, 10L)
  expect_identical(comp$hierarchy, "c6-tree-gender-age5-year-v1")
  expect_true(all(c("N", "status:root", "time:root", "recurrent:root") %in%
                    names(comp$allocation_fraction)))
  expect_equal(comp$sensitivity[["recurrent:root"]], 10)
  expect_match(label$components[[1L]]$estimand, "first 10 per person")
})

test_that("first-observation strata reconcile to the root release (fixed route)", {
  .release_state()
  h <- create_test_handle(n_persons = 600)
  on.exit(cleanup_handle(h), add = TRUE)
  .h_first_obs_checks(h, NULL, "fixed_synopsis")
})

test_that("first-observation strata reconcile to the root release (realised route)", {
  .release_state()
  h <- create_test_handle(n_persons = 600)
  on.exit(cleanup_handle(h), add = TRUE)
  cohort <- .release_cohort(h, "hier_fop", 1:400)
  .h_first_obs_checks(h, cohort, "realised_sticky")
})

test_that("interaction families are partitions of the arms' own components", {
  .release_state()
  h <- create_test_handle(n_persons = 1400)
  on.exit(cleanup_handle(h), add = TRUE)
  .release_dated_cohort(h, "hier_it_t", 1:600, "2020-01-01", "2023-12-31")
  .release_dated_cohort(h, "hier_it_c", 601:1200, "2020-01-01", "2023-12-31")
  .release_add_condition(h, c(1:80, 601:640), 4000002L, "2020-06-01")
  ov <- .h_interaction(h, subgroup_kind = "overall")
  sx <- .h_interaction(h, subgroup_kind = "sex")
  coarse <- .h_interaction(h, subgroup_kind = "age", age_breaks = "40,60")
  fine <- .h_interaction(h, subgroup_kind = "age", age_breaks = "40,50,60")
  cols <- c("target_persons", "comparator_persons", "target_outcomes",
            "comparator_outcomes", "target_person_days",
            "comparator_person_days")
  for (fam in list(sx, coarse, fine)) {
    for (f in cols) {
      expect_equal(sum(fam[[f]]), ov[[f]], tolerance = 1e-6, info = f)
    }
  }
  # Different public breaks are views of the same 5-year atoms.
  for (f in cols) {
    expect_equal(coarse[[f]][coarse$subgroup_label == "age: 40-59"],
                 sum(fine[[f]][fine$subgroup_label %in%
                                 c("age: 40-49", "age: 50-59")]),
                 tolerance = 1e-6, info = f)
    for (lv in c("age: <40", "age: >=60", "age: unknown")) {
      expect_equal(coarse[[f]][coarse$subgroup_label == lv],
                   fine[[f]][fine$subgroup_label == lv], tolerance = 1e-9,
                   info = paste(lv, f))
    }
  }
  # Signed components: each family's nodes add up to the arms' components,
  # which are the overall subgroup's (and the effect estimate's) components.
  arm <- attr(ov, "dsomop_release")$owners[[1L]]$components
  owners <- attr(sx, "dsomop_release")$owners
  expect_identical(owners[[length(owners)]]$components, arm)
  for (a in 1:2) {
    expect_equal(sum(vapply(owners[1:3], function(o) o$components[[a]]$n,
                            numeric(1L))), arm[[a]]$n, tolerance = 1e-9)
    expect_equal(Reduce(`+`, lapply(owners[1:3], function(o) {
      o$components[[a]]$status
    })), arm[[a]]$status, tolerance = 1e-9)
  }
  # The overall row is the arms themselves.
  eff <- .release_run(h, "dsomop:cm.effect_estimate", list(
    outcome_concept_id = "4000002", tar_start_offset = "0",
    tar_end_offset = "365", model_type = "poisson"),
    scope = list("hier_it_t", "hier_it_c"))
  expect_equal(ov$target_persons, eff$persons[eff$arm == "target"])
})
