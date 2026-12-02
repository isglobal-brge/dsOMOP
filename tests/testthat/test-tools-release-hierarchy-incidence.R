# Non-crossed incidence margins and age coarsenings. The two crossed views
# run in their own default files, using exactly the same 1,200-person fixture.
local({
  fixture <- .h_incidence_fixture(c("all", "g", "a10", "a20", "a5", "ga", "y", "gy"))

  test_that("every non-crossed incidence view is post-processing of one tree", {
    v <- fixture()
    .h_check_root(v$all, v[c("g", "a10", "a20", "a5", "ga", "y", "gy")])
    .h_check_margins(v$g, v$ga, 1L)
    .h_check_margins(v$g, v$gy, 1L)
    .h_check_margins(v$y, v$gy, 2L)
    .h_check_coarsening(v$a5, v$a10, 10L)
    .h_check_coarsening(v$a5, v$a20, 20L)
    .h_check_coarsening(v$a10, v$a20, 20L)
    for (view in v[c("g", "a10", "ga", "gy")]) {
      expect_true(all(view$person_outcomes <= view$persons_at_risk + 1e-9))
      expect_true(all(view$person_days <= view$persons_at_risk * 3650 + 1e-6))
      expect_true(all(view$outcomes >= view$person_outcomes - 1e-9))
      expect_true(all(view$outcomes <= 10 * view$person_outcomes + 1e-9))
    }
    for (view in v[c("all", "g", "a10", "a20", "a5", "ga", "y", "gy")]) {
      expect_true(all(unlist(view[.h_fields]) >= 0))
    }
  })

  test_that("equal contribution maps replay through any cohort name", {
    v <- fixture()
    .release_dated_cohort(v$h, "hier_inc_twin", seq_len(900L),
                          start = "2021-01-01", end = "2023-12-31")
    b <- .release_run(v$h, "dsomop:incidence.rate", list(
      outcome_concept_id = "4000002", tar_end_offset = "365",
      strat_by_gender = "1", strat_by_age = "1"), scope = "hier_inc_twin")
    expect_identical(.release_values(v$ga), .release_values(b))
  })
})
