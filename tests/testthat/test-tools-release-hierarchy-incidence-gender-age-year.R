# The same full crossed request supplies margin, replay and protection-label
# assertions. The second gender request is deliberately executed afresh.
local({
  fixture <- .h_incidence_fixture(c("all", "g", "ga", "gy", "gay"))

  test_that("the gender-age-year incidence view reconciles to both parent margins", {
    v <- fixture()
    .h_check_root(v$all, list(v$gay))
    .h_check_margins(v$ga, v$gay, 1:2)
    .h_check_margins(v$gy, v$gay, c(1L, 3L))
    expect_true(all(unlist(v$gay[.h_fields]) >= 0))
  })

  test_that("the gender view's parents never move when children are requested", {
    v <- fixture()
    g2 <- .h_run(v$h, strat_by_gender = "1")
    expect_identical(.release_values(g2), .release_values(v$g))
    expect_identical(.h_comp(g2), .h_comp(v$g))
  })

  test_that("a stratified request reports the union of its drawn levels", {
    gay <- fixture()$gay
    comp <- attr(gay, "dsomop_protection")$components[[1L]]
    expect_setequal(comp$levels, c("root", "gender", "gender|age5",
                                   "gender|year", "gender|age5|year"))
    alloc <- comp$allocation_fraction
    expect_true(all(c("N_strata:gender", "N_strata:gender|age5",
                      "N_strata:gender|year", "status:gender|age5|year",
                      "recurrent:gender|age5|year") %in% names(alloc)))
    expect_false("N_strata:gender|age5|year" %in% names(alloc))
    expect_true(is.na(attr(gay, "dsomop_protection")$mechanism_epsilon))
  })
})
