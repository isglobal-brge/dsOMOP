# Keep the complete public age x year domain and its two signed/displayed
# margin comparisons in one bounded default test file.
local({
  fixture <- .h_incidence_fixture(c("all", "a10", "y", "ay"))

  test_that("the age-year incidence view reconciles to both parent margins", {
    v <- fixture()
    .h_check_root(v$all, list(v$ay))
    .h_check_margins(v$a10, v$ay, 1L)
    .h_check_margins(v$y, v$ay, 2L)
    expect_true(all(unlist(v$ay[.h_fields]) >= 0))
  })
})
