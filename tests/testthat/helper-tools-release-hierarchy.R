# Helpers for every default hierarchy regression file. The incidence fixtures
# share complete production endpoint answers only within their own file;
# no sampler, fingerprint, projection or endpoint is mocked or memoized.

.h_comp <- function(x, i = 1L) {
  comps <- attr(x, "dsomop_release")$owners[[i]]$components
  stats::setNames(comps, vapply(comps, `[[`, character(1L), "stratum"))
}

.h_signed <- function(x, field = "n", i = 1L, k = 1L) {
  vapply(.h_comp(x, i), function(c) as.numeric(c[[field]])[[k]], numeric(1L))
}

# Sum a child view over the cells whose key (or label) has a parent prefix,
# suffix or interior part.
.h_sum_by <- function(values, keys, parent_keys, part) {
  # Public keys have nonempty pipe-delimited parts. Split each child once;
  # values are still summed in their original order for every parent.
  groups <- vapply(strsplit(keys, "|", fixed = TRUE), function(k) {
    paste(k[part], collapse = "|")
  }, character(1L))
  vapply(parent_keys, function(p) {
    sum(values[groups == p])
  }, numeric(1L))
}

.h_incidence_handle <- function(n = 1200L) {
  h <- create_test_handle(n_persons = n)
  .release_dated_cohort(h, "hier_inc", seq_len(round(n * 0.75)),
                        start = "2021-01-01", end = "2023-12-31")
  # Recurrent outcome events: up to 14 per person inside the window.
  for (p in seq_len(60L)) {
    .release_add_condition(h, rep(p, 1L + p %% 14L), 4000002L,
                           format(as.Date("2021-02-01") + p))
  }
  h
}

.h_run <- function(h, ...) {
  .release_run(h, "dsomop:incidence.rate", c(list(
    outcome_concept_id = "4000002", tar_end_offset = "365"), list(...)),
    scope = "hier_inc")
}

.h_first_obs_checks <- function(h, scope = NULL, route) {
  run <- function(id) .release_run(h, id, scope = scope)
  a101 <- run("dsomop:achilles.101")
  a102 <- run("dsomop:achilles.102")
  expect_identical(attr(a102, "dsomop_protection")$protection, route)
  # Bands by gender add up to the root bands (displayed) ...
  expect_equal(vapply(a101$age_band, function(b) {
    sum(a102$count_value[a102$age_band == b])
  }, numeric(1L)), a101$count_value, tolerance = 1e-6)
  # ... and to the gender totals of 104.
  a104 <- run("dsomop:achilles.104")
  expect_equal(vapply(a104$gender_name, function(g) {
    sum(a102$count_value[a102$gender_name == g])
  }, numeric(1L)), stats::setNames(a104$count_value, a104$gender_name),
  tolerance = 1e-6)
  # Signed cells and moment sums reconcile to the root owner's.
  c101 <- .h_comp(a101)[[1L]]
  c102 <- .h_comp(a102)
  expect_equal(Reduce(`+`, lapply(c102, `[[`, "h")), c101$h,
               tolerance = 1e-8)
  a103 <- run("dsomop:achilles.103")
  expect_equal(sum(vapply(.h_comp(a104), `[[`, numeric(1L), "s")),
               .h_comp(a103)[[1L]]$s, tolerance = 1e-6)
  # The root owner is part of the stratified release, drawn as a root
  # request draws it.
  expect_identical(attr(a102, "dsomop_release")$owners[[2L]],
                   attr(a101, "dsomop_release")$owners[[1L]])
  a105 <- run("dsomop:achilles.105")
  a107 <- run("dsomop:achilles.107")
  expect_equal(sum(a107$count_value), a105$count_value, tolerance = 1e-6)
  expect_equal(Reduce(`+`, lapply(.h_comp(a107), `[[`, "h")),
               .h_comp(a105)[[1L]]$h, tolerance = 1e-8)
}

.h_interaction <- function(h, ...) {
  .release_run(h, "dsomop:cm.interaction_estimate", c(list(
    outcome_concept_id = "4000002", tar_start_offset = "0",
    tar_end_offset = "365", model_type = "poisson"), list(...)),
    scope = list("hier_it_t", "hier_it_c"))
}


.h_fields <- c("persons_at_risk", "person_outcomes", "person_days", "outcomes")

.h_view_params <- list(
  all = list(),
  g = list(strat_by_gender = "1"),
  a10 = list(strat_by_age = "1", age_band_years = "10"),
  a20 = list(strat_by_age = "1", age_band_years = "20"),
  a5 = list(strat_by_age = "1", age_band_years = "5"),
  ga = list(strat_by_gender = "1", strat_by_age = "1"),
  y = list(strat_by_year = "1"),
  gy = list(strat_by_gender = "1", strat_by_year = "1"),
  ay = list(strat_by_age = "1", strat_by_year = "1"),
  gay = list(strat_by_gender = "1", strat_by_age = "1", strat_by_year = "1")
)

# Lazy, file-local fixtures keep setup failures inside test_that(), and clean
# up the connection and release policy when the enclosing local() finishes.
.h_incidence_fixture <- function(views, .local_envir = parent.frame()) {
  force(.local_envir)
  fixture <- NULL
  function() {
    if (is.null(fixture)) {
      .release_state(.local_envir = .local_envir)
      h <- .h_incidence_handle()
      withr::defer(cleanup_handle(h), envir = .local_envir)
      answers <- lapply(.h_view_params[views], function(params) {
        do.call(.h_run, c(list(h), params))
      })
      fixture <<- c(list(h = h), answers)
    }
    fixture
  }
}

.h_check_root <- function(root, views) {
  for (v in views) {
    for (f in .h_fields) {
      expect_equal(sum(v[[f]]), root[[f]], tolerance = 1e-6, info = f)
    }
  }
}

.h_check_margins <- function(parent, child, part) {
  for (f in .h_fields) {
    expect_equal(.h_sum_by(child[[f]], child$stratum, parent$stratum, part),
                 stats::setNames(parent[[f]], parent$stratum),
                 tolerance = 1e-6, info = f)
  }
  # Signed components: persons, status pair, time, recurrent.
  ck <- names(.h_comp(child))
  pk <- names(.h_comp(parent))
  for (field in c("n", "time", "recurrent")) {
    expect_equal(.h_sum_by(.h_signed(child, field), ck, pk, part),
                 stats::setNames(.h_signed(parent, field), pk),
                 tolerance = 1e-6, info = field)
  }
  expect_equal(.h_sum_by(.h_signed(child, "status", k = 1L), ck, pk, part),
               stats::setNames(.h_signed(parent, "status", k = 1L), pk),
               tolerance = 1e-6, info = "events")
}

.h_check_coarsening <- function(fine, coarse, band) {
  lo <- suppressWarnings(as.integer(fine$stratum))
  key <- ifelse(is.na(lo), "unknown",
                as.character(pmin((lo %/% band) * band,
                                  max(seq(0L, 110L, by = band)))))
  for (f in .h_fields) {
    expect_equal(vapply(coarse$stratum, function(s) sum(fine[[f]][key == s]),
                        numeric(1L)),
                 stats::setNames(coarse[[f]], coarse$stratum),
                 tolerance = 1e-6, info = paste(band, f))
  }
}
