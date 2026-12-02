# R11 fixtures use the exported endpoint, production fingerprints, complete
# public domains and exact sampler. Each crossed grid has a separate default
# file; its root is freshly released for the original margin comparison.

.r11_incidence_views <- function() {
  dimensions <- expand.grid(gender = 0:1, age = 0:1, year = 0:1,
                             KEEP.OUT.ATTRS = FALSE)
  gender_labels <- .dsomopToolsGenders()$gender_name
  year_labels <- c("before 1970", as.character(1970:2026), "unknown")
  views <- list()
  for (i in seq_len(nrow(dimensions))) {
    d <- dimensions[i, ]
    for (band in if (d$age == 1L) c(5L, 10L, 20L) else 10L) {
      labels <- list()
      if (d$gender == 1L) labels$gender <- gender_labels
      if (d$age == 1L) labels$age <- c(as.character(seq(0L, 110L, by = band)),
                                       "unknown")
      if (d$year == 1L) labels$year <- year_labels
      strata <- if (length(labels)) {
        do.call(paste, c(expand.grid(labels, KEEP.OUT.ATTRS = FALSE,
                                      stringsAsFactors = FALSE), sep = "|"))
      } else "all"
      views[[length(views) + 1L]] <- list(
        params = list(outcome_concept_id = "4000002",
                      strat_by_gender = as.character(d$gender),
                      strat_by_age = as.character(d$age),
                      strat_by_year = as.character(d$year),
                      age_band_years = as.character(band)),
        strata = strata)
    }
  }
  views
}

.r11_temp_objects <- function(h) DBI::dbGetQuery(h$conn,
  "SELECT name, type FROM sqlite_temp_master ORDER BY name, type")

.r11_incidence_fixture <- function(n, .local_envir = parent.frame()) {
  .release_state(.local_envir = .local_envir)
  h <- create_test_handle(n_persons = 24)
  withr::defer(cleanup_handle(h), envir = .local_envir)
  assign("handle_r11_incidence", h, envir = .dsomop_env)
  withr::defer(rm(list = "handle_r11_incidence", envir = .dsomop_env),
              envir = .local_envir)
  .release_dated_cohort(h, "r11_parent", 1:24, "2021-01-01", "2022-01-01")
  before_parent <- DBI::dbReadTable(h$conn, "r11_parent")
  before_temps <- h$temp_tables
  before_objects <- .r11_temp_objects(h)
  DBI::dbExecute(h$conn, "DELETE FROM observation_period")
  if (n > 0L) {
    DBI::dbWriteTable(h$conn, "observation_period", data.frame(
      observation_period_id = seq_len(n), person_id = seq_len(n),
      observation_period_start_date = "2020-01-01",
      observation_period_end_date = "2024-12-31",
      period_type_concept_id = 44814724L), append = TRUE)
  }
  list(h = h, before_parent = before_parent, before_temps = before_temps,
       before_objects = before_objects)
}

.r11_check_incidence_views <- function(n, view_ids) {
  f <- .r11_incidence_fixture(n)
  h <- f$h
  fields <- c("persons_at_risk", "person_days", "outcomes", "person_outcomes")
  columns <- c("stratum", fields, "proportion", "rate")
  views <- .r11_incidence_views()
  root_values <- NULL
  root_component <- NULL
  for (i in unique(c(1L, view_ids))) {
    view <- views[[i]]
    info <- paste("eligible people", n, "view", i)
    answer <- suppressWarnings(suppressMessages(omopAnalysisRunDS(
      "r11_incidence", "dsomop:incidence.rate", view$params, "r11_parent")))
    expect_s3_class(answer, "data.frame")
    expect_identical(names(answer), columns, info = info)
    # Every public cell survives, including the unknown/tail strata, with
    # no eligible-cell emptiness or subthreshold support gate.
    expect_identical(answer$stratum, view$strata, info = info)
    expect_true(all(is.finite(as.matrix(answer[fields]))), info = info)
    expect_true(all(as.matrix(answer[fields]) >= 0), info = info)
    label <- attr(answer, "dsomop_protection")
    expect_identical(label$protection, "realised_sticky", info = info)
    owner <- attr(answer, "dsomop_release")$owners[[1L]]
    expect_equal(length(owner$components), nrow(answer), info = info)
    if (i == 1L) {
      root_values <- vapply(answer[fields], sum, numeric(1L))
      root_component <- owner$hierarchy_nodes$root
    } else {
      expect_equal(vapply(answer[fields], sum, numeric(1L)), root_values,
                   tolerance = 1e-6, info = info)
      expect_identical(owner$hierarchy_nodes$root, root_component, info = info)
    }
    expect_null(h$read_snapshot)
    expect_identical(h$temp_tables, f$before_temps, info = info)
    expect_identical(.r11_temp_objects(h), f$before_objects, info = info)
    expect_identical(DBI::dbReadTable(h$conn, "r11_parent"), f$before_parent,
                     info = info)
  }
}
