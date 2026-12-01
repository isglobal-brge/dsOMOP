# Hand-computed examples of the HIP outcome/gestation stages. All rows here are
# synthetic, private kernel inputs; no aggregate gate is exercised by these.
hip_defs <- function() {
  data.frame(concept_id = 1:9,
    category = c("LB", "SB", "ECT", "AB", "SA", "DELIV", "PREG", "PREG", "PREG"),
    gest_value = c(rep(NA_real_, 6L), 30, 10, 12))
}

hip_events <- function(concepts, days, persons = 1L, values = NA_real_) {
  data.frame(person_id = persons, concept_id = concepts,
             event_date = as.Date("2020-01-01") + days, value_as_number = values)
}

test_that("HIP pins all reference categories and published Matcho durations", {
  concepts <- .derivedPregnancyConcepts()
  expect_equal(nrow(concepts), 1551L)
  expect_false(anyDuplicated(concepts$concept_id) > 0)
  expect_setequal(unique(concepts$category), c("LB", "SB", "ECT", "AB", "SA", "DELIV", "PREG"))
  expect_equal(concepts$gest_value[match(4337360L, concepts$concept_id)], 1)
  expect_type(concepts$concept_id, "integer")
  expect_true(all(c(37018878L, 40480278L) %in% concepts$concept_id))
  expect_equal(nrow(.derivedPregnancyReference("outcome_limits")), 36L)
  x <- .derivedPregnancyEpisodes(hip_events(1:6, rep(500, 6), 1:6), concepts = hip_defs())
  expect_equal(as.numeric(x$episode_end - x$episode_start), c(308, 308, 84, 168, 139, 308))
  expect_equal(x$outcome, c("LB", "SB", "ECT", "AB", "SA", "DELIV"))
})

test_that("HIP uses gestational weeks to infer a known pregnancy start", {
  # 30 weeks = 210 days at day 210; birth at day 280 implies start at day 0.
  x <- .derivedPregnancyEpisodes(hip_events(c(7, 1), c(210, 280)), concepts = hip_defs())
  expect_equal(x$episode_start, as.Date("2020-01-01"))
  expect_equal(x$episode_end, as.Date("2020-01-01") + 280)
  expect_equal(x$outcome, "LB")
  # Numeric GA measurements use the value; non-GA outcome values do not.
  defs <- rbind(hip_defs(), data.frame(concept_id = 3048230L, category = "PREG", gest_value = NA_real_))
  measured <- .derivedPregnancyEpisodes(
    hip_events(c(3048230L, 1), c(210, 280), values = c(30, 15)), concepts = defs)
  expect_equal(measured, x)
  outcome_only <- .derivedPregnancyEpisodes(hip_events(1, 280, values = 30), concepts = defs)
  expect_equal(as.numeric(outcome_only$episode_end - outcome_only$episode_start), 308)
  invalid_ga <- .derivedPregnancyEpisodes(
    hip_events(c(3048230L, 1), c(210, 280), values = c(45, NA)), concepts = defs)
  expect_equal(invalid_ga, outcome_only)
})

test_that("HIP resolves hierarchy and earlier delivery dates", {
  same_day <- .derivedPregnancyEpisodes(hip_events(1:6, rep(280, 6)), concepts = hip_defs())
  expect_equal(same_day$outcome, "LB")
  delivery <- .derivedPregnancyEpisodes(hip_events(c(6, 1), c(275, 280)), concepts = hip_defs())
  expect_equal(delivery$outcome, "LB")
  expect_equal(delivery$episode_end, as.Date("2020-01-01") + 275)
  abortion <- .derivedPregnancyEpisodes(hip_events(c(5, 4), c(100, 100)), concepts = hip_defs())
  expect_equal(abortion$outcome, "AB") # lower concept ID resolves AB/SA ties
})

test_that("HIP spacing uses preceding visits and directional outcome limits", {
  # 300 and 480 are suppressed: their preceding LB visit gaps are 20 and 180.
  # 662 remains: it is 182 days after the preceding recorded LB visit.
  x <- .derivedPregnancyEpisodes(hip_events(rep(1, 4), c(280, 300, 480, 662)), concepts = hip_defs())
  expect_equal(x$episode_end, as.Date("2020-01-01") + c(280, 662))
  # A miscarriage at 70 followed 182 days later by LB is retained; overlapping
  # default starts move the second start to SA end + 14 = day 84.
  y <- .derivedPregnancyEpisodes(hip_events(c(5, 1), c(70, 252)), concepts = hip_defs())
  expect_equal(y$outcome, c("SA", "LB"))
  expect_equal(y$episode_start, as.Date("2020-01-01") + c(-69, 84))
  expect_equal(y$episode_id, 1:2)
  # In the opposite direction, LB -> SA needs only 70 days.
  z <- .derivedPregnancyEpisodes(hip_events(c(1, 5), c(280, 350)), concepts = hip_defs())
  expect_equal(z$outcome, c("LB", "SA"))
  expect_equal(z$episode_start[2], as.Date("2020-01-01") + 308)
})

test_that("HIP keeps gestation-only episodes optional and splits trajectories", {
  events <- hip_events(c(8, 9, 8), c(70, 84, 200))
  expect_equal(nrow(.derivedPregnancyEpisodes(events, concepts = hip_defs())), 0L)
  x <- .derivedPregnancyEpisodes(events, concepts = hip_defs(), include_gestation_only = TRUE)
  expect_equal(x$outcome, rep("PREG", 2))
  expect_equal(x$episode_start, as.Date("2020-01-01") + c(0, 130))
  expect_equal(x$episode_end, as.Date("2020-01-01") + c(84, 200))
  # Increasing gestation can also split: elapsed 130 exceeds 2 weeks + 28 days.
  y <- .derivedPregnancyEpisodes(hip_events(c(8, 9), c(70, 200)), concepts = hip_defs(),
                                include_gestation_only = TRUE)
  expect_equal(y$episode_start, as.Date("2020-01-01") + c(0, 116))
  # A subsequent gestation episode overlaps the preceding PREG and replaces it.
  z <- .derivedPregnancyEpisodes(hip_events(c(8, 9), c(70, 140)), concepts = hip_defs(),
                                include_gestation_only = TRUE)
  expect_equal(z$episode_start, as.Date("2020-01-01") + 56)
  expect_equal(z$episode_end, as.Date("2020-01-01") + 140)
})

test_that("HIP demotes anchors inconsistent with gestational evidence", {
  # 10 weeks at day 70 plus live birth at day 100 is below the LB minimum 161.
  short <- .derivedPregnancyEpisodes(hip_events(c(8, 1), c(70, 100)), concepts = hip_defs())
  expect_equal(short$outcome, "PREG")
  expect_equal(short$episode_start, as.Date("2020-01-01"))
  expect_equal(short$episode_end, as.Date("2020-01-01") + 70)
  # Start at day 0 and delivery at 400 exceeds the maximum 308 days.
  long <- .derivedPregnancyEpisodes(hip_events(c(7, 1), c(210, 400)), concepts = hip_defs())
  expect_equal(long$outcome, "PREG")
  expect_equal(long$episode_end, as.Date("2020-01-01") + 210)
  # Gestation evidence more than 28 days after the outcome removes the outcome.
  future <- .derivedPregnancyEpisodes(hip_events(c(1, 7), c(280, 310)), concepts = hip_defs())
  expect_equal(future$outcome, "PREG")
  expect_equal(future$episode_end, as.Date("2020-01-01") + 310)
})

test_that("HIP retains a later outcome without gestation evidence in its window", {
  events <- hip_events(c(7, 1, 1), c(210, 280, 1000))
  x <- .derivedPregnancyEpisodes(events, concepts = hip_defs())
  expect_equal(x$episode_end, as.Date("2020-01-01") + c(280, 1000))
  expect_equal(x$episode_start, as.Date("2020-01-01") + c(0, 692))
  expect_equal(x, .derivedPregnancyEpisodes(events[c(3, 1, 2), ], concepts = hip_defs()))
  # Overlapping gestation/outcome candidates have deterministic tie handling.
  ambiguous <- hip_events(c(8, 9, 1), c(70, 140, 280))
  expect_equal(.derivedPregnancyEpisodes(ambiguous, concepts = hip_defs()),
               .derivedPregnancyEpisodes(ambiguous[3:1, ], concepts = hip_defs()))
})

test_that("HIP demographics follow the maintained initialization", {
  persons <- data.frame(person_id = 1:5, gender_concept_id = c(8532, 8507, 8532, 8532, 8532),
                        year_of_birth = c(1990, 1990, 2010, 1960, NA),
                        month_of_birth = NA_integer_, day_of_birth = NA_integer_)
  x <- .derivedPregnancyEpisodes(hip_events(rep(1, 5), rep(280, 5), 1:5),
                                persons = persons, concepts = hip_defs())
  expect_equal(x$person_id, 1L)
  y <- .derivedPregnancyEpisodes(hip_events(rep(1, 5), rep(280, 5), 1:5),
                                persons = persons, concepts = hip_defs(), age_bounds = c(0, 100))
  expect_equal(y$person_id, c(1L, 3L, 4L))
})

test_that("HIP ignores invalid evidence and rejects malformed contracts", {
  ev <- hip_events(c(1, 7, 99), c(280, 210, 400))
  ev$event_date[2] <- as.Date(NA)
  x <- .derivedPregnancyEpisodes(ev, concepts = hip_defs())
  expect_equal(as.numeric(x$episode_end - x$episode_start), 308)
  expect_true(all(x$episode_start <= x$episode_end))
  empty <- .derivedPregnancyEpisodes(ev[FALSE, ], concepts = hip_defs())
  expect_equal(nrow(empty), 0L)
  expect_s3_class(empty$episode_start, "Date")
  expect_error(.derivedPregnancyEpisodes(ev, concepts = hip_defs(), age_bounds = c(20, 10)), "age bounds")
  expect_error(.derivedPregnancyEpisodes(ev, concepts = hip_defs(), include_gestation_only = NA), "TRUE or FALSE")
  expect_error(.derivedPregnancyEpisodes(ev, concepts = hip_defs()[c(1, 1), ]), "definition frame")
})

test_that("the HIP CDM reader honours a private person scope and date window", {
  h <- create_test_handle(n_persons = 15)
  on.exit(cleanup_handle(h))
  DBI::dbExecute(h$conn, "UPDATE person SET gender_concept_id = 8532, year_of_birth = 1990, month_of_birth = 1, day_of_birth = 1 WHERE person_id IN (1, 2)")
  DBI::dbExecute(h$conn, "INSERT INTO condition_occurrence (condition_occurrence_id, person_id, condition_concept_id, condition_start_date) VALUES (91001, 1, 73019, '2020-10-07'), (91002, 2, 73019, '2020-10-07')")
  DBI::dbExecute(h$conn, "INSERT INTO measurement (measurement_id, person_id, measurement_concept_id, measurement_date, value_as_number) VALUES (91001, 1, 3048230, '2020-07-29', 30)")
  DBI::dbExecute(h$conn, "INSERT INTO observation (observation_id, person_id, observation_concept_id, observation_date, value_as_number) VALUES (91002, 2, 3048230, '2020-07-29', 30)")
  ctx <- list(person_set_sql = "(SELECT person_id FROM person WHERE person_id = 1)")
  params <- list(start_date = "2020-01-01", end_date = "2020-12-31", min_age = "15", max_age = "55")
  x <- .derivedPregnancyRead(h, ctx, params)
  expect_equal(x$person_id, 1L)
  expect_equal(x$episode_start_date, as.Date("2020-01-01"))
  expect_equal(x$episode_end_date, as.Date("2020-10-07"))
  expect_equal(x$outcome, "LB")
  observed <- .derivedPregnancyRead(h, list(person_set_sql = "(SELECT person_id FROM person WHERE person_id = 2)"), params)
  expect_equal(observed$episode_start_date, as.Date("2020-01-01"))
  expect_equal(observed$person_id, 2L)
  expect_equal(nrow(.derivedPregnancyRead(h, ctx, c(params, list(outcome = "SB")))), 0L)
  absent <- .derivedPregnancyRead(h, ctx, list(end_date = "2019-12-31"))
  expect_equal(nrow(absent), 0L)
  expect_error(.derivedPregnancyRead(h, ctx, list(start_date = "2021-01-01", end_date = "2020-01-01")), "must not follow")
})
