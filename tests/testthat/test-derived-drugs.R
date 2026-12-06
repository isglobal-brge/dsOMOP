.derivedDrugFixture <- function() {
  list(
    exposures = data.frame(person_id = c(1L, 1L, 1L, 2L), drug_concept_id = c(101L, 101L, 102L, 103L),
      drug_exposure_start_date = as.Date(c("2020-01-01", "2020-01-06", "2020-01-01", "2020-01-01")),
      drug_exposure_end_date = as.Date(c("2020-01-10", "2020-01-15", NA, "2020-01-04")),
      quantity = c(20, 10, 2, 10), days_supply = c(10, 10, 5, 4), route_concept_id = 1L),
    strengths = data.frame(drug_concept_id = 101:103, ingredient_concept_id = c(11L, 12L, 13L),
      amount_value = c(.5, NA, NA), amount_unit_concept_id = c(2L, NA, NA),
      numerator_value = c(NA, 1250, 2), numerator_unit_concept_id = c(NA, 1L, 1L),
      denominator_value = c(NA, 5, NA), denominator_unit_concept_id = c(NA, 3L, 1L)),
    units = data.frame(concept_id = 1:3, concept_code = c("mg", "g", "mL")))
}

test_that("doses normalize mass, quantified packs and denominator units", {
  expect_equal(.derivedUnits(c("kg", "ug", "L", "IU", "mol"))$scale, c(1e6, .001, 1000, 1, 1000))
  expect_equal(.derivedUnits(c("kg", "ug", "L", "IU", "mol"))$unit, c("mg", "mg", "mL", "IU", "mmol"))
  f <- .derivedDrugFixture()
  # Synthetic DDD, deliberately unrelated to any index value.
  ref <- data.frame(ingredient_concept_id = 11L, route_concept_id = 1L, ddd = .75, unit = "g")
  z <- .derivedDose(f$exposures, f$strengths, f$units, ddd_reference = ref)
  expect_equal(z$cumulative_dose, c(15000, 2500, 20000))
  expect_equal(z$exposed_days, c(15, 5, 4))
  expect_equal(z$average_daily_dose, c(1000, 500, 5000))
  expect_equal(z$cumulative_ddd, c(20, NA, NA))
  expect_equal(z$average_daily_ddd, c(20 / 15, NA, NA))
  clipped <- .derivedDose(f$exposures, f$strengths, f$units,
                         start_date = "2020-01-06", end_date = "2020-01-10")
  expect_equal(clipped$cumulative_dose, 7500)
  expect_equal(clipped$average_daily_dose, 1500)
  # Explicit quantity in mL changes quantified pack interpretation: 2 mL of 1250mg/5mL.
  liquid <- .derivedDose(f$exposures[3, ], f$strengths, f$units, quantity_unit = "mL")
  expect_equal(liquid$cumulative_dose, 500)
})

test_that("unknown and ambiguous strengths are not silently omitted", {
  f <- .derivedDrugFixture()
  f$exposures$quantity[1] <- NA
  z <- .derivedDose(f$exposures, f$strengths, f$units)
  expect_true(is.na(z$cumulative_dose[1]))
  f <- .derivedDrugFixture()
  s <- rbind(f$strengths, f$strengths[1, ]); s$amount_value[4] <- 1
  expect_true(is.na(.derivedDose(f$exposures, s, f$units)$cumulative_dose[1]))
  expect_error(.derivedDddReference(data.frame(ingredient_concept_id = 1, route_concept_id = 1,
    ddd = -1, unit = "mg")), "positive")
  f$exposures$route_concept_id <- 2L
  ref <- data.frame(ingredient_concept_id = 11L, route_concept_id = 1L, ddd = 1, unit = "mg")
  expect_true(all(is.na(.derivedDose(f$exposures, f$strengths, f$units, ddd_reference = ref)$cumulative_ddd)))
})

test_that("polypharmacy counts distinct treatments including zeros and carry-in", {
  f <- .derivedDrugFixture()
  x <- f$exposures[rep(1, 16), ]; x$person_id <- c(rep(1, 6), rep(2, 10))
  x$drug_concept_id <- c(1:5, 1, 1:10)
  map <- data.frame(descendant_concept_id = 1:10, group_id = 1:10)
  z <- .derivedPolypharmacy(x, rbind(map, map), 1:3, "2020-01-05", "2020-01-06")
  expect_equal(z$n_treatments, c(5, 10, 0))
  expect_equal(as.character(z$polypharmacy), c("5-9", "10+", "0-4"))
  map$group_id <- rep(1:2, 5)
  expect_equal(.derivedPolypharmacy(x, map, 1:3)$n_treatments, c(2, 2, 0))
})

test_that("pathways retain overlaps, uncovered gaps and recurring treatment", {
  f <- .derivedDrugFixture()
  x <- f$exposures[rep(1, 4), ]
  x$drug_concept_id <- c(101, 102, 101, 101)
  x$drug_exposure_start_date <- as.Date("2020-01-01") + c(0, 2, 7, 8)
  x$drug_exposure_end_date <- as.Date("2020-01-01") + c(4, 5, 9, 8)
  map <- data.frame(descendant_concept_id = c(101, 102), group_id = c(11, 12))
  expect_equal(unname(.derivedPathSequences(x, map)), "11 > 11+12 > 12 > gap > 11")
  expect_equal(unname(.derivedPathSequences(x, map, gap_days = 2L)), "11 > 11+12 > 11")
  withr::local_options(list(nfilter.tab = 5))
  counts <- .derivedPathCounts(c(rep("common", 5), rep("rare_a", 3), rep("rare_b", 2)))
  expect_equal(nrow(counts), 0L)
  admitted <- .derivedPathCounts(c(rep("common", 7), rep("second", 5)))
  expect_equal(admitted$pathway, c("common", "second"))
  expect_equal(admitted$person_count, c(7, 5))
  expect_false(any(grepl("rare", unlist(counts))))
  expect_equal(nrow(.derivedPathCounts(c("one", "two"))), 0L)
})
