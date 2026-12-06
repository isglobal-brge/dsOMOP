test_that("attrition withholds the full sequence when a cell or a difference is small", {
  withr::local_options(list(nfilter.tab = 5L))
  entry <- .derivedCatalogEntries(NULL)[["dsomop:derived.attrition"]]
  raw <- data.frame(step = 0:4, inclusion = c("initial", paste0("inclusion_", 1:4)),
                    person_count = c(23, 12, 4, 1, 0))
  released <- .omopAnalysisGate(NULL, raw, entry)
  expect_true(all(is.na(released$person_count)))
  expect_equal(released$status, rep("suppressed", 5))
  expect_identical(released$inclusion, raw$inclusion)
  expect_identical(names(released), c("step", "inclusion", "person_count", "status"))
  expect_null(attr(released, "raw_counts"))
  raw$person_count <- c(30, 20, 10, 5, 0)
  released <- .omopAnalysisGate(NULL, raw, entry)
  expect_equal(released$person_count, raw$person_count)
  expect_true(all(released$status == "released"))
  raw$person_count <- c(30, 28, 20, 10, 0)
  expect_true(all(is.na(.omopAnalysisGate(NULL, raw, entry)$person_count)))
})

test_that("only closed native structured parameters bypass scalar sanitization", {
  entries <- .derivedCatalogEntries(NULL)
  ref <- data.frame(ingredient_concept_id = 11L, route_concept_id = 1L, ddd = 1, unit = "mg")
  expect_equal(.omopAnalysisSanitizeParams(entries[["dsomop:derived.dose"]],
    list(ddd_reference = ref))$ddd_reference, ref)
  forged <- entries[["dsomop:derived.dose"]]; forged$name <- "external:fake"
  expect_error(.omopAnalysisSanitizeParams(forged, list(ddd_reference = ref)), "scalar")
  expect_error(.omopAnalysisSanitizeParams(entries[["dsomop:derived.pathways"]],
    list(start_date = "2020-02-31")), "valid YYYY")
  expect_error(.omopAnalysisSanitizeParams(entries[["dsomop:derived.pathways"]],
    list(gap_days = 2147483648)), "max|above|<=|range")
  expect_error(.derivedAttritionSpec(list(kind = "cohort", cohort = list(), sql = "SELECT person_id")), "fields")
})
