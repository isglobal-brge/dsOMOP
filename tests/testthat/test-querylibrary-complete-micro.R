test_that("every upstream QueryLibrary definition has an honest disclosure route", {
  entries <- dsOMOP:::.omopQueryLibraryCompleteEntries(list(target_dialect = "sqlite"))
  expect_length(entries, 201L)
  expect_identical(anyDuplicated(names(entries)), 0L)
  for (entry in entries) {
    expect_true(nzchar(entry$meta$definition), info = entry$name)
    expect_false(grepl("```sql", entry$meta$definition, fixed = TRUE), info = entry$name)
    expect_true(nzchar(entry$disclosure$class), info = entry$name)
    expect_true(nzchar(entry$disclosure$protection), info = entry$name)
    expect_true(nzchar(entry$disclosure$rationale), info = entry$name)
    expect_match(entry$meta$upstream$sha256, "^[0-9a-f]{64}$", info = entry$name)
    if (entry$meta$availability != "supported") {
      expect_error(entry$compute$fn(NULL, NULL, list()), "[Pp]repare|privately",
                   info = entry$name)
    }
  }
  expect_equal(sum(vapply(entries, function(e) {
    identical(e$meta$availability, "preparation_required")
  }, logical(1))), 18L)
  expect_equal(sum(vapply(entries, function(e) {
    identical(e$meta$availability, "private_only")
  }, logical(1))), 4L)
  expect_false(entries[["dsomop:querylibrary.DEX12"]]$disclosure$disclosive)
  expect_true(entries[["dsomop:querylibrary.CS01"]]$disclosure$disclosive)
  expect_true(entries[["dsomop:querylibrary.DER02"]]$disclosure$disclosive)
  expect_match(entries[["dsomop:querylibrary.PE08"]]$disclosure$class, "coarse")
})

test_that("reference ports read only the declared non-patient tables", {
  ports <- dsOMOP:::.omopQueryLibraryRead("querylibrary_reference_ports.json")$ports
  vocabulary <- c("concept", "concept_ancestor", "concept_relationship",
                  "concept_synonym", "relationship", "vocabulary")
  expect_length(ports, 53L)
  for (port in ports) {
    expect_true(all(unlist(port$tables) %in% vocabulary), info = port$upstream_id)
    expect_false(grepl("@(cdm|results)\\.", port$sql), info = port$upstream_id)
    expect_false(grepl("\\b(person|death|drug_exposure|care_site)\\b",
                       port$sql, ignore.case = TRUE), info = port$upstream_id)
    expect_identical(anyDuplicated(unlist(port$output_fields)), 0L,
                     info = port$upstream_id)
  }
})

test_that("reference gate refuses forged provenance and schemas", {
  entries <- dsOMOP:::.omopQueryLibraryCompleteEntries(list(target_dialect = "sqlite"))
  entry <- entries[["dsomop:querylibrary.G15"]]
  good <- data.frame(vocabulary_id = "SNOMED", concept_class_id = "Clinical Finding",
                     standard_concept = "S", num_records = 1L)
  expect_equal(dsOMOP:::.omopQueryLibraryReferenceGate(good, entry), good)
  bad <- entry
  bad$dependencies$tables <- "person"
  expect_error(dsOMOP:::.omopQueryLibraryReferenceGate(good, bad), "provenance")
  good$person_id <- 1L
  expect_error(dsOMOP:::.omopQueryLibraryReferenceGate(good, entry), "schema")
  structural <- entries[["dsomop:querylibrary.CS01"]]
  small <- data.frame(place_of_service_concept_id = 1L, places_of_service_count = 1L)
  gated <- dsOMOP:::.omopQueryLibraryReferenceGate(small, structural)
  expect_true(nrow(gated) == 0L || all(is.na(gated$places_of_service_count)))
})

test_that("new aggregate alternatives never declare row or observed-label output", {
  catalog <- dsOMOP:::.omopQueryLibraryStickyCatalog()
  extra <- catalog[catalog$redesign_scope != "bounded_aggregate", ]
  expect_equal(nrow(extra), 14L)
  expect_setequal(extra$statistic, c("categorical_histogram", "count", "numeric_histogram"))
  expect_true(all(!extra$literal_sql_authorized))
  labels <- extra[extra$redesign_scope == "public_domain_aggregate", ]
  expect_true(all(labels$record_cap_required & labels$order_by_required))
  expect_length(intersect(catalog$upstream_id, c("CO06", "DER01", "DER02", "DER04")), 0L)
})

test_that("the integrated catalogue discovers every pinned question", {
  handle <- new.env(parent = emptyenv())
  handle$target_dialect <- "sqlite"
  handle$cdm_schema <- NULL
  handle$vocab_schema <- NULL
  handle$results_schema <- NULL
  entries <- suppressWarnings(dsOMOP:::.omopAnalysisRegistry(handle))
  ours <- entries[grepl("^dsomop:querylibrary\\.", names(entries))]
  expect_length(ours, 201L)
  expect_equal(sum(vapply(ours, function(e) {
    identical(e$meta$availability, "supported")
  }, logical(1))), 197L)
  # Alias metadata retains the original target so the existing protected
  # mechanism, canonical noise identity and pooling contract remain in force.
  alias <- ours[["dsomop:querylibrary.PE11"]]
  expect_identical(alias$meta$alias_target, "dsomop:person.birth_month_distribution")
  expect_identical(alias$meta$adapter, "tools_auto")
})

test_that("automatic patient definitions state their actual metric and restrictions", {
  entries <- dsOMOP:::.omopQueryLibraryCompleteEntries(list(target_dialect = "sqlite"))
  for (id in names(dsOMOP:::.omopQueryLibraryPatientSpecs())) {
    entry <- entries[[paste0("dsomop:querylibrary.", id)]]
    text <- entry$meta$querylibrary_semantics
    expect_identical(anyDuplicated(names(entry$meta$querylibrary_variant)), 0L, info = id)
    expect_match(text, "Input table:.*Reduced metric:.*Output strata:", info = id)
    expect_match(text, if (is.null(entry$meta$querylibrary_variant$clinical_id)) "all available source history" else "clinical selection and explicit time windows", info = id)
    if (entry$meta$querylibrary_variant$metric != "records") {
      expect_match(text, "fixed public edges", info = id)
    }
  }
  expect_match(entries[["dsomop:querylibrary.CO12"]]$meta$querylibrary_semantics,
               "MAX\\(calendar year of condition_end_date\\).*latest observed end year")
  expect_match(entries[["dsomop:querylibrary.CO13"]]$meta$querylibrary_semantics,
               "MIN\\(calendar year of condition_start_date\\).*earliest observed start year")
  expect_match(entries[["dsomop:querylibrary.DEX07"]]$meta$querylibrary_semantics,
               "record count, not distinct concepts")
  expect_match(entries[["dsomop:querylibrary.DEX08"]]$meta$querylibrary_semantics,
               "COUNT\\(DISTINCT drug_concept_id\\)")
  expect_match(entries[["dsomop:querylibrary.CO25"]]$meta$querylibrary_semantics,
               "Output strata: concept_id")
})


test_that("the clinical manifest resolves executable parameters and output bins", {
  manifest <- dsOMOP:::.omopQueryLibraryRead("querylibrary_clinical_selections.json")
  entries <- dsOMOP:::.omopQueryLibraryCompleteEntries(list(target_dialect="sqlite"))
  expect_length(manifest$queries,23L)
  for (definition in manifest$queries) {
    entry <- entries[[paste0("dsomop:querylibrary.",definition$upstream_id)]]
    expect_identical(entry$meta$availability,"supported")
    expect_true(all(unlist(definition$strata) %in% entry$meta$output_fields))
    expect_equal(unlist(definition$histogram_edges),
                 dsOMOP:::.omopQueryLibraryPatientBreaks(entry$meta$querylibrary_variant))
    expect_equal(entry$params,definition$parameters)
    expect_identical(definition$source_sha256,entry$meta$upstream$sha256)
  }
})
