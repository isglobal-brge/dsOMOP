# Disclosure regressions for 2.11.3: one Achilles analysis per request, date
# grain merged (never coarsened) across table verbs, drilldown and preview
# reference relations, and the mutation survivors of the 2.11.2 verification.

.dr2113_achilles <- function(h, rows) {
  DBI::dbExecute(h$conn, "DELETE FROM achilles_results")
  DBI::dbWriteTable(h$conn, "achilles_results", data.frame(analysis_id = rows$id,
    stratum_1 = rows$s1, stratum_2 = rows$s2 %||% NA_character_, stratum_3 = NA_character_,
    stratum_4 = NA_character_, stratum_5 = NA_character_, count_value = rows$n), append = TRUE)
}

.dr2113_public <- function(h, fun, ...) {
  testthat::with_mocked_bindings(fun("verify", ...), .getHandle = function(...) h, .package = "dsOMOP")
}

.dr2113_load <- function(h, policy) {
  .omopAnalysisRun(h, "dsomop:condition_occurrence.load", assign = TRUE,
    assign_date_handling = policy)
}

.dr2113_policies <- list(year = list(mode = "binned", bin_width = "year"),
  month = list(mode = "binned", bin_width = "month"),
  week = list(mode = "binned", bin_width = "week"),
  duration = "relative", day = "absolute")

# TRUE when every categorical statistic is released, FALSE when every one refuses.
.dr2113_categorical <- function(x, column) {
  values <- unique(as.character(x[[column]][!is.na(x[[column]])]))
  released <- vapply(c("categorical_histogram", "binary_rate", "distinct"), function(stat) {
    out <- tryCatch(omopTableSummaryDS(x, list(statistic = stat, variable = column,
      levels = values, positive = values[[1L]])), error = function(e) e)
    if (inherits(out, "error")) {
      expect_match(conditionMessage(out), "calendar month", info = paste(column, stat))
      return(FALSE)
    }
    expect_s3_class(out, "data.frame")
    TRUE
  }, logical(1))
  expect_length(unique(released), 1L)
  released[[1L]]
}

test_that("disclosure regression W1: Achilles results admit one analysis per request", {
  h <- .dr2111_handle(); on.exit(cleanup_handle(h))
  pairs <- list(
    list(ids = c(1L, 113L), rows = function(loss) list(id = c(1L, 113L, 113L),
      s1 = c(NA, "1", "2"), n = c(40, 30, 10 - loss))),
    list(ids = c(2L, 113L), rows = function(loss) list(id = c(2L, 2L, 113L, 113L),
      s1 = c("8507", "8532", "1", "2"), n = c(20, 20, 30, 10 - loss))),
    list(ids = c(2000L, 2002L), rows = function(loss) list(id = c(2000L, 2002L),
      s1 = NA_character_, n = c(40, 40 - loss))),
    list(ids = c(2003L, 200L), rows = function(loss) list(id = c(2003L, 200L),
      s1 = c(NA, "9201"), n = c(40, 40 - loss))),
    list(ids = c(400L, 402L), rows = function(loss) list(id = c(400L, 402L),
      s1 = c("201820", "201820"), s2 = c(NA, "202103"), n = c(39, 39 - loss))))
  for (pair in pairs) for (loss in 0:3) {
    .dr2113_achilles(h, pair$rows(loss))
    info <- paste(paste(pair$ids, collapse = "+"), "complement", loss)
    expect_error(.achillesGetResults(h, pair$ids), "One Achilles analysis is read per request", info = info)
    expect_error(.dr2113_public(h, omopAchillesResultsDS, pair$ids), "One Achilles analysis", info = info)
    expect_error(.dr2113_public(h, omopAchillesResultsDS, rev(pair$ids)), "One Achilles analysis", info = info)
    # Each analysis alone is released: differences across requests are the
    # ordinary dsBase residual.
    for (id in pair$ids) {
      out <- .dr2113_public(h, omopAchillesResultsDS, id)
      expect_true(nrow(out) > 0L && all(out$analysis_id == id), info = paste(info, id))
    }
  }
  expect_error(.achillesGetResults(h, integer()), "One Achilles analysis")
  expect_equal(nrow(.achillesGetResults(h, c(400L, 400L))), 1L)
})

test_that("disclosure regression W1/WS2: Achilles distributions admit one analysis per request", {
  h <- .dr2111_handle(); on.exit(cleanup_handle(h))
  for (loss in 0:3) {
    ids <- seq_len(40 - loss)
    DBI::dbExecute(h$conn, "DELETE FROM condition_occurrence")
    DBI::dbWriteTable(h$conn, "condition_occurrence", data.frame(
      condition_occurrence_id = seq_len(2 * length(ids)), person_id = c(ids, ids),
      condition_concept_id = rep(c(201820L, 255573L), each = length(ids)),
      condition_start_date = "2021-03-15", condition_end_date = "2021-03-15",
      condition_type_concept_id = 32020L), append = TRUE)
    for (pair in list(c(103L, 403L), c(403L, 406L), c(103L, 406L), c(104L, 406L)))
      expect_error(.dr2113_public(h, omopAchillesDistributionDS, pair),
        "One Achilles analysis is read per request", info = paste(pair, collapse = "+"))
    persons <- .dr2113_public(h, omopAchillesDistributionDS, 403L)
    expect_equal(persons$count_value, 40 - loss)
    expect_equal(.dr2113_public(h, omopAchillesDistributionDS, 103L)$count_value, 40)
  }
})

test_that("disclosure regression WS1: stratified Achilles distributions release their own keys", {
  h <- .dr2111_handle(); on.exit(cleanup_handle(h))
  .dr2111_conditions(h, 1:40, concepts = 201820L, dates = "2021-03-15")
  by_concept <- .dr2113_public(h, omopAchillesDistributionDS, 406L)
  expect_equal(by_concept$concept_id, 201820)
  expect_equal(by_concept$count_value, 40)
  by_gender <- .dr2113_public(h, omopAchillesDistributionDS, 104L)
  expect_setequal(by_gender$gender_concept_id, c(8507, 8532))
  expect_equal(sum(by_gender$count_value), 40)
  # Another numeric field still fails closed.
  expect_error(.omopCoreValidateOutput("omopAchillesDistributionDS",
    transform(by_gender, unreviewed_persons = 39), new.env()), "Undeclared numeric output")
})

test_that("disclosure regression W2: bound tables keep the finest date grain of their inputs", {
  withr::local_options(list(nfilter.tab = 3, nfilter.subset = 3))
  h <- .dr2111_handle(); on.exit(cleanup_handle(h))
  .dr2111_conditions(h, 1:40, dates = rep(c("2020-02-12", "2020-02-19"), each = 20))
  loads <- lapply(.dr2113_policies, function(policy) .dr2113_load(h, policy))
  for (name in names(loads))
    expect_identical(.omopFrameDateGrain(loads[[name]], "condition_start_date"), name, info = name)
  fine <- c("week", "day")
  for (a in names(loads)) for (b in setdiff(names(loads), a)) {
    info <- paste(a, "then", b)
    bound <- omopBindRowsDS(loads[[a]], loads[[b]])
    expected <- if (any(c(a, b) == "day")) "day" else if (any(c(a, b) == "week")) "week" else
      if (any(c(a, b) == "month")) "month" else "year"
    expect_identical(.omopFrameDateGrain(bound, "condition_start_date"), expected, info = info)
    # No first-input contract or calendar domain describes the second input's rows.
    expect_null(attr(bound, "omop_column_contract"), info = info)
    expect_null(attr(bound, "omop_category_columns"), info = info)
    expect_identical(.dr2113_categorical(bound, "condition_start_date"), !any(c(a, b) %in% fine), info = info)
  }
  # Identical inputs keep their shared contract and grain.
  same <- omopBindRowsDS(loads$month, loads$month)
  expect_identical(attr(same, "omop_column_contract"), attr(loads$month, "omop_column_contract"))
  expect_true(.dr2113_categorical(same, "condition_start_date"))
})

test_that("disclosure regression W2: other table verbs never coarsen a date grain", {
  withr::local_options(list(nfilter.tab = 3, nfilter.subset = 3))
  h <- .dr2111_handle(); on.exit(cleanup_handle(h))
  .dr2111_conditions(h, 1:40, dates = rep(c("2020-02-12", "2020-02-19"), each = 20))
  month <- .dr2113_load(h, .dr2113_policies$month)
  week <- .dr2113_load(h, .dr2113_policies$week)
  day <- .dr2113_load(h, "absolute")
  expect_true(.dr2113_categorical(omopFilterDS(month, "condition_start_date", "!=", "x"), "condition_start_date"))
  expect_false(.dr2113_categorical(omopFilterDS(day, "condition_start_date", "!=", "x"), "condition_start_date"))
  expect_true(.dr2113_categorical(omopSelectDS(month, "condition_start_date"), "condition_start_date"))
  expect_false(.dr2113_categorical(omopSelectDS(week, "condition_start_date"), "condition_start_date"))
  merged <- omopMergeDS(omopSelectDS(month, "condition_start_date"), omopSelectDS(day, "condition_start_date"))
  expect_false(.dr2113_categorical(merged, "condition_start_date.y"))
  # A calendar domain without a tag is grain evidence for every verb.
  x <- .testPseudonymize(data.frame(person_id = 1:40, label = rep(c("2020-02-10", "2020-02-17"), each = 20)))
  class(x) <- c("omop.table", "data.frame")
  attr(x, "omop_category_columns") <- list(label = list(calendar = list(category = "legacy_date_bin", precision = "week")))
  for (out in list(omopSelectDS(x, "label"), omopFilterDS(x, "label", "!=", "x"),
                   omopMutateDS(x, list(version = 1L, assign = list(list(name = "copy", expr = list(col = "label")))))))
    expect_false(.dr2113_categorical(out, "label"))
})

test_that("disclosure regression WS4: partial date policies keep untransformed columns exact", {
  withr::local_options(list(nfilter.tab = 3, nfilter.subset = 3))
  h <- .dr2111_handle(); on.exit(cleanup_handle(h))
  .dr2111_conditions(h, 1:40, dates = rep(c("2020-02-12", "2020-02-19"), each = 20))
  x <- .dr2113_load(h, list(mode = "binned", bin_width = "month", date_columns = "condition_start_date"))
  expect_identical(.omopFrameDateGrain(x, "condition_start_date"), "month")
  expect_identical(.omopFrameDateGrain(x, "condition_end_date"), "day")
  expect_true(.dr2113_categorical(x, "condition_start_date"))
  expect_false(.dr2113_categorical(x, "condition_end_date"))
})

test_that("disclosure regression WS4: mutate copies of week and day columns stay fine", {
  withr::local_options(list(nfilter.tab = 3, nfilter.subset = 3))
  h <- .dr2111_handle(); on.exit(cleanup_handle(h))
  .dr2111_conditions(h, 1:40, dates = rep(c("2020-02-12", "2020-02-19"), each = 20))
  copy <- list(version = 1L, assign = list(list(name = "copy", expr = list(col = "condition_start_date"))))
  for (policy in list(.dr2113_policies$week, "absolute")) {
    out <- omopMutateDS(.dr2113_load(h, policy), copy)
    expect_false(.dr2113_categorical(out, "copy"))
    expect_false(.dr2113_categorical(out, "condition_start_date"))
  }
})

test_that("disclosure regression W2: grain helpers add or refine, never coarsen", {
  expect_identical(.omopFinestDateGrain(c("year", "month", "duration")), "month")
  expect_identical(.omopFinestDateGrain(c("month", "week")), "week")
  expect_identical(.omopFinestDateGrain(c("duration", "day")), "day")
  expect_identical(.omopFinestDateGrain(c("year", "unreviewed_grain")), "unreviewed_grain")
  expect_null(.omopFinestDateGrain(character()))
  frame <- data.frame(d = "2020-02-12")
  attr(frame, "dsomop_date_grains") <- list(d = "day")
  monthly <- .fragmentColumn("date"); attr(monthly, "calendar_grain") <- "month"
  expect_identical(attr(.omopTagDateGrains(frame, list(d = monthly)), "dsomop_date_grains")$d, "day")
  daily <- .fragmentColumn("date"); attr(daily, "calendar_grain") <- "day"
  attr(frame, "dsomop_date_grains") <- list(d = "month")
  expect_identical(attr(.omopTagDateGrains(frame, list(d = daily)), "dsomop_date_grains")$d, "day")
  attr(frame, "omop_column_contract") <- list(d = daily)
  expect_identical(.omopFrameDateGrain(frame, "d"), "day")
  contracts <- .omopDateContractGrains(list(d = list(kind = "date", date_grain = "day")), list(d = "month"))
  expect_identical(contracts$d$date_grain, "day")
})

test_that("disclosure regression WS1: drilldown years are subsets of the concept's people and records", {
  withr::local_options(list(nfilter.tab = 3, nfilter.subset = 3))
  h <- .dr2111_handle(); on.exit(cleanup_handle(h))
  for (loss in 0:3) {
    # Everyone has records in 2022; 40 - loss people also in 2021.
    ids <- c(1:40, 1:40, seq_len(40 - loss))
    dates <- c(rep("2022-04-10", 40), rep("2022-05-10", 40), rep("2021-03-15", 40 - loss))
    .dr2111_conditions(h, ids, dates = dates)
    out <- .profileConceptDrilldown(h, "condition_occurrence", 4000002L)
    expect_equal(out$summary$n_persons, 40)
    expect_equal(is.null(out$date_range), loss %in% 1:2, info = paste("complement", loss))
    public <- .dr2113_public(h, omopConceptDrilldownDS, "condition_occurrence", 4000002L)
    expect_identical(public$date_range, out$date_range)
    if (!loss %in% 1:2) expect_equal(public$date_range$date_counts$n_persons, c(40 - loss, 40))
  }
  # Records without a date are the rest of the concept's records.
  for (undated in 0:3) {
    ids <- c(1:40, 1:40, seq_len(undated))
    dates <- c(rep("2022-04-10", 40), rep("2022-05-10", 40), rep(NA, undated))
    .dr2111_conditions(h, ids, dates = dates)
    out <- .profileConceptDrilldown(h, "condition_occurrence", 4000002L)
    expect_equal(is.null(out$date_range), undated %in% 1:2, info = paste("undated", undated))
  }
  d <- .omopCoreCountContracts()$omopConceptDrilldownDS
  for (loss in 0:3) {
    value <- list(summary = list(n_records = 80, n_persons = 40, pct_persons_multi = 100),
      date_range = list(date_counts = data.frame(period = c("2021", "2022"),
        n_records = c(40, 40), n_persons = c(40 - loss, 40))))
    if (loss %in% 1:2) expect_error(.omopCoreCheckRelations("omopConceptDrilldownDS", value, d),
      "unsupported count relation") else expect_silent(.omopCoreCheckRelations("omopConceptDrilldownDS", value, d))
  }
})

test_that("disclosure regression WS1: drilldown numeric and categorical parts are supported subsets", {
  withr::local_options(list(nfilter.tab = 3, nfilter.subset = 3))
  h <- .dr2111_handle(); on.exit(cleanup_handle(h))
  for (loss in 0:3) {
    DBI::dbExecute(h$conn, "DELETE FROM measurement")
    DBI::dbWriteTable(h$conn, "measurement", data.frame(measurement_id = 1:40, person_id = 1:40,
      measurement_concept_id = 3025315L, measurement_date = "2020-02-14",
      measurement_type_concept_id = 32817L, value_as_number = c(seq_len(40 - loss) + 50, rep(NA, loss)),
      value_as_concept_id = c(rep(4000002L, 40 - loss), rep(NA, loss)), unit_concept_id = 9529L),
      append = TRUE)
    out <- .profileConceptDrilldown(h, "measurement", 3025315L)
    info <- paste("complement", loss)
    expect_equal(out$summary$n_persons, 40)
    expect_equal(is.null(out$numeric_summary), loss %in% 1:2, info = info)
    expect_equal(is.null(out$categorical_values), loss %in% 1:2, info = info)
    if (!loss %in% 1:2) {
      expect_equal(unique(out$numeric_summary$quantiles$count), 40 - loss)
      expect_equal(out$categorical_values$n, 40 - loss)
    }
    public <- .dr2113_public(h, omopConceptDrilldownDS, "measurement", 3025315L)
    expect_identical(public$numeric_summary, out$numeric_summary)
  }
  d <- .omopCoreCountContracts()$omopConceptDrilldownDS
  value <- list(summary = list(n_records = 40, n_persons = 40, pct_persons_multi = 0),
    numeric_summary = list(quantiles = data.frame(probability = 0.5, value = 1, count = 39)))
  expect_error(.omopCoreCheckRelations("omopConceptDrilldownDS", value, d), "unsupported count relation")
  value$numeric_summary <- NULL
  value$categorical_values <- data.frame(value_as_concept_id = "1", concept_name = "", n = 38)
  expect_error(.omopCoreCheckRelations("omopConceptDrilldownDS", value, d), "unsupported count relation")
  value$categorical_values$n <- 37
  expect_silent(.omopCoreCheckRelations("omopConceptDrilldownDS", value, d))
})

test_that("disclosure regression WS2: plan previews compare listed tables with private CDM persons", {
  h <- .dr2111_handle(); on.exit(cleanup_handle(h))
  plan <- list(cohort = NULL, anchor = list(table = "person", id_col = "person_id"), outputs = list(
    periods = list(type = "event_level", table = "observation_period",
      columns = c("person_id", "observation_period_id")),
    conditions = list(type = "event_level", table = "condition_occurrence",
      columns = c("person_id", "condition_concept_id"))),
    options = list(translate_concepts = FALSE, block_sensitive = TRUE))
  class(plan) <- c("omop_plan", "list")
  for (loss in 0:3) {
    .dr2111_conditions(h, seq_len(40 - loss))
    info <- paste("complement", loss)
    if (loss %in% 1:2) {
      expect_error(.planPreview(h, plan), "unsupported count relation", info = info)
      expect_error(.dr2113_public(h, omopPlanPreviewDS, plan), "unsupported count relation", info = info)
    } else {
      out <- .dr2113_public(h, omopPlanPreviewDS, plan)
      expect_equal(out$outputs$conditions$n_persons, 40 - loss, info = info)
      expect_setequal(names(out$outputs), c("periods", "conditions"))
      # The return guard reads the same private reference, and refuses without it.
      expect_silent(.omopCoreValidateOutput("omopPlanPreviewDS", out, list2env(list(handle = h))))
      expect_error(.omopCoreValidateOutput("omopPlanPreviewDS", out, new.env()), "unsupported count relation")
    }
  }
})

test_that("disclosure regression WS2: derived tables are compared with their source tables", {
  h <- .dr2111_handle(); on.exit(cleanup_handle(h))
  DBI::dbExecute(h$conn, paste("CREATE TABLE condition_era (condition_era_id INTEGER PRIMARY KEY,",
    "person_id INTEGER, condition_concept_id INTEGER, condition_era_start_date TEXT,",
    "condition_era_end_date TEXT, condition_occurrence_count INTEGER)"))
  .dr2111_conditions(h, 1:30)
  plan <- list(cohort = NULL, anchor = list(table = "person", id_col = "person_id"), outputs = list(
    eras = list(type = "event_level", table = "condition_era",
      columns = c("person_id", "condition_concept_id"))),
    options = list(translate_concepts = FALSE, block_sensitive = TRUE))
  class(plan) <- c("omop_plan", "list")
  for (loss in 0:3) {
    ids <- seq_len(30 - loss)
    DBI::dbExecute(h$conn, "DELETE FROM condition_era")
    DBI::dbWriteTable(h$conn, "condition_era", data.frame(condition_era_id = ids, person_id = ids,
      condition_concept_id = 4000002L, condition_era_start_date = "2020-02-14",
      condition_era_end_date = "2020-02-14", condition_occurrence_count = 1L), append = TRUE)
    .buildBlueprint(h, force = TRUE)
    info <- paste("complement", loss)
    coverage <- .profileDomainCoverage(h)
    expect_equal(nrow(coverage) > 0L, !loss %in% 1:2, info = info)
    if (nrow(coverage)) expect_equal(coverage$n_persons[coverage$table_name == "condition_era"], 30 - loss)
    if (loss %in% 1:2) expect_error(.planPreview(h, plan), "unsupported count relation", info = info)
    else expect_equal(.planPreview(h, plan)$outputs$eras$n_persons, 30 - loss, info = info)
  }
})

test_that("disclosure regression WS3: external-pack refusals do not echo output names", {
  entry <- list(name = "dsomop:examplepack.counts", meta = list(external_pack = TRUE,
    pack_package = "examplepack", output_contract = list(version = 1, max_rows = 100,
      columns = list(n_persons = list(semantic = "count"), seen = list(semantic = "count")))),
    disclosure = .omopAnalysisDisclosure(count_cols = c("n_persons", "seen")))
  frames <- list(
    undeclared = data.frame(n_persons = 40, seen = 1, rare_condition_seen_in_one_person = 1),
    missing = data.frame(n_persons = 40),
    identifier = data.frame(n_persons = 40, seen = 1, subject_id = 1),
    sensitive = data.frame(n_persons = 40, seen = 1, rare_condition_note_text = "x"),
    date = data.frame(n_persons = 40, seen = 1, rare_condition_date = "2020-01-01"))
  for (kind in names(frames)) {
    error <- tryCatch({ .omopAnalysisExternalOutputFirewall(frames[[kind]], entry, phase = "raw"); NULL },
      error = identity)
    expect_true(inherits(error, "error"), info = kind)
    if (inherits(error, "error")) {
      expect_match(conditionMessage(error), "output rejected", info = kind)
      for (name in c("rare_condition", "subject_id", "seen"))
        expect_false(grepl(name, conditionMessage(error), fixed = TRUE), info = paste(kind, name))
    }
  }
})

test_that("disclosure regression WS4: integer, date and deeper-path fields cannot escape schemas", {
  entry <- list(name = "future.kernel", meta = list(),
    disclosure = .omopAnalysisDisclosure(count_cols = "persons"))
  expect_silent(.omopAnalysisGate(NULL, data.frame(persons = 40L), entry))
  expect_error(.omopAnalysisGate(NULL, data.frame(persons = 40L, outcome_persons = 39L), entry),
    "Undeclared numeric output")
  expect_error(.omopCoreValidateOutput("omopGetCapabilitiesDS",
    list(total_persons = 40, first_visit = as.Date("2020-02-12")), new.env()), "Undeclared numeric output")
  expect_error(.omopCoreValidateOutput("omopGetCapabilitiesDS",
    list(total_persons = 40, first_visit = as.POSIXct("2020-02-12", tz = "UTC")), new.env()),
    "Undeclared numeric output")
  expect_silent(.omopCoreValidateOutput("omopPlanStatusDS",
    list(published = list(a = list(b = list(n_columns = 3)))), new.env()))
  expect_error(.omopCoreValidateOutput("omopPlanStatusDS",
    list(published = list(a = list(b = list(c = list(n_columns = 3))))), new.env()),
    "Undeclared numeric output")
  expect_false(.omopReleasePathMatches("a/b/c", "a/*"))
  expect_true(.omopReleasePathMatches("a/b/c", "a/**"))
})
