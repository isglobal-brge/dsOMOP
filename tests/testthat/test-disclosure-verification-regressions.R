test_that("disclosure regression V1: all nine assign entries preserve post-policy date grain", {
  h <- .dr2111_handle(); on.exit(cleanup_handle(h))
  entries <- Filter(function(e) identical(e$mode, "assign"), .omopAnalysisRegistry(h))
  expect_length(entries, 9L)
  raw <- data.frame(person_id = 1:40,
    event_date = rep(c("2020-02-12", "2020-02-19"), each = 20))
  # The shared assign boundary is exercised for every registered producer,
  # including derived producers whose current output need not contain dates.
  for (entry in entries) for (grain in c("day", "week", "month", "duration")) {
    policy <- switch(grain, day = "absolute", duration = "relative",
      list(mode = "binned", bin_width = grain))
    x <- .omopAnalysisFinalizeAssign(h, raw, entry, policy)
    expect_identical(.omopFrameDateGrain(x, "event_date"), grain, info = entry$name)
    for (stat in c("categorical_histogram", "binary_rate", "distinct")) {
      spec <- list(statistic = stat, variable = "event_date",
        levels = unique(as.character(x$event_date)), positive = as.character(x$event_date[1]))
      if (grain %in% c("day", "week"))
        expect_error(omopTableSummaryDS(x, spec), "calendar month", info = paste(entry$name, grain, stat))
      else expect_s3_class(omopTableSummaryDS(x, spec), "data.frame")
    }
  }
  .dr2111_conditions(h, 1:40, dates = raw$event_date)
  for (policy in list("absolute", list(mode = "binned", bin_width = "week"))) {
    x <- .omopAnalysisRun(h, "dsomop:condition_occurrence.load", assign = TRUE,
      assign_date_handling = policy)
    for (stat in c("categorical_histogram", "binary_rate", "distinct"))
      expect_error(omopTableSummaryDS(x, list(statistic = stat, variable = "condition_start_date",
        levels = unique(x$condition_start_date), positive = x$condition_start_date[1])), "calendar month")
  }
})

test_that("disclosure regression V1: untyped legacy calendar domains cannot bypass date controls", {
  x <- .testPseudonymize(data.frame(person_id = 1:40, label = rep(c("2020-02-10", "2020-02-17"), each = 20)))
  class(x) <- c("omop.table", "data.frame")
  for (grain in c("day", "week", "iso_week")) {
    attr(x, "omop_category_columns") <- list(label = list(calendar = list(category = "legacy_date_bin", precision = grain)))
    for (stat in c("categorical_histogram", "binary_rate", "distinct"))
      expect_error(omopTableSummaryDS(x, list(statistic = stat, variable = "label",
        levels = unique(x$label), positive = x$label[1])), "calendar month")
  }
})

test_that("disclosure regression V2: all MDRR aliases check each arm's non-case complement", {
  h <- .dr2111_handle(); on.exit(cleanup_handle(h))
  a <- .dr2111_scope(h, 1:20, "verify_a"); b <- .dr2111_scope(h, 21:40, "verify_b")
  params <- list(outcome_concept_id = "4000002", tar_start_offset = "0",
    tar_end_offset = "365", tar_anchor_end = "start")
  for (loss in 0:3) for (arm in c("target", "comparator")) {
    ids <- if (arm == "target") c(seq_len(20-loss), 21:40) else seq_len(40-loss)
    .dr2111_conditions(h, ids, dates = "2020-03-01")
    for (id in c("dsomop:cm.mdrr", "dsomop:ohdsi.cohort_method.cm_result", "dsomop:hades.cohortmethod.cm_result")) {
      out <- .dr2111_run(h, id, list(a,b), params)
      expect_equal(nrow(out), if (loss %in% 1:2) 0L else 2L, info = paste(id, arm, loss))
      expect_false(".outcome_persons" %in% names(out))
    }
  }
})

test_that("disclosure regression V3: mixed Achilles analyses use the all-person reference", {
  h <- .dr2111_handle(); on.exit(cleanup_handle(h))
  for (loss in 0:3) {
    DBI::dbExecute(h$conn, "DELETE FROM achilles_results")
    DBI::dbWriteTable(h$conn, "achilles_results", data.frame(analysis_id = c(1L,400L,400L),
      stratum_1 = c(NA,"201820","255573"), stratum_2 = NA_character_, stratum_3 = NA_character_,
      stratum_4 = NA_character_, stratum_5 = NA_character_, count_value = c(40,40-loss,20)), append = TRUE)
    # Since 2.11.3 one request reads one analysis; the reference remains a
    # second guard for any person-unit row returned with analysis 1.
    expect_error(.achillesGetResults(h,c(1L,400L)), "One Achilles analysis")
    expect_equal(nrow(.achillesGetResults(h,400L)), 2L)
    rows <- DBI::dbGetQuery(h$conn, "SELECT analysis_id, stratum_1, stratum_2, stratum_3, stratum_4, stratum_5, count_value FROM achilles_results")
    expect_equal(nrow(.omopCountRelations(rows, .omopCoreCountContracts()$omopAchillesResultsDS)),
      if(loss %in% 1:2) 0L else 3L)
  }
})

test_that("disclosure regression V4: plan preview compares person and subset tables", {
  h <- .dr2111_handle(); on.exit(cleanup_handle(h))
  plan <- list(anchor = list(table="person",id_col="person_id"),
    outputs = list(baseline = list(type="person_level", tables=list(
      person=c("person_id","gender_concept_id"), death=c("person_id","death_date")))),
    options=list(translate_concepts=FALSE,block_sensitive=TRUE))
  class(plan) <- c("omop_plan","list")
  for (loss in 0:3) {
    DBI::dbExecute(h$conn,"DELETE FROM death")
    DBI::dbWriteTable(h$conn,"death",data.frame(person_id=seq_len(40-loss),death_date="2021-03-15",
      death_type_concept_id=32817L,cause_concept_id=4000002L,cause_source_value="x",cause_source_concept_id=0L),append=TRUE)
    if (loss %in% 1:2) expect_error(.planPreview(h,plan),"unsupported count relation")
    else expect_equal(.planPreview(h,plan)$outputs$baseline$tables$death$n_persons,40-loss)
  }
})

test_that("disclosure regression VS4: typed binary-rate non-case complements are supported", {
  for (loss in 0:3) {
    x <- .testPseudonymize(data.frame(person_id=1:40, outcome=c(rep("yes",40-loss),rep("no",loss))))
    class(x) <- c("omop.table","data.frame")
    out <- omopTableSummaryDS(x,list(statistic="binary_rate",variable="outcome",positive="yes"))
    expect_equal(nrow(out),as.integer(!loss %in% 1:2))
    if(nrow(out)) expect_equal(out$rate,(40-loss)/40)
  }
})

test_that("disclosure regression VS4: missingness refuses small nonmissing complements", {
  h <- .dr2111_handle(); on.exit(cleanup_handle(h))
  for(loss in 0:3) {
    DBI::dbExecute(h$conn,"UPDATE person SET gender_concept_id = NULL")
    if(loss) DBI::dbExecute(h$conn,paste0("UPDATE person SET gender_concept_id = 1 WHERE person_id <= ",loss))
    out <- .profileMissingness(h,"person",columns="gender_concept_id")
    expect_equal(nrow(out),as.integer(!loss %in% 1:2))
    if(nrow(out)) expect_equal(out$n_missing,40-loss)
  }
})

test_that("disclosure regression VS4: drilldown withholds multi-record complements", {
  h <- .dr2111_handle(); on.exit(cleanup_handle(h))
  for(loss in 0:3) {
    .dr2111_conditions(h,c(1:40,seq_len(40-loss)))
    out <- .profileConceptDrilldown(h,"condition_occurrence",4000002L)
    expect_equal(is.na(out$summary$pct_persons_multi),loss %in% 1:2)
    if(!loss %in% 1:2) expect_equal(out$summary$pct_persons_multi,(40-loss)/40*100)
  }
})

test_that("disclosure regression VS4: subgroup partition gate retains private outcome-person bases", {
  h <- .dr2111_handle(); on.exit(cleanup_handle(h))
  for(id in c("dsomop:cm.interaction_estimate", "dsomop:ohdsi.cohort_method.cm_interaction_result",
    "dsomop:hades.cohortmethod.cm_interaction_result")) {
    entry <- .omopAnalysisResolve(h,id)
    for(loss in 0:3) for(arm in c("target","comparator")) {
      # Isolate the shared return gate from the earlier family-completeness
      # check: either guard must independently protect an added producer.
      frame <- data.frame(target_persons=40,comparator_persons=40,
        .target_outcome_persons=40,.comparator_outcome_persons=40)
      frame[[paste0(".",arm,"_outcome_persons")]] <- 40-loss
      out <- .omopAnalysisGate(h,frame,entry)
      expect_equal(nrow(out),as.integer(!loss %in% 1:2),info=paste(id,arm,loss))
    }
  }
})

test_that("disclosure regression VS4: column statistics never release distinct calendar-day counts", {
  h <- .dr2111_handle(); on.exit(cleanup_handle(h))
  .dr2111_conditions(h,1:40,dates=rep(c("2020-02-12","2020-02-19"),each=20))
  local_mocked_bindings(.getHandle=function(...) h)
  out <- omopColumnStatsDS("verify","condition_occurrence","condition_start_date")
  expect_true(is.na(out$n_distinct))
  expect_equal(out$n_persons,40)
})


test_that("disclosure regression V1: all nine real assign routes enforce date grain in categorical statistics", {
  h <- .dr2111_handle(); on.exit(cleanup_handle(h))
  # Supply the public vocabulary rows needed by the real dose route.
  drugs <- DBI::dbGetQuery(h$conn, "SELECT DISTINCT drug_concept_id FROM drug_exposure")$drug_concept_id
  DBI::dbExecute(h$conn, "INSERT INTO concept (concept_id, concept_name, domain_id, vocabulary_id, concept_code) VALUES (900000001, 'test mg', 'Unit', 'UCUM', 'mg')")
  DBI::dbWriteTable(h$conn, "drug_strength", data.frame(drug_concept_id = drugs,
    ingredient_concept_id = drugs, amount_value = 1, amount_unit_concept_id = 900000001L,
    numerator_value = 0, numerator_unit_concept_id = 900000001L, denominator_value = 0,
    denominator_unit_concept_id = 900000001L, invalid_reason = NA_character_))
  DBI::dbExecute(h$conn, "ALTER TABLE drug_exposure ADD COLUMN days_supply INTEGER")
  DBI::dbExecute(h$conn, "ALTER TABLE drug_exposure ADD COLUMN route_concept_id INTEGER")
  # Complete the optional columns selected by the six real loader queries.
  loader_columns <- list(
    death = c(death_datetime = "TEXT"),
    drug_exposure = c(drug_exposure_start_datetime = "TEXT", drug_exposure_end_datetime = "TEXT",
      verbatim_end_date = "TEXT", refills = "INTEGER", lot_number = "TEXT",
      visit_detail_id = "INTEGER", provider_id = "INTEGER"),
    measurement = c(measurement_datetime = "TEXT", measurement_time = "TEXT",
      operator_concept_id = "INTEGER", value_as_concept_id = "INTEGER",
      visit_detail_id = "INTEGER", provider_id = "INTEGER"),
    observation = c(observation_datetime = "TEXT", qualifier_concept_id = "INTEGER", unit_concept_id = "INTEGER",
      visit_detail_id = "INTEGER", provider_id = "INTEGER"),
    procedure_occurrence = c(procedure_datetime = "TEXT", modifier_concept_id = "INTEGER",
      quantity = "REAL", visit_detail_id = "INTEGER", provider_id = "INTEGER"))
  for (table in names(loader_columns)) {
    columns <- loader_columns[[table]]
    for (column in setdiff(names(columns), DBI::dbListFields(h$conn, table)))
      DBI::dbExecute(h$conn, paste("ALTER TABLE", table, "ADD COLUMN", column, columns[[column]]))
    for (column in grep("_datetime$", names(columns), value = TRUE))
      DBI::dbExecute(h$conn, paste0("UPDATE ", table, " SET ", column, " = ",
        sub("_datetime$", "_date", column), " || ' 12:00:00'"))
  }
  DBI::dbExecute(h$conn, "UPDATE drug_exposure SET verbatim_end_date = drug_exposure_end_date")
  DBI::dbExecute(h$conn, "UPDATE person SET gender_concept_id = 8532, year_of_birth = 1990, month_of_birth = 1, day_of_birth = 1")
  pregnancy <- .derivedPregnancyConcepts()
  concept <- pregnancy$concept_id[which(pregnancy$category == "LB")][1L]
  .dr2111_conditions(h, 1:40, concepts = concept,
    dates = rep(c("2020-02-12", "2020-02-19"), each = 20))
  .buildBlueprint(h, force = TRUE)
  entries <- Filter(function(e) identical(e$mode, "assign"),
    suppressWarnings(.omopAnalysisRegistry(h, force = TRUE)))
  expect_length(entries, 9L)
  for (entry in entries) for (grain in c("day", "week")) {
    policy <- if (grain == "day") "absolute" else list(mode = "binned", bin_width = "week")
    x <- .omopAnalysisRun(h, entry$name, assign = TRUE, assign_date_handling = policy)
    expect_true(inherits(x, "omop.table"), info = entry$name)
    expect_true(nrow(x) > 0L, info = entry$name)
    grains <- attr(x, "dsomop_date_grains", exact = TRUE)
    if (entry$name %in% c("dsomop:derived.dose", "dsomop:derived.polypharmacy")) {
      # These current outputs contain quantities/durations, without dates.
      # The separate shared-boundary matrix covers a future date added to either.
      expect_length(grains, 0L)
    } else {
      expect_true(length(grains) > 0L, info = entry$name)
      if (entry$name == "dsomop:derived.pregnancy") expect_equal(nrow(x), 40L)
      for (column in names(grains)) {
        expect_identical(grains[[column]], grain, info = paste(entry$name, column))
        for (stat in c("categorical_histogram", "binary_rate", "distinct"))
          expect_error(omopTableSummaryDS(x, list(statistic = stat, variable = column,
            levels = unique(as.character(x[[column]])), positive = as.character(x[[column]][1L]))),
            "calendar month", info = paste(entry$name, grain, column, stat))
      }
    }
  }
})
