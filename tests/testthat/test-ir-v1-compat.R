# Immutable historical-capture and oracle contracts; the complete 1,156-case
# replay is distributed across test-ir-v1-compat-01.R through -08.R.
local({
  source(testthat::test_path("fixtures", "ir-v1-compat-replay.R"), local = TRUE)

  test_that("compatibility hashes never silently discard temporal numeric payloads", {
    expect_error(.compat_sha(as.Date("2020-01-01")), "exact numeric-payload baseline recapture", fixed = TRUE)
    expect_error(.compat_sha(list(t = as.POSIXct("2020-01-01", tz = "UTC"))),
                 "exact numeric-payload baseline recapture", fixed = TRUE)
    expect_silent(.compat_sha(list(date_text = "2020-01-01")))
  })

  test_that("v1 compatibility dispositions name exact cases and reviewed contracts", {
    ids <- vapply(.compat_fx$cases, `[[`, "", "id")
    expect_identical(.compat_dispositions$baseline, .compat_fx$baseline$dsOMOP)
    expect_true(all(names(.compat_dispositions$cases) %in% ids))
    expect_identical(.compat_policy_fx$baseline$dsOMOP, .compat_fx$baseline$dsOMOP)
    expect_identical(.compat_policy_fx$baseline$dsOMOPClient, .compat_fx$baseline$dsOMOPClient)
    expect_length(.compat_policy_fx$captures, 2L)
    policy_ids <- names(Filter(function(d) identical(d$current, "policy_oracle"),
                              .compat_dispositions$cases))
    expect_setequal(policy_ids, names(.compat_policy_fx$cases))
    for (id in policy_ids) {
      disposition <- .compat_dispositions$cases[[id]]
      original <- .compat_fx$cases[[match(id, ids)]]
      expect_identical(original$baseline$status, "error", info = id)
      expect_identical(disposition$classification, "newly_permitted", info = id)
      expect_identical(disposition$result_from, id, info = id)
      expect_identical(.compat_policy_fx$cases[[id]]$plan_sha256, original$plan_sha256,
                       info = paste(id, "policy oracle uses the original transport plan"))
    }
    for (d in .compat_dispositions$cases) {
      expect_true(nzchar(d$reference) && nzchar(d$reason))
      expect_true(d$current %in% c("refused", "ok", "unchanged_refusal", "policy_oracle"))
      if (identical(d$current, "refused")) expect_true(nzchar(d$field))
      if (identical(d$current, "ok")) expect_true(d$result_from %in% ids)
      if (!is.null(d$refusal_from)) {
        expect_true(d$refusal_from %in% ids)
        control <- .compat_fx$cases[[match(d$refusal_from, ids)]]
        expect_identical(d$message, control$baseline$error$message)
      }
      if (identical(d$current, "policy_oracle")) {
        expect_true(d$result_from %in% names(.compat_policy_fx$cases))
        control <- .compat_policy_fx$cases[[d$result_from]]
        expect_true(control$status %in% c("ok", "error"))
        if (identical(control$status, "ok")) {
          expect_true(grepl("^[0-9a-f]{64}$", control$result_sha256))
        } else {
          expect_true(is.character(control$message) && length(control$message) == 1L)
        }
      }
    }
  })

  test_that("the v1 compatibility fixture is a reviewed 2.10.2 capture", {
    fx <- .compat_fx
    expect_identical(fx$version, 2L)
    expect_identical(fx$baseline$dsOMOP, "30b7905617dbe3de5d06699c324095635c68011f")
    expect_identical(fx$baseline$dsOMOPClient, "7eb2f6c8c2b49e5492e1f778916b84319626341d")
    expect_length(fx$baseline$captures, 2L)
    ids <- vapply(fx$cases, `[[`, "", "id")
    expect_false(anyDuplicated(ids) > 0L)
    shards <- lapply(seq_len(.compat_shards), .compat_cases)
    replay_ids <- unlist(lapply(shards, function(cases) vapply(cases, `[[`, "", "id")),
                         use.names = FALSE)
    expect_setequal(replay_ids, ids)
    expect_identical(length(replay_ids), length(ids))
    expect_true(all(file.exists(testthat::test_path(sprintf(
      "test-ir-v1-compat-%02d.R", seq_len(.compat_shards))))))
    expect_setequal(unique(vapply(fx$cases, `[[`, "", "section")), c("A", "B", "C", "D", "E", "F"))
    expect_identical(length(fx$cases), fx$counts$cases)
    for (case in fx$cases) {
      info <- case$id
      expect_true(case$baseline$status %in% c("ok", "error"), info = info)
      expect_true(case$ir_expectation %in% c("accept", "refuse", "none"), info = info)
      if (identical(case$baseline$status, "ok")) {
        expect_identical(case$ir_expectation, "accept", info = info)
        expect_true(grepl("^[0-9a-f]{64}$", case$baseline$result_sha256), info = info)
      } else {
        expect_true(case$baseline$error$stage %in% c("plan", "site", "executor", "data", "session"),
                    info = info)
        expect_identical(case$ir_expectation,
                         if (identical(case$baseline$error$stage, "plan")) "refuse" else "none",
                         info = info)
      }
      if (!is.null(case[["setup"]])) expect_false(is.null(fx$setups[[case$setup]]), info = info)
      # the plan object is reconstructed exactly from the transport JSON
      expect_identical(.compat_sha(.compat_plan(fx, case)), case$plan_sha256,
                       info = paste(info, "plan reconstruction"))
    }
  })

  test_that("SQLite source storage projection is exact and limited to reviewed fields", {
    value <- list(
      e = data.frame(person_id = c(1, NA_real_), measurement_concept_id = c(3000000, 3000001),
                     value_as_number = c(1, 2.5), row_id = 1:2),
      unrelated = data.frame(person_id = c(1, 2)),
      course = data.frame(person_id = c("1", "2")))
    projected <- .compat_project_source_storage(value, list(id = "guard"))
    expect_identical(projected$e$person_id, c(1L, NA_integer_))
    expect_identical(projected$e$measurement_concept_id, c(3000000L, 3000001L))
    expect_identical(projected$e$value_as_number, value$e$value_as_number)
    expect_identical(projected$e$row_id, value$e$row_id)
    expect_identical(projected$unrelated, value$unrelated)
    expect_identical(projected$course, value$course)
    expect_error(.compat_source_integer(1L, "guard"), "current SQLite source type", fixed = TRUE)
    expect_error(.compat_source_integer(setNames(1, "id"), "guard"), "current SQLite source type", fixed = TRUE)
    for (invalid in list(1.5, 2^31, Inf, NaN)) {
      expect_error(.compat_source_integer(invalid, "guard"), "cannot restore exact historical integer", fixed = TRUE)
    }
  })

  test_that("empty storage projection checks the current type and exact reviewed case", {
    value <- list(tte = data.frame(person_id = double(0), event = integer(0),
                                  time_to_event_days = integer(0)))
    case <- list(id = "A.survival.washout_days.alt")
    projected <- .compat_project_source_storage(value, case)
    expect_identical(projected$tte$person_id, integer(0))
    expect_identical(projected$tte$event, logical(0))
    expect_identical(projected$tte$time_to_event_days, logical(0))
    other <- .compat_project_source_storage(value, list(id = "other"))
    expect_identical(other$tte$event, integer(0))
    value$tte$event <- double(0)
    expect_error(.compat_project_source_storage(value, case), "unexpected current empty-column type", fixed = TRUE)
  })
})
