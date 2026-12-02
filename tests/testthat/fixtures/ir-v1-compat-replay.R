# WS-2 acceptance, regression WS-2 re-review R1/R3 and amendment A-19 item 7:
# v1 COMPATIBILITY differential replay.
#
# fixtures/ir-v1-compat.json holds independent BASELINE (dsOMOP 2.10.2,
# 30b7905) outcomes of v1 plans whose scalar fields or predicate literals are
# written in a historically coercible or invalid form (sections A-F of
# the historical baseline capture, which captured them twice in fresh R processes
# and built the fixture). The coordinator's decision (A-19 item 7): v1 plans
# preserve 2.10.2 behaviour -- what 2.10.2 executed (deterministically) keeps
# executing with an identical result through validated compatibility
# normalisation in the v1 lowering; what 2.10.2 refused may be refused.
#
# Every case is replayed on the CURRENT code, on a fresh handle/connection
# copied from one pristine create_test_handle() fixture per replay file. No
# options, issued safe bins, temporary tables or handle caches are shared. After
# the case's setup (issued safe bins), replay uses the baseline option state
# plus the case's options (other nfilter.* / dsomop.* / dsstaging.* /
# datashield.* options unset), with the plan decoded exactly as .ds_arg()
# decodes the transport JSON (section A: the field's template with the
# variant literal substituted):
#   - baseline `ok`: .planExecute() succeeds and the sha256 of the b10
#     canonical form of its value at 17 significant digits equals
#     the baseline's; on a mismatch the failure lists the rows and columns of
#     both for comparison of the canonical values. Date/POSIX objects are refused
#     before hashing until an independent numeric-payload capture pins them;
#   - baseline `error`: the current code refuses the plan; where the case
#     carries `typed_refusal` (the R1 malformed shapes 2.10.2 refused with an R
#     error) the refusal inherits dsomop_plan_rejection;
#   - `ir_expectation`: .irPrepare(plan) WITHOUT a handle accepts (baseline
#     ok) or refuses with a dsomop_plan_rejection (baseline refused at the plan
#     stage); `none` when 2.10.2 refused only at the site, executor, data or
#     session stage;
#   - ir-v1-compat-dispositions.json records each reviewed contract change
#     separately from the immutable baseline capture. A new refusal checks
#     its typed code and field, a newly permitted case compares its exact
#     result to an admissible independently captured baseline control, and
#     a deferred legacy declaration checks its reviewed context refusal text;
#   - policy_oracle cases retain the original raw baseline refusal, and check
#     the newly permitted predicate against two independent baseline captures
#     with only the endorsed assignment granularity gates removed. Their SQL
#     compiler, value coercion, output shaping and pseudonymization are baseline
#     code; this is a policy-adjusted oracle, not unchanged raw-baseline fidelity;
#   - SQLite source fields newly typed in 2.10.13 assert their current storage
#     and exact integer payload before comparison in historical storage; six
#     reviewed empty cases also assert the new empty expression types before
#     restoring only their pinned historical logical(0) columns;
#   - a case flagged nondeterministic at the baseline is not replayed.
# Cases fail where the current code has not (yet) restored the 2.10.2
# behaviour; that is the purpose of the fixture.

# >>> b10-canonical: the .b10_canon() family copied verbatim from the
# b10-canonical block of tests/testthat/test-ir-results.R (at cb5907c), as in
# the historical baseline capture; always called here with 17 significant digits.
.b10_num <- function(v, digits) {
  v <- as.vector(unclass(v))
  s <- sprintf(paste0("%.", digits, "g"), v)
  s[is.na(v)] <- NA_character_
  s[is.nan(v)] <- "NaN"
  s
}
.b10_attrs <- function(x, drop, digits) {
  a <- attributes(x)
  a <- a[setdiff(names(a), drop)]
  if (!length(a)) return(NULL)
  a <- a[order(names(a))]
  lapply(a, .b10_canon, digits = digits)
}
.b10_canon <- function(x, digits = 15L) {
  if (is.null(x)) return(list(kind = "null"))
  if (is.environment(x)) return(list(kind = "environment", class = I(class(x))))
  if (is.function(x)) return(list(kind = "function"))
  if (is.data.frame(x)) {
    rn <- if (.row_names_info(x, type = 1L) < 0L) NULL else
      I(as.character(attr(x, "row.names")))
    return(list(kind = "data.frame", class = I(class(x)),
                names = I(as.character(names(x))), nrow = nrow(x),
                row_names = rn,
                columns = lapply(seq_along(x), function(j) .b10_canon(x[[j]], digits)),
                attrs = .b10_attrs(x, c("names", "row.names", "class"), digits)))
  }
  if (is.list(x)) {
    return(list(kind = "list", class = I(class(x)),
                names = if (is.null(names(x))) NULL else I(as.character(names(x))),
                items = lapply(seq_along(x), function(i) .b10_canon(x[[i]], digits)),
                attrs = .b10_attrs(x, c("names", "class"), digits)))
  }
  if (is.atomic(x)) {
    lev <- NULL
    if (is.factor(x)) {
      lev <- I(as.character(levels(x)))
      vals <- as.character(x)
    } else if (inherits(x, "Date")) {
      vals <- format(x, "%Y-%m-%d")
    } else if (inherits(x, "POSIXt")) {
      vals <- format(as.POSIXct(x), "%Y-%m-%dT%H:%M:%OS6Z", tz = "UTC")
    } else if (inherits(x, "integer64")) {
      vals <- if (requireNamespace("bit64", quietly = TRUE)) {
        bit64::as.character.integer64(x)
      } else paste0("integer64-bits:", .b10_num(unclass(x), 17L))
    } else if (is.double(x)) {
      vals <- .b10_num(x, digits)
    } else if (is.complex(x)) {
      vals <- paste0(.b10_num(Re(x), digits), "|", .b10_num(Im(x), digits))
      vals[is.na(x)] <- NA_character_
    } else if (is.raw(x)) {
      vals <- as.character(x)
    } else if (is.character(x)) {
      vals <- enc2utf8(as.vector(x))
    } else {
      vals <- as.vector(unclass(x))
    }
    vals <- as.vector(vals)
    attributes(vals) <- NULL
    return(list(kind = "atomic", class = I(class(x)), type = typeof(x),
                length = length(x), levels = lev, values = I(vals),
                names = if (is.null(names(x))) NULL else I(as.character(names(x))),
                attrs = .b10_attrs(x, c("names", "class", "levels"), digits)))
  }
  list(kind = "other", class = I(class(x)), type = typeof(x))
}
# <<< b10-canonical

.COMPAT_OPTION_PATTERN <- "^(default\\.)?(nfilter|dsomop|dsstaging|datashield)\\."

.compat_or <- function(a, b) if (is.null(a)) b else a

# the serialisation of the historical baseline capture (.cc_json) and its sha256
.compat_json <- function(x) {
  as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", na = "null",
                                digits = NA, force = TRUE))
}
.compat_has_temporal_object <- function(x) {
  if (inherits(x, "Date") || inherits(x, "POSIXt")) return(TRUE)
  if (is.list(x) && any(vapply(x, .compat_has_temporal_object, logical(1)))) return(TRUE)
  a <- attributes(x)
  !is.null(a) && any(vapply(a, .compat_has_temporal_object, logical(1)))
}
.compat_sha <- function(x) {
  # This immutable capture used format-only temporal encoding. Its 17-digit
  # numeric comparison is exact only for the types actually represented: a
  # Date/POSIX result requires an independent numeric-payload recapture.
  if (.compat_has_temporal_object(x)) {
    stop("Compatibility result contains Date/POSIX objects; exact numeric-payload baseline recapture required.",
         call. = FALSE)
  }
  x <- .project_legacy_concepts(x)
  unclass(as.character(openssl::sha256(charToRaw(enc2utf8(.compat_json(.b10_canon(x, 17L)))))))
}

# 2.10.13 deliberately gives SQLite raw source INTEGER columns one lossless
# double representation over the whole source, including empty scopes. These
# are the source-ID fields in this immutable fixture's named outputs, not a
# general numeric-column coercion. Generated row IDs, measures, derived values,
# course's character IDs and every unrelated attribute retain their old checks.
.compat_source_ids <- list(
  demo = c("person_id", "gender_concept_id"), cm = "subject_id",
  e = c("person_id", "measurement_concept_id", "concept_id",
        "condition_type_concept_id", "condition_concept_id", "procedure_concept_id"),
  p = "person_id", f = "person_id", tte = "person_id", people = c("person_id", "gender_concept_id"),
  iv = "subject_id", tc = "person_id", pp = "person_id"
)

.compat_source_integer <- function(x, field) {
  if (!identical(typeof(x), "double") || !is.null(attributes(x))) {
    stop(field, ": current SQLite source type must be an unclassed double vector.", call. = FALSE)
  }
  if (any(is.nan(x) | (!is.na(x) &
      (!is.finite(x) | x != trunc(x) | abs(x) > .Machine$integer.max)))) {
    stop(field, ": cannot restore exact historical integer storage.", call. = FALSE)
  }
  legacy <- as.integer(x)
  expect_identical(as.numeric(legacy), x, info = paste(field, "lossless source-ID storage migration"))
  legacy
}

# The immutable captures also pin these six empty plans' old SQLite expression
# inference as logical(0). New source/expression typing keeps the stated current
# empty types. Check that full current contract before projecting only the named
# zero-length columns; the original whole-result hash still checks everything.
.compat_empty_storage <- list(
  A.intervals_long.concept_filter.boolean = list(
    iv = c(interval_type = "character", start_days_from_index = "integer",
           end_days_from_index = "integer")),
  A.cohort.spec.concept_set.item.boolean = list(demo = c(cohort_end_date = "character")),
  A.inclusion.concept_set.item.boolean = list(demo = c(cohort_end_date = "character")),
  A.inclusion.index_window.end.boolean = list(demo = c(cohort_end_date = "character")),
  A.survival.washout_days.alt = list(tte = c(event = "integer", time_to_event_days = "integer")),
  A.survival.washout_days.boolean = list(tte = c(event = "integer", time_to_event_days = "integer"))
)

.compat_project_source_storage <- function(value, case) {
  project <- function(x, output) {
    if (is.data.frame(x)) {
      for (column in intersect(.compat_source_ids[[output]], names(x))) {
        # The separately checked 2.10.6 concept-factor migration owns factors.
        if (inherits(x[[column]], "dsomop_concept_factor")) next
        x[[column]] <- .compat_source_integer(x[[column]], paste(case$id, output, column))
      }
    } else if (is.list(x)) {
      for (i in seq_along(x)) x[i] <- list(project(x[[i]], output))
    }
    x
  }
  for (output in names(value)) value[output] <- list(project(value[[output]], output))
  empty <- .compat_empty_storage[[case$id]]
  for (output in names(empty)) {
    for (column in names(empty[[output]])) {
      current <- value[[output]][[column]]
      prototype <- switch(empty[[output]][[column]],
                          character = character(0), integer = integer(0))
      if (!is.data.frame(value[[output]]) || nrow(value[[output]]) != 0L ||
          !identical(current, prototype)) {
        stop(case$id, ": unexpected current empty-column type at ", output, "/", column, call. = FALSE)
      }
      expect_identical(current, prototype, info = paste(case$id, output, column, "current empty type"))
      value[[output]][[column]] <- logical(0)
    }
  }
  value
}

.compat_result_sha <- function(value, case) {
  .compat_sha(.compat_project_source_storage(value, case))
}

# Rebuild an R value from its canonical form (the option state).
.compat_decode <- function(n) {
  if (is.null(n) || identical(n$kind, "null")) return(NULL)
  cls <- as.character(unlist(n$class))
  finish <- function(x) {
    if (!is.null(n$names)) names(x) <- vapply(n$names, as.character, "")
    if (!identical(class(x), cls)) class(x) <- cls
    x
  }
  if (identical(n$kind, "atomic")) {
    v <- vapply(n$values, function(v) if (is.null(v)) NA_character_ else as.character(v), "")
    x <- switch(n$type, logical = as.logical(v), integer = as.integer(v),
                double = as.numeric(v), character = v,
                stop("cannot decode a canonical ", n$type, " option"))
    return(finish(x))
  }
  if (identical(n$kind, "list")) return(finish(lapply(n$items, .compat_decode)))
  stop("cannot decode a canonical '", n$kind, "' option")
}

# The case's plan in its transport form, decoded as .ds_arg() decodes it.
.compat_plan <- function(fx, case) {
  if (is.null(case[["template"]])) return(case$plan)
  template <- fx$templates[[case$template]]$template
  jsonlite::fromJSON(gsub("@V@", case$value, template, fixed = TRUE), simplifyVector = FALSE)
}
# every output name -> "<name>_df"
.compat_out <- function(plan) {
  nm <- names(plan$outputs)
  stats::setNames(as.list(paste0(nm, "_df")), nm)
}

# the baseline option state, the case's options over it, every other server
# option of the pattern unset
.compat_options <- function(fx, case) {
  opts <- lapply(fx$option_state$options, .compat_decode)
  own <- .compat_or(case[["options"]], fx$default_options)
  for (nm in names(own)) opts[nm] <- list(own[[nm]])
  stale <- setdiff(grep(.COMPAT_OPTION_PATTERN, names(options()), value = TRUE), names(opts))
  c(opts, stats::setNames(vector("list", length(stale)), stale))
}
.compat_env <- function(fx) {
  env <- unlist(lapply(fx$option_state$env, as.character))
  stale <- setdiff(grep("^DSOMOP_", names(Sys.getenv()), value = TRUE),
                   c(names(env), "DSOMOP_RESULT_CAPTURE_DIR", "DSOMOP_RESULT_CAPTURE_LABEL",
                     "DSOMOP_RESULT_CAPTURE_PKG"))
  c(env, stats::setNames(rep(NA_character_, length(stale)), stale))
}

.compat_setup <- function(fx, handle, case) {
  setup <- if (!is.null(case[["setup"]])) fx$setups[[case$setup]]
  bins <- setup$issue_bins
  if (!is.null(bins)) {
    .test_issue_safe_bins(handle, breaks = as.numeric(unlist(bins$breaks)), table = bins$table,
                          column = bins$column, concept_id = bins$concept_id,
                          concept_col = bins$concept_col, n_bins = bins$n_bins)
  }
  invisible(NULL)
}

# Run fn() under the case's options and DSOMOP_* environment.
.compat_with <- function(fx, case, fn) {
  env <- .compat_env(fx)
  withr::with_options(.compat_options(fx, case), {
    if (length(env)) withr::with_envvar(env, fn()) else fn()
  })
}

# Build the expensive OMOP fixture only once per replay file. SQLite's backup
# API copies its database into a new in-memory connection for every case, so
# writes, temporary objects and handle-owned state retain the original isolation.
.compat_handle <- function(fixture) {
  handle <- list2env(as.list(fixture), parent = emptyenv())
  handle$conn <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  tryCatch(RSQLite::sqliteCopyDatabase(fixture$conn, handle$conn),
           error = function(e) {
             cleanup_handle(handle)
             stop(e)
           })
  handle
}

.compat_execute <- function(fx, case, plan, fixture) {
  handle <- .compat_handle(fixture)
  on.exit(cleanup_handle(handle), add = TRUE)
  .compat_setup(fx, handle, case)
  .compat_with(fx, case, function() tryCatch(
    list(value = suppressWarnings(suppressMessages(.planExecute(handle, plan, .compat_out(plan))))),
    error = function(e) list(error = e)))
}

.compat_prepare <- function(fx, case, plan) {
  .compat_with(fx, case, function() tryCatch({
    suppressWarnings(suppressMessages(.irPrepare(plan)))
    NULL
  }, error = function(e) e))
}

# rows and columns of each returned output (the fixture's `outputs`)
.compat_outputs <- function(value) {
  lapply(value, function(x) {
    if (is.data.frame(x)) list(nrow = nrow(x), columns = names(x))
    else if (is.list(x)) list(components = .compat_or(names(x), character(0)))
    else list(kind = class(x)[[1L]])
  })
}

.compat_baseline_text <- function(case) {
  b <- case$baseline
  if (identical(b$status, "ok")) return("2.10.2 executed it")
  paste0("2.10.2 refused it at the ", b$error$stage, " stage",
         if (isTRUE(b$error$refused_before_query)) " before any query" else " while running",
         ": ", b$error$message)
}

.compat_fx <- jsonlite::fromJSON(testthat::test_path("fixtures", "ir-v1-compat.json"),
                                 simplifyVector = FALSE)
.compat_dispositions <- jsonlite::fromJSON(
  testthat::test_path("fixtures", "ir-v1-compat-dispositions.json"), simplifyVector = FALSE)
.compat_policy_fx <- jsonlite::fromJSON(
  testthat::test_path("fixtures", "ir-v1-policy-results.json"), simplifyVector = FALSE)
.compat_fx$cases <- lapply(.compat_fx$cases, function(case) {
  case$disposition <- .compat_dispositions$cases[[case$id]]
  case
})

# Round-robin shards keep all historical cases in the default test discovery
# while distributing expensive successful plans and cheap validation refusals.
.compat_shards <- 8L
.compat_cases <- function(shard) {
  .compat_fx$cases[seq.int(shard, length(.compat_fx$cases), by = .compat_shards)]
}

.compat_replay <- function(shard) {
  cases <- .compat_cases(shard)
  fixture <- create_test_handle()
  on.exit(cleanup_handle(fixture), add = TRUE)

  for (.compat_case in cases) local({
    case <- .compat_case
    name <- if (is.null(case[["title"]])) paste0(case$id, " = ", case$value) else paste0(case$id, ": ", case$title)
    test_that(paste("v1 compat", name), {
      fx <- .compat_fx
      if (case$id %in% unlist(fx$nondeterministic)) skip("nondeterministic at the 2.10.2 baseline")
      plan <- .compat_plan(fx, case)
      disposition <- case[["disposition"]]
      run <- .compat_execute(fx, case, plan, fixture)
      info <- paste0(case$id, " (", .compat_baseline_text(case), ")")
      if (identical(case[["template"]], "baseline.age_breaks.item") &&
          identical(case$baseline$status, "ok") && is.null(run$error)) {
        # Exactly the sixteen successful historical age-break variants. Their
        # hashes still compare all values with the original independent capture;
        # only the separately checked A-27/A-28 category presentation is removed.
        run$value$demo <- .compat_with(fx, case, function()
          .expect_legacy_age_text(run$value$demo, plan$outputs$demo$age_breaks, info))
      }
      if (is.list(disposition)) {
        # Each changed case has an explicit reviewed structural/publication
        # contract and an outcome assertion; no blanket compatibility waiver.
        if (identical(disposition$current, "refused")) {
          expect_s3_class(run$error, "dsomop_plan_rejection")
          if (!is.null(run$error)) {
            expect_identical(run$error$code, "validation_error")
            location <- c(run$error$field, run$error$errors, conditionMessage(run$error))
            expect_true(any(grepl(disposition$field, location, fixed = TRUE)),
                        info = paste(case$id, "expected refusal field", disposition$field))
          }
        } else if (identical(disposition$current, "policy_oracle")) {
          control <- .compat_policy_fx$cases[[disposition$result_from]]
          if (identical(control$status, "ok")) {
            expect_null(run$error, info = paste(info, "policy-adjusted baseline oracle"))
            if (is.null(run$error)) {
              expect_identical(.compat_result_sha(run$value, case), control$result_sha256,
                               info = paste(info, "policy-adjusted baseline result"))
            }
          } else {
            expect_s3_class(run$error, "error")
            if (!is.null(run$error)) {
              expect_identical(conditionMessage(run$error), control$message)
              if (!is.null(control$code)) expect_identical(run$error$code, control$code)
            }
          }
          expect_null(.compat_prepare(fx, case, plan))
        } else if (identical(disposition$current, "unchanged_refusal")) {
          expect_s3_class(run$error, "error")
          if (!is.null(run$error)) {
            expect_match(conditionMessage(run$error), disposition$message, fixed = TRUE)
          }
        } else {
          expect_null(run$error, info = paste(info, "disposition", disposition$reference))
          if (is.null(run$error)) {
            control <- Filter(function(c) identical(c$id, disposition$result_from), fx$cases)[[1L]]
            expect_identical(.compat_result_sha(run$value, case), control$baseline$result_sha256,
                             info = paste(info, "independent control", control$id))
          }
          expect_null(.compat_prepare(fx, case, plan))
        }
        return(invisible())
      }
      if (identical(case$baseline$status, "ok")) {
        if (!is.null(run$error)) {
          fail(paste0(info, "; the current code refuses it: ", conditionMessage(run$error)))
        } else {
          got <- .compat_result_sha(run$value, case)
          if (identical(got, case$baseline$result_sha256)) {
            succeed()
          } else {
            fail(paste0(info, "; the lossless canonical result differs (sha256 ", substr(got, 1L, 12L),
                        ", baseline ", substr(case$baseline$result_sha256, 1L, 12L), "); outputs ",
                        .compat_json(.compat_outputs(run$value)), ", baseline ",
                        .compat_json(case$baseline$outputs),
                        "; compare the canonical output values with the pinned baseline"))
          }
        }
      } else {
        expect_false(is.null(run$error),
                     info = paste0(info, "; the current code executes it"))
        if (isTRUE(case[["typed_refusal"]]) && !is.null(run$error)) {
          expect_s3_class(run$error, "dsomop_plan_rejection")
        }
      }
      # the plan-level expectation (no handle)
      if (!identical(case$ir_expectation, "none")) {
        ir <- .compat_prepare(fx, case, plan)
        if (identical(case$ir_expectation, "accept")) {
          expect_null(ir, info = paste0(info, "; .irPrepare(plan) refuses it: ",
                                        if (!is.null(ir)) conditionMessage(ir)))
        } else {
          expect_s3_class(ir, "dsomop_plan_rejection")
        }
      }
    })
  })
}

