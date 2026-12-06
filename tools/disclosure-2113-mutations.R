# Namespace-only mutations of the 2.11.3 disclosure rules and of the six
# mutation survivors of the 2.11.2 verification. Run from the source root, one
# disposable process per mutant: Rscript tools/disclosure-2113-mutations.R <mutant>
# ("list" prints them). Each mutant rewrites one expression of the loaded
# namespace (never a file) and runs tests/testthat/test-disclosure-2-11-3-regressions.R.
# Exit status 0 means baseline passes or the mutant survives; nonzero kills it.
args <- commandArgs(TRUE)
mutations <- list(
  # One Achilles analysis per request.
  achilles_results_multi = list(".achillesGetResults",
    'analysis_ids <- .achillesSingleAnalysis(analysis_ids, "Achilles results")',
    'analysis_ids <- .conceptIdList(analysis_ids)'),
  achilles_distribution_multi = list(".achillesGetDistributions",
    'ids <- .achillesSingleAnalysis(analysis_ids, "Achilles distributions")',
    'ids <- .conceptIdList(analysis_ids)'),
  # Reviewed paths of the restored outputs.
  distribution_keys_undeclared = list(".omopCoreOutputSchemas",
    'c("analysis_id", paste0("stratum_", 1:5), "concept_id", "gender_concept_id")',
    'c("analysis_id", paste0("stratum_", 1:5))'),
  drilldown_year_paths = list(".omopCoreOutputSchemas",
    'c("summary/n_records", "summary/n_persons", "numeric_summary/quantiles/count", "numeric_summary/histogram/count", "categorical_values/n", "date_range/date_counts/n_records", "date_range/date_counts/n_persons", "missingness/n_total", "missingness/n_missing")',
    'c("summary/n_records", "summary/n_persons", "numeric_summary/quantiles/count", "numeric_summary/histogram/count", "categorical_values/n", "date_range/year_counts/n_records", "date_range/year_counts/n_persons", "missingness/n_total", "missingness/n_missing")'),
  # Drilldown part relations: each part and each enforcement layer.
  drilldown_years_persons_off = list(".omopDrilldownPartFrames",
    'if ("n_persons" %in% names(years)) frames$date_persons <- data.frame(part = c("concept", paste0("period:", years$period)), n_persons = c(persons, suppressWarnings(as.numeric(years$n_persons))), stringsAsFactors = FALSE)',
    'NULL'),
  drilldown_years_records_off = list(".omopDrilldownPartFrames",
    'frames$date_records <- data.frame(part = c("concept", paste0("period:", years$period)), n_records = c(records, year_records), n_records_parts = c(sum(year_records), year_records), stringsAsFactors = FALSE)',
    'NULL'),
  drilldown_numeric_off = list(".omopDrilldownPartFrames", 'parts <- parts[!is.na(parts)]', 'parts <- numeric()'),
  drilldown_categorical_off = list(".omopDrilldownPartFrames",
    'is.data.frame(categories) && nrow(categories)', 'FALSE'),
  drilldown_internal_off = list(".profileConceptDrilldown", 'out[owner[[part]]] <- list(NULL)', 'NULL'),
  drilldown_return_off = list(".omopCoreCheckRelations", 'length(disclosure$part_relations)', 'FALSE'),
  # Plan preview: mandatory private person reference at both layers.
  preview_reference_2112 = list(".omopCoreCheckRelations",
    'if (length(hidden) && is.function(private)) value <- rbind(value, private(hidden))', 'NULL',
    contract = function(x) { x$omopPlanPreviewDS$references[[1L]]$optional <- TRUE; x }),
  preview_private_off = list(".omopCoreCheckRelations",
    'if (length(hidden) && is.function(private)) value <- rbind(value, private(hidden))', 'NULL'),
  preview_return_private_off = list(".omopCoreValidateOutput", 'is.environment(env)', 'FALSE'),
  derived_references_off = list(".omopCdmDerivedPersonTables",
    'c(condition_era = "condition_occurrence", drug_era = "drug_exposure", dose_era = "drug_exposure", visit_detail = "visit_occurrence")',
    'character()'),
  # Date grain: never coarsened, verbs carry only agreeing contracts.
  tag_overwrites = list(".omopTagDateGrains",
    'if (!is.null(grain)) grains[[col]] <- .omopFinestDateGrain(c(grains[[col]], grain))',
    'if (!is.null(grain)) grains[[col]] <- grain'),
  contract_grain_overwrites = list(".omopDateContractGrains",
    'contracts[[col]]$date_grain <- .omopFinestDateGrain(c(contracts[[col]]$date_grain, grain))',
    'contracts[[col]]$date_grain <- grain'),
  frame_grain_first = list(".omopFrameDateGrain",
    '.omopFinestDateGrain(c(grain, if (!is.null(domain)) .omopCalendarDomainGrain(domain), if (!is.null(fragment)) .omopCalendarGrain(fragment)))',
    'c(grain, if (!is.null(domain)) .omopCalendarDomainGrain(domain), if (!is.null(fragment)) .omopCalendarGrain(fragment))[1L]'),
  retag_last_wins = list(".retagOmopTable", 'grain <- .omopFinestDateGrain(found)',
    'grain <- if (length(found)) found[[length(found)]]'),
  retag_tags_only = list(".retagOmopTable", '.omopFrameDateGrain(source, key)',
    '(attr(source, "dsomop_date_grains", exact = TRUE) %||% list())[[key]]'),
  retag_contract_kept = list(".retagOmopTable", 'attr(result, which) <- if (agree && length(kept)) kept else NULL',
    'attr(result, which) <- if (length(kept)) kept else NULL'),
  mutate_tags_only = list("omopMutateDS", '.omopFrameDateGrain(x, col)',
    '(attr(x, "dsomop_date_grains", exact = TRUE) %||% list())[[col]]'),
  # Name-free external-pack refusals.
  firewall_echo_undeclared = list(".omopAnalysisExternalOutputFirewall",
    'fail("the result has an undeclared column.")', 'fail("undeclared column(s): ", paste(extra, collapse = ", "), ".")'),
  firewall_echo_missing = list(".omopAnalysisExternalOutputFirewall",
    'fail("a declared column is missing.")', 'fail("declared column(s) missing: ", paste(missing, collapse = ", "), ".")'),
  firewall_echo_identifier = list(".omopAnalysisExternalOutputFirewall",
    'fail("a person/subject identifier column is forbidden.")',
    'fail("person/subject identifier column \'", column, "\' is forbidden.")'),
  # The six surviving mutants of the 2.11.2 verification (same rewrites).
  transformed_all = list(".applyDateHandling", 'transformed <- policy$date_columns %||% dates', 'transformed <- dates'),
  mutate_day_only = list("omopMutateDS",
    'calendar_columns <- names(Filter(function(grain) !identical(grain, "duration"), date_grains))',
    'calendar_columns <- names(Filter(function(grain) identical(grain, "day"), date_grains))'),
  catalogue_double_only = list(".omopValidateCountRelations", 'vapply(output, is.numeric, logical(1))',
    'vapply(output, is.double, logical(1))'),
  leaves_no_dates = list(".omopReleaseNumericLeaves", 'is.numeric(x) || inherits(x, c("Date", "POSIXt"))',
    'is.numeric(x) && !inherits(x, c("Date", "POSIXt"))'),
  path_star_multi = list(".omopReleasePathMatches", '"[^/]+"', '".+"'))
if (!length(args) || args[1] == "list") {
  cat(paste(c("baseline", names(mutations)), collapse = "\n"), "\n"); quit(status = 0)
}
mutant <- args[1]; stopifnot(mutant %in% c("baseline", "anchors", names(mutations)))
pkgload::load_all(".", quiet = TRUE)
ns <- asNamespace("dsOMOP")
replace <- function(name, fn, closure = FALSE) {
  if (!closure) environment(fn) <- ns
  unlockBinding(name, ns); assign(name, fn, ns); lockBinding(name, ns)
}
# Source references of nested function literals would defeat AST matching.
unsource <- function(x) {
  if (!is.call(x)) return(x)
  if (identical(x[[1L]], as.name("function")) && length(x) == 4L) x[4L] <- list(NULL)
  for (i in seq_along(x)) {
    el <- x[[i]]
    if (missing(el) || is.null(el)) next
    x[i] <- list(unsource(el))
  }
  x
}
rewrite <- function(name, from, to) {
  fn <- utils::removeSource(get(name, ns)); hits <- 0L
  body(fn) <- unsource(body(fn))
  from <- str2lang(from); to <- str2lang(to)
  walk <- function(x) {
    if (identical(x, from)) { hits <<- hits + 1L; return(to) }
    if (is.call(x)) for (i in seq_along(x)) {
      el <- x[[i]]
      if (missing(el) || is.null(el)) next
      x[i] <- list(walk(el))
    }
    x
  }
  body(fn) <- walk(body(fn))
  if (hits != 1L) stop("Mutation anchor matched ", hits, " times in ", name, ".")
  replace(name, fn)
}
if (mutant == "anchors") {
  # Checks that every anchor occurs exactly once, without running tests.
  for (name in names(mutations)) {
    m <- mutations[[name]]
    original <- get(m[[1L]], ns)
    rewrite(m[[1L]], m[[2L]], m[[3L]])
    replace(m[[1L]], original, closure = TRUE)
    cat("ANCHOR-OK", name, "\n")
  }
  quit(status = 0)
}
if (mutant != "baseline") {
  m <- mutations[[mutant]]
  rewrite(m[[1L]], m[[2L]], m[[3L]])
  if (is.function(m$contract)) {
    original <- get(".omopCoreCountContracts", ns)
    replace(".omopCoreCountContracts", local({ old <- original; edit <- m$contract
      function() edit(old()) }), closure = TRUE)
  }
}
cat("MUTANT", mutant, "\n")
testthat::test_file("tests/testthat/test-disclosure-2-11-3-regressions.R", package = "dsOMOP",
  load_package = "installed", reporter = "summary", stop_on_failure = TRUE)
