# Numeric release fields are an executable schema, never inferred from the
# result a kernel happens to return. Patterns address named list paths; * is
# one component, ** is a reviewed metadata subtree containing no observations.
.omopReleaseNumericLeaves <- function(x, path = "") {
  if (is.numeric(x) || inherits(x, c("Date", "POSIXt")))
    return(stats::setNames(list(x), path))
  if (!is.list(x)) return(list())
  out <- list()
  for (i in seq_along(x)) {
    key <- if (is.null(names(x)) || !nzchar(names(x)[i])) "*" else names(x)[i]
    child <- if (nzchar(path)) paste(path, key, sep = "/") else key
    out <- c(out, .omopReleaseNumericLeaves(x[[i]], child))
  }
  out
}

.omopReleasePathMatches <- function(paths, patterns) {
  vapply(paths, function(path) any(vapply(patterns, function(pattern) {
    parts <- strsplit(pattern, "/", fixed = TRUE)[[1L]]
    regex <- vapply(parts, function(p) if (p == "**") ".*" else if (p == "*")
      "[^/]+" else substring(utils::glob2rx(p), 2L, nchar(utils::glob2rx(p)) - 1L), character(1))
    grepl(paste0("^", paste(regex, collapse = "/"), "$"), path)
  }, logical(1))), logical(1))
}

.omopCoreOutputSchemas <- function() {
  schema <- function(count = character(), ratio = character(), statistic = character(),
                     key = character(), metadata = character(), withheld = character(),
                     no_patient_counts = NULL, delegate = NULL) {
    list(count = count, ratio = ratio, statistic = statistic, key = key,
      metadata = metadata, withheld = withheld, no_patient_counts = no_patient_counts,
      delegate = delegate)
  }
  meta <- function(fields = character(), reason = "Public schema, configuration or vocabulary metadata; no patient counts.")
    schema(metadata = fields, no_patient_counts = reason)
  vocabulary <- meta(c("concept_id", "concept_id_1", "concept_id_2", "ancestor_concept_id",
    "descendant_concept_id", "min_levels_of_separation", "max_levels_of_separation",
    "related_concept_id", "valid_start_date", "valid_end_date", "language_concept_id", "vocabulary_concept_id", "domain_concept_id", "concept_class_concept_id"))
  hist <- schema(count = "count", statistic = c("bin_start", "bin_end"))
  quant <- schema(count = "count", statistic = c("probability", "value"))
  schemas <- list(
    omopPlanStatusDS = meta("published/*/*/n_columns",
      "Authenticated publication inventory reports column dimensions only; no row or person counts."),
    omopStagedRevokeDS = meta(), omopPingDS = meta("timestamp"),
    omopGetCapabilitiesDS = schema(count = "total_persons", metadata = c("n_tables",
      "cdm_info/**", "spec_upstream/**", "database_support/**", "disclosure/**", "pseudonymization/**", "recipe_language/**")),
    omopDisclosureSettingsDS = meta(c("nfilter_subset", "nfilter_tab", "nfilter_levels_max",
      "nfilter_levels_density", "nfilter_string", "nfilter_string_short", "nfilter_stringShort",
      "nfilter_noise", "nfilter_kNN", "nfilter_glm", "nfilter_age_range", "nfilter_date_range", "max_feature_specs",
      "max_pivot_concepts", "auto_declared_levels_max", "max_output_columns", "max_temporal_bins",
      "max_events_per_group", "max_filter_depth", "max_filter_nodes", "max_filter_values",
      "max_plan_outputs", "max_analysis_scope_tables", "max_temp_tables_per_handle", "age_breaks")),
    omopListTablesDS = meta(), omopListColumnsDS = meta(c("ordinal_position", "disclosure_class", "class")),
    omopRelationshipGraphDS = meta(), omopCdmSourceDS = meta(c("cdm_version_concept_id", "source_release_date", "cdm_release_date")),
    omopCdmVersionDS = meta(),
    omopTableStatsDS = schema(count = c("rows", "persons")),
    omopColumnStatsDS = schema(count = c("n_total", "n_missing", "n_persons"), statistic = c("n_distinct", "mean", "sd")),
    omopDomainCoverageDS = schema(count = "n_persons"),
    omopMissingnessDS = schema(count = c("n_total", "n_missing"), ratio = "missing_rate"),
    omopValueCountsDS = schema(count = c("n", "n_persons"), key = c("value", "concept_id")),
    omopPlanPreviewDS = schema(count = c("outputs/*/n_persons", "outputs/*/tables/*/n_persons"),
      metadata = c("outputs/*/options/**", "outputs/*/features/**", "outputs/*/sources/**", "outputs/*/columns/**",
        "outputs/*/tar/**", "outputs/*/outcomes/*/concept_set", "outputs/*/multi_state/**",
        "outputs/*/select_n", "outputs/*/bin_width", "outputs/*/window/**", "validation/**")),
    omopPlanExplainDS = meta(c("source_version", "plan/**", "operations/**", "defaults/**", "roles/**",
      "column_classes/**", "concept_presentation/**", "number_presentation/**", "concept_classes/**",
      "site_findings/**", "unavailable/**", "unavailable_outputs/**", "dialect/**", "legacy_annex/**"),
      "Only the analyst plan, its public defaults and schema/compiler findings; no populations are executed."),
    omopCohortListDS = schema(count = "size", key = "cohort_definition_id"),
    omopConceptPrevalenceDS = schema(count = c("n_records", "n_persons"), key = "concept_id"),
    omopLocateConceptDS = schema(count = c("n_records", "n_persons"), key = "concept_id"),
    omopCrossTabDS = schema(count = c("counts", "row_margins", "col_margins", "grand_total",
      "strata/*/counts", "strata/*/row_margins", "strata/*/col_margins", "strata/*/grand_total")),
    omopNumericRangeDS = schema(count = "n_total", statistic = c("lower", "upper")),
    omopNumericHistogramDS = hist, omopNumericQuantilesDS = quant,
    omopDateCountsDS = schema(count = c("n_records", "n_persons")),
    omopConceptDrilldownDS = schema(count = c("summary/n_records", "summary/n_persons",
      "numeric_summary/quantiles/count", "numeric_summary/histogram/count", "categorical_values/n",
      "date_range/date_counts/n_records", "date_range/date_counts/n_persons", "missingness/n_total", "missingness/n_missing"),
      ratio = c("summary/records_per_person_mean", "summary/pct_persons_multi", "missingness/missing_rate"),
      key = c("summary/concept_id", "categorical_values/value_as_concept_id"),
      statistic = c("numeric_summary/quantiles/probability", "numeric_summary/quantiles/value",
        "numeric_summary/histogram/bin_start", "numeric_summary/histogram/bin_end")),
    omopSafeCutpointsDS = schema(count = "counts", metadata = c("breaks", "contract/concept_id", "contract/n_bins", "grid/lower", "grid/upper")),
    omopAchillesStatusDS = meta(c("n_analyses", "n_heel_warnings")),
    omopAchillesAnalysesDS = meta(c("analysis_id", "distribution")),
    omopAchillesCatalogDS = meta(c("analysis_id", "distribution")),
    omopAchillesResultsDS = schema(count = "count_value", key = c("analysis_id", paste0("stratum_", 1:5))),
    omopAchillesDistributionDS = schema(count = c("count_value", "n_persons"),
      key = c("analysis_id", paste0("stratum_", 1:5), "concept_id", "gender_concept_id"),
      statistic = c("avg_value", "stdev_value", "median_value", "p05_value", "p10_value", "p25_value", "p75_value", "p90_value", "p95_value")),
    omopOhdsiStatusDS = schema(metadata = "*/n_tables", withheld = "*/total_rows", no_patient_counts = "Tool/table availability; patient-derived row totals are always NA."),
    omopOhdsiTablesDS = meta(), omopOhdsiSummaryDS = meta(),
    omopOhdsiResultsDS = schema(delegate = "physical"),
    omopOhdsiResultContractDS = meta(c("version", "contract_version", "pooling_contract/**")),
    omopQueryListDS = meta("n_inputs"), omopQueryGetDS = meta(c("params/**", "inputs/**", "outputs/**", "disclosure/**", "pooling_contract/**")),
    omopQueryExecDS = schema(delegate = "native"),
    omopAnalysisListDS = meta(),
    omopAnalysisGetDS = meta(c("params/**", "scope/**", "disclosure/**", "pooling_contract/**", "output_contract/**",
      "plot/**", "querylibrary_summary/**", "route_guidance/**", "definition/**", "upstream/**")),
    omopAnalysisRunDS = schema(delegate = "catalogue"),
    omopQueryLibrarySummaryCatalogDS = meta(c("version", "items/**", "summaries/**", "queries/**")),
    omopTableSummaryDS = schema(count = c("count", "n_persons"),
      statistic = c("mean", "sd", "minimum", "maximum", "lower", "upper", "probability", "value", "bin_start", "bin_end")),
    omopFactorLevelsDS = meta(c("nfilter_levels_max", "protocol_version", "columns/*/n_levels",
      "columns/*/level_count", "columns/*/levels_count", "columns/*/count", "columns/*/spec/**",
      "columns/*/category/**", "columns/*/date/**", "codebook/**", "schema/**",
      "concept_protocol", "lists/*/n", "concepts/*/*/concept_id", "records/*/concept_id", "concepts/*/*/order", "records/*/order",
      "concepts/*/*/number/**", "concepts/*/*/calendar/**", "concepts/*/*/category/**",
      "records/*/number/**", "records/*/calendar/**", "records/*/category/**",
      "calendars/**", "categories/**", "numbers/**", "generated/*/concept_id", "generated/*/number/**"),
      "Supported categorical domains, codebooks and server level limits; patient counts are not reported."),
    omopCohortGetDefinitionDS = meta(), omopAchillesHeelDS = meta())
  for (name in c("omopSearchConceptsDS", "omopLookupConceptsDS", "omopGetDescendantsDS",
    "omopConceptAncestorsDS", "omopConceptSynonymsDS", "omopConceptRelationshipsDS", "omopListConceptsDS",
    "omopVocabulariesDS", "omopDomainsDS", "omopConceptClassesDS")) schemas[[name]] <- vocabulary
  schemas$omopListConceptsDS <- meta(c("rows/concept_id", "rows/valid_start_date", "rows/valid_end_date", "total_count", "offset", "limit"),
    "Paginated public vocabulary records and vocabulary dimensions; no patient counts.")
  schemas$omopExpandConceptSetDS <- meta("", "A vector of public vocabulary concept identifiers; no patient counts.")
  schemas
}

# Called by on.exit in every registered aggregate, including early-return
# branches. Checks the actual return value without changing calling frames or
# trusting a kernel's declared count_cols to describe its entire output.
.omopCoreValidateOutput <- function(method, value, env) {
  if (is.null(value)) return(invisible(TRUE))
  contracts <- .omopCoreCountContracts()
  d <- contracts[[method]]
  if (is.null(d)) stop("Unreviewed core aggregate method: ", method, call. = FALSE)
  delegate <- d$output_schema$delegate
  if (!is.null(delegate)) {
    if (delegate == "physical") {
      c <- .ohdsiResolveResultContract(env$table_name, env$tool_id)$contract
      entry <- list(name = method, core_method = TRUE, disclosure = .ohdsiCountDisclosure(c))
    } else {
      id <- if (delegate == "native") paste0("dsomop:", env$query_id) else env$name
      entry <- .omopAnalysisResolve(env$handle, id)
    }
    .omopValidateCountRelations(entry, value)
    return(invisible(TRUE))
  }
  if (method == "omopTableSummaryDS" && identical(env$statistic, "binary_rate"))
    d <- contracts$omopTableSummaryDS.binary_rate
  leaves <- .omopReleaseNumericLeaves(value)
  fields <- unlist(d$output_schema[c("count", "ratio", "statistic", "key", "metadata", "withheld")], use.names = FALSE)
  unknown <- names(leaves)[!.omopReleasePathMatches(names(leaves), fields)]
  if (length(unknown)) stop("Undeclared numeric output in '", method, "'.", call. = FALSE)
  for (path in names(leaves)[.omopReleasePathMatches(names(leaves), d$output_schema$withheld)])
    if (any(!is.na(leaves[[path]]))) stop("Closed core output: ", path, call. = FALSE)
  .omopValidateCountRelations(list(name = method, core_method = TRUE, disclosure = d))
  private <- if (length(d$private_reference_tables) && is.environment(env) &&
    exists("handle", envir = env, inherits = FALSE))
    function(tables) .omopPrivatePersonReferences(get("handle", envir = env, inherits = FALSE), tables)
  .omopCoreCheckRelations(method, value, d, private = private)
  invisible(TRUE)
}

# Private reference rows: distinct people of each named table, read from the
# CDM but never released. NA when the table is absent, so that a mandatory
# reference fails closed.
.omopPrivatePersonReferences <- function(handle, tables) {
  bp <- .buildBlueprint(handle)
  data.frame(table_name = tables, n_persons = vapply(tables, function(table) {
    row <- bp$tables[bp$tables$table_name == table & bp$tables$present_in_db, , drop = FALSE]
    if (nrow(row) != 1L) return(NA_real_)
    as.numeric(.executeQuery(handle, paste0("SELECT COUNT(DISTINCT person_id) AS n FROM ",
      row$qualified_name[1L]))$n[1L])
  }, numeric(1), USE.NAMES = FALSE), stringsAsFactors = FALSE)
}

.omopCoreCheckRelations <- function(method, value, disclosure, private = NULL) {
  if (method == "omopPlanPreviewDS") {
    rows <- list()
    add <- function(table, x) {
      if (is.list(x) && is.numeric(x$n_persons) && length(x$n_persons) == 1L && !is.na(x$n_persons))
        rows[[length(rows) + 1L]] <<- data.frame(table_name = tolower(table), n_persons = x$n_persons)
    }
    for (out in value$outputs) {
      if (is.list(out$tables)) for (table in names(out$tables)) add(table, out$tables[[table]])
      if (!is.null(out$table)) add(out$table, out)
    }
    if (!length(rows)) return(invisible(TRUE))
    value <- unique(do.call(rbind, rows))
    # A reference that is not released is read privately, only when a released
    # row is compared with it; without a resolver (or without the table) a
    # mandatory reference refuses.
    hidden <- setdiff(disclosure$private_reference_tables, value$table_name)
    hidden <- intersect(hidden, unlist(lapply(disclosure$references, function(reference)
      if (is.null(reference$subset) || any(value[[reference$subset$key]] %in% reference$subset$values))
        as.character(reference$value)), use.names = FALSE))
    if (length(hidden) && is.function(private)) value <- rbind(value, private(hidden))
  }
  # Nested private bases must be reconstructible from the actual released
  # counts/ratios. Missing declared bases never silently disable a relation.
  if (!is.null(disclosure$relation_component)) {
    if (method == "omopConceptDrilldownDS" && !is.null(value$missingness))
      .omopCoreCheckRelations("omopMissingnessDS", value$missingness,
        .omopCoreCountContracts()$omopMissingnessDS)
    if (length(disclosure$part_relations)) {
      frames <- .omopDrilldownPartFrames(value)
      for (part in names(frames))
        if (nrow(.omopCountRelations(frames[[part]], disclosure$part_relations[[part]])) != nrow(frames[[part]]))
          stop("Disclosive: unsupported count relation in ", method, ".", call. = FALSE)
    }
    value <- value[[disclosure$relation_component]]
  }
  for (name in names(disclosure$derived_bases)) {
    basis <- disclosure$derived_bases[[name]]
    if (!all(c(basis$total, basis$ratio) %in% names(value)))
      stop("Missing released count/ratio basis in ", method, ".", call. = FALSE)
    inferred <- value[[basis$total]] * value[[basis$ratio]] / basis$scale
    if (any(abs(inferred - round(inferred)) > 1e-8, na.rm = TRUE))
      stop("Invalid released person-count ratio in ", method, ".", call. = FALSE)
    value[[name]] <- round(inferred)
  }
  relation_cols <- unique(c(unlist(disclosure$partitions, use.names = FALSE),
    unlist(lapply(disclosure$sequences, function(x) c(x$cols, x$total)), use.names = FALSE),
    vapply(disclosure$references, function(x) x$col, character(1))))
  if (!length(relation_cols)) return(invisible(TRUE))
  if (!all(relation_cols %in% names(value)))
    stop("Missing declared core count relation basis in ", method, ".", call. = FALSE)
  if (!is.data.frame(value) && is.list(value)) {
    if (!all(vapply(value[relation_cols], function(x) is.numeric(x) && length(x) == 1L, logical(1))))
      stop("Invalid declared core count relation basis in ", method, ".", call. = FALSE)
    value <- as.data.frame(value[relation_cols])
  }
  if (!is.data.frame(value) || !nrow(value)) return(invisible(TRUE))
  # NA is already withheld and exposes no recoverable part/complement.
  if (length(disclosure$partitions))
    value <- value[stats::complete.cases(value[relation_cols]), , drop = FALSE]
  if (nrow(.omopCountRelations(value, disclosure)) != nrow(value))
    stop("Disclosive: unsupported count relation in ", method, ".", call. = FALSE)
  invisible(TRUE)
}

# Registration is closed as well as dispatch: a newly exported aggregate must
# supply both a reviewed schema and the actual-return guard before it can load.
.omopValidateCoreRegistry <- function(methods, namespace) {
  contracts <- .omopCoreCountContracts()
  for (method in methods) {
    if (is.null(contracts[[method]]$output_schema))
      stop("Unreviewed core aggregate method: ", method, call. = FALSE)
    fn <- get(method, envir = namespace, inherits = FALSE)
    guard <- substitute(on.exit(.omopCoreValidateOutput(METHOD, returnValue(), environment()), add = TRUE),
      list(METHOD = method))
    if (length(body(fn)) < 2L || !identical(body(fn)[[2L]], guard))
      stop("Core aggregate lacks an actual-return check: ", method, call. = FALSE)
  }
  invisible(TRUE)
}
