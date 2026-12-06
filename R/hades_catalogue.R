# Release inventories and closed, person-supported result contracts. Native
# dsOMOP estimands are labelled as variants; discovery never claims that a
# native model implements every upstream model or interchange format.
.omopHadesModels <- function() {
  jsonlite::fromJSON(system.file("catalogues", "hades-result-models.json",
                                package = "dsOMOP"), simplifyVector = FALSE)
}

.omopHadesCountSpecs <- function() {
  spec <- function(keys, counts, persons, mode = NULL, sequence = NULL)
    list(keys = keys, counts = counts, persons = persons, mode = mode, sequence = sequence)
  list(
    "CohortGenerator/cg_cohort_count" = spec("cohort_id", c("cohort_entries", "cohort_subjects"), "cohort_subjects"),
    "CohortGenerator/cg_cohort_count_neg_ctrl" = spec("cohort_id", c("cohort_entries", "cohort_subjects"), "cohort_subjects"),
    "Characterization/target_counts" = spec(c("characterization_target_id", "setting_id"), c("n_events", "n_people"), "n_people"),
    "Characterization/case_counts" = spec(c("characterization_case_id", "setting_id", "cohort_type"), c("n_events", "n_people"), "n_people"),
    "Characterization/target_attrition" = spec(c("characterization_target_id", "setting_id", "attr_order"), "n_people", "n_people", sequence = "attr_order"),
    "Characterization/case_attrition" = spec(c("characterization_case_id", "setting_id", "attr_order"), "n_people", "n_people", sequence = "attr_order"),
    "SelfControlledCaseSeries/sccs_age_spanning" = spec(c("analysis_id", "exposures_outcome_set_id", "age_month"), "cover_before_after_subjects", "cover_before_after_subjects"),
    "SelfControlledCaseSeries/sccs_calendar_time_spanning" = spec(c("analysis_id", "exposures_outcome_set_id", "calendar_year", "calendar_month"), "cover_before_after_subjects", "cover_before_after_subjects"),
    "SelfControlledCaseSeries/sccs_time_to_event" = spec(c("analysis_id", "exposures_outcome_set_id", "era_id", "week"), "observed_subjects", "observed_subjects")
  )
}

.omopHadesCountRun <- function(model, spec) {
  force(model); force(spec)
  function(handle, ctx, params) {
    keys <- spec$keys
    info <- .listColumnsRaw(handle, model$table, .effectiveResultsSchema(handle))
    have <- tolower(as.character(info$column_name))
    current <- "database_id" %in% have
    if (current) {
      allowed <- vapply(model$columns, `[[`, "", "column_name")
      keys <- c("database_id", keys)
      if (anyDuplicated(have) || length(setdiff(have, allowed)))
        stop("Unsupported HADES physical result schema.", call. = FALSE)
      types <- stats::setNames(.ohdsiSchemaType(info$data_type), have)
      text <- intersect(keys, c("database_id", "setting_id", "cohort_type"))
      if (length(setdiff(c(keys, spec$counts), have)) ||
          any(types[text] != "text") || any(types[setdiff(keys, text)] != "integer") ||
          any(!types[spec$counts] %in% c("integer", "number")))
        stop("Unsupported HADES physical identity/count types.", call. = FALSE)
      physical <- list(qualified_name = .qualifyTable(handle, model$table, .effectiveResultsSchema(handle)))
      .ohdsiValidateUniqueResultKeys(handle, physical, keys, text_keys = text)
      .ohdsiInteropCountIntegrity(handle, physical, spec$counts)
    }
    columns <- unique(c(keys, spec$counts))
    # Exact columns of the checked-in release schema, never an analyst's SQL,
    # arbitrary strings, model coefficients, dates or source labels.
    sql <- paste0("SELECT ", paste(columns, collapse = ", "), " FROM ",
      .qualifyTable(handle, model$table, handle$results_schema))
    x <- tryCatch(.omopReleaseFetch(handle, sql), error = function(e)
      stop("The pinned HADES result table is unavailable or has a different schema.", call. = FALSE))
    if (!nrow(x)) return(x)
    if (!identical(names(x), columns) || anyDuplicated(x[keys]))
      stop("HADES result keys must identify one row on this connection.", call. = FALSE)
    # Study IDs and coordinates in these contracts are numeric; local text
    # labels are not a public vocabulary and are never admitted by coercion.
    for (column in columns) {
      v <- x[[column]]
      if (current && column %in% c("database_id", "setting_id")) {
        if (!is.character(v) || anyNA(v) || any(!nzchar(v)))
          stop("Invalid HADES text study identity.", call. = FALSE)
        next
      }
      if (column == "cohort_type" && is.character(v) &&
          all(!is.na(v) & v %in% c("case", "non-case", "non_case"))) next
      if (column %in% keys) {
        if (!.ohdsiExactIntegerIdentity(v)) stop("Invalid HADES numeric study identity.", call. = FALSE)
        next
      }
      if (current && column %in% spec$counts) {
        if (!is.numeric(v) || any(!is.na(v) & (!is.finite(v) | v != floor(v))))
          stop("Invalid HADES count.", call. = FALSE)
        x[[column]][!is.na(v) & v < 0] <- NA_real_
        next
      }
      if (!is.numeric(v) || any(!is.finite(v)) ||
          any(v != floor(v)) || (column %in% spec$counts && any(v < 0)))
        stop("HADES result violates its numeric identity/count contract.", call. = FALSE)
    }
    s <- .omopDisclosureSettings(); floor <- max(s$nfilter_subset, s$nfilter_tab)
    safe <- .omopNonzeroSupport(x[[spec$persons]], floor)
    if (!is.null(spec$sequence)) {
      group_keys <- setdiff(keys, spec$sequence)
      groups <- vapply(seq_len(nrow(x)), function(i)
        .dsomopFrame(as.list(x[i, group_keys, drop = FALSE])), character(1))
      for (indices in split(seq_len(nrow(x)), groups)) {
        indices <- indices[!is.na(x[[spec$persons]][indices])]
        if (!length(indices)) next
        indices <- indices[order(x[[spec$sequence]][indices])]
        values <- x[[spec$persons]][indices]
        if (any(diff(values) > 0)) stop("HADES attrition must be monotone.", call. = FALSE)
        # Coalesce small adjacent losses by withholding the later step.
        # This is based on the previous released raw step, so several skipped
        # losses cannot combine into an unprotected residual.
        previous <- if (length(indices)) indices[1L] else NA_integer_
        for (i in indices[-1L]) {
          loss <- x[[spec$persons]][previous] - x[[spec$persons]][i]
          if (loss > 0 && loss < floor) safe[i] <- FALSE else previous <- i
        }
      }
    }
    .omopWholeTable(x, safe)
  }
}

.omopHadesCatalogueEntries <- function(handle, existing) {
  models <- .omopHadesModels(); specs <- .omopHadesCountSpecs()
  tools <- c(CohortDiagnostics = "cohort_diagnostics", CohortMethod = "cohort_method",
    Characterization = "characterization", PatientLevelPrediction = "plp",
    SelfControlledCaseSeries = "sccs", CohortGenerator = "cohort_generator",
    CohortIncidence = "cohort_incidence", TreatmentPatterns = "treatment_patterns")
  out <- list()
  for (model in models) {
    id <- paste(model$package, model$table, sep = "/")
    name <- paste0("dsomop:hades.", tolower(model$package), ".", model$table)
    spec <- specs[[id]]
    cols <- vapply(model$columns, `[[`, character(1L), "column_name")
    private <- any(grepl("person_key|subject_id|sql_command|(^|_)sql$|^json$|coefficient|model_file", cols))
    metadata <- !any(grepl("count|subjects|people|sum_value|mean|average|rr$|likelihood|survival|density|value$|ratio|outcomes", cols))
    class <- if (private) "private_rows_or_model_internals" else if (metadata) "study_definition" else "upstream_result"
    route <- if (!is.null(spec)) "same_row_person_gate_and_nfilter" else
      if (private) "private_assignment_then_reviewed_aggregate" else "reviewed_native_or_typed_recipe"
    rationale <- if (!is.null(spec))
      paste0("Physical study identities (including database_id and text setting_id in current exports). Released measures and legacy keys: ",
        paste(c(spec$keys, spec$counts), collapse = ", "),
        ". Each released count has its own person support; small cells are suppressed and counts released. ",
        "Event totals are omitted from attrition and time-to-event tables because they lack a distinct outcome/loss-person basis.") else
      "An upstream table name does not establish person support or public labels. Use a reviewed native estimand or a protected recipe; physical result identity adapters are a separate interoperability contract."
    unavailable <- local({ reason <- rationale; function(handle, ctx, params)
      stop(reason, call. = FALSE) })
    counts <- if (is.null(spec)) character() else spec$counts
    disc <- .omopAnalysisDisclosure("record", counts,
      person_id_col = if (!is.null(spec)) spec$persons else NULL,
      sequences = if (!is.null(spec$sequence)) list(list(order_by = spec$sequence, cols = spec$persons, group_by = setdiff(spec$keys, spec$sequence), optional_group_by = "database_id")) else list(), independent_counts = "Record totals and their distinct-person support are different units.")
    disc$class <- if (!is.null(spec)) "person_supported_result_counts" else class
    disc$key_cols <- if (!is.null(spec)) c("database_id", spec$keys) else character()
    disc$release_rule <- route; disc$rationale <- rationale
    entry <- .omopAnalysisEntry(name,
      paste(model$package, model$table, "release result definition"), "general", list(),
      list(kind = "r", fn = if (!is.null(spec)) .omopHadesCountRun(model, spec) else unavailable),
      list(tables = character(), packages = character()), disc,
      .omopAnalysisScope(FALSE, FALSE, 0L), meta = list(
        adapter = "hades_catalogue", availability = if (!is.null(spec)) "supported_physical_identity_variant" else
          if (private) "private_only" else "interoperability_required",
        definition = list(table = model$table, columns = model$columns,
          released_columns = if (!is.null(spec)) c("database_id", spec$keys, spec$counts) else character(),
          native_variant = rationale),
        upstream = model[c("repository", "release", "commit", "source_path", "source_sha256")],
        route_instructions = rationale,
        catalogue_pooling = .omopPoolingNotPoolable("Upstream result identities require an explicit cross-study pooling contract.")))
    # Existing public live ports remain the executable route. Their own
    # parameter, disclosure, scope and pooling contracts travel with the alias;
    # the source definition is not a claim of literal upstream parity.
    candidates <- paste0("dsomop:ohdsi.", tools[[model$package]], ".",
      c(model$table, paste0("c_", model$table), paste0("plp_", model$table)))
    target <- intersect(candidates, names(existing))
    if (length(target)) {
      native <- existing[[target[1L]]]
      native$name <- name
      native$meta$alias_target <- native$meta$alias_target %||% target[1L]
      native$meta$upstream <- entry$meta$upstream
      native$meta$definition <- list(upstream = entry$meta$definition,
                                    native_variant = native$description)
      native$meta$availability <- "supported_native_variant"
      native$meta$route_instructions <- paste0("Runs ", target[1L],
        "; inspect its native definition and parameters. This is not a physical result-schema adapter.")
      entry <- native
    }
    out[[name]] <- entry
  }
  out
}

# FeatureExtraction identifiers overlap between namespaces. Retain all four
# namespaces and their upstream settings without claiming that the existing
# native fe.* estimands implement every temporal convention.
.omopFeatureExtractionCatalogueEntries <- function() {
  source <- jsonlite::fromJSON(system.file("catalogues", "feature-extraction.json",
    package = "dsOMOP"), simplifyVector = FALSE)
  out <- list()
  for (row in source) {
    name <- paste0("dsomop:hades.featureextraction.", tolower(row$namespace), ".",
                   row$definition$analysisId)
    reason <- paste0("Upstream covariates are private person rows. Prepare them server-side with a typed recipe; ",
      "use client omop_feature_settings() and omop_fe_covariate() for supported pinned templates and exact IDs, ",
      "then release an ordinary protected recipe summary. omop_fe_references() provides public reference declarations; ",
      "this catalogue entry does not read a physical person-covariate table.")
    disc <- .omopAnalysisDisclosure("record")
    disc$class <- "private_covariate_rows"
    disc$release_rule <- "private_preparation_then_nfilter_aggregate"
    disc$rationale <- reason
    fn <- local({ message <- reason; function(handle, ctx, params) stop(message, call. = FALSE) })
    out[[name]] <- .omopAnalysisEntry(name,
      paste("FeatureExtraction", row$namespace, row$definition$analysisName),
      "feature_extraction", list(), list(kind = "r", fn = fn),
      list(tables = character(), packages = character()), disc,
      .omopAnalysisScope(FALSE, FALSE, 0L), meta = list(adapter = "hades_catalogue",
        availability = "private_recipe_adapter", definition = row$definition,
        upstream = row[c("repository", "release", "commit", "source_path", "source_sha256")],
        route_instructions = reason,
        catalogue_pooling = .omopPoolingNotPoolable("Private covariates require a reviewed aggregate contract.")))
  }
  out
}
