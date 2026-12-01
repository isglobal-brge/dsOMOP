# Complete, pinned QueryLibrary discovery. Public reference ports and protected
# alternatives are separate contracts: an upstream question is never silently
# replaced by a count with different population/stratum semantics.

.omopQueryLibraryRead <- function(filename) {
  path <- system.file("queries", filename, package = "dsOMOP")
  if (!nzchar(path) || !file.exists(path)) {
    stop("The installed QueryLibrary catalogue is unavailable.", call. = FALSE)
  }
  jsonlite::fromJSON(path, simplifyVector = FALSE)
}

.omopQueryLibraryReferenceSpec <- function(id) {
  if (identical(id, "CS01")) {
    return(list(
      upstream_id = "CS01", tables = list("care_site"), params = list(),
      sql = paste("SELECT place_of_service_concept_id,",
                  "COUNT(*) AS places_of_service_count FROM @cdm.care_site",
                  "GROUP BY place_of_service_concept_id",
                  "ORDER BY place_of_service_concept_id"),
      output_fields = list("place_of_service_concept_id", "places_of_service_count"),
      sql_sha256 = "structural-care-site-count-v1"
    ))
  }
  source <- .omopQueryLibraryRead("querylibrary_reference_ports.json")
  if (!identical(source$schema_version, 1L) ||
      !identical(source$source_commit,
                 "df8a21074b08519e581ca1afb7510468538117a4")) {
    stop("The installed QueryLibrary reference ports are inconsistent.", call. = FALSE)
  }
  ids <- vapply(source$ports, `[[`, character(1L), "upstream_id")
  if (length(ids) != 53L || anyDuplicated(ids)) {
    stop("The installed QueryLibrary reference allowlist is inconsistent.", call. = FALSE)
  }
  pos <- match(id, ids)
  if (is.na(pos)) stop("Not a reviewed QueryLibrary reference query.", call. = FALSE)
  port <- source$ports[[pos]]
  allowed <- c("concept", "concept_ancestor", "concept_relationship",
               "concept_synonym", "relationship", "vocabulary")
  sql_hash <- paste0(openssl::sha256(charToRaw(enc2utf8(port$sql))))
  if (!all(unlist(port$tables, use.names = FALSE) %in% allowed) ||
      !identical(sql_hash, port$sql_sha256)) {
    stop("The installed QueryLibrary reference port is inconsistent.", call. = FALSE)
  }
  port
}

.omopQueryLibraryReferenceRun <- function(handle, id, params) {
  spec <- .omopQueryLibraryReferenceSpec(id)
  specs <- stats::setNames(spec$params,
                           vapply(spec$params, `[[`, character(1L), "name"))
  if (length(setdiff(names(params), names(specs)))) {
    stop("Unknown QueryLibrary reference parameter.", call. = FALSE)
  }
  effective <- lapply(specs, function(p) p$default)
  effective[names(params)] <- params
  replacements <- lapply(names(specs), function(name) {
    p <- specs[[name]]
    value <- effective[[name]]
    if (length(value) != 1L || is.na(value)) {
      stop("QueryLibrary reference parameters must be non-missing scalars.", call. = FALSE)
    }
    if (identical(p$type, "concept_id")) {
      number <- suppressWarnings(as.numeric(value))
      if (!is.finite(number) || number < 0 || number != floor(number) ||
          number > .Machine$integer.max) {
        stop("QueryLibrary concept IDs must be non-negative integers.", call. = FALSE)
      }
      return(as.character(as.integer(number)))
    }
    value <- as.character(value)
    if (nchar(value, type = "bytes") > 256L || grepl("[\r\n]", value)) {
      stop("QueryLibrary reference text must be at most 256 bytes on one line.", call. = FALSE)
    }
    if (identical(p$format, "date") &&
        (!grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", value) ||
         is.na(as.Date(value)))) {
      stop("as_of_date must be a valid ISO calendar date.", call. = FALSE)
    }
    .quoteLiteral(value, handle)
  })
  names(replacements) <- names(specs)
  sql <- .qlRenderSchema(handle, spec$sql)
  # Replace all placeholders simultaneously. A supplied literal containing an
  # @token cannot be interpreted as another parameter in a subsequent pass.
  locations <- gregexpr("@[A-Za-z_][A-Za-z0-9_]*", sql, perl = TRUE)
  if (locations[[1L]][[1L]] != -1L) {
    tokens <- regmatches(sql, locations)[[1L]]
    keys <- substring(tokens, 2L)
    if (any(!keys %in% names(replacements))) {
      stop("Unbound QueryLibrary reference parameter.", call. = FALSE)
    }
    regmatches(sql, locations) <- list(unlist(replacements[keys], use.names = FALSE))
  }
  sql <- .sql_translate(sql, handle$target_dialect)
  .executeQuery(handle, sql)
}

# This gate is callable only for the closed native reference adapter. Counts
# here count public vocabulary entities, never persons or clinical events.
.omopQueryLibraryReferenceGate <- function(df, entry) {
  id <- entry$meta$querylibrary_id
  spec <- .omopQueryLibraryReferenceSpec(id)
  fields <- unlist(spec$output_fields, use.names = FALSE)
  if (!identical(entry$meta$adapter, "querylibrary_reference") ||
      !identical(entry$name, paste0("dsomop:querylibrary.", id)) ||
      !identical(entry$meta$reference_signature, spec$sql_sha256) ||
      !identical(sort(entry$dependencies$tables),
                 sort(unlist(spec$tables, use.names = FALSE))) ||
      !is.data.frame(df) || anyDuplicated(names(df)) ||
      !identical(names(df), fields)) {
    stop("Disclosive: QueryLibrary reference schema or provenance mismatch.", call. = FALSE)
  }
  if (nrow(df) > .omopDisclosureSettings()$nfilter_levels_max) {
    stop("QueryLibrary reference result exceeds nfilter.levels.max; narrow its public inputs.", call. = FALSE)
  }
  if (identical(id, "CS01")) {
    # Structural care-site counts are not patient support. Preserve this
    # distinction and suppress/band the counts without inventing person counts.
    df <- .suppressSmallCounts(df, "places_of_service_count")
    if (nrow(df)) df$places_of_service_count <- vapply(
      df$places_of_service_count, .bandCount, numeric(1L),
      band_width = .omopDisclosureSettings()$nfilter_band)
  }
  df
}

# These reviewed ports retain the existing target's exact protection and
# pooling contract. The semantic note states any protected output change.
.omopQueryLibraryAutomatic <- function() {
  list(
    PE06 = c("person.year_of_birth_distribution", "Protected year-of-birth distribution; follows the target's public bins."),
    PE12 = c("person.year_of_birth_distribution", "Protected year-of-birth distribution replaces raw extrema and quantiles."),
    PE11 = c("person.birth_month_distribution", "Persons by birth month; no exact birth dates."),
    PE10 = c("person.birth_month_distribution", "Birth month coarsens the upstream birth-month-and-day distribution; exact birthdays remain private."),
    PP02 = c("payer_plan.by_plan_concept", "Distinct persons by standardized plan concept replace raw plan source labels and record-based percentages; source strings remain private."),
    CO01 = c("condition.duration_stats", "Protected distribution of each person's mean condition duration; replaces the raw record-frequency curve."),
    CE01 = c("condition_era.length_stats", "Protected condition-era length summary by concept; raw extrema are withheld."),
    DEX23 = c("drug.days_supply_stats", "Protected distribution of each person's mean days supply; replaces raw record summaries."),
    DEX24 = c("drug.days_supply_stats", "Protected distribution of each person's mean days supply; replaces the raw record-frequency curve."),
    DEX34 = c("drug.quantity_stats", "Protected quantity summary per drug; raw extrema are withheld."),
    DEX35 = c("drug.quantity_stats", "Protected quantity summary per drug replaces exact-value frequencies."),
    OP20 = c("observation_period.length_by_gender", "Protected per-person observation-duration distribution by gender; replaces raw period-level summaries."),
    DRC01 = c("drug_cost.cost_per_unit_stats", "Protected total-paid-per-unit summary by drug and currency; raw extrema are withheld."),
    DRC03 = c("drug_cost.out_of_pocket_stats", "Protected paid-by-patient summary by drug and currency."),
    DRC07 = c("achilles.1503", "Protected bounded coinsurance histogram for drug-linked costs, separated by drug concept and currency. Includes the native route's eligible values rather than the source's strictly-positive-only filter; at most 10 records per person and fixed signed 1-2-5 bins replace raw moments/extrema. The original source SQL reads costs from all domains; this variant is drug-specific."),
    OP01 = c("observation_period.long_period_count", "Distinct persons with an observation period longer than the declared threshold."),
    CO14 = c("condition_occurrence.type_distribution", "Condition-type record counts with distinct-person support."),
    CO22 = c("condition_occurrence.type_distribution", "Condition-type record counts with distinct-person support.")
  )
}

.omopQueryLibraryPreparationNotes <- function(id) {
  notes <- list(
    CE07 = "Define the index-condition descendants and first onset per person; exclude index-condition concepts from the comorbidities and apply the declared onset-relative window before person/concept reduction.",
    CE08 = "Define the index-condition descendants, index calendar restriction and first onset; derive the number of qualifying comorbidities in the declared onset-relative window per person.",
    CO07 = "Link the selected condition, hospital visits, care-site inpatient concepts and condition eras using person and event dates; reduce qualifying hospitalizations per person before binning.",
    CO08 = "Link the selected condition to qualifying inpatient visits within the specified condition interval; derive inclusive visit duration and one bounded reduced value per person.",
    COC01 = "Define the incident condition, clean/follow-up observation windows and post-diagnosis drug-start window; map drugs to public ingredient concepts and deduplicate people per ingredient.",
    COC02 = "Use the incident-condition and post-diagnosis treatment selection, then derive inclusive treatment duration with a fixed per-person reduction and public bounds/bins.",
    COC05 = "Define the first qualifying infarction with the required prior observation and follow-up; derive the person-level death indicator within the declared outcome window.",
    COC06 = "Define the first qualifying infarction and prior observation; match subsequent death and derive a bounded elapsed time per person, without raw extrema.",
    COC07 = "Resolve the public phenotype/procedure concept sets and require the diagnostic procedure within the specified pre-diagnosis window; count qualifying people rather than returning their rows.",
    COC08 = "Resolve the public phenotype and measurement concepts, thresholds and temporal window; count qualifying people rather than returning person/date rows.",
    COC09 = "Define the disease concept mappings and person-level indicator, plus a complete producer-known public regional domain; derive regional rates from protected numerators/denominators, never observed arbitrary state labels.",
    COC10 = "Define index-condition episodes and drug, surgery and therapy within the post-index window; derive the fixed mutually exclusive treatment class and a bounded condition duration per person.",
    COC11 = "Define index-condition episodes and post-index drug, surgery and therapy flags; assign the fixed mutually exclusive public treatment classes before person-level counting.",
    DER05 = "Resolve the declared indication relationships and ingredient ancestry; prepare distinct person/drug membership and a complete public drug domain before protected proportions.",
    DER06 = "Resolve the selected drug-class descendants and ingredient ancestry; prepare distinct person/drug membership and the complete public domain before protected proportions.",
    DEX10 = "Specify the index-drug concept set and calendar window, select exposed people, then derive their concomitant drug memberships in that same window without duplicate person/drug rows.",
    DEX11 = "Resolve generic-to-brand vocabulary relationships and exposure source-concept mappings; retain complete public brand categories and bounded per-person contributions for the protected brand distribution.",
    DEX14 = "Resolve both drug-class descendant sets and same-person overlapping exposure intervals; derive one bounded co-exposure outcome per eligible person.",
    DEX15 = "Resolve the drug-class descendants and first exposure per person; enforce the specified prior-observation/follow-up windows and derive follow-up length in public bins.",
    DEX16 = "Resolve ingredient descendants, exposure-to-era membership and days-supply sums within each treatment period; define fixed contribution caps, a person reduction and finite adherence bounds.",
    DEX19 = "Resolve the indication's public descendant drug set and restrict to standard RxNorm Drug concepts; prepare the qualifying person population for protected counting.",
    DEX20 = "Resolve the indication treatment set and condition set, derive first treatment and first diagnosis per person, then retain diagnoses preceding treatment before protected counting.",
    DEX21 = "Resolve public contraindication-to-condition relationships; require the same person's condition diagnosis on or before exposure and deduplicate qualifying people."
  )
  notes[[id]] %||% "Define the question's population, variables and strata using a typed recipe before release."
}

.omopQueryLibraryCompleteEntries <- function(handle, existing = list()) {
  audit <- .omopQueryLibraryRead("upstream_querylibrary_audit.json")
  definitions <- .omopQueryLibraryRead("querylibrary_definitions.json")
  if (!identical(audit$commit, definitions$source_commit) ||
      !identical(length(audit$queries), 201L) ||
      !identical(length(definitions$queries), 201L)) {
    stop("The complete QueryLibrary catalogue is inconsistent.", call. = FALSE)
  }
  def <- stats::setNames(lapply(definitions$queries, `[[`, "definition"),
                        vapply(definitions$queries, `[[`, character(1L), "upstream_id"))
  sticky <- .omopQueryLibraryStickyCatalog()
  automatic <- .omopQueryLibraryAutomatic()
  patient_ports <- .omopQueryLibraryPatientSpecs()
  entries <- list()
  for (query in audit$queries) {
    id <- query$upstream_id
    name <- paste0("dsomop:querylibrary.", id)
    definition <- def[[id]]
    if (!is.character(definition) || length(definition) != 1L || !nzchar(definition)) {
      stop("QueryLibrary analysis has no definition.", call. = FALSE)
    }
    source <- list(repository = audit$source, commit = audit$commit,
                   version = audit$source_version, id = id, path = query$path,
                   sha256 = query$sha256,
                   url = paste0(audit$source, "/blob/", audit$commit, "/",
                                audit$query_root, "/", query$path))
    public <- identical(query$triage_class, "vocabulary_reference_metadata")
    row <- sticky[sticky$upstream_id == id, , drop = FALSE]
    native <- automatic[[id]]
    target <- if (!is.null(native)) existing[[paste0("dsomop:", native[[1L]])]] else NULL
    if (!is.null(target)) {
      entry <- target
      entry$name <- name
      entry$description <- paste(query$title, native[[2L]])
      entry$meta$alias_target <- target$name
      entry$meta$availability <- "supported"
      entry$meta$querylibrary_semantics <- native[[2L]]
      entry$meta$querylibrary_original_output <- "protected_variant"
      entry$disclosure$class <- "protected_patient_aggregate"
      entry$disclosure$protection <- "existing_reviewed_analysis_route"
      entry$disclosure$rationale <- paste(query$triage_reason,
                                          "Uses the unchanged target's release contract.")
    } else if (!is.null(patient_ports[[id]])) {
      entry <- .omopQueryLibraryPatientEntry(id, query, patient_ports[[id]])
    } else if (public) {
      spec <- .omopQueryLibraryReferenceSpec(id)
      run <- local({ qid <- id; function(handle, ctx, params) {
        .omopQueryLibraryReferenceRun(handle, qid, params)
      } })
      entry <- .omopAnalysisEntry(
        name, query$title, "vocabulary", spec$params,
        list(kind = "r", fn = run),
        list(tables = unlist(spec$tables, use.names = FALSE), packages = character()),
        .omopAnalysisDisclosure(unit = "reference", gate = "closed_public_reference"),
        .omopAnalysisScope(FALSE, FALSE, 0L),
        meta = list(adapter = "querylibrary_reference", availability = "supported",
                    public_vocabulary_metadata = !identical(id, "CS01"),
                    reference_signature = spec$sql_sha256,
                    output_fields = unlist(spec$output_fields, use.names = FALSE),
                    catalogue_pooling = .omopPoolingNotPoolable(
                      "Reference data describe local vocabulary/structural metadata; counts are not additive across sites."))
      )
      entry$disclosure$class <- if (id == "CS01") "structural_metadata" else "public_vocabulary"
      entry$disclosure$protection <- if (id == "CS01") "structural_count_suppression_and_banding" else "closed_vocabulary_tables"
      entry$disclosure$rationale <- if (id == "CS01") {
        "Counts care sites by public place-of-service concept; no person/event table is read. Structural counts are suppressed and banded."
      } else {
        "Only public OMOP vocabulary tables are read. Vocabulary entity counts and labels contain no patient contribution; no person threshold applies."
      }
      entry$meta$querylibrary_semantics <- paste(c(
        "Reviewed parameterized reference port. The as_of_date default, when present, is pinned to 2026-12-01.",
        unlist(spec$corrections, use.names = FALSE)), collapse = " ")
      entry$meta$querylibrary_original_output <- "reference_port"
    } else {
      prepared <- nrow(row) == 1L
      route <- if (prepared) "typed_recipe_sticky_release" else "private_typed_recipe_assignment"
      guidance <- if (prepared) paste0(
        "Preparation: ", .omopQueryLibraryPreparationNotes(id), " ",
        "Prepare the population, variables and strata described by QueryLibrary ", id,
        " using a typed recipe, then call ds.omop.querylibrary.sticky.release(",
        "omop_querylibrary_sticky(\"", id, "\", ..., preparation = recipe)). ",
        "The release returns only the named bounded primitive, not the original rows, extrema or labels."
      ) else paste0(
        "QueryLibrary ", id, " selects one person or one episode. Retain the ",
        "result privately through a typed recipe/plan assignment. Individual ",
        "rows and selected-person statistics cannot be released."
      )
      run <- local({ message <- guidance; function(handle, ctx, params) {
        stop(message, call. = FALSE)
      } })
      entry <- .omopAnalysisEntry(
        name, paste(query$title, guidance), tolower(dirname(query$path)), list(),
        list(kind = "r", fn = run),
        list(tables = unlist(query$tables, use.names = FALSE), packages = character()),
        .omopAnalysisDisclosure(unit = "person", gate = route),
        .omopAnalysisScope(FALSE, FALSE, 0L),
        meta = list(adapter = "querylibrary_catalogue",
                    availability = if (prepared) "preparation_required" else "private_only",
                    route_instructions = guidance,
                    catalogue_pooling = .omopPoolingNotPoolable(
                      "Prepare and release through the typed primitive's own pooling contract."))
      )
      entry$disclosure$class <- if (!prepared) "private_person_or_event_rows" else if (
        row$redesign_scope == "aggregate_of_private_rows") "private_rows_with_protected_aggregate" else if (
          row$redesign_scope == "public_domain_aggregate") "source_labels_with_public_domain_aggregate" else if (
            row$redesign_scope == "coarse_public_geography") "fine_geography_with_coarse_aggregate" else "patient_aggregate"
      entry$disclosure$protection <- route
      entry$disclosure$rationale <- paste(query$triage_reason, guidance)
      if (prepared && row$statistic %in% c("categorical_histogram", "bounded_distinct", "binary_rate")) {
        entry$meta$route_instructions <- paste(guidance,
          "Categorical views require a complete domain sealed by the producer or a built-in OMOP domain; analyst-supplied levels alone never authorize a new domain.")
      }
      if (prepared) entry$meta$sticky_mapping <- as.list(row[1L, , drop = FALSE])
      entry$meta$querylibrary_original_output <- if (prepared) "protected_variant" else "private_only"
    }
    entry$disclosure$disclosive <- !public || identical(id, "CS01")
    entry$meta$querylibrary_id <- id
    entry$meta$upstream <- source
    entry$meta$definition <- definition
    entry$meta$upstream_output_fields <- unlist(query$output_fields, use.names = FALSE)
    entry$meta$upstream_disclosure_class <- query$triage_class
    entries[[name]] <- entry
  }
  entries
}
