# Public per-analysis disclosure metadata, attached after aliases and protected
# release contracts resolve. The metadata describes the route; it cannot grant
# a runtime exemption from a gate or make an external pack a trusted adapter.
.omopAnalysisAttachDisclosureClasses <- function(entries) {
  pins <- jsonlite::fromJSON(system.file("catalogues", "upstream.json", package = "dsOMOP"),
                            simplifyVector = FALSE)$sources
  upstream_achilles <- .omopAchillesUpstream()
  tool_packages <- c(cohort_diagnostics = "CohortDiagnostics", cohort_method = "CohortMethod",
    characterization = "Characterization", plp = "PatientLevelPrediction",
    sccs = "SelfControlledCaseSeries", evidence_synthesis = "EvidenceSynthesis",
    cohort_incidence = "CohortIncidence", treatment_patterns = "TreatmentPatterns")
  for (id in names(entries)) {
    e <- entries[[id]]
    if (is.null(e$meta$definition)) e$meta$definition <- e$description
    tool <- e$meta$tool_id
    if (is.null(tool)) {
      prefix <- sub("^dsomop:([^.]*)[.].*$", "\\1", id)
      tool <- switch(prefix, fe = "feature_extraction", cm = "cohort_method",
        plp = "plp", sccs = "sccs", txpath = "treatment_patterns", NULL)
    }
    package <- if (identical(tool, "feature_extraction")) "FeatureExtraction" else tool_packages[tool]
    if (is.null(e$meta$upstream) && length(package) == 1L && !is.na(package)) {
      e$meta$upstream <- pins[[package]]
      e$meta$definition <- list(native = e$meta$definition,
        comparison = "Native dsOMOP estimand; not a claim of literal package or physical-result parity.")
    }
    if (is.null(e$meta$upstream) && grepl("^dsomop:achilles[.]", id)) {
      row <- upstream_achilles[upstream_achilles$analysis_id == e$meta$analysis_id, , drop = FALSE]
      if (nrow(row) == 1L) e$meta$upstream <- c(pins$Achilles,
        list(path = row$source_path, sha256 = row$sha256))
    }
    if (is.null(e$disclosure$class)) {
      release <- .omopToolsReleaseContract(e)
      unit <- e$disclosure$unit
      private <- identical(e$mode, "assign")
      public <- isTRUE(e$meta$public_vocabulary_metadata) ||
        identical(e$meta$adapter, "querylibrary_reference")
      if (private) {
        class <- "person_rows_private"
        route <- "private_assignment_then_final_release_gate"
        reason <- "Person rows stay server-side; only a subsequent reviewed aggregate may leave the server."
      } else if (public) {
        class <- "public_vocabulary"
        route <- "closed_public_metadata_schema"
        reason <- "Only public vocabulary definitions are selected; no patient-dependent presence, counts or ordering."
      } else if (!is.null(release)) {
        class <- paste0("protected_", release$class)
        route <- if (isTRUE(release$mixed)) "protected_components_and_person_gate" else
          if (is.null(release$run)) "person_gate_and_masked_statistics" else "deterministic_bounded_components"
        reason <- paste0("The closed estimand contract bounds person contributions and shares canonical noise owners; ",
          "support gates remain active. Unsupported exact statistics are masked on fallback routes.")
      } else if (identical(unit, "person")) {
        class <- "person_counts"
        route <- "minimum_person_suppression_and_banding"
        reason <- "Each count is a distinct-person basis; small cells are suppressed and admitted counts are banded."
      } else if (identical(unit, "record")) {
        class <- "record_counts_or_supported_model"
        route <- "same_stratum_person_gate_and_banding"
        reason <- "Record totals do not prove person support; the companion person basis and coupled statistic bases are required."
      } else if (identical(unit, "dist")) {
        class <- "distribution"
        route <- "minimum_person_distribution_gate_no_extrema"
        reason <- "Every declared person/value basis must meet the distribution floor; extrema are removed."
      } else {
        class <- "controller_only"
        route <- "strict_mode_refusal"
        reason <- "No reviewed analyst release contract exists for this administrative output."
      }
      e$disclosure$class <- class
      e$disclosure$protection <- route
      e$disclosure$rationale <- reason
    }
    e$disclosure$potentially_disclosive <- !identical(e$disclosure$class, "public_vocabulary")
    e$disclosure$disclosive <- e$disclosure$potentially_disclosive
    entries[[id]] <- e
  }
  entries
}
