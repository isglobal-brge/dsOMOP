

#' Build one evidence-synthesis delegate onto a per-site PLR canonical
#'
#' Overlays \code{dsomop:ohdsi.evidence_synthesis.<table_name>} onto the
#' per-site canonical \code{builder()} (e.g. \code{.omopCmEffectEstimateEntry}),
#' preserving its compute / disclosure / scope verbatim and only re-labelling the
#' id, table name, and description (a note that the value is a per-site estimate
#' to meta-analyze client-side). Mirrors \code{\link{.ohdsiSccsAliasEntry}}.
#'
#' @param table_name Character; the es_* table id this delegate overlays.
#' @param builder Zero-arg builder of the per-site canonical entry to delegate to.
#' @return An \code{omop_analysis_entry} keyed by the es_* overlay id.
#' @keywords internal
.ohdsiEvidenceSynthesisAliasEntry <- function(table_name, builder) {
  canonical <- builder()
  name <- paste0("dsomop:ohdsi.evidence_synthesis.", table_name)
  fn <- function(handle, ctx, params) builder()$compute$fn(handle, ctx, params)
  note <- paste0(" NOTE: this is the PER-SITE estimate (cross-database ",
                 "meta-analysis is performed CLIENT-side over the per-site ",
                 "log-estimate + SE via dsOMOPClient::ds.omop.meta.effect_",
                 "estimate); a single site cannot compute a pooled estimate.")
  .omopAnalysisEntry(
    name        = name,
    description = paste0(canonical$description, note),
    domain      = canonical$domain,
    params      = canonical$params,
    compute     = list(kind = "r", sql = NULL, fn = fn,
                       plot = canonical$compute$plot),
    dependencies = canonical$dependencies,
    disclosure  = canonical$disclosure,
    scope = .omopAnalysisScope(
      accepts_cohort  = isTRUE(canonical$scope$accepts_cohort),
      accepts_tables  = isTRUE(canonical$scope$accepts_tables),
      max_tables      = canonical$scope$max_tables %||% 1L,
      requires_cohort = isTRUE(canonical$scope$requires_cohort)),
    mode  = "aggregate",
    meta  = list(adapter      = canonical$meta$adapter %||% "ohdsi_live",
                 tool_id      = "evidence_synthesis",
                 table_name   = table_name,
                 alias_target = canonical$name)
  )
}

#' Emit the live evidence-synthesis per-site delegate entries
#'
#' Overlays the four precomputed \code{dsomop:ohdsi.evidence_synthesis.es_*}
#' registry ids with live delegates onto their per-site PLR canonical ports (see
#' file header). The read-precomputed es_* path is now dead for these ids — the
#' client meta-analyzes the per-site estimates these emit. Takes \code{handle}
#' for signature parity with the other pack registrars (no DB I/O at build time).
#'
#' @param handle CDM handle (signature parity; not queried at build time).
#' @return Named list of \code{omop_analysis_entry} objects keyed by es_* id.
#' @keywords internal
.ohdsiPackEvidenceSynthesisEntries <- function(handle) {
  entries <- list(
    .ohdsiEvidenceSynthesisAliasEntry("es_cm_result",
                                      .omopCmEffectEstimateCanonicalEntry),
    .ohdsiEvidenceSynthesisAliasEntry("es_sccs_result",
                                      .omopSccsIncidenceRateRatio),
    .ohdsiEvidenceSynthesisAliasEntry("es_cm_diagnostics_summary",
                                      .omopCmDiagnosticsSummaryCanonicalEntry),
    .ohdsiEvidenceSynthesisAliasEntry("es_sccs_diagnostics_summary",
                                      .omopSccsAssumptionChecks)
  )
  stats::setNames(entries, vapply(entries, function(e) e$name, character(1)))
}
