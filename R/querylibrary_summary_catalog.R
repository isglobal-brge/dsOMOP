#' List reviewed typed QueryLibrary summaries (Aggregate)
#' @name omopQueryLibrarySummaryCatalogDS
#' @return Public mappings of upstream questions to nfilter summary primitives.
.omopQueryLibrarySummaryCatalog <- function() {
  registry <- jsonlite::fromJSON(system.file("queries", "summary_registry.json", package = "dsOMOP"), simplifyVector = FALSE)
  audit <- jsonlite::fromJSON(system.file("queries", "upstream_querylibrary_audit.json", package = "dsOMOP"), simplifyVector = FALSE)
  if (!identical(registry$source$commit, audit$commit)) stop("Inconsistent QueryLibrary pins.", call. = FALSE)
  rows <- lapply(registry$mapping_groups, function(g) data.frame(
    upstream_id = unlist(g$upstream_ids), family = g$id, statistic = g$statistic,
    reducer = g$reducer, redesign_scope = g$redesign_scope %||% "bounded_aggregate", source_commit = audit$commit, literal_sql_authorized = FALSE))
  out <- do.call(rbind, rows)
  out <- out[vapply(out$upstream_id, .omopQueryLibraryReleaseAllowed, logical(1)), , drop = FALSE]
  out[order(out$upstream_id), , drop = FALSE]
}

#' @rdname omopQueryLibrarySummaryCatalogDS
#' @export
omopQueryLibrarySummaryCatalogDS <- function() {
  on.exit(.omopCoreValidateOutput("omopQueryLibrarySummaryCatalogDS", returnValue(), environment()), add = TRUE)
  .dsomopRequireCommunityTool()
  .omopQueryLibrarySummaryCatalog()
}
