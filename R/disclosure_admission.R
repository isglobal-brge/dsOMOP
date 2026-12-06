.omopDisclosureRefuse <- function(id, reason) {
  stop("Closed: ", id, ". ", reason,
       " This refusal cannot be disabled by server settings.", call. = FALSE)
}

.omopCatalogueDecision <- function(name) {
  .omopCatalogueDisclosurePolicy()[[name]] %||% list(
    classification = "DISCLOSIVE", dsbase_equivalent = "",
    reason = "No immutable dsBase-equivalent release contract exists for this item.")
}

.omopAssertCatalogueRelease <- function(name) {
  decision <- .omopCatalogueDecision(name)
  if (!identical(decision$classification, "SAFE"))
    .omopDisclosureRefuse(name, decision$reason)
  invisible(TRUE)
}

.omopAttachReleaseDecisions <- function(entries) {
  for (name in names(entries)) {
    decision <- .omopCatalogueDecision(name)
    entries[[name]]$disclosure$classification <- decision$classification
    entries[[name]]$disclosure$dsbase_equivalent <- decision$dsbase_equivalent
    entries[[name]]$disclosure$rationale <- decision$reason
    entries[[name]]$disclosure$disclosive <- decision$classification == "DISCLOSIVE"
    if (decision$classification == "DISCLOSIVE" && entries[[name]]$mode != "assign") {
      entries[[name]]$meta$availability <- "closed"
      entries[[name]]$meta$route_instructions <- decision$reason
      entries[[name]]$compute <- list(kind = "r", fn = local({
        id <- name; why <- decision$reason
        function(handle, ctx, params) .omopDisclosureRefuse(id, why)
      }))
    }
  }
  entries
}

.omopQueryLibraryReleaseAllowed <- function(id) {
  identical(.omopCatalogueDecision(paste0("dsomop:querylibrary.", id))$classification, "SAFE")
}
