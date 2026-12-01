# Reviewed CDM 5.3/5.4 Visit attributes. "source" in the 5.3 admission
# name describes the place of origin, not a source-vocabulary identifier.
# https://ohdsi.github.io/CommonDataModel/cdm53.html#visit_occurrence
# https://ohdsi.github.io/CommonDataModel/cdm54.html#visit_occurrence
.standardVisitConceptColumns <- function() {
  c("admitting_source_concept_id", "admitted_from_concept_id",
    "discharge_to_concept_id", "discharged_to_concept_id")
}

.sourceConceptColumn <- function(column, table = NULL) {
  column <- tolower(column)
  grepl("(^|_)source_concept_id$", column) &
    !(column %in% .standardVisitConceptColumns() &
        (length(table) == 1L && tolower(table) %in% c("visit_occurrence", "visit_detail")))
}
