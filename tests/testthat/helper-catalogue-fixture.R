# Exhaustive catalogue microchecks; one small synthetic CDM, no vendor suite.
.catalogue_micro_handle <- function() {
  h <- create_test_handle(40)
  fields <- utils::read.csv(system.file("ohdsi", "OMOP_CDMv5.4_Field_Level.csv",
    package = "dsOMOP"), stringsAsFactors = FALSE)
  tables <- c("person", "observation_period", "provider", "location", "care_site",
    "visit_occurrence", "visit_detail", "condition_occurrence", "drug_exposure",
    "drug_era", "condition_era", "procedure_occurrence", "observation",
    "measurement", "device_exposure", "payer_plan_period", "cost", "note", "death")
  for (table in tables) {
    f <- fields[fields$cdmTableName == table, ]
    x <- stats::setNames(lapply(seq_len(nrow(f)), function(i) {
      name <- f$cdmFieldName[i]; type <- f$cdmDatatype[i]
      if (name == "year_of_birth") return(rep(1980L, 40))
      if (name == "cost_domain_id") return(rep("Drug", 40))
      if (grepl("date", type)) return(rep(if (grepl("end", name)) "2022-12-31" else "2020-01-01", 40))
      if (grepl("integer|bigint|float", type)) return(if (name == "person_id" ||
        name == paste0(table, "_id")) 1:40 else rep(1L, 40))
      rep("", 40)
    }), f$cdmFieldName)
    DBI::dbWriteTable(h$conn, table, as.data.frame(x), overwrite = TRUE)
  }
  # Empty public vocabulary relation schemas complete the pinned query corpus.
  for (table in setdiff(unique(fields$cdmTableName), DBI::dbListTables(h$conn))) {
    f <- fields[fields$cdmTableName == table, ]
    x <- stats::setNames(lapply(f$cdmDatatype, function(type)
      if (grepl("integer|bigint|float", type)) numeric() else character()), f$cdmFieldName)
    DBI::dbWriteTable(h$conn, table, as.data.frame(x), overwrite = TRUE)
  }
  h$blueprint <- NULL
  h
}
