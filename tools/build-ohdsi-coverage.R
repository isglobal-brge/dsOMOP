# Run after installing this worktree into the development library:
# Rscript tools/build-ohdsi-coverage.R
# Discovery is static: no database, patient data or analysis execution.
args <- commandArgs(trailingOnly = FALSE)
file <- sub("^--file=", "", args[grepl("^--file=", args)])
root <- normalizePath(file.path(dirname(file), ".."))
pkgload::load_all(root, quiet = TRUE)
`%||%` <- function(x, y) if (is.null(x)) y else x
h <- new.env(parent = emptyenv()); h$target_dialect <- "sqlite"
registry <- suppressWarnings(getFromNamespace(".omopAnalysisRegistry", "dsOMOP")(h))
# The old precomputed-reader allowlist is intentionally unchanged by this job;
# it identifies the 70 Achilles entries present in the integration baseline.
original_achilles <- paste0("dsomop:achilles.",
  getFromNamespace(".achilles_catalog_static", "dsOMOP")()$analysis_id)
rows <- lapply(registry, function(e) {
  list(name = e$name, adapter = e$meta$adapter, mode = e$mode,
    description = e$description, parameters = e$params,
    change = if (grepl("^dsomop:(querylibrary|hades)[.]", e$name) ||
      (grepl("^dsomop:achilles[.]", e$name) && !e$name %in% original_achilles))
      "added_catalogue_entry" else "reviewed_metadata_and_disclosure",
    availability = e$meta$availability %||% "supported",
    classification = e$disclosure$classification,
    dsbase_equivalent = e$disclosure$dsbase_equivalent,
    disclosive = e$disclosure$disclosive,
    disclosure_class = e$disclosure$class,
    release_rule = e$disclosure$release_rule,
    rationale = e$disclosure$rationale,
    definition = e$meta$definition,
    upstream = e$meta$upstream,
    route_instructions = e$meta$route_instructions,
    alias_target = e$meta$alias_target)
})
jsonlite::write_json(list(schema_version = 1L,
  baseline = list(server = "ac1bdc1", client = "2e31f3a7", removed_analyses = character()),
  analyses = unname(rows)),
  file.path(root, "inst/catalogues/dsomop-coverage.json"), pretty = TRUE, auto_unbox = TRUE, null = "null")
summary <- as.data.frame(table(vapply(rows, function(x) {
  if (grepl("^dsomop:querylibrary[.]", x$name)) "QueryLibrary" else
  if (grepl("^dsomop:achilles[.]", x$name)) "Achilles" else
  if (grepl("^dsomop:hades[.]featureextraction[.]", x$name)) "FeatureExtraction" else
  if (grepl("^dsomop:hades[.]", x$name)) "HADES result model" else "Existing native/other"
}, character(1)), vapply(rows, `[[`, character(1), "availability")))
print(summary[summary$Freq > 0, ], row.names = FALSE)
