# Run after installing this worktree into the development library:
# Rscript tools/build-ohdsi-coverage.R
# Discovery is static: no database, patient data or analysis execution.
args <- commandArgs(trailingOnly = FALSE)
file <- sub("^--file=", "", args[grepl("^--file=", args)])
root <- normalizePath(file.path(dirname(file), ".."))
library(dsOMOP)
`%||%` <- function(x, y) if (is.null(x)) y else x
h <- new.env(parent = emptyenv()); h$target_dialect <- "sqlite"
registry <- suppressWarnings(getFromNamespace(".omopAnalysisRegistry", "dsOMOP")(h))
rows <- lapply(registry, function(e) {
  list(name = e$name, adapter = e$meta$adapter, mode = e$mode,
    availability = e$meta$availability %||% "supported",
    disclosive = e$disclosure$disclosive,
    disclosure_class = e$disclosure$class,
    protection_route = e$disclosure$protection,
    rationale = e$disclosure$rationale,
    definition = e$meta$definition,
    upstream = e$meta$upstream,
    route_instructions = e$meta$route_instructions,
    alias_target = e$meta$alias_target)
})
jsonlite::write_json(list(schema_version = 1L, analyses = unname(rows)),
  file.path(root, "inst/catalogues/dsomop-coverage.json"), pretty = TRUE, auto_unbox = TRUE, null = "null")
summary <- as.data.frame(table(vapply(rows, function(x) {
  if (grepl("^dsomop:querylibrary[.]", x$name)) "QueryLibrary" else
  if (grepl("^dsomop:achilles[.]", x$name)) "Achilles" else
  if (grepl("^dsomop:hades[.]featureextraction[.]", x$name)) "FeatureExtraction" else
  if (grepl("^dsomop:hades[.]", x$name)) "HADES result model" else "Existing native/other"
}, character(1)), vapply(rows, `[[`, character(1), "availability")))
print(summary[summary$Freq > 0, ], row.names = FALSE)
