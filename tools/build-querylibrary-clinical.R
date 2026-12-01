#!/usr/bin/env Rscript
# Rebuild the reviewable clinical-selector manifest from code-owned definitions.
# No patient SQL or database connection is needed; source hashes refer to the
# same pinned QueryLibrary corpus used by build-querylibrary-complete.py.
args <- commandArgs(trailingOnly = FALSE)
script <- sub("^--file=", "", args[grepl("^--file=", args)])
root <- normalizePath(file.path(dirname(script), ".."))
env <- new.env(parent = baseenv())
sys.source(file.path(root, "R", "querylibrary_clinical_sources.R"), env)
audit <- jsonlite::fromJSON(file.path(root, "inst", "queries", "upstream_querylibrary_audit.json"), simplifyVector = FALSE)
specs <- env$.omopQueryLibraryClinicalSpecs()
queries <- lapply(names(specs), function(id) {
  source <- Filter(function(q) identical(q$upstream_id, id), audit$queries)[[1L]]
  spec <- specs[[id]]
  list(upstream_id = id, source_sha256 = source$sha256,
       tables = unique(c(spec$clinical_tables, "person")), parameters = spec$clinical_params,
       metric = spec$metric, strata = c(if (spec$by_concept) "concept_id",
         if (identical(spec$group, "zip_outcome")) c("zip_leading_digit", "case_status") else spec$group),
       histogram_edges = if (spec$metric == "records") NULL else if (!is.null(spec$histogram_edges)) spec$histogram_edges else c(0, 1, 2, 5, 10, 20, 50, 100),
       definition = spec$note,
       protection = "fixed_coarsening_distinct_person_suppression_and_banding")
})
payload <- list(schema_version = 1L, source_commit = audit$commit,
                implementation_sha256 = digest::digest(file = file.path(root, "R", "querylibrary_clinical_sources.R"), algo = "sha256"),
                queries = queries)
jsonlite::write_json(payload, file.path(root, "inst", "queries", "querylibrary_clinical_selections.json"), pretty = TRUE, auto_unbox = TRUE, null = "null")
cat("Wrote", length(queries), "closed clinical selectors.\n")
