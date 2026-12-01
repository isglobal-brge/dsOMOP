These are public release definitions, not executable upstream SQL or exported
patient data. `upstream.json` pins the repositories, releases and commits checked
on 2026-12-01. Every analysis SQL or source model has its own SHA256 provenance.

Rebuild with Python 3 (standard library only):

    python3 tools/fetch-ohdsi-upstream.py /path/to/scratch/upstream
    python3 tools/build-ohdsi-catalogues.py /path/to/scratch/upstream

After installing this worktree into the development R library, rebuild the
per-entry audit matrix (no database or analysis execution):

    Rscript tools/build-ohdsi-coverage.R

`dsomop-coverage.json` records every definition, upstream pin, disclosure class,
rationale, protection route, availability and added/updated status relative to
the integration baseline. Its baseline identifiers are audit provenance, not
an installed-package version.

`achilles.csv` includes all 294 analyses from Achilles v1.7.2. SQL hashes identify
the upstream definition; dsOMOP runs reviewed native kernels and reports any
coarsening or bounded estimand in `ds.omop.analysis.get()`.

`hades-result-models.json` preserves the release result models of the exposed
HADES families. A result model describes a table, not a universal analysis ID.
Native analysis variants and supported result readers are marked separately
from definitions requiring an interoperability adapter. EvidenceSynthesis has
no such result-model CSV; its existing aliases remain per-site native inputs
for client-side synthesis, not claimed upstream `es_*` physical tables.

`feature-extraction.json` retains all four Prespec namespaces. Their numeric IDs
are not interchangeable. Exact temporal covariate conventions belong to the
FeatureExtraction interoperability adapter; person covariates stay private.

Source definitions originate in the linked OHDSI repositories and
darwin-eu/TreatmentPatterns, under Apache License 2.0; see `OHDSI-LICENSE` and
`OHDSI-NOTICE`. The
repository URLs, commit, file path and digest accompany each source model.
QueryLibrary provenance and licence notices are in `inst/queries`.
