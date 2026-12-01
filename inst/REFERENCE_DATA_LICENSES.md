# Installed resource licences

`REFERENCE_DATA_LICENSES.csv` lists every file installed from `inst/`, its
licence, provenance key and SHA-256. The inventory itself is MIT and omits its
own checksum. The licence micro-test checks both source completeness and
installed bytes; additions and changes require an explicit inventory review.

The package's original work remains MIT. Apache-2.0 resources retain their
separate permissive terms and notices below; they are not relicensed as MIT.

- `project`: dsOMOP-authored metadata, disclosure classifications, role and
  operator registries, SQL templates, wire schemas, examples, synthetic
  acceptance data, resource connector UI and documentation. These use the
  package's MIT licence. The 80 SQL templates identify dsOMOP as author;
  `queries/QUERY_REFERENCE.md` describes their local implementation. References
  to other query services are not bundled implementations of those services.
- `clinical-publications`: the independently transcribed clinical coding and
  point facts in `clinical/elixhauser.csv`, MIT for this implementation.
  `clinical/README.md` cites the publications, consulted copies and build script.
- `hip-apache`: the three `derived/pregnancy_hip_*.csv` files are transformed
  from PregnancyIdentifier commit `47666d6043b483dc12cfe45a7d051f391a3c594d`.
  The pinned repository's [Apache-2.0 declaration](https://github.com/darwin-eu/PregnancyIdentifier/blob/47666d6043b483dc12cfe45a7d051f391a3c594d/LICENSE.md)
  applies. `derived/pregnancy_hip_SOURCE.md` records all transformations and
  publication lineage; `derived/pregnancy_hip_APACHE-2.0.md` retains the licence.
  Concept names were omitted; these files contain numeric concept IDs,
  outcome labels and timing parameters. No WHO DDD table is bundled.
- `cdm-apache`: the four `ohdsi/OMOP_CDMv5.*.csv` files are unchanged upstream
  CommonDataModel resources; `ohdsi/cdm_columns.csv` is a reduced union of
  their column identities. The pinned R package explicitly declares
  Apache-2.0 in both [v5.3.2 DESCRIPTION](https://github.com/OHDSI/CommonDataModel/blob/dd85c0d30bb3dd4bd16c5dbef7dbf9dd93075fa2/DESCRIPTION)
  and [v5.4.2 DESCRIPTION](https://github.com/OHDSI/CommonDataModel/blob/aa047a3c620b5c842b4370a0c965e2aa72203b1d/DESCRIPTION).
  The source hashes and revisions remain in `ohdsi/UPSTREAM_METADATA.json`.
  See `NOTICE` and `APACHE-2.0.txt` for attribution and terms.
- `query-audit-apache`: `queries/upstream_querylibrary_audit.json` contains
  query titles and factual audit metadata from OHDSI QueryLibrary commit
  `df8a21074b08519e581ca1afb7510468538117a4`, plus dsOMOP classifications.
  It contains no upstream SQL. This adapted catalogue retains Apache-2.0,
  declared by the [pinned package](https://github.com/OHDSI/QueryLibrary/blob/df8a21074b08519e581ca1afb7510468538117a4/DESCRIPTION).
- `vocabulary-facts`: `contracts/ohdsi-webapi-concepts.json` and
  `ohdsi/reviewed_concepts.csv` are project-curated factual identifiers and
  provenance under MIT for this compilation. Display labels are CDM field
  names, mathematical operators and ISO currency codes. They do not bundle a
  clinical terminology dictionary. Runtime clinical vocabulary stays local.

Growth calculations use the exported functions in the separately installed
WHO `anthro` and `anthroplus` dependencies. No WHO reference table is installed
by dsOMOP. Test-only synthetic known answers and an optional independent
`comorbidity` oracle do not supply shipped reference data.
