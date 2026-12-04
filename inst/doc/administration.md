# Administering dsOMOP

This guide covers OMOP resources, database capabilities and server-local outputs.
Start with the [tagged installation and profile publication instructions](https://github.com/isglobal-brge/dsOMOP#datashield-administrators).
Use dsOMOP 2.10.15 with dsOMOPClient 2.10.14. Historical migration notes are in
[NEWS](https://github.com/isglobal-brge/dsOMOP/blob/main/NEWS.md); the [disclosure-control contract](https://github.com/isglobal-brge/dsOMOP/blob/main/DISCLOSURE_CONTROL.md)
defines the privacy boundary.

## Persistent server identity

On first use, dsOMOP automatically creates private state under the R service
user's `~/.dsomop`: directories use mode `0700` and secret files mode `0600`.
The pseudonym root is generated only when an actual OMOP handle first needs it;
the DP noise root is generated on first protected use. Installation and package
loading do not create or embed secrets. Concurrent workers converge on the same
durable root, and subsequent calls and service restarts reuse it automatically.
No administrator provisioning or key rotation is required for ordinary use.

Existing valid per-resource keys and roots are retained. Pseudonym keys are
resource-separated, and raw secret bytes are neither stored in DataSHIELD
handles nor returned to analysts. Public key IDs, provider and epoch identify
incompatible saved objects without revealing the secret. Manipulation preserves
the `dsomop_pseudonymization` contract; merge and row binding reject incompatible
keys, epochs, protocols or resource scopes. Historical objects lacking that
contract are recreated from their resource rather than accepted on the strength
of token-looking strings.

Optional deployments can use `DSOMOP_STATE_DIR`, the `file`, `injected` or
`scoped` pseudonym providers, `DSOMOP_PSEUDONYM_ROOT`, or resource-specific
`DSOMOP_PSEUDONYM_KEY_<resource-hash>` values. The default provider is `auto`.
Explicit option/environment conflicts, weak secrets, unsafe paths and failed
durability checks fail closed. `DSOMOP_PSEUDONYM_REQUIRE_EXISTING=true` is an
optional pre-provisioned-root policy, not an installation prerequisite.
The historical global `DSOMOP_PSEUDONYM_KEY` and raw-key handles remain rejected
unless the explicit legacy-global compatibility opt-in is enabled; this path
retains its cross-resource linkage risk.

State persistence follows the service user's filesystem. Ordinary restart and
package upgrade preserve the existing keys; replacing a container with an empty
home is a different storage lifecycle and is not covered by that guarantee.
Moving or deleting existing state changes key continuity. Root loss or rotation
invalidates existing tokens, and unsafe or substituted roots fail closed.
`DSOMOP_PSEUDONYM_EPOCH` defaults to 1 and is an optional lifecycle marker;
changing it does not itself rotate or derive a key.

## Creating OMOP CDM resources

OMOP resources use format `omop.dbi.db` and hold the connection details to OMOP CDM databases. Each declared database engine has its own resource factory: `postgresql`, `mysql`, `mariadb`, `sqlserver`, `synapse`, `pdw`, `oracle`, `redshift`, `bigquery`, `snowflake`, `spark`, `databricks`, `sqlite` or `duckdb`.

These resources contain the following parameters:
- `host`: The hostname or server/account identifier. For BigQuery this field is
  the GCP project ID.
- `port`: The port number on which the database server is listening.
- `database`: The database name (the BigQuery dataset). For file-based engines
  (SQLite, DuckDB) this is the path to the database file, and `host`/`port` are
  omitted.
- `cdm_schema` (optional): The schema holding the OMOP CDM tables. Defaults to
  the engine default (for PostgreSQL, `public`); when that schema holds no
  `person` table, the single schema that does is used (OHDSI Broadsea keeps its
  CDM in `demo_cdm`). When several schemas hold one, the connection stops and
  lists them: name the CDM schema in the resource.
- `vocabulary_schema` (optional): The schema holding the vocabulary tables.
  Defaults to the CDM schema, or to the single schema holding `concept` when
  the CDM schema has none.
- `results_schema` (optional): The schema holding cohorts, Achilles and other
  OHDSI result tables. Auto-detection is limited and should be pinned when the
  deployment uses a separate results daimon.
- `warehouse` / `driver` (backend-specific, optional): Snowflake warehouse or
  an ODBC driver-name override.
- TLS is optional and never required by default: the DataSHIELD server and
  the database sit inside the data owner's domain, often on one machine or one
  Docker network. A resource that leaves its TLS settings empty connects the
  way the driver does by default.
- PostgreSQL TLS options `sslmode`, `sslrootcert`, `sslcert` and `sslkey`.
  Without `sslmode` no mode reaches libpq, whose default (`prefer`, or
  `PGSSLMODE` when the R server sets it) uses TLS only when the database offers
  it. Optional modes `require`, `verify-ca` and `verify-full` enforce TLS.
- MySQL/MariaDB TLS options `ssl_required`, `ssl_ca`, `ssl_cert` and `ssl_key`.
  TLS is required, with a verified server certificate, only when
  `ssl_required=true` or TLS material is set; an optional `ssl_ca` supplies a
  server CA that is not already in the connector trust store. dsOMOP disables
  RMariaDB option-file groups so a host-level client configuration cannot
  change this. Required TLS sessions must negotiate TLS 1.2 or TLS 1.3.
- SQL Server, Synapse and PDW through Microsoft's ODBC drivers connect with
  `Encrypt=no` and `TrustServerCertificate=yes`, so Driver 18 does not require
  TLS either.

Where the backend uses username/password authentication, credentials are not URL
parameters: they are supplied separately as the resource identity and secret.
BigQuery and file-backed engines use the service account's configured cloud or
filesystem identity instead.

The resource uses these connection details to access the OMOP CDM database.

Resources created with the dsOMOP 1.x form (format `omop.cdm.db`, URL
`postgresql://host:port/db//dsomop::/schema:cdm/vocabulary_schema:vocab`, also
`mysql://` and `mariadb://`) keep working: dsOMOP reads them as the equivalent
2.x resource, with the same checks. The form only creates 2.x resources;
re-create old ones with it whenever convenient.

### Database support contract

The following matrix separates executable backend support from rendered SQL
contracts. A plan is admitted only when every typed
SQL helper it needs is available in the site's dialect and its materialisation
needs fit the backend. Unsupported constructs fail at preflight with
`dialect_unsupported`, naming the construct. `recipe_explain()` and the
capability `dialect` block expose `family`, `temporary_materialization`,
`typed_sql`, `sha256_sql` and `window_frames` before execution.

| helper or construct | used by | PostgreSQL | SQLite (RSQLite) | DuckDB | MySQL ≥ 8.0, MariaDB ≥ 10.2 | SQL Server, Synapse, PDW | Oracle | Redshift | BigQuery | Snowflake | Spark, Databricks |
|---|---|---|---|---|---|---|---|---|---|---|---|
| `.sqlDateAddDays` with expression operands | windows, ends, eras, TARs | ✓ interval arithmetic | ✓ `date(x, '+n day')` via `printf` | ✓ | ✓ `DATE_ADD(x, INTERVAL n DAY)` | ○ `DATEADD(day, n, x)` | ○ `x + n` | ○ `DATEADD` | ○ `DATE_ADD(x, INTERVAL n DAY)` | ○ `DATEADD` | ○ `DATE_ADD` |
| `.sqlDateDiffDays` with expression operands | offsets, durations, gaps | ✓ `(b - a)` | ✓ `julianday` | ✓ | ✓ `DATEDIFF(b, a)` | ○ `DATEDIFF(day, a, b)` | ○ `b - a` | ○ `DATEDIFF(day, a, b)` | ○ `DATE_DIFF` | ○ `DATEDIFF` | ○ `DATEDIFF` |
| `.sqlYear`, `.sqlMonthKey`, `.sqlCalendarFloor/Advance`, `.sqlMakeDate` | age, calendar bins, partitions | ✓ | ✓ `strftime` | ✓ | ✓ | ○ | ○ `TRUNC`, `ADD_MONTHS` | ○ | ○ | ○ | ○ |
| `.sqlDateLiteral` typed | predicates on dates, admin censoring | ✓ `DATE '…'` | ✓ text | ✓ | ✓ | ○ `CAST(… AS date)` | ○ `DATE '…'` | ○ | ○ `DATE '…'` | ○ | ○ `DATE '…'` |
| `.sqlLeast/.sqlGreatest` | ends, exposure overlap, censoring | ✓ | ✓ `MIN/MAX` scalar | ✓ | ✓ | ○ CASE | ○ | ○ | ○ | ○ | ○ |
| `.sqlRowNumber`, `LAG`, `LEAD`, `SUM/MAX OVER (ROWS …)` | selection, eras, partitions, long projections | ✓ | ✓ (runtime SQLite version read at preflight; frame feature executed in tests, never inferred from the package name) | ✓ | ✓ | ○ | ○ | ○ | ○ | ○ | ○ |
| `.sqlLosslessKey` (BIGINT cast) | identities, keys | ✓ | ✓ | ✓ | ✓ | ○ | ○ | ○ | ○ | ○ | ○ |
| `.sqlSha256Hex` (optional push-down of the matching order) | matching | ✓ `encode(sha256(...))` | ✗ (R fallback) | ✓ | ✓ `SHA2(x, 256)` | ○ `HASHBYTES` | ○ `STANDARD_HASH` | ○ `SHA2` | ○ `SHA256` | ○ `SHA2` | ○ `sha2` |
| EXISTS / NOT EXISTS, correlated COUNT, CTEs | criteria, visits, every fragment | ✓ | ✓ | ✓ | ✓ (version floor enforced) | ○ | ○ | ○ | ○ | ○ | ○ |
| session temp tables (rosters reused by several statements) | populations, set-ops, scope | ✓ | ✓ | ✓ | ✓ | ✗ preflight refusal when reuse is needed | ✗ | ✗ | ✗ | ✗ | ✗ |
| verification in this repository | | live CI | embedded tests | optional embedded | live CI | snapshot only | snapshot only | snapshot only | snapshot only | snapshot only | snapshot only |

✓ = an executable implementation covered by repository tests; ○ = a rendered
SQL contract without a live-backend validation claim; ✗ = unavailable. A connector
alone does not establish support for every plan shape. Runtime capabilities
report `family`, `temporary_materialization`, `typed_sql`, `sha256_sql` and
`window_frames`; inspect them through the client before choosing a plan.

SQLite preflight probes the runtime window-frame support. MySQL requires at
least 8.0 and MariaDB at least 10.2. The
[vendor integration workflow](https://github.com/isglobal-brge/dsOMOP/blob/main/.github/workflows/vendor-db-integration.yaml)
targets PostgreSQL 16, MySQL 8.4 and MariaDB 11.4; DuckDB execution tests are
conditional on its driver being installed. Test coverage describes the checked-in
suite, not a claim that every backend has been exercised in a particular
installation. Release evidence belongs in [NEWS](https://github.com/isglobal-brge/dsOMOP/blob/main/NEWS.md) and
[GitHub releases](https://github.com/isglobal-brge/dsOMOP/releases).

Database execution uses DBI: RPostgres (RPostgreSQL fallback), RSQLite, duckdb,
RMariaDB, odbc, ROracle or bigrquery as appropriate. DatabaseConnector is not a
runtime dependency. Optional controller-owned OHDSI SQL translation uses
SqlRender with no silent fallback. dsOMOP does not impose a universal TLS requirement; configure transport according to the deployment policy. Snapshot-only
families are SQL contracts, not live-database validation; cross-statement
roster reuse is refused on those families even when a single statement renders.

### OHDSI alignment and interoperability

The implementation follows OMOP table/field semantics and uses the following
OHDSI assets, but "aligned" does not mean that every HADES package is embedded:

- OMOP CDM metadata are vendored from official `CommonDataModel` releases:
  [v5.3.2 commit `dd85c0d30bb3dd4bd16c5dbef7dbf9dd93075fa2`](https://github.com/OHDSI/CommonDataModel/commit/dd85c0d30bb3dd4bd16c5dbef7dbf9dd93075fa2)
  and [v5.4.2 commit `aa047a3c620b5c842b4370a0c965e2aa72203b1d`](https://github.com/OHDSI/CommonDataModel/commit/aa047a3c620b5c842b4370a0c965e2aa72203b1d).
  [`UPSTREAM_METADATA.json`](../ohdsi/UPSTREAM_METADATA.json) pins each CSV SHA-256. If
  `CommonDataModel` is installed, its published CSV metadata can supply another
  explicitly supported version. An unknown version fails closed. Non-standard
  tables/columns are invisible unless the controller lists them in
  `dsomop.allowed_cdm_extensions`. That list grants visibility, not identifier
  semantics: unknown extension `*_id`, `*_key`, and `*_identifier` fields remain
  blocked (also when sensitive-column access is enabled); person keys are
  pseudonymized and explicitly listed `*_concept_id` fields retain their OMOP
  concept semantics.
- The package can consume standard cohort/result tables and selected Achilles
  results. Some catalog analyses are local ports with OHDSI-inspired IDs or
  output shapes; they are not calls into Achilles, CohortMethod,
  FeatureExtraction or other HADES packages.
- Every aggregate catalog entry exposes a closed, typed pooling contract to the
  client. Contracts identify grouping keys, presentation labels, additive
  sufficient statistics, reconstructible ratios and moments, inverse-variance
  effects, Kaplan-Meier risk sets, or an explicit non-poolable estimand. Physical
  OHDSI result tables have a separate reviewed contract endpoint, so a live
  catalog overlay can never be mistaken for the requested stored result table.
  Standard concept IDs, rather than human-readable labels, define cross-site
  identity when both are available.
- Two-arm CohortMethod ports use the pinned upstream default
  `keep first, truncate to second`: the first treatment in time wins, its era is
  truncated before the second starts when they overlap, and same-day first
  treatments are excluded. Both effective arms are re-gated before modelling;
  only the protected `cohort_overlap` diagnostic intentionally retains the raw
  arms. This contract is audited against OHDSI CohortMethod commit
  [`dd1a2a856ef608547a99d3db2d60d5c872f80dc6`](https://github.com/OHDSI/CohortMethod/blob/dd1a2a856ef608547a99d3db2d60d5c872f80dc6/inst/sql/CreateOrCountCohorts.sql#L62-L106).
- Circe/ATLAS JSON interoperability is a documented subset implemented by
  dsOMOPClient. `CirceR` and `CohortGenerator` are not runtime dependencies, and
  the package does not promise arbitrary Circe expression execution. Age
  criteria deliberately use the same annual expression as OHDSI Circe
  (`YEAR(event_date) - person.year_of_birth`), rather than silently inventing a
  birthday from nullable OMOP month/day fields; see the audited Circe-be source
  at [commit `498893689a9cf4f09c2a43cc893bb01116db7184`](https://github.com/OHDSI/Circe-be/blob/498893689a9cf4f09c2a43cc893bb01116db7184/src/main/java/org/ohdsi/circe/cohortdefinition/builders/ConditionOccurrenceSqlBuilder.java#L173-L176).
  Index-event cohorts likewise use the unique observation period covering the
  event as their default end. The supported Circe `DateOffset` subset can use
  `StartDate` or `EndDate` plus an integer day offset, always capped at the
  observation-period end; `EndDate + 0` requests the source-event end. This
  follows the audited [Circe cohort-end builder](https://github.com/OHDSI/Circe-be/blob/498893689a9cf4f09c2a43cc893bb01116db7184/src/main/java/org/ohdsi/circe/cohortdefinition/CohortExpressionQueryBuilder.java#L332-L338).
- Longitudinal analyses use OMOP's native repeated-row model: every source row
  remains a distinct fact and can attach to each compatible recurrent cohort
  episode. Public analytical time is deliberately `calendar_day`; same-day
  facts remain distinct and are ordered internally by their OMOP primary key,
  while source row identifiers and cross-episode linkage tokens stay private.
  A named person-level OHDSI estimand is the explicit exception: it selects one
  deterministic index episode per person and pre-aggregates recurrent outcomes,
  so repeated outcome facts can increase event counts without multiplying that
  person's time at risk.
- Multi-state plans accept the transition-matrix convention used by `mstate`
  and return its expanded `(Tstart, Tstop]` risk-set shape, class/`trans`
  attribute in memory, plus an explicit transition reference for Parquet
  interchange. This is interoperable with the experimental
  [OHDSI OmopMultistate snapshot](https://github.com/OHDSI/OmopMultistate/tree/51f40d41470c14f6e7bf86e1ee5334d244f5c0b8),
  but does not depend on it: dsOMOP keeps source events in schema-qualified SQL
  and feeds an ordered bounded-memory state machine instead of collecting the
  full event history into R. The public graph may contain cycles; it is fixed by
  the analyst and never inferred from private site data. Repeated observations
  of one state on one calendar day collapse to one state observation; public
  `priority` or `sequential` policies resolve distinct states observed that day.
  Sequential staged output labels its unit as
  `calendar_day_with_public_within_day_offsets`; the fractions are analytic,
  not observed timestamps.
  Across all longitudinal survival formats, malformed or incompletely observed
  episodes are excluded by SQL eligibility rules and the resulting eligible
  population is re-gated with the ordinary DataSHIELD person threshold. They do
  not create query-selective data-quality errors that could be used to probe
  private dates or event integrity.
- Sparse and temporal-covariate outputs use a FeatureExtraction-style shape,
  including reference tables, but are not FeatureExtraction `CovariateData`
  objects and do not implement its complete settings/covariate universe.
- FeatureExtraction analysis IDs and concept/code references used by local score
  adapters are audited against
  [v3.14.0 commit `53266f0233c2ee7cae127e8669ad35b0d60406ae`](https://github.com/OHDSI/FeatureExtraction/commit/53266f0233c2ee7cae127e8669ad35b0d60406ae).
  The adapters are explicitly not upstream-equivalent: they use
  `condition_occurrence`, local vocabulary/descendant rules and dsOMOP date
  semantics instead of FeatureExtraction's `condition_era`, cohort-relative
  windows and index-specific inclusion/exclusion SQL. The analysis-catalog
  comorbidity entry is a one-point-per-component burden approximation, not a
  published Charlson/DCSI/CHADS2/CHA2DS2-VASc/HFRS implementation.
- Standard concept IDs follow OMOP vocabulary semantics, but dsOMOP does not
  make different site vocabulary snapshots equivalent. Descendant/mapped
  expansion and local mappings must be versioned and compared for a federated
  phenotype.
- The Query Library is a local curated catalog, not a vendored or automatically
  synchronized copy of OHDSI QueryLibrary. A machine-readable per-query audit
  pins [upstream commit `df8a21074b08519e581ca1afb7510468538117a4`](https://github.com/OHDSI/QueryLibrary/commit/df8a21074b08519e581ca1afb7510468538117a4),
  file hashes, dependencies, output risks and redesign triage so drift is
  detectable; it does not enable any upstream query or imply local template
  lineage. See [the query reference](../queries/QUERY_REFERENCE.md) for provenance and the backlog.

### Staged outputs

`output_mode = "staged"` stores outputs in a private server-local directory and
assigns descriptors instead of final in-session data frames. Arrow produces one
Parquet file from bounded DBI fetches and row groups; without Arrow the fallback
is CSV. SQL-backed long-event, interval, survival,
temporal-covariate and person-period components stream without materialising
the complete result in R. Wide/features, baseline, person-level and other
in-memory outputs are still materialised before staging.

The path is readable only by the server OS identity (directory `0700`, files
`0600`). A descriptor is neither a client download URL nor a general export
permission. Another package running as the same OS account may implement the
reviewed descriptor contract; it should resolve files through
`omopStagedDatasetPath()` rather than trust the embedded path. That resolver
checks token confinement, type, expiry, owner-only permissions and the optional
non-secret pseudonym-key ID/epoch (required for person-bearing files). Every v2
plan descriptor must also carry a canonical component semantic contract (output
type/format/grain plus age/date semantics) and an output-level bundle contract.
The bundle binds sibling files to the same logical output and high-entropy
staging token without incorrectly requiring `personRef`, reference and sparse
components to have the same shape. The resolver accepts
`expected_semantic_contract` for exact same-shape comparisons and
`expected_bundle_contract` for compatible sibling comparisons; either mismatch
fails before a consumer opens the file. Comparing those contracts and key
identity prevents invalid combinations after policy, key or replica changes. A
different service account needs a separately reviewed broker.
Person-bearing staged output requires a resource-scoped provider; the deprecated
global legacy key is retained for historical in-memory tokens but is rejected
at this broader interoperability boundary.
The owner-only v2 `manifest.json` stores complete descriptors (including token,
origin, pseudonymization, component semantics and bundle semantics) with
explicit JSON nulls. Internal `.readStagingManifest()` reconstructs and resolves
each descriptor through the same validation path, rather than treating a
partial manifest projection as an authority.
Row/byte/output/directory limits and TTL cleanup reduce resource exhaustion, but
production deployments still need filesystem quotas and a controller-owned
periodic cleanup job.

Extraction shape is also bounded before expensive R-side expansion. The
server defaults are `dsomop.max_feature_specs = 1000`,
`dsomop.max_pivot_concepts = 1000`, `dsomop.max_output_columns = 5000` and
`dsomop.max_temporal_bins = 10000`, plus filter depth/nodes/values of
32/1,024/10,000, 100 outputs per plan and 256 live temporary tables per handle.
They bound explicit features, wide/sparse/temporal expansion, recursive filter
work, multi-output amplification and session-owned database state. These are
controller-configurable operational resource caps, not statistical disclosure
parameters. A federated request uses the lowest compatible advertised plan cap;
each server independently enforces its handle-state cap.

### Creating resources from GUI

In the project's **Resources** panel, choose **Add Resource**, then the
**OMOP CDM** category and the database engine. Enter the connection parameters
above and store the database credentials with the resource.

### Creating resources from the R console

If you are using an Opal server and have access to an administrator account, you can create the OMOP CDM resources from the R console using the `opalr` package. If you do not have the `opalr` package installed, you can install it using the following command:
```R
install.packages("opalr")
```

To create a login object for the server, change the following code to match your specific server details and administrator credentials:
```R
# Set OPAL_URL and OPAL_ADMIN_TOKEN locally before running this example.
o <- opalr::opal.login(url = Sys.getenv("OPAL_URL"),
                       token = Sys.getenv("OPAL_ADMIN_TOKEN"))
```

You can then use the following function to create an OMOP CDM resource. The `factory` argument selects the database engine (here `postgresql`):
```R
opalr::opal.resource_extension_create(o,
  project = "my_project",
  name = "my_resource",
  provider = "dsOMOP",
  factory = "postgresql",
  parameters = list(
    host = "database.internal",
    port = 5432,
    database = "my_database",
    cdm_schema = "cdm",
    vocabulary_schema = "vocab"
  ),
  credentials = list(
    username = Sys.getenv("OMOP_DB_USER"),
    password = Sys.getenv("OMOP_DB_PASSWORD")
  )
)
opalr::opal.logout(o)
```

## Extending backend support

Adding a DBMS is not only a resource-factory change. A production adapter needs
a reviewed connection path, identifier/schema qualification, metadata discovery,
SQL translation, date arithmetic, temporary-object semantics, reconnect tests
and executable integration tests. Until that full contract exists, an adapter
should be described as experimental rather than as supported feature parity.
