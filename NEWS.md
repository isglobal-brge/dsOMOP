# dsOMOP 2.11.3

- Closes the remaining findings of the independent verification of 2.11.2.
  Upgrade from any 2.11.x release together with dsOMOPClient 2.11.3.
- `omopAchillesResultsDS()` and `omopAchillesDistributionDS()` read one
  analysis per request. Person-unit analyses nest by definition (partitions of
  all persons or of persons with an observation period, 2002 within 2000, 200
  within 2003, 402 within 400), so several analyses in one result could release
  a small difference. Separate requests remain the ordinary dsBase residual.
- Table verbs never coarsen a date column. Bound, joined, filtered, selected
  and mutated tables record the finest grain of their inputs and keep a column
  contract or calendar domain only when every input agrees. A row bind of a
  monthly, yearly or relative-date table with an exact-date table no longer
  publishes day cells under the first table's grain.
- Restores two reviewed outputs that 2.11.2 refused, now with their relations.
  The concept drilldown on dated tables releases each part only when its
  difference from the concept's totals is zero or reaches `nfilter.tab`:
  calendar years (people and records), people with a numeric value and records
  with a categorical value; otherwise that part is withheld. Stratified Achilles
  distributions release their reviewed `concept_id` and `gender_concept_id` keys.
- Plan previews compare every released table count with the CDM's persons,
  read privately when the plan does not list the person table.
- External analysis-pack output refusals no longer name the result's columns.
- Adds disclosure regression tests and mutation checks for these rules and for
  partial date policies, mutate copies, mixed-grain binds, integer and date
  fields, and path wildcards.

# dsOMOP 2.11.2

- Completes the 2.11.1 disclosure fixes with a structural check found by an
  independent verification. Upgrade from 2.11.0 or 2.11.1.
- Actual numeric return fields must match reviewed schemas across catalogue,
  native, physical and core aggregates. Every registered core method is checked
  at package load and at return; undeclared counts or ratios fail closed.
  Refusal diagnostics omit undeclared output names.
- Closes non-case complements in MDRR and both CM result aliases, mixed
  all-person/subset Achilles reads, and person/subset plan previews.
- All nine assign producers retain date grain after date handling. Absolute
  dates and weekly bins cannot become categorical summaries; legacy untyped
  calendar domains receive the same check. Legacy plans using weekly date bins
  now fail at execution when their calendar levels would be published.
- Adds disclosure regression tests and mutation checks for these paths and for
  binary-rate, missingness, drilldown, subgroup complements and distinct-day counts.

# dsOMOP 2.11.1

- Disclosure regression fixes declare person-count partitions, step sequences
  and reference totals centrally. Unsupported differences withhold the whole
  result, including ratios and observation durations. SAFE outputs with multiple
  counts or ratios require relations or a reviewed independent-count reason.
- Closes complementary-cell releases in CM, PLP and SCCS attrition, mortality,
  covariate balance, fitted effects, dechallenge/rechallenge, treatment layers,
  domain coverage and mixed binary/continuous covariates, including aliases.
- Every in-session model checks binary response, predictor and offset classes
  on its fitted design, alongside saturation. SCCS's single exposure parameter
  deliberately follows dsSurvival's conditioned-strata precedent.
- Calendar-derived cells and levels require calendar months or coarser precision.
  Exact Date/datetime summaries only support calendar-month histograms; derived
  day/week labels, categorical CDM dates and partial-period date windows refuse.
  Date provenance survives publication, table verbs and staged materialisation.
- `omopAnalysisReconcileRatio()` defaults to `complement = TRUE`; use FALSE
  only for reviewed rates whose numerator is not a subset of the denominator.
- Adds disclosure regression tests for boundary complements, every declared
  relation, caller complement choices, model designs and calendar release paths.
  All existing rigid closures remain in force.

# dsOMOP 2.11.0

- Aggregate releases use the dsBase/DataSHIELD contract: exact counts under
  `nfilter.tab`, whole-table or whole-stratum suppression for nonzero small
  cells, and distinct-person support for record counts. Zero cells pass.
- Means, sample SDs and fixed type-7 quantiles follow dsBase. Histograms use
  dsBase's smallCellsRule, deterministic or probabilistic method, standard
  options and `datashield.seed`. Numeric ranges use `rangeDS` anonymisation;
  exact numeric extrema and extreme dates are unavailable.
- Closed Achilles analyses: 0, 118, 207, 225, 325, 409, 425, 509, 525, 609,
  625, 709, 725, 809, 825, 908, 1008, 1307, 1325, 1425, 1809, 1825, 1900, 2125.
  Achilles Heel and stored cohort-definition retrieval are also closed.
- Closed QueryLibrary templates: CE11, CE12, CO02, CO06, CO12, CO13, CO16, CO20, COC07, COC08, DER01, DER02, DER04, DER10, DER11, DER14, DER16, DER23, DEX17, DEX26, DEX27, DEX30, DEX32, DEX38, DEX41, DEX43, OP09, OP11, OP13, PP02, PE08, PE10.
  The full item inventory in dsOMOP's `inst/disclosure-inventory.csv` includes
  every catalogue entry, physical OHDSI/HADES table and pinned DQD check,
  its dsBase equivalent and the reason for each permanent closure.
  Server settings cannot reopen closed items; client calls refuse clearly.
- DQD releases each pinned check as a two-cell table. Its counts, percentage
  and decision are withheld together when either nonzero cell lacks support.
  Clean table/field checks pass; absent and small concept strata remain
  indistinguishable. `dsomop.dqd = FALSE` is a restrict-only institutional choice.
- Split, combined and both views use centre releases only. Incomplete pools
  are unavailable or identify the contributing and suppressed centres.
  Quantile pooling uses the dsBase weighted approximation. DQD adds a network
  view with pass/fail/suppressed/not-served centres and labelled partial shares.
- A share of persons is released only when both cells of its two-cell table are
  supported: incidence (persons at risk with and without the outcome), site-produced
  CohortIncidence results and every derived percentage of persons withhold the whole
  result when the complement is a small nonzero count.
- Models fitted in the server session (CohortMethod effects, subgroup effects, SCCS)
  apply dsBase's `nfilter.glm` saturation rule to their final design before any
  estimate is released; the counts beside them keep their own controls.
- Date and UTC datetime histogram breaks must start calendar months: cells are a
  month or longer, and exact days or instants stay closed under any settings.
- The inventory lists all 13 assign methods as private assignments; a permanent
  test checks that every published method is inventoried.
- Standard CDM_SOURCE fields remain institutional metadata; free text is
  capped by `nfilter.string`. Extra fields are excluded.
- dsOMOP is pure R. Package load removes the obsolete secret file if present,
  preserves the pseudonymisation key and never creates that obsolete file.
- Migration: upgrade both packages together and regenerate the DataSHIELD
  profile. Prepare private tables with `recipe_execute()` or
  `ds.omop.plan.execute()` and summarise them with `omop_summary()` and
  `ds.omop.table.summary()`. QueryLibrary summaries use
  `omop_querylibrary_summary()` and `ds.omop.querylibrary.summary()`.
  Recompute Achilles distributions from the CDM to obtain dsBase statistics.
- Options removed in this release no longer exist, including the inert
  `dsomop.allow_absolute_dates`.

# dsOMOP 2.10.15

## Installation
- The WHO growth packages `anthro` and `anthroplus` are now optional (Suggests). dsOMOP installs from GitHub
  on Rock images whose CRAN snapshot predates their 1.1.0 releases (January and February 2026); before this
  change the installation stopped on those images while Opal reported the task as completed. Plans that ask
  for WHO growth z-scores or flags are refused with the reason `number_dependency_unavailable` until the
  server administrator installs `anthro` and `anthroplus` (>= 1.1.0). Every other feature is unchanged.

# dsOMOP 2.10.14

## Corrected
- SQLite incompatibility refusals name the actual CASE, COALESCE or other
  expression and its source columns. The refusal timing, type checks and
  disclosure gates are unchanged; messages contain no scope-dependent values.
- Compatibility and release test matrices reuse fixtures and run in bounded,
  default-discovered files while retaining every case. BIGINT tests report
  unavailable database engines separately and still run available engines.

Use dsOMOPClient 2.10.14 (matching version; test changes only).

# dsOMOP 2.10.13

## Corrected
- SQLite reads now check every referenced source column, including raw catalogue
  fields and inputs to release gates, independently of column, alias or object
  names. Each raw result column uses one lossless representation chosen over its
  whole source column, including empty scopes and streamed chunks. Nested aliases,
  CTE column lists, wildcards and UNION positions retain that source typing.
  Mixed numeric/text storage, BLOBs and incompatible INTEGER64/REAL storage are
  newly refused on these additional fields; normalize the whole source column
  to one lossless numeric or text representation to use these routes.
  Reads with unverifiable source bindings fail closed; use explicit, ordinary
  table references and aliases in templates.
- SQLite temporary cohorts and other copies now check their whole source
  columns before materialization and retain those source type decisions through
  later copies. Mixed storage anywhere in a referenced source column refuses
  every scope, including scopes that exclude the mixed rows; normalize the whole
  source column to restore these operations. Temporary tables created outside
  dsOMOP must be recreated through dsOMOP so their source types can be certified.
  Empty and other sub-threshold workspace cohorts receive the same population
  refusal before token values are inspected.
- Staged integer conversion no longer depends on identifier-like column names.
  SQLite uses the whole-source decision; static-type drivers keep their declared
  types, with INTEGER64 values represented as exact text in bounded streams.

Use dsOMOPClient 2.10.13 (matching version; no functional client change).

# dsOMOP 2.10.12

## Corrected
- Profiling canonicalizes integral concept IDs from raw database values,
  so REAL-stored IDs such as `8532.0` resolve to vocabulary key `8532`.
  Lossy SQL text casts cannot round an ID into a different concept, and signed
  numeric or text zero resolves to concept `0`.
  Cross-tab rows, columns and strata retain canonical identity keys alongside
  vocabulary labels for correct federated pooling. Missing vocabulary entries
  retain their IDs. Canonical keys do not combine raw groups; count banding
  and noise rules are unchanged.
- Separately released raw levels sharing a concept key retain distinct labels
  with their raw level as a suffix. Inspect the per-site levels when pooling
  reports a duplicate key; separately banded counts are not merged.
- Fractional numeric cross-tab strata now select the exact value that passed
  the stratum gate, preserving nearby fractional levels as separate slices.
- SQLite category reads now choose a lossless numeric or text representation
  from the whole source column, independently of scopes and suppression. Mixed text
  and numeric storage, BLOBs, incompatible INTEGER64/REAL mixtures and
  incompatible category representations across query sources are
  refused; normalize the whole column to one lossless numeric or text type to
  use these routes. This also applies to catalogue category and stratum reads.
  Values, cross-tab cells, margins and reconstructed slices must each meet
  `nfilter.subset` on their own population as well as the existing cell rules.
- Some gates are stricter: prevalence listings drop concepts below `nfilter.subset`
  before paging, cross-tab cells use the larger of `nfilter.tab` and `nfilter.subset`,
  and a margin without enough distinct people is withheld (`NA`). Some small cells
  and strata that 2.10.11 released are now withheld.

Use dsOMOPClient 2.10.12 to pool these canonical identities across sites.

# dsOMOP 2.10.11

Released together with dsOMOPClient 2.10.11. No new DataSHIELD methods: the published method list is unchanged.
The server now imports the WHO packages `anthro` and `anthroplus` (installed automatically).

## New analyses and derived variables
- Weighted comorbidity (Elixhauser, van Walraven weights) and bleeding-risk (HAS-BLED) scores, with explicit component
  definitions and missing-value handling.
- Clinical formulas: calculated LDL (Friedewald), QTc (Bazett, Fridericia), body surface area (Mosteller, DuBois),
  corrected calcium and anion gap, each with explicit units and validity limits; glycated-haemoglobin and WHO anaemia
  categories.
- Acute kidney injury stages (KDIGO) from serial creatinine, with timed lookbacks and unit conversion.
- Paediatric growth z-scores (WHO 2006 and 2007 references) with implausibility flags, computed through WHO's own
  packages.
- Cumulative and average daily ingredient doses with unit normalisation and an optional, analyst- or data-manager-
  supplied DDD reference; ingredient and ATC polypharmacy counts.
- Protected treatment-pathway counts (combinations, gaps, rare pathways pooled), outcome-anchored HIP pregnancy
  episodes, and protected cohort and recipe attrition tables that keep suppressed steps visible as suppressed.
- Complete, pinned catalogues: all OHDSI QueryLibrary and Achilles analyses and the exposed HADES and
  FeatureExtraction definitions, each with a disclosure class, its rationale and its protection route (person-based
  suppression, fixed coarsening or deterministic protected histograms). Unsafe individual outputs stay private.
- Data-quality checks in the style of the DataQualityDashboard (completeness, conformance, plausibility) with the
  upstream check IDs and thresholds, released as protected aggregates.
- OHDSI interoperability on the server side: covariate, analysis and temporal reference identifiers, time-at-risk
  conventions, results-model identities for supported aggregate results (including older CohortMethod exports),
  negative-control outcomes with protected per-site estimates, and a wider Circe cohort-expression compiler.

## Privacy and protection
- Every catalogue analysis checks its scope's minimum size before computing anything; empty windows are valid
  protected answers.
- Catalogue boundary parameters and nested numeric and date boundaries in aggregate attrition definitions use public
  grids, regardless of recipe names. Fixed-date window anchors and offsets are added before snapping the effective
  lower/upper date to the first/last day of its month; relative recipe windows use the nearest signed day-grid point.
  Schema-declared concept IDs retain their exact identities, and date literals remain valid recipe inputs; quoted,
  exponent and hexadecimal numeric spellings cannot bypass boundary snapping.
- Zero and sub-threshold contributors return the same protected answer on every protected distribution route.
- Outcome protection uses the vocabulary-resolved definition and realised contributions. Absent concept IDs,
  duplicates, reordering and exclusions that remove nothing do not create new definitions. Different resolved
  definitions, including ones whose realised outcomes are identical, receive separate noise draws. Under unlimited
  queries an analyst can average such draws for CohortMethod and negative-control estimates. Multi-concept outcome
  definitions broaden this residual risk beyond 2.10.10; see DISCLOSURE_CONTROL.md. Outcome definitions accept at most
  10,000 supplied concept and exclusion IDs and at most 10,000 expanded IDs per set.
- Statistics are never computed from source fields: data-quality checks on source fields return
  `not_served_source_field`. Standard admission and discharge concepts are recognised across CDM 5.3 and 5.4 Visit
  tables, and the exact name `source_concept_id` is protected like other source concepts.
- Data-quality and Achilles analyses aggregate in SQL; medicine and pregnancy derivations use bounded streams.

## Other changes
- Numeric bins and other non-calendar ordered categories no longer carry a date-specific class.
- Released codebooks report character and Date semantics from the final column type (Date unit `not_applicable`) and
  include per-column interoperability declarations (concept roles, windows, CDM version, producing method).
- Recipe attrition requires recipe language 2 (re-export with `recipe_to_plan(..., version = 2)`).
- Aggregate recipe attrition now refuses nonzero `index.offset`, shifted Circe event dates or index ends, Circe
  collapse padding or `censor_start`, interval persistence, and nonzero offsets from computed `index_end` anchors.
  These compositions can change coverage, selection, grouping or clipped ends and cannot be faithfully flattened
  to one public bound.
  Use unshifted sources and express the complete boundary in one window, or use fixed-date bounds. Private recipe
  execution keeps its exact inputs.
- Outcome/exposure concept IDs absent from the site's `concept` table now match no events instead of falling back
  to raw IDs, including in incidence, interaction, SCCS, time-to-event, characterization, PLP and CohortMethod.
  Sites using local concepts must include them in their vocabulary. An explicit treatment-pattern filter that
  resolves to an empty set now matches nothing instead of the whole domain; omitting the filter still selects all.
- Every installed resource is listed with its licence, provenance and checksum in `REFERENCE_DATA_LICENSES.csv`; the
  package contains no GPL-licensed files.

# dsOMOP 2.10.10 (2026-11-23)

- Version aligned with dsOMOPClient 2.10.10, which fixes pooled summary shapes,
  optional count columns and data-frame conversion. Server releases and
  disclosure checks are unchanged.

# dsOMOP 2.10.9 (2026-11-19)

- Copies for tables: `omopAsFactorColumnsDS(kind = "suppress_small")` makes the
  values of categories (or, for a two-way table, cells) held by fewer than
  `nfilter.tab` people at a site missing, with secondary suppression so that a
  total minus a table never gives a small count. Used by
  `ds.omop.drop_small_categories()` and `ds.omop.table(small = "missing")`; the
  published table is unchanged.
- Labels that dsBase's functions carry on Opal: Opal's expression parser rejects
  spaces, accented letters and most punctuation in strings, and `ds.table()`
  splits its level list at commas. When the client asks, published factor
  labels keep ASCII letters, digits, `.`, `_`, `-` and `+` (common Latin
  letters transliterated with a fixed table, the same at every site; a label in
  another script takes its identity; collisions get a suffix). Level reports
  say which columns carry them.
- Two-way table copies for `ds.omop.table(by = )`.
- `omopMissingnessDS()` also returns `n_total` and `n_missing`, the banded
  counts behind each `missing_rate` (persons for person tables, rows
  otherwise), so clients can pool missingness across servers. `n_missing` is
  released only when the rate is; nothing else changes and no method needs to
  be published again. `omopConceptDrilldownDS()` does the same for its
  missingness (banded record counts; the total is the summary's `n_records`).

# dsOMOP 2.10.8 (2026-11-19)

- Adaptive vocabulary levels: an automatic list climbs the public hierarchy
  (`concept_ancestor`) only as far as DataSHIELD's level rule needs. At each
  separation every observed concept takes one ancestor (fewest descendants,
  then smallest ID); the first separation whose containers, with the kinds and
  leftover values, pass the rule once is kept, and the list is the valid
  descendants of those containers of the observed kinds. Sixty observed
  diagnoses in six subgroups declare those subgroups' concepts, not the whole
  vocabulary. Only the containers and kinds come from the data, and they are
  counted under the rule; vocabularies without a hierarchy keep the kinds' list.
- Fingerprints for long public lists: `omopFactorLevelsDS(fingerprint = TRUE)`
  sends a plain concept column's list of 500 or more declared vocabulary
  records as a digest, `omopFactorLevelsDS(list_records = )` returns those
  records once (only for a column the site's report admits), and
  `omopAsFactorColumnsDS()` rebuilds a compact shared column from the site's
  own list, checking the list's digest and a digest of the complete shared
  resolution. Older clients get full reports and specs as before.
- Observed levels are weighed against observations: DataSHIELD's
  `nfilter.levels.density` applies to a column's rows, where a person's
  repeated value counts once. Copies of a person's value stacked
  (`omopBindRowsDS`), joined (`omopMergeDS`) or broadcast onto the event rows
  of a long output no longer loosen the rule; a wide output (one row per
  person) counts its rows, as before. This applies at publication, to concept
  level reports, to the levels-in-use report of `ds.omop.drop_empty_levels()`,
  to staged outputs, to concept dictionaries and to the legacy factor
  transport. A long or episode output whose observed levels passed only
  because people repeat their values is now published with its automatic
  vocabulary list (its observed levels then stay hidden, and the level set is
  the public list) or, without such a list, refused with the rule named. A
  copy that lost its person key (a column subset by another package) releases
  no level through the legacy factor transport.
- Faster reconciliation: the relevel reuses its report's evidence digest.
- Corrected: verbs over a published recipe output keep its shared factors.
  Before, publication presented them again, which failed on every v2 output
  ("argument is of length zero") and read translated labels as concept IDs.
  `omopFilterDS` and `omopBindRowsDS` also keep the concept identities of the
  rows they keep or stack, so level reports (and `ds.omop.table()`) work on
  their results.

# dsOMOP 2.10.7 (2026-11-19)

- Automatic vocabulary levels: a concept column whose observed levels fail
  DataSHIELD's factor-level rule declares, on its own, the public vocabulary
  list that holds them when one is short enough: every valid concept of the
  vocabularies, domains, classes and standard flags its values have. Those
  kinds are the only part derived from the data: they count under the same rule
  together with any remaining observed values (invalid or unknown concepts).
  The list is read from the vocabulary tables, as `omop_concept_levels()`
  declares it, so the levels themselves do not reveal which concepts occur;
  counts over them keep their usual cell rules. Only publication applies it:
  intermediate presentations inside a recipe (category reducers, indicators)
  are unchanged, and so are dictionaries. A recipe that needed
  `omop_category_spec(levels = )` for this now publishes unchanged. Columns
  whose observed levels pass the rule keep exactly those levels, and recipes
  that already publish are unchanged.
- New server option `dsomop.auto_declared_levels_max` (default 10000; 0 turns
  automatic lists off): the longest list declared automatically. On a real
  Opal, two connections publish 1,000 automatic levels in about 5 s and 14,000
  in about 25 s. The limit is practical, not a disclosure one: a longer list
  is refused with this rule named, and grouping (`omop_category_rollup()`, `omop_category_recode()`) or
  an explicit `omop_concept_levels()` list is the analyst's decision. A site
  whose vocabulary tables hold only the concepts its data use already shows
  them through the vocabulary methods; it can set the option to 0.
- Calendars: year factors and finer calendars (semester to week, fiscal or not)
  without `level_range` whose observed periods fail the rule declare every
  period of their observed years (decades, for years) once those years pass
  the rule. Which periods occur is not released; the same option bounds the
  list. `level_range` declares exactly its own periods, as before.
- Date components stored as REAL/NUMERIC (whole numbers, as in many ETL
  exports and GiBleed's birth columns) give dates and ages, including
  `omop_age_at()`. A value that is not a whole number is an invalid component
  (NA), like any other.
- Levels for models: `omopFactorLevelsDS(occurring = )` reports which levels of
  the concept columns of a reconciled output hold a value at the site, under
  the same level rule and without counts, and `omopAsFactorColumnsDS()` with a
  `drop_levels` spec returns a copy for models whose columns keep only the
  given levels. Both refuse an output that has not been reconciled (its levels
  are still this site's own observed values; any new presentation of a table
  clears that mark), the report returns nothing about a column whose levels in
  use fail the rule, and the copy checks this site's
  levels in use against the rule before anything else, so a refusal never
  answers, level by level, whether one is in use. The copy carries no DP
  lineage. Both are existing methods: there is no new method to publish.
- Corrected: a legacy `concept_dictionary` output names a source column's
  observed concepts only when that list passes DataSHIELD's level rule on its
  own (declared concepts aside). Before, it named them whatever the column's
  verdict, including when the source column was refused, so a client could
  receive them before the refusal revoked the outputs.
- Vocabulary lookups for labels, codes, synonyms, hierarchy rollups and
  automatic lists split long concept lists (at most 500 per query), so
  declared lists longer than 1000 work on every SQL dialect.
- Faster long level lists: concept, category and calendar resolution group
  their records once instead of scanning them per level, so presentation time
  grows linearly with the number of declared levels (it grew quadratically:
  14,000 levels took about 15 minutes on Opal, now about 25 s). Encoded
  arguments longer than a million characters decode whole (substring()
  stopped at one million characters).

# dsOMOP 2.10.6 (2026-11-18)

- Concept IDs are categories everywhere; DataSHIELD's factor-level rule.
  Concept-valued outputs, including aliases, value-preserving reducers, joins,
  reference components and staged outputs, always use shared factors. With
  `translate_concepts = FALSE`, labels are decimal IDs in numeric ID order:
  compare labels such as `"4306655"`, not numbers. `factor_concepts = TRUE`
  remains accepted; `factor_concepts = FALSE` is no longer supported.
  Republish tables retained with raw concept columns before applying row verbs.
- Observed level discovery follows dsBase 6.3.5 `asFactorDS1`: refuse when the
  number of distinct nondeclared levels exceeds `nfilter.levels.max` or
  `nfilter.levels.density` times the output column length, including missing
  rows. There is no per-level `nfilter.tab` minimum or federation-union cap;
  assignment of the shared domain has no additional level-count rule.
  Stricter discovery protects nothing: `ds.asFactor` on the same column already
  releases these levels, and declared per-concept 0/1 columns give exact counts
  through their means. Looser discovery would create a disclosure gap.
- Declared levels need no discovery and have no level limit: analyst-declared
  levels, label maps, complete recodes, binary domains, and concept sets
  resolved on the public vocabulary tables. A table event restricted by a
  concept set declares that resolved set for its concept column, in long
  outputs, value reducers and dictionaries. Values outside a declaration, kept
  unmapped values and hierarchy targets reached only through observed values
  are discovered.
  Refusals identify the column, site and rule without counts and revoke outputs;
  declare levels, group them with `omop_category_recode()` or
  `omop_category_rollup()`, or narrow events with `concepts =`. Each server's
  administrator may also raise `nfilter.levels.max` / `nfilter.levels.density`.
- Exploration with many concept codes: for concept columns,
  `ds.omop.value.counts`, `ds.omop.crosstab` and concept drilldowns release the
  codes held by at least `nfilter.tab` persons, with banded counts, and no longer
  refuse because rarer, unreleased codes push a column past
  `nfilter.levels.max`. Date, time and other non-concept columns keep that level
  gate, as before. Cross-tabs are bounded by
  `dsomop.max_pivot_concepts` supported levels per axis. Generated concept
  column names (legacy wide pivots and features) and covariate references follow
  the level rule without a per-concept person minimum, translated or not.
- Assigning shared levels re-applies the site's own factor-level verdict before
  anything else (A-27 and legacy contracts), so an assignment cannot be used to
  test which values occur. Generated concept columns a site does not admit are
  refused at publication, translated or not (status reason
  `concept_level_rule`), and reports never name their concept-bearing keys.
  Legacy concept dictionaries name the declared sets and concept columns of
  their sources (not reducer aliases such as `n_concept_id`), and only declared
  concepts when the server publishes partially (`dsomop.query_strict = FALSE`).
  Hierarchy rollups over a declared domain (keys or a vocabulary concept set)
  treat the domain and its targets as declared. Legacy interval outputs present
  concept IDs as factors. `omopBindRowsDS` keeps shared concept factors and
  refuses inputs whose level sets differ.
- Catalog loaders (the library's assign queries, such as
  `condition_occurrence.load`) keep concept IDs as text codes: categories, never
  numbers, identical at every site. They bring whole tables in as private inputs
  for protected analyses, and their hundreds of concepts could not be shared as
  factor levels without passing DataSHIELD's level rule; `ds.asFactor` shares a
  narrowed column's levels under that rule. Row verbs accept these codes and
  shared factors, and refuse numeric concept columns retained from older tables.
- Untranslated legacy plans (and their DP preparation) require dsOMOPClient
  2.10.6 or later (`concept_protocol`), because older clients do not reconcile
  their concept factors across servers; they are refused with a message to
  update the client.
- Counts/tables, subset, DP, person-key and sensitive-column protections are
  unchanged.

# dsOMOP 2.10.5 (2026-11-15)

- Release: paired server/client 2.10.5, with checked numeric expressions,
  typed categories and shared codebooks, versioned clinical formulas and
  recorded-day reduction. Republish server methods and Options after upgrading;
  retain existing private roots. Broader workflow/declaration-library work is
  deferred.

Release validation: [Opal contract run 43661271157](https://github.com/davidsarrat/dsomop-opal-e2e/actions/runs/43661271157)
and [end-to-end run 43661274062](https://github.com/davidsarrat/dsomop-opal-e2e/actions/runs/43661274062).
The release pipeline records both as successful; the end-to-end artifacts cover
fresh installation and upgrade from 2.10.4 on Opal 6.2.1, including preservation
of the existing DP noise root. These runs do not establish live execution on
every SQL dialect or exercise the separate numeric scenario N.

- Corrected (integration): imported OHDSI validity has a complete dialect
  capability mapping. Ordinary reducer schemas stay identical when a source
  table is unavailable; category consumers retain missing-source provenance.

- Corrected: pinned analysis loaders seal DP provenance after final publication
  presentation, within the original read snapshot. Re-run affected loaders to
  obtain a valid fixed-synopsis input; provenance verification remains strict.

- Corrected (integration): SQL BIGINT selectors, including mode/min/max, retain
  the full signed domain and stable character transport, including all-NULL and
  empty streams. Re-run affected recipes to recover the signed minimum.
- Corrected: staging cleanup remembers the validated root in which each owned
  directory was created, so changing the staging base does not strand valid
  outputs. Ownership, canonical paths, permissions and symlink checks still
  apply to every root and directory; unsafe paths remain tracked for retry.
- Corrected: protocol-1 factor-only conversions preserve unrelated numeric
  values and metadata when no numeric reconciliation is requested. Explicit
  numeric contracts and cross-site reconciliation still require exact matches.

- Corrected (STG-R1-01): staging cleanup validates every committed descriptor
  before classifying expired or consumed output. Parseable malformed manifests
  preserve the entire directory and its ownership tracking. Re-run affected
  recipes after upgrading; public readers still reject invalid or expired data.

- Newly permitted (CR-33 / A-32): repeated staged executions no longer stop at
  a per-handle directory count. Before reserving a directory, the server reclaims
  only handle-owned staging whose committed outputs are all expired, consumed
  (data files removed), or revoked. Live outputs and active executions remain
  intact; byte and row caps still protect staging. Re-run affected recipes;
  `dsomop.max_staging_dirs_per_handle` is retired and ignored.

- Corrected (A-29 second review): integer numeric expressions retain a
  conservative signed64 result type through nested formulas, selectors and
  publication, including empty inputs. Re-run affected recipes; integer
  expression results now consistently use integer64 storage.
- Newly refused: native numeric arithmetic and mixed numeric branches/coalesce
  reject inexact integer-to-binary64 conversions even for inline intermediates.
  Retain raw/count identity representation or use exactly representable inputs;
  naming an intermediate does not change admission. Legacy mutate semantics
  and the closed expression grammar are unchanged.

- Corrected (shared codebook presentation): prospective columns use the execution
  numeric/date/category evaluators on empty public prototypes, including existing
  and generated dates, canonical numeric copies and categorical copies. Membership
  provenance and mixed covariate ordering share their execution declarations.
  Rebuild existing codebooks; recipe syntax does not change.
- Corrected (cross-format equivalence): requested plain numeric covariates no
  longer disappear without an explicit number specification, mixed covariates
  follow declared order, and untranslated reference tables retain the provenance
  needed for codebook reconciliation. Existing recipes gain their requested
  columns; downstream code should select columns by their declared names.
- Corrected (native multi-state identity): restore lossless episode keys after
  state-machine evaluation, including keys above 2^53 and empty results. Native
  row keys are character strings; use them as opaque identifiers rather than
  converting them to floating point. The v1 state machine is unchanged.

- Corrected (membership/long codebook review): prospective existing date columns
  honor recipe category defaults, with producer-specific applicability. Membership
  schemas also include the declared roster's index provenance in publication order.
  Rebuild affected codebooks; recipe declarations and published data do not change.

- Corrected (generated date factor review): prospective codebooks apply recipe
  category defaults to generated date endpoints, including ordering, recodes,
  public levels, reference and contrasts in nested and joined outputs. Rebuild
  affected codebooks; recipe declarations and published data do not change.

- Corrected / newly refused: CKD-EPI 2021 eGFR rejects input-local source-unit
  maps that differ from the age anchor's shared event normalization. Such maps
  could select creatinine from a different date and use the wrong calendar age
  or adult eligibility. Move `omop_unit()` normalization onto the event shared
  by creatinine and `omop_age_at()`; retain explicit numeric coordinate
  conversions on the creatinine input. Aligned shared maps and day-zero/index
  age inputs remain supported.

- Newly permitted: four exact-version client formula constructors (BMI,
  arithmetic MAP, ratio, and race-free CKD-EPI 2021 creatinine eGFR) expand into
  existing typed private operations. Declare source selection, canonical units
  or explicit conversions, and the eGFR sex mapping/calendar-age anchor. Invalid
  values yield typed NA; structural unit/anchor/version errors refuse. Formula
  identity and derivative provenance survive JSON, YAML and generated R.
- Newly permitted: `omop_number_daily()` selects original events, applies input
  presentation, collapses within recorded concept-days, then applies the outer
  numeric reducer and final presentation. Mean/max/first and skip/propagate are
  explicit. Use this route for equal-day weighting instead of ordinary record
  weighting. It requires the server's `number.daily` capability; old servers
  refuse before assignment. No absent days, reference ranges or support counts
  are invented.
- Corrected: YAML and generated R retain small binary64 coefficients exactly,
  including the eGFR age factor. Regenerate affected serialized recipes from
  their original numeric declarations; already rounded coefficients cannot be
  recovered from saved text.
- Scope: broader A-31 deliverables are deferred as listed in
  the issue tracker. Real Opal evidence is cited above; numeric scenario N was not exercised there.

- Corrected (audit prerequisite integration): imported vocabulary validity
  remains executable in category rollup domains, including exclusions.
  Use a server advertising vocabulary.ohdsi_import_validity for these domains.
- Corrected: prospective generated-date columns apply category ordering defaults
  consistently with publication. Rebuild affected codebooks.

- Newly refused: physical OHDSI result layouts with uncontracted columns are
  unknown and cannot be released or pooled. Use a listed supported export
  layout; dropping columns from a request cannot establish schema compatibility.

* **Corrected / newly refused:** physical-result discovery reports structural
  fingerprints and layout status without inferring upstream package versions.
  Per-tool status includes schema contracts, including admin-only and recognized
  unsupported layouts. Duplicate inline result identities now refuse before
  caller filters or row limits; re-export one row per contracted identity.
  Optional columns with incompatible physical types refuse before row access.
  These historical inline contracts do not certify a modern upstream export.

* **Corrected:** imported-vocabulary capability and preflight traversal now
  distinguishes declaration registries from advisory metadata. Event and
  concept-set names such as `meta`, `metadata`, and `circe_provenance` retain
  identical validation and capability requirements. Existing names remain
  valid; use a capable server and valid vocabulary references for these plans.

* **Corrected / newly refused:** both OHDSI import paths attach the executable
  `ohdsi-import-1` vocabulary policy. Explicit included/excluded concepts must
  exist as valid public vocabulary records (including concept 0); invalid
  descendants and invalid mapped sources are excluded. Mapping follows valid
  Maps-to sources toward selected targets; classification concepts are allowed.
  Native declarations retain their existing behavior. Re-import old saved
  definitions to opt into the stricter policy. Policy-bearing plans require
  the paired server's `vocabulary.ohdsi_import_validity` capability; incapable
  servers refuse without native fallback. Save/load, code generation, merge,
  wire normalization and semantic digests retain the policy.

* **Corrected:** physical result row identities now follow their declared text
  or exact integer contract. Fractional, malformed and inexact numeric keys
  refuse with a generic integrity message even when keys are projected away.
  SQLite storage is checked before driver coercion; BIGINT keys remain exact
  decimal text beyond the int32 range. Re-export malformed identities using
  exact integer storage; do not round identifiers to repair an export.
* **Corrected:** absent optional physical-result statistics and labels are
  completed only under their closed column contract, with numeric or text NA
  of the declared type, including empty results. Required identities and
  support columns cannot be completed. Re-read supported exports to obtain
  the corrected optional-column types.

* **Newly refused:** incidence `clean_window` values other than zero and
  `fe.prevalence` `time_windows` values other than zero now fail with a bounded
  setting-specific remedy before patient computation on ordinary, protected
  and alias routes. These selectors previously did not implement the requested
  science. Use a validated native risk/window recipe when that setting matters;
  dropping a required window is not an equivalent analysis. Explicit null,
  nonfinite/fractional values and malformed selectors are invalid settings.
* **Newly refused:** physical OHDSI readers and pooling discovery require the
  inline identity columns of their reviewed layout. CohortMethod's
  `target_comparator_id` lookup layout is recognized and refused until a
  versioned adapter exists; target/comparator IDs cannot be filled with NA.
  Missing row identities and unrecognized negative count encodings also refuse
  with generic integrity/suppression messages. Use the documented supported
  physical layout; live analysis remains a separate explicitly requested route.

* **Corrected:** incidence discovery describes the first-target-episode,
  full-window person-day estimand and separates contribution bounds from risk
  windows. FE prevalence describes all-history events among scoped members,
  without a cohort-relative date predicate.

- Corrected (date/category schema review): prospective codebooks include native
  date endpoints before final selection, with their effective presentation types
  and order, including nested survival and joined outputs. Rebuild affected
  codebooks; recipe declarations and published data do not change.

- Corrected (categorical schema review): prospective codebooks enumerate closed
  panel source columns and apply the same required numeric-role rules as
  execution for selected panel and survival copies, including nested components.
  Rebuild affected codebooks; no recipe declaration changes are needed.

- Corrected (categorical composition review): final column selection and order
  apply to output-local copies and expanded variables in both execution and
  prospective codebooks. Structural columns remain present.
- Corrected: output-local category copies accept categorical selector reductions
  (including mode and vector nth), retaining consumed identity, missingness and
  admission contracts while allowing independent presentation. Re-run affected
  native recipes; no declaration changes are needed.

- Corrected (categorical review): prospective codebooks expand native nth-value
  columns and honor effective numeric, date and category presentation defaults,
  overrides and untranslated concepts. Native outputs can select expanded
  keys such as `answer_3` in the requested order.
- Corrected: recipe hierarchy defaults are inactive for semantic flags and
  numeric/date categories, including `multiple="all"`. Explicit incompatible
  hierarchy requests still refuse; use concept inputs and category indicators
  when multiple hierarchy targets are intended.

- Native language-2 releases now carry codebook metadata for every real table,
  including plain numeric and untranslated plans. They require
  `output.codebook_metadata`; upgrade participating servers to 2.10.5.
  Existing v1 plans retain their compatibility path.

- Newly permitted (A-30 / CR-31): native category specifications add typed
  identity order, nominal recodes, hierarchy maps, language and code labels,
  explicit Missing/Unknown levels and semantic-flag representations. Category
  event projections, indicators and reductions preserve explicit identity.
- Newly permitted: declared repeated time-point/visit columns and output-local
  category copies; client codebooks use public plans and admitted release
  metadata. These constructs require native language 2 and matching 2.10.5
  capabilities. Use wide/long typed columns for factor analyses, with a numeric
  sibling for quantitative arithmetic.
- Newly refused: ambiguous hierarchy mappings require a declared priority or
  membership indicators. A mixed zero/nonzero user-label merge cannot become
  an Unknown sentinel: retain unknown=keep, use separate labels, or explicitly
  recode its identities before sentinel handling.

- Corrected: native matrix and person-period outputs no longer implicitly
  consume unrelated recipe variables. Select analytic columns explicitly;
  use a typed wide companion for factor/logical matrix covariates.
- Corrected: explicit outer vocabulary styling and hierarchy stages use the
  effective concept retained by category reduction, preserving original
  admission evidence and upstream equivalences.
- Corrected: undefined anchors remain NA through repeated subsetting and
  Missing presentation. Staged empty category contracts preserve nullable
  references, declared levels and contrast specifications.
- Newly permitted: prospective codebooks describe structural schema and
  survival/reference component families locally; published codebooks retain
  reconciled names, category provenance and mapping contracts.
- Categorical binary presentation of abnormal-event reducers means at least
  one abnormal event. Keep an unwrapped numeric sibling for event counts.

- Corrected (A-29 review): independently normalized numeric siblings retain
  their original event-row binding in long and intervals outputs. BIGINT
  longitudinal arithmetic now checks exact conversion before calculation;
  retain raw/count identity when a binary64 conversion is refused.
- Corrected: expression types follow each selected canonical/presented input
  prefix, preserving fractional values and exact integers. Slope reducers and
  generated relation-day columns retain class-2 provenance through copies,
  categories and transport. Supply roles use days; unrelated numeric roles
  do not inherit measurement units. Re-run affected numeric recipes.
- Newly refused: scalar formulas in long output, including nested formulas,
  require explicit `broadcast = TRUE`, just like direct scalar reducers.

- Newly permitted (A-29 / CR-30): native numeric presentation with declared
  source and fixed units, ordered transforms, exact binary64 decimal rounding,
  public bins and clinical categories, flags and value presence/missingness.
  Numeric rows, counts, longitudinal changes, closed multi-input expressions
  and output-local canonical column copies run before protection and release.
  Numeric capabilities are negotiated before assignment; new declarations
  require native language 2 and dsOMOP 2.10.5 at every selected site.
- Newly permitted: numeric factor reconciliation retains the complete ordered
  public domain, including unused levels. Memory and Parquet carry numeric
  units, expression identity, domains and privacy lineage. Incompatible retained
  contracts fail and roll back; a numeric sibling is required for arithmetic.
- Corrected: A-29 CV results are dimensionless SD/mean. The compatibility route
  without numeric declarations retains its percentage CV. To display a native
  CV as a percent, explicitly apply an affine factor of 100.
- Corrected: exact BIGINT selectors and integer count promotion avoid silent
  binary64/32-bit loss. Identity and round(none) retain integer64; operations
  requiring an inexact double conversion refuse with a bounded remedy.
- Newly refused: explicit numeric presentation of identifiers, concept values,
  Dates/factors, model weights or structural codes; factor-valued matrix cells;
  implicit event broadcasts; presentations that change implicit matrix zeros;
  and nonnumeric/foreign expression bindings.
  Use registered numeric measures, explicit numeric date representations,
  declared broadcasts/reducers, and typed wide/long companions as applicable.

- Corrected: death reduction preserves zero-row population frames, including
  populations emptied by eligibility criteria. Empty survival outputs now reach
  the ordinary final support gate: default federation rollback, or explicit
  small-site skipping with supported sites retained. Re-run affected recipes
  with the corrected server; no recipe or owner configuration changes are needed.

# dsOMOP 2.10.4 (2026-11-13)

- Corrected: derived sex is a factor with the public `F`, `M` domain, including
  an unused level at a site. Assigned age bands, birth-year bands, panel age
  and calendar categories, and legacy binned dates are ordered factors at
  publication. Values and private arithmetic stay unchanged; concept recodes
  and date categories retain the existing federation reconciliation and
  disclosure gates. Re-run recipes to recreate these columns. Code that needs
  their labels should use `as.character()`; use explicit numeric date
  representations for arithmetic rather than factor codes.
- Corrected: staged CSV and Parquet preserve ordinary factor levels and order,
  including unused levels. Parquet presentation rewrites now supply Arrow's
  required row-group size. Staged v1 age-band validation accepts the same
  strictly increasing public breakpoints as in-memory assignment; it no longer
  incorrectly applies the aggregate age grid. Re-run affected recipes; no
  owner configuration is needed.
- Corrected: publication formats ordinary integer lineage keys in a vectorized
  operation, avoiding per-row formatting overhead in large panels. Key bytes,
  lineage validation and publication thresholds are unchanged.

- Corrected: an unavailable protected Poisson rate ratio now carries an
  explanatory `unavailable_reason`, including the standard-mode protected
  block. The label depends only on protected results; estimates, noise and
  support gates are unchanged. Re-run the analysis to receive the explanation;
  no recipe changes are needed.

- Corrected: an unavailable protected MDRR now carries an explanatory
  `unavailable_reason` in its protection label, including the CohortMethod
  aliases, diagnostics summary and standard-mode protected block. The reason
  depends only on the protected result; counts, noise and support gates are
  unchanged. Re-run the analysis to receive the label; no recipe changes
  are needed.

- Corrected: large protected releases reuse a request-local OpenSSL HMAC
  context for person tokens and streams contribution chunks when system headers
  are available. Hash framing,
  token bytes and complete release results are unchanged; builds without those
  headers automatically use the existing R openssl implementation. No new
  persistent state or owner configuration is needed.

## Date presentation (A-28 / CR-29)

- Corrected (DATES-B4): year-bearing custom factors include every year in a
  declared `level_range`, including unused middle years and ISO boundary weeks.
  Empty inputs stay empty, including patterns with literal separators. Empty
  or disjoint observed dates no longer cause valid public keys to refuse
  publication. Re-execute affected recipes; no declaration changes are needed.

- Corrected (DATES-B1–B3): native date reducers and raw date columns apply the
  effective invalid/domain/future policy after selection and before presentation.
  A selected date beyond `as_of` becomes NA; no earlier event is substituted.
  Yearless custom factors use first appearance in exactly 2000–2399, and escaped
  percent directives are literal text in validation, rendering and label keys.
  Re-execute affected recipes to refresh values and ordered-factor contrasts;
  no declaration changes are needed. Active `%Y-W%V` remains refused: use `%G-W%V`.

- Newly permitted: `omop_date_spec()`, `omop_date()`, `omop_date_components()`,
  `omop_date_parts()`, `omop_time_between()` and `omop_age_at()` compose native
  calendar dates, periods, partial dates, date parts and independently anchored
  ages. Variable fields override recipe defaults. Calendar, fiscal, ISO/CDC and
  explicitly profiled epi weeks support ordered factors, numeric coordinates
  and inclusive period bounds. English names and validated custom patterns are
  locale independent. Date factors reconcile through the existing controlled
  factor transport, including public zero-count categories.
- Corrected: exact-date assignment needs no `dsomop.allow_absolute_dates`
  setting. All date-derived forms retain class-2 provenance, and publication,
  protected lineage and aggregate admission remain enforced. Native presentation
  cannot be erased by an omitted legacy date policy. Numeric measures stay
  numeric. Legacy `first_date`/`last_date` offsets and `omop_age()` annual ages
  keep their existing meaning when the new APIs are absent.
- Newly refused: unsafe/custom patterns (use `%G-W%V` for ISO weeks), incomplete
  epi profiles, irrelevant spec fields, duplicate part names and overlapping
  explicit legacy/native date policies. Express native policies in `date_spec`.
  Formats without a roster date slot refuse a date variable rather than
  encoding a Date/factor into a numeric sparse matrix.
- Migration: replace fixed-anchor offsets plus `mutate()`/`cut()` with
  `omop_date("first_visit", omop_date_spec(precision="quarter"))`; replace
  annual ages with `omop_age_at("death")` for completed years. Incomplete birth
  dates give NA unless an explicit imputation or `unit="annual_years"` is chosen.
  Coarsened labels are ordered factors; request `representation="number"` for
  trends or `"start"`/`"end"` for Date bounds. Native interval/panel/survival
  endpoint columns are added alongside unchanged internal day offsets when a
  recipe date spec requests presentation.

## Concept labels and categorical outputs

- Corrected: concept-valued outputs are unordered factors by semantic type,
  including renamed reducers, dictionaries and staged components. Vocabulary
  labels and generated names reconcile by concept ID across retained sites;
  absent categories retain their declared levels. Presentation-only requests
  may use different vocabulary versions. Computation continues to use IDs.
- Newly permitted: `labels` and `column_names` maps on `omop_variable()` and
  `omop_recipe()`, with variable maps taking precedence. Equal concept labels
  deliberately merge categories; column names must be unique valid R names.
  Use `options = list(translate_concepts = FALSE)` for numeric concept IDs and
  untranslated generated names. Ordinary age/calendar categories still reconcile.
- Newly permitted: `ds.omop.table(data, column, conns)` pools concept counts
  while preserving the complete permitted category contract, including unused
  zero-count levels and labels containing commas. Failed or suppressed site
  counts are never filled with zeros. Actual missing values stay missing.
- Corrected: concept model frames retain shared levels during subsetting.
  CSV staging distinguishes literal `"NA"` and leading backslashes from missing
  values through the descriptor's `backslash-v1` encoding. Consumers must use
  the descriptor-aware reader. Existing descriptors retain legacy decoding.
- Newly refused: malformed/empty label maps, colliding explicit column names,
  translation with `factor_concepts = FALSE`, and servers lacking the concept
  presentation capability. Remove that flag or disable translation explicitly;
  use matching 2.10.4 packages for the new presentation contract. Reconciliation
  failures roll back all sites and cannot be bypassed with small-site skipping.

## Native execution and compatibility

- Corrected: native outputs and reducers complete the integrated language-2
  path, preserving BIGINT values for empty/all-NULL streams, population
  membership, interval coverage, survival censoring and panel source identity.
  Concept reconciliation retains authenticated person lineage and snapshot
  provenance when resealing. Final publication and aggregate gates still apply.
- Corrected: v1 lowering retains supported legacy empty populations, owned
  cohort references, output shapes and score semantics in the compatibility
  layer. Native v2 keeps explicit coverage, anchors, censoring and grain rules.
  Unsupported or ambiguous forms fail with a typed reason; use explicit native
  declarations when migrating. See the population and extraction vignettes.

## Upgrading from 2.10.3

Install dsOMOP and dsOMOPClient 2.10.4 together, publish dsOMOP's methods and
Options on Opal, and check `ds.omop.server.version()`. Existing valid secrets
are reused automatically; no privacy setting, state provisioning, epoch bump,
ETL hook or TLS change is needed. Re-execute recipes to recreate categorical
columns. Use `as.character()` for factor labels, never numeric factor codes for
arithmetic. Legacy date offsets and annual `omop_age()` retain their meaning;
choose the native date/age helpers explicitly for new semantics. The protected
release protocol introduced in 2.10.3 is unchanged; pooling still requires
compatible contracts and logical source identities.

The release candidate passed recipe/publication and end-to-end checks for fresh installations and upgrades on Opal 5.7.6 and 6.1.3. These checks do not establish live execution on every supported SQL dialect.

# dsOMOP 2.10.3 (2026-11-13)

Security release: the P0 fixes of the OHDSI-tools audit.

- Release 2.10.3 pairs both packages, including recipe language 2 and the
  publication protocol. Existing valid secrets are reused; ordinary operation
  needs no privacy settings, state provisioning, epoch bump, ETL hook or TLS
  change. Opal's installed package and published profile remain distinct;
  the version check identifies a stale profile. README upgrade notes describe
  compatible pooling, legacy execution and changed-answer behavior.

- Reduce protected-release overhead by reusing canonical person text and fixed
  SHA-256 framing, consuming consecutive sampler bits in blocks, and using exact
  two-digit arithmetic for small rational coins. Larger coins retain arbitrary
  precision. Fingerprints, random bits and signed release components are unchanged;
  no cross-request cache or additional dependency is introduced.
- Corrected concurrent DP-root creation logging: only the worker that durably
  creates the private root reports creation. Other workers reuse the same root
  automatically; no administrator provisioning is needed.
- Contribution HMACs avoid copying UTF-8 input through R raw vectors; the
  cryptographic bytes, signed components and deterministic answers are unchanged.

- Corrected DP-only admission for analysis assign loaders: private server-side
  preparation can now create the sealed inputs needed by fixed typed releases.
  The tools-disabled gate, publication controls and final protected-release
  checks still apply; no administrator setup is needed.
- Large fixed histograms avoid repeated whole-population cell scans and factor
  construction during fingerprint chunking. The signed components, byte framing,
  noise and per-request generation are unchanged; no answer cache is added.

- Protected OHDSI-tool outputs now share canonical components across
  equivalent automatic/typed analyses, public-grid views, statistic aliases and
  validated lineage/rename variants. Complete registered domains and common
  histogram/moment bases remove fresh draws from dummy levels, clamp-only outer
  breaks and harmless cap variants. Flexible scopes reuse matching realised
  bounded contributions; supported fixed-synopsis views use only their common
  protected basis.
- No privacy accountant, total-epsilon budget, rate limit, query cap, or
  refusal based on the number of questions asked is introduced. Reference
  calibration remains 0.1; component allocations and approximation metadata are
  explicit. Public grids and clipping may change released precision. Old
  clients must not pool unsupported protected payloads.
- Automatic protection now covers the demonstrated disclosive distribution and
  flexible-window routes, including direct readers and aliases. Known-disclosive
  exact fallbacks are unavailable. Achilles observation-period support and
  2102/506 contracts, SCCS exposed-case statistic support, overlap/MDRR
  dependencies, model cell/complement admission, and PostgreSQL grouping for
  Achilles 2/4/5/10/12 are corrected. Typed releases now honor the
  community-tool enabled gate and redacted audit.
- Residual risk: different overlapping scopes, data/mechanism changes and other
  permitted exact methods can still support inference. Realised-contribution
  sharing has data-dependent equality/correlation leakage and is not a general
  transcript-DP guarantee. Exact support gates remain DataSHIELD-style
  controls. See DISCLOSURE_CONTROL.md for the threat model, supported
  fixed-synopsis guarantees and utility costs.

## Corrected

- Snapshot source certification now checks generated-column expressions and
  their column dependencies, including behind nested definer views. Volatile,
  stateful or unverifiable expressions refuse the whole request; deterministic
  generated columns and stored timestamp defaults remain supported. Normalized
  source definitions and session expression settings are rechecked on exit.

- MySQL and MariaDB snapshot requests certify the transitive sources of views,
  including external schemas, and refuse unverifiable or nontransactional
  dependencies. Snapshot failures revoke pending plan publications.
- Native population and matching compilers preserve those request snapshots.
  Active MySQL/MariaDB snapshots freeze populations through the existing
  private R transfer, requiring memory for the complete relation without
  imposing a row cap. Failed transfers retain temporary-table cleanup ownership.
- Nested Achilles histogram quantile intervals and tail flags follow the final
  reconciled histogram. Empty eligible incidence populations use the complete
  protected basis under the existing cohort-parent gate.
- Streamed membership digests preserve the minimum signed 64-bit identifier
  by selecting decimal text before driver conversion. This does not extend
  the separate person-token contract to that identifier.
- Achilles 2, 4, 5, 10 and 12 group by every selected concept name and run on
  PostgreSQL, SQL Server, DuckDB, Oracle and BigQuery (before, only SQLite and
  MySQL/MariaDB accepted their SQL). Verified on PostgreSQL 14, MariaDB 10.6
  and DuckDB, together with every live Achilles analysis.
- Achilles reader: record analyses 220/420/620/720/820/1820, 505 and 1818 count
  persons only over records inside an observation period, as upstream does,
  through a correlated `EXISTS` (duplicate or overlapping periods add no
  support). A missing observation_period table or stratum column withholds
  these cells; contracted stratum keys are never shortened.
- Achilles 2102 is persons by device exposure start month, by device concept:
  the reader serves its rows (it returned none) and the live entry returns
  persons instead of the monthly device record count (new output columns
  `calendar_month, concept_id, concept_name, count_value`). The reader keeps
  refusing 506; the live 506 counts one death (the earliest) per person.
- The OHDSI results reader no longer releases SCCS effect statistics (rr, CI
  bounds, p, log_rr, se_log_rr) resting on fewer than `nfilter.subset` exposed
  cases: `sccs_result` statistics also need `covariate_subjects` and enough
  outcomes inside and outside exposed time; `cm_result` (both arms) and
  `plp_performances` (both outcome classes) get the same private statistic
  basis, read even when only `rr` is selected. Tables without the basis return
  NA statistics and keep their counts.
- `cohortdx.cohort_overlap` no longer returns the redundant `either` row, which
  next to `a_only` and `b_only` revealed a suppressed `both` region; sum the
  released regions for the union.
- The MDRR of `cm.mdrr`, `ohdsi.cohort_method.cm_result` and the diagnostics
  summary is derived from the protected arm components in auto mode (one owner:
  the three entries show the same value). On standard routes it is
  unavailable, like the person-time it depends on; its standard kernel needs
  each arm's persons, outcome persons, outcomes and person-time separately and
  uses the released arm values (band(target) + band(comparator)), never the
  band of their total.
- PLP and propensity models admit a binary covariate only with `nfilter.tab`
  persons with and without it within each outcome class or arm; an
  inadmissible response releases no model (no intercept-only fallback, except
  the propensity model's explicit intercept-only contract). PLP calibration
  means need supported outcomes and non-outcomes per bin and are released at
  banded precision. Interaction subgroup families are complete partitions
  (with unknown gender and unknown age) released only when every level and its
  complement pass in both arms.
- CohortMethod, incidence, Kaplan-Meier and interaction ports intersect the
  time at risk with the observation period containing the index (coalesced
  periods, half-open windows): outcomes outside observation no longer count and
  person-days count whole days of `[start, end + 1)`.
- MariaDB servers with a distribution suffix in their version (for example
  Ubuntu's `10.6.23-MariaDB-0ubuntu0.22.04.1`) are recognized. Before, the
  last dotted number (`0.22.04`) was read as the server version, so every
  connection to such a server was refused as older than MariaDB 10.2.

## Newly protected (auto mode)

- Release contracts (`R/tools_release_contracts.R`) cover Achilles 3, 10,
  101-107, 203/403/603/703/803/1803, 206/406/606/706/806/1806/2106, 506 and
  715-717; the reviewed QueryLibrary histograms and partitions,
  `person.age_distribution_decade` and `observation_period.long_period_count`;
  `fe.continuous`, `fe.comorbidity_index`, `cohortdx.time_distribution`,
  `cm.followup_distribution`, the temporal covariate value distribution,
  `txpath.duration_eras` and `char.time_to_event`; the distribution rows of
  `fe.table1` and `char.target_covariates` and the MDRR of the CohortMethod
  diagnostics summary (mixed frames); `incidence.rate`,
  `cm.mdrr`/`cm_result`, `cm.effect_estimate` and the interaction estimate
  (person-time status and time components; Poisson rate ratios derived from
  them), and every alias of these entries. Every other scope is
  realised-contribution protected.
- Fixed synopses compute a canonical person-membership digest within each
  request's pinned snapshot. Clinical COUNT/MAX scans and cross-request
  generation/failure caches are removed. Membership insertions, removals and
  balanced replacements redraw fixed components; unrelated clinical inserts
  leave unchanged components stable. Clinical edits with unchanged membership
  retain the documented component-change residual and no evolving-transcript
  DP guarantee. `snapshot_id` affects only display metadata, including restored
  sealed tables. Epoch rotation is optional hardening.
- Aggregate requests use backend snapshot transactions where supported, pin the
  connection through support/generation/components, and roll back on exit.
  Snapshot loss fails the entire request. PostgreSQL permits temporary-table
  DDL under REPEATABLE READ; MySQL/MariaDB use consistent snapshots, and
  DuckDB/SQLite use explicit transactions. Other capabilities are labelled.
- CohortMethod Cox and admitted interaction Cox use one full-horizon protected
  exit-time/status basis with shared C6 event parents (Breslow ties, 3650 days,
  labelled as such, not the raw Efron estimator); the SCCS incidence rate
  ratio is estimated from a protected histogram of the q-gridded conditional
  sufficient statistics (each person's first 10 events); both report standard
  errors that include the release noise. In standard mode with the DP
  service, incidence and CohortMethod person-time, rates, MDRRs and effects
  are filled from the same protected run (mixed frames).
- Client pooling preserves Cox status parents and complete interaction
  families before age-view coarsening. Signed family exports include public
  atom/view identities; supplemental pooled rows and cells retain their view
  labels. Effect estimates continue to use per-site inverse-variance
  meta-analysis rather than a pooled Cox refit.
- Continuous values of `fe.continuous`, target covariates and temporal value
  distributions are reduced per person within concept × unit (unknown units a
  separate stratum; only registry-declared conversions); registered
  concept × unit scales (built-ins and `dsomop.release.measurement_scales`)
  give bounded moments, other strata a coarse histogram. The outputs gain
  `unit_concept_id` and `unit_name`.
- The eight QueryLibrary record summaries release capped record-weighted
  moments in auto mode (K = 10 records per person by date and
  key; persons, records and lattice sums; days [0, 10957], calendar months
  [0, 360]; quantity and cost scales through `dsomop.release.quantity_scales`
  and `dsomop.release.cost_scales`). Unregistered scales retain weighted
  value histograms and interval quantiles; moments stay unavailable. Observed
  strata are honestly labelled realised-sticky and DP-exclusive mode refuses
  them. Standard mode retains its established governance exception.
- Capped recurrent incidence counts and event-time histograms are restored.
  Event-time 1/30/365-day views share one public hierarchy with a whole-person
  cap across episodes and bins; first-event requests remain distinct. Recurrent
  `persons` counts distinct contributors among those same kept occurrences via
  a complete 998-interval presence vector with sensitivity 3K. Static fractions
  are N/R .2 each, A/B/C .1 each and P .3; displayed R lies in [N,K N]. The
  versioned radial projection enforces event/person bounds and interval
  constraints but can add bias toward its event-mass anchor. Coarse persons
  select presence coordinates and are never sums of daily person counts.
- Typed binary pooling validates complete semantic domains and numerator/
  denominator masks. Weighted numeric views project the complete atom basis
  before coarsening on server and client. Catalogue guarantee scopes are checked
  alongside epsilon/delta. New clients warn about old servers and refuse mixed
  protected pooling; old typed clients receive a clear upgrade refusal.
- Quantiles include bin intervals and open/censored flags. SCCS documentation
  distinguishes signed estimating equations from likelihood fits, states q-grid
  clipping bias, and reports simulation uncertainty as approximate.
- The public marginal hierarchy: one canonical parent person total per
  eligible population, shared by its stratifications; strata are reconciled to
  it and projected onto its displayed total, so a child request never moves
  its parent. Person-time components belong to scientific owners (one outcome
  definition, one time contract), never to labels or spellings. Protected
  person-time is capped at the 3650-day horizon before event selection.
- Free numeric parameters of every built-in aggregate entry snap to public
  grids before evaluation (time-at-risk, windows, look-backs, ages, age bands,
  `min_days`, reference year, alpha/power; model feature counts and calibration
  bins) and the label reports requested and effective values. Day parameters
  use the clinical grids (anchors 0, 1, 7, 14, 21, 28, 30, 60, 90, 120, 180,
  270, 365, 545, 730, 1095, 1460, 1825, 3650): standard windows such as
  [1, 365], look-back 365 and [0, 0] are unchanged.
- The reviewed QueryLibrary histograms use the public grids of the release
  layer (durations on the clinical duration grid up to 10957 days, counts per
  person 0-100+); unbounded scales have an explicit underflow bin.
- Typed releases are views of registered complete public bases (complete
  categorical domains with Other and Unknown, fixed numeric atoms); the
  release-person map is sealed with the table, aliases of one eligible
  population share its person total, and compound identities use injective
  length-framed encodings.
- Every protected release carries a public `source$logical_source_id`;
  realised and mixed releases state no `delta`.
- Pooling: `release_pooling` descriptors carry the established contract;
  dsOMOPClient 2.10.3 pools record summaries by their signed components and
  effect estimates by inverse-variance meta-analysis of the per-site
  protected estimates.

## Newly refused or unavailable

- Standard routes (standard mode, or auto mode without the DP service) release
  exact scoped moments and quantiles of per-person distributions as NA
  (`protected_output_required` / `protected_mechanism_unavailable`). Exact
  flexible-window person-days, rates, MDRRs and effect estimates/CI/SE are
  never released: without the DP service they are NA, with it (also in
  standard mode) they come from the protected run.
- The Achilles support of the reader's companion cells is recomputed on every
  read (no per-handle cache), and private SCCS person support uses
  `max(nfilter.subset, nfilter.tab)` for every person basis and complement.
- The long observation-period count is released only from its protected
  histogram; without the DP service it returns a stable unavailable row.
- In auto mode the precomputed Achilles distribution reader returns its
  summaries as NA (`protected_basis_unavailable`); the live analyses release
  protected summaries.
- DP-only mode accepts only fixed-synopsis releases: cohort- or table-scoped
  protected questions, unscoped ones whose data generation cannot be derived,
  and typed releases other than counts, capped record counts and
  registered-scale means of unscoped pinned loader tables of a connected
  database are refused with a stable message.
- Typed `bounded_mean` needs one registered public scale
  (`public_scale_unavailable` otherwise; custodians can add scales with
  `dsomop.release.public_scales`). Typed counts now use the shared person-total
  allocation (0.2 of the reference calibration), so a standalone typed count is
  noisier than its former full-epsilon release.
- `omopDpReleaseDS` requires the community tools (`dsomop.tools.enabled`) and
  logs every attempt; it returns the protected payload of
  `dsomop-protected-release-v1` and needs dsOMOPClient 2.10.3. The previous
  per-request semantic identities and the private database version (largest
  clinical primary keys) are removed: realised releases re-draw exactly the
  components whose contributions changed, and fixed synopses follow the
  automatic data generation.
- DP status advertises the protected-release contract
  (`privacy_contract = "protected_release_fixed_basis_or_realised_v1"`,
  `history_based_admission = FALSE`); clients older than 2.10.3 refuse typed
  releases from it.

## Recipe language integration

Recipe language 2.0: a typed plan graph (`plan-v2.json`), publication as the
only disclosure gate on assignment paths, explicit coverage, eras, anchors,
matching and adapters. The integrated compiler, client constructors and
publication contracts ship together; the entries below describe corrected, newly permitted and newly
refused behavior, including migration paths.

## Corrected (results that were wrong and now follow the documented rule)

- (WS-9 re-review R1–R2) Mutation and expression-filter predicates compare
  factor labels as text, including leading zeros. Datetime scalar, membership
  and range thresholds consistently use civil midnight in the input timezone;
  inclusive day ranges respect daylight-saving calendar boundaries.

- (WS-9 review B3–B4; A-23) Mutation branches and coalescing use a common
  physical type, preserving integer64 values and datetime classes/timezones.
  Integer arithmetic is exact before overflow checks and promotes beyond
  32 bits; bit64 is now a required dependency. Evaluated columns are checked
  against their inferred type before publication. Expression meaning is
  independent of JSON member order, and repeated public cut labels group
  their intervals. Integer64 mutation and expression-filter predicates compare
  fractional and out-of-range public literals exactly, preserving UNKNOWN
  semantics for missing observations and avoiding rounded membership matches.

- (WS-6 review B1-B3, N1) Person associations survive intersection,
  difference and mixed unions, including cohort-seeded people. Mixed unions
  and their children declare nullable start dates independently of indexed
  status. Matching admits only dated cases, retaining dated zero-control
  cases and stable case-rank gaps under the requested insufficient policy.
  The closed A-21 `legacy_empty` variant compiles to typed empty relations;
  it remains unavailable on the language-2.0 wire.
- (A-20; WS-5 review B1–B4, B6–B7, N1–N2) Era `min_days` uses the
  normalised recorded span even when stockpiling; persistence and carry do
  not satisfy the threshold. Direct-event coverage applies the interval
  quality policy, unavailable reducers return NA, and visit/episode
  associations restrict anchors and streams before interval construction.
  Private fetches are bounded, compiler temporary tables follow execution
  context cleanup, and duplicate observed periods preserve segment keys.
  On MySQL, downstream consumers may reuse a stockpiled interval's course,
  recorded rows and effective rows in one statement without reopening its
  session temporary table.
  The compiler handoff is recorded in
  `inst/contracts/ws5-interval-anchor-coverage.md`.
- (WS-6; A-20) The language-2.0 population compiler freezes raw candidates,
  final rosters, matching case identities/strata and observation-period
  records in private session tables. Source changes between statements cannot
  renumber a retained episode or reassign its coverage component. Coverage is
  compiled once on candidates and its selected component is transferred to
  final rows; observed segments retain the original recorded periods.
- (WS-6; A-20) Population criteria use the same visit/parent association as
  anchors and streams. Rosters preserve `index_visit_id` and the separate
  `origin_source`/`origin_key` through parents, set operations and matched
  cases. Person-scoped adapter criteria count each physical event once;
  visit-qualified era identities remain distinct when dates coincide.
- (A-E10; WS-6) `set_id` and `cohort_row_id` are reviewed analytic keys and
  survive identifier handling. Each matched row retains its own person's
  lineage. Matching excludes same-time outcomes, uses the complete bounded
  eligible pool and full case identity, and returns tentative controls when
  an insufficient case is dropped. Case weights are 1; controls have
  `N_c / m_c` weights under `between_sets` and NA under `none`. A released
  `N_c / m_c` weight reveals eligible-pool information and is assigned data
  subject to final publication support and downstream DataSHIELD controls.
  The WS-7 handoff is `inst/contracts/ws6-populations-matching.md`.
- Publication validates one genuine person per final row through direct keys or
  an immutable roster. Composite families commit together; support is counted
  on the materialized component, including streamed staged files.
- Without an explicit `publish`, only outputs named in `out` are released;
  other computed outputs remain private. For example,
  `out = c(conditions = "cond_df")` publishes only `cond_df`, preserving the
  2.10.2 behavior and agreeing with client status validation.
- Roster keys use the same decimal representation for doubles, integers,
  BIGINT values and CSV-staged characters. Large keys such as `100000` no
  longer cause a false `lineage_malformed` refusal through scientific notation.
- Output names come from the committed inventory and never overwrite occupied
  symbols. Tokenization, DP sealing, assignments and manifest publication share
  verified rollback; staged readers require exact committed membership.
- `omopPlanStatusDS()` transports bounded execution status before client cleanup;
  `omopStagedRevokeDS()` revokes execution-owned symbols and staged files.
  Strict/non-strict behavior and small-site skipping are decided before commit.
- DP preparation follows the full normalized graph and authenticated scopes;
  matching taints descendants and sealing completes before publication.
- Publication contexts carry the probed SQL dialect profile. Native compiled
  statements pass the typed SQL check before execution, and shared dialect
  refusals use the bounded publication status transport. Invalid publication
  policy errors name the `commit_policy` argument.

- (B-8) Before 2.10.3, `parent_id` recorded provenance but did not restrict
  membership; from 2.10.3 a child population is a subset of its parent, as
  `print()` has always shown. A child without an index inherits its parent's
  episodes before filtering; a child with its own index, or a set-operation
  child, restricts its own episodes to the parent's persons.
- (A-E1) A specified concept set that resolves to no concept now matches no
  row (`{concepts = 123, exclude = 123}` yields zero counts); it was treated
  as unrestricted in feature extraction. A v1 feature specification whose
  declared set resolves to nothing selects no row of the shared stream and
  counts zero; the language-2.0 concept-set node has the explicit states
  `all` (no set declared), `set` and `none` (SQL `1 = 0`, never unrestricted).
- (A-E4) Cohort unions keep distinct same-date index events of different
  sources or keys; they collapsed on (subject, start, end). The language-2.0
  compiler deduplicates full origin identities and preserves left-hand
  episodes in person-based intersections and differences.
- (A-E3) Index-event concept sets accept `exclude`, resolved by the shared
  concept-set resolver like every other concept set; they were refused with
  "Unknown index-event concept-set field(s): exclude".
- (B-20) On CDM 5.4, an index event on `procedure_occurrence` with an
  `EndDate` end strategy ends at `procedure_end_date` when it is recorded (role
  registry, design section 6.2); 2.10.2 always used `procedure_date`.
- (A-9) The plan code no longer claims that windowed population filters
  without a cohort index fall back to the server wall clock: they need an
  explicit `reference_date` and fail closed without one (behaviour unchanged).
- The `base` population of a multi-population v1 plan, declared without
  criteria, is every person, as in a single-population plan; without a plan
  cohort and a scope it restricted its outputs to no person.

## Newly permitted (previously refused by an intermediate or granularity gate)

- (WS-6) The language-2.0 compiler evaluates complete criteria and candidate
  anchors for `first_eligible`, allowing a later eligible episode after an
  earlier candidate fails. `first`, `last` and `nth` retain the legacy
  selection-before-criteria order. Private populations, set-operation inputs
  and matching pools have no minimum-person gate; `keep_available` can retain
  a case with no controls, with publication support checked on final rows.
- (B-20) Index events may come from any table with an event role record in
  the role registry (`inst/ohdsi/roles-5.3.csv`, `roles-5.4.csv`): besides the
  seven tables of 2.10.2, `visit_detail`, `observation_period`, `death`,
  `specimen`, `note`, `payer_plan_period`, the era tables and, on CDM 5.4,
  `episode`. Tables that are never event sources (`cost`, `episode_event`,
  `provider`, `care_site`, `location`, `fact_relationship`) stay refused.
- A baseline `age_breaks` grid is validated by shape only: any strictly
  increasing integer grid starting at 0 (for example `c(0, 18, 19, 65)`) is a
  valid assigned grid; the aggregate on-grid/coarsening rule of
  `.computeAgeGroups()` no longer applies to it at validation (design 4.5 b).

- Small private intermediates (populations, set-operation members, candidate
  rosters) run; only the released object's minimum persons is checked.
- Windows under 30 days, age ranges under 5 years and off-grid age bands on
  assignment paths; numeric filter operators; point tables in interval
  outputs; exact birth components and exact age in assigned tables
  (`year_of_birth`, `month_of_birth`, `day_of_birth`, `birth_datetime`);
  aggregate endpoints keep their own controls.
- (F-1) A row concept-set filter without a concept column (the
  table-agnostic `concept_id` sentinel emitted by 2.10.1 clients) matches the
  table's domain concept column, resolved like the `start_date`/`end_date`
  sentinels; it was refused as an unknown column.
- NOT groups (`{"not": ...}`) in v1 row filters and population filter trees,
  as in the language-2.0 predicate and criteria grammars (design 6.6), with
  SQL three-valued logic: a negated UNKNOWN stays UNKNOWN and only TRUE rows
  and persons are kept. The closed v1 envelope, the v1-to-IR lowering and the
  DP lineage accept them.
- `omopFilterDS()` no longer applies the `nfilter_levels_max` and
  `nfilter_levels_density` cardinality gates, following the publication-only
  disclosure rule in design section 7.2. Filtered results still need the
  minimum number of distinct persons at publication.
- `omopFilterDS(expr =)` admits every comparison of the predicate grammar
  (`< <= > >=`, `between`, null tests and logic) on numeric, integer, date and
  boolean columns, and equality / IN on text columns; the excluded rows stay
  private and only the result's distinct persons are checked.
- (A-E6) Observation-period coverage follows the default policy (`unique`,
  `on_ambiguous = "drop"`, design sections 1.3 and 6.13) instead of aborting
  the plan: a v1 index-event candidate whose index date is covered by two
  observation periods is dropped privately before the primary-limit selection
  (2.10.2: "Candidate index events cannot have overlapping covering
  observation_period records"); temporal panels drop, with their events, the
  episodes without exactly one covering period (2.10.2: "Every cohort episode
  must have exactly one observation_period covering its index date"); baseline
  drops an episode covered by several periods and keeps an uncovered episode
  with NA observation fields. Aggregate endpoints keep their own controls.
- `intervals_long` accepts point-event tables (measurement, observation,
  death, specimen, note, 5.3 procedures) as intervals with `end = start`
  (defect A-16); a table without a start role is still refused. (2.10.2: "no
  reviewed start/end date pair"; corpus class `newly_permitted`, amendment
  A-20 item 4.)

## Newly refused

### Structural
- (WS-9 review B5; A-23) Class-1 source columns are refused by mutation and
  expression-filter validation before row evaluation, including when the
  administrator allows their direct projection. Protected-key restrictions
  remain in force; class-2 columns remain available.
- (WS-6) Set-operation members must share one effective coverage policy,
  including policies inherited through nested set operations or matching;
  mismatches are refused before site queries. A union carrying contradictory
  metadata for one origin identity fails with `setop_identity_conflict`.
  A matching controls template has one instantiation per plan and cannot
  also serve as an ordinary roster or another match's template.
- (WS-6) Matching fetches at most the effective candidate cap plus one row;
  overflow fails with `match_candidates_exceeded` before selection. No pool
  is truncated or reported as an insufficient case. Snapshot/materialisation
  failures release operation-owned tables, retaining failed drops for
  execution-context cleanup to retry.
- Unknown fields anywhere in a plan, mixed population shapes, legacy
  constructs on the wire, `tie_policy = "error"`.
- Every plan passes one validation sequence before any query (design 4.5):
  the closed envelope of its version, normalisation (a v1 plan is lowered to
  the compatibility IR), `ir-v2.json` and the semantic rules. A v1 plan with an
  unknown field at the root, in an output (including `concept_dictionary` and
  `cohort_membership` outputs) or in any nested object is refused with the
  field's path; `already_gated` was accepted at the root and in a dictionary
  output. A null-valued known field still counts as absent; an unknown member
  is refused even when its value is null. Every nested object is closed
  (output `options`, visit filters, concept-set objects of survival outcomes,
  `value_bin` operands, safe scopes, inclusion criteria, ...).
- v1 plans are refused before any query, with the typed codes the status
  transports, for what the v1 executors refused only while running: invalid
  temporal specs, filter trees, custom filters, index end strategies,
  multi-state graphs, interval windows and selections, survival censoring and
  TAR, date handling and person_period grain; person_level raw tables other
  than person/death and feature time windows there; event_level
  wide/features/sparse grain and index-window couplings; set-op members
  declared after the set operation; `episode_policy` with `index_event`;
  tables, results-cohort tables and custom-filter columns this site does not
  provide (`unavailable_table`, `validation_error`), the custom filter of a
  person_level output over its raw person/death tables, unknown or blocked
  baseline person columns (with the executors' own messages: "Baseline
  person column(s) not found", "Disclosive: ... are blocked"); and the
  session temporary tables the v1 executors need on SQL families without
  them (`dialect_unsupported`). Typed site checks refuse what 2.10.2 left to
  SQL coercion: a predicate literal whose type does not match its column (a
  text literal on a numeric or concept column, a non-ISO date) and a
  `concept_col` that is not a filterable concept column (2.10.2 accepted any
  existing column, class-1 columns included). An unknown v1 output type
  keeps the executor's "Unsupported output type" wording. The plan-declaration error
  of an output that needs a cohort keeps the executor's untyped error.
- (A-15) A v1 inclusion `occurrence` is the executor's `{type, count}`
  object, its type matched exactly (`at_least`, `at_most`, `exactly`): any
  other member or type is refused at validation, where 2.10.2 refused it
  only while running.
- (A-10) A v1 results-cohort `cohort_definition_id` of 0 is refused, naming
  the field; the optional identifier of an inline cohort spec may be 0
  (A-16).
- A plan cannot carry resolved workspace frames: `scope.tables_frames` is
  refused; scope tables come only from the endpoint's scope arguments.
- A v1 baseline `derived` value other than `age_at_index`,
  `prior_observation` or `future_observation` is refused: unknown names were
  dropped silently, and `cohort_start_date`, `cohort_end_date`,
  `observation_period_start_date` and `observation_period_end_date` released
  exact dates outside the absolute-date policy.
- A v1 criteria population other than `base` without `filter_tree`,
  `cohort_definition_id` or `index_event` (it resolved to no person) and a
  difference of a population with itself (always empty) are refused.
- (A-E2) v1 set-operation populations carrying `filter_tree`,
  `cohort_definition_id`, `index_event` or `episode_policy` are refused (the
  first two were silently ignored), and a population of an unknown `kind` is
  refused instead of being read as a criteria population.
- A v1 output targeting a population the multi-population plan does not
  declare (`base` included), and a dictionary whose `source_outputs` name
  missing outputs, are refused at validation (the output was skipped with a
  warning).
- A plan `version` other than none, 1 or 2 is refused. Language 2.0 plans are
  validated and explained (`omopPlanExplainDS`) but not executed by this build
  until the 2.0 compilers are installed; `recipe_language.operations` is empty
  until then, so 2.10.3 clients emit v1.
- Validation failures are plan-level errors under `dsomop.query_strict = FALSE`
  as well (design 7.3); per-output failures of the v1 executors keep their
  non-strict behaviour.

### Publication
- Orphan, conflicting or nonunique roster mappings fail closed. A set identifier
  alone is never person lineage; reference companions cannot escape a refused
  patient family. Uncommitted, altered and revoked staged descriptors are refused.
- Final patient components with fewer than `nfilter.subset` persons,
  including empty sparse or recurrent components, are refused at
  publication; safe-result equivalence applies only to results that satisfy
  the final publication contract.
- The in-memory row-filter mask follows the SQL truth table (design 6.6):
  `in` / `not_in` over a missing value are UNKNOWN rather than FALSE, `not`
  keeps UNKNOWN, and a filter column the evaluated rows do not carry is
  refused instead of matching nothing (the kept rows of 2.10.2 filters are
  unchanged; only TRUE rows are kept).
- Manipulation verbs revalidate class-1 sensitive columns in their results.
  If a frame was loaded with `dsomop.allow_sensitive_columns = TRUE` and the
  administrator later disables that option, a verb result retaining blocked
  columns is now refused (design section 7.6).

### Dialect
- A v2 plan that needs an SQL construct the server's database family cannot
  run is refused at preflight, before any query, with the typed
  `dialect_unsupported` rejection naming the output and the construct:
  session temporary tables for a roster reused by several statements on SQL
  Server/Synapse/PDW, Oracle, Redshift, BigQuery, Snowflake and
  Spark/Databricks; window functions on a SQLite runtime that cannot execute
  the 1-PRECEDING frame (the runtime is probed, never inferred from the
  package version); MySQL below 8.0 and MariaDB below 10.2. The SQL SHA-256
  push-down is never required: matching computes its order in R where the
  family lacks it, as on SQLite.

## Upgrading clients and servers

- Pair dsOMOP 2.10.3 with dsOMOPClient 2.10.3 for the publication-status
  protocol. The new client requires `omopPlanStatusDS` and
  `omopStagedRevokeDS`; a 2.10.1 server lacks them.
  `ds.omop.server.version()` reports missing methods. On Opal, package
  installation and profile publication are separate steps;
  the profile exposes the new methods after publication of the package settings.
- A 2.10.1 client against a 2.10.3 server still fails closed on a strict
  publication refusal: no output is published. The assign call now returns
  status `refused`, so the old client reports that requested outputs did not
  materialize instead of receiving the previous constant `Disclosive` error.
- A federation that still has a server older than 2.10.3 receives, from
  dsOMOPClient 2.10.3, the legacy execution call of dsOMOPClient 2.10.2 on
  every site for a v1 plan (language-2 plans are refused before any
  assignment). This server runs that call, positional and without
  `commit_policy`, under the documented default `commit_policy = "server"`:
  its own strict mode decides, as for the DP preparation (WS-8 review B1).
- `omopPlanExecuteDS()` and `omopDpPlanExecuteDS()` accept an empty out
  mapping exactly when the plan's `publish` is an explicit empty array:
  the full plan is validated, nothing is materialized or assigned and the
  status is `ok` with empty inventories (A-22; WS-8 review B6). Invalid unused
  declarations still refuse the plan. Any other plan still needs a non-empty
  mapping.

## Recipe language design amendments

- A-1 results-cohort index sources (namespace `cohort:<n>`, `event_end` =
  `cohort_end_date`), A-2 `omop_score()` conditions on or before the reference
  date (v1 adapter all-time, IR flag `legacy_all_time_conditions`), A-3
  `person_period` carry-forward keyed by source and per-identity column names,
  A-4 reviewed `episode_event` field concepts (visit 1147070, specimen 1147049),
  A-5 native survival / recurrent component schemas, A-6 one identifier grammar
  in the mutation AST, A-7 `omop_censor(when_index_source =)`.

- A-9 recipe 12 uses the importer's deterministic Circe names
  (`type_2_diabetes`, `type_2_diabetes_dx`); A-10 nine closed IR-only variants
  carry the v1 semantics the wire cannot express (`legacy_columns`,
  `legacy_temporal`, `legacy_automatic_features`, `legacy_single_outcome`,
  `legacy_states`, `legacy_state_step`, `legacy_episodes`/`legacy_index_anchor`,
  `observed_days.legacy_containing_period`, `legacy_names`,
  `legacy_concept_scope`); A-11 the pinned v2 normal form
  (`R/plan_normalize_v2.R`, vendored byte-identically, with the normalised
  fixtures of `inst/schema/normalized/`); A-12/A-13 client signature lines;
  A-14 execution plan selection for 2.10.1-style recipes and `source_analyses`
  on temporal and person-period outputs. A-24 corrects the exact frozen
  windowed-features corpus row `#1` to `unchanged_invalid`: its implicit
  `base` is unindexed. Neither compatibility, the features preset nor root
  cohort scope supplies an index. Its explicit v1 omitted-grain refusal
  permits attempted native rendering, which refuses the unindexed fixture
  before assignment. The separate indexed, per-variable-window variant
  defaults to episode grain and passes server semantic validation; real
  execution remains gated on native compiler integration. Explicit
  incompatible grain and the corresponding `wide` grain refusal remain
  ordinary v1 refusals; explicit episode grain retains v1 selection when
  the complete recipe is v1-expressible.
- A-15 the `legacy_spec` inclusion `occurrence` is the executor's historical
  `{type: at_least | at_most | exactly, count >= 0}` object (defaults
  `at_least`, 1), not `{min, max}`; A-16 five further IR-only variants carry
  the v1 semantics the executor audit found (`legacy_raw_filter`, the
  nearest-only non-zero `legacy_anchor_offset`, `legacy_spec.cohort_definition_id
  >= 0`, scope `legacy_cohort_sources` with the materialised `combine`,
  `legacy_automatic_features` format `sparse`); probes I41-I60 and the wire
  refusals P64-P66.
- A-18 a rejected status entry may carry a third closed field `reason`
  (`adapter_person_mismatch`, `cost_currency_mixed` and, amendment A-20 (j),
  `stockpile_row_cap`, `reducer_row_cap`), present only with
  `validation_error`: every status writer builds its entry with
  `.rejectionEntry()`, which copies the reason from the condition only under
  those conditions and never its raw message, field path or state;
  `.validatePlanStatus()` admits exactly that field and vocabulary.

## Concept sets, events, adapters and predicates (WS-4)

- `R/compile_concept.R`: `.compileConceptSet()` resolves a concept-set node
  once per plan (memoised on its canonical JSON): concepts, then descendants
  (`concept_ancestor`), then the `'Maps to'` sources of the set, minus the
  exclusion; (A-15) an object-valued `exclude` is expanded with its own flags
  before it is removed, a bare vector still means exact ids. The RxNorm
  ingredient map of drug concepts (fragment identity `("map", "ingredient")`)
  serves eras grouped `by = "ingredient"`.
- `R/compile_event.R`: one event compiler in three stages: the table's roles
  from the role registry (the event's own end policy, the original recorded
  end and supply kept for era overrides and supply reducers, the scoping
  concept, value/unit/operator/range sources, the visit link, the other
  filterable columns), unit normalisation (one affine map per source unit
  applied to the value and the reference ranges; unknown units `missing`
  (NA, `unit_unknown = 1`) or `exclude`; reviewed inequality operators
  (`inst/ohdsi/operator_classes.csv`) kept or excluded, NULL and unknown
  operators counting as equality), then the `where` predicate over the
  normalised columns. The configured value column and `value` bind to the
  normalised value; `value_source` / `unit_source` keep the source values.
  Predicates are typed against the column (ISO dates, integer concept ids,
  finite numbers, text in equality and IN only) and refuse identifiers,
  class-1 columns and roles the table lacks. `on_missing_table =
  "unavailable"` compiles to a typed unavailable source; `"error"` refuses
  with `unavailable_table`. Visit-type restrictions use the visit link;
  index-visit events are joined by the consumer.
- `R/compile_adapters.R`: `episode_members` (rows linked through
  `episode_event` by the reviewed field mapping of amendment A-4; one row per
  episode-member link; a member of another person is refused,
  `adapter_person_mismatch`) and `cost` (cost rows of a table event by the
  reviewed `cost_domain_id` mapping; one amount field; a source mixing
  currencies without `currency` is refused, `cost_currency_mixed`); both
  carry the parent event identity (`parent_source_ns`, `parent_event_id`).
  These refusals are plan rejections transported as `validation_error` with
  their closed `reason` (A-18). An unavailable adapter keeps the declared
  columns, unique key, source identity, ordering and private columns of the
  available one (A-17).
- `R/compile_predicate.R` (the language-2.0 predicate grammar in SQL, with
  the Kleene `any`/`all` table) and `R/compile_statement.R` (the fragment
  registry of the execution context and `.buildStatement()`: one WITH chain
  in dependency order, typed-SQL checked). (A-17) Fragment SQL identifiers
  are allocated per execution context from the structured identity (prefix,
  name, stage): every identity of the plan is preallocated in canonical
  order, so the allocation is deterministic and independent of compilation
  order; a readable name is kept only when no other identity reads the same
  under the dialect's identifier comparison and limit (PostgreSQL 63 bytes,
  Oracle 30), otherwise a stem plus a ten-digit SHA-256 prefix and the first
  free `_2`, `_3`, ... are used. A final fragment never shares an identifier
  with a stage, and events differing only by case never collide.
- Language-2.0 plans compile their event sources (adapters included) in the
  private execution context before the refusal that they are not executed
  yet, so the section 11 adapter refusals reach the status, and the
  analyst's error, with their reason; nothing is published. Covered end to
  end on PostgreSQL through `omopPlanExecuteDS` under both commit policies
  and through `ds.omop.plan.execute()` over DSLite under both
  `on_small_site` settings.

## Standalone verbs of language 2.0 (WS-9)

- New assign method `omopMutateDS(x, exprs)` (design 2.11, 4.6; listed in
  `DATASHIELD`): derives columns of an `omop.table` from the closed mutation
  AST of `inst/schema/mutate-v1.json` -- column references, typed literals,
  `+ - * /` (division by zero or a non-finite result is `NA`; integer results
  outside the 32-bit range are `NA`), date - date (integer days), date +/-
  integer, three-valued predicates, `ifelse` / `case_when` (the first
  non-FALSE test decides: TRUE takes its value, UNKNOWN yields `NA`; no case
  gives `else` or `NA`), `coalesce` (one type; integer and numeric unify to
  numeric) and `cut` with public, strictly increasing breaks (text labels,
  `NA` outside the breaks). The request is data: it is validated against the
  frozen schema and type-checked against the frame -- references resolve to
  input columns or earlier assignments, every expression has a static type --
  before any row is evaluated; nothing is evaluated as R code. Person, episode
  and set keys and `dsomop_protected` columns can be neither read nor
  written; class-1 names are refused; an existing non-protected column may be
  overwritten. The result passes the standalone publication boundary (its
  distinct persons must reach `nfilter.subset`, constant message) and
  carries no DP provenance. Text literals and labels keep the
  `nfilter.string` length limit; expression nesting keeps the
  `dsomop.max_filter_depth` cap.
- `omopFilterDS(x, var, op, value, expr = NULL)`: the `expr` form filters with
  the plan-v2 predicate grammar (`== != < <= > >= in not_in is_null not_null
  between and or not`), validated against `plan-v2.json` and type-checked
  before any row is read, three-valued (only TRUE rows are kept), released
  through the same boundary; protected columns are refused. The legacy form is
  unchanged.
- The capability block advertises `status.accessor`, `verb.mutate` and
  `verb.filter_expr` with their own endpoints, whether or not every plan
  compiler is installed (it advertised nothing while a compiler was missing).
  A deployment that lists `verb.mutate` or `verb.filter_expr` in
  `dsomop.recipe_operations_disabled` refuses that verb.
## Intervals, anchors and coverage (WS-5)

- `R/compile_interval.R`: eras (`omop_era()`) normalise each source row to a
  closed recorded interval by the era's own `end`/`fallback` from the event's
  original recorded-end and supply roles (never its coalesced end; `end =
  "start"` makes point records, `fallback = "none"` ignores the supply), apply
  one private data-quality policy (NULL start, end before start, an invalid
  supply as the only end source), and form courses by gaps and islands with a
  running maximum of prior ends per (person, group) (a record starts a new era
  when start > previous maximum end + gap + 1; `persistence` extends course
  construction only; `min_days` filters by the recorded span). Grouping
  `by = "event"`, `"concept"` or RxNorm `"ingredient"` (unmapped concepts kept
  or dropped); era identities are group-qualified (`<group>:<era_no>`). The
  recorded intervals stay separate from the course: [1,2] + [10,11] with gap 30
  is one 11-day course and 4 covered days. `stockpile = TRUE` adds an
  effective-supply relation from a bounded deterministic iterator over the
  whole recorded history (supply precedence: positive supply, recorded length,
  one day; carry capped by `dsomop.max_stockpile_days`, default 90); the fills
  [1,30] and [15,44] cover 44 recorded and 60 effective days. Reducer bases:
  `covered_days` (union length of the selected relation clipped to the window,
  optionally intersected with the episode's observed segments, the PDC
  numerator) and `supply_days` (`start_in_window` or `clipped`).
- `R/compile_coverage.R`: observation-period coverage per population,
  `unique`, `earliest` or `union` with `on_ambiguous` (`drop` or the typed
  `coverage_ambiguous` failure), `on_missing` (`drop` or `keep` with NULL
  bounds) and `gap`; missing coverage is resolved before ambiguity; under
  `union` the index must lie inside an actual recorded period (records [1,2]
  and [10,11] with gap 7 leave an index on day 5 uncovered). Eligibility spans
  (`opc_<pop>`) and actually observed segments (`seg_<pop>_rec`, associated
  through the selected component) are separate fragments: a gap allowance
  satisfies continuity but never adds observed days.
- `R/compile_anchor.R`: anchors (`index`, `index_end`, `observation_start`,
  `observation_end`, dates, and source anchors selecting one complete row by
  `(start_date, source_ns, row key)` with `first`, `last`, `nth`,
  `latest_end`, `field`, `scope = "episode"` and `search` windows) compiled per
  roster and phase (candidate or final); windows with independent bounds; a
  missing required anchor makes a window undefined (criteria UNKNOWN, also for
  absence and `count == 0`; reducers NA).

## Plan IR, role registry, explain and capabilities (WS-2)

- `R/ir.R`: `.irPrepare()` (the frozen sequence), `.irNormalize()`,
  `.irValidate()`, `.irOrder()`, `.irNode()`; failures are typed
  `dsomop_plan_rejection` conditions naming fields, outputs and constructs
  only, with the codes the publication status transports: `validation_error`
  (plan findings), `unavailable_table` (an event source this site cannot
  serve under `on_missing_table = "error"`) and `dialect_unsupported`
  (preflight, naming the output). Sources served under
  `on_missing_table = "unavailable"` are reported with the outputs that read
  them, never refused. `omopPlanPreviewDS()` and `ds.omop.plan.validate()`
  report the same findings in `validation$errors`. Native and lowered v1
  plans pass every stage, the site checks and the dialect preflight
  included. Each plan meets the site rules of the engine that executes it: a
  native plan the compilers' own metadata rules (WS-4's `.eventSiteCheck()`
  for every event and adapter source with the reducer predicates over its
  rows, `.predicateTableCatalogue()` for criteria person predicates); a
  lowered v1 plan first the v1 executors' own checks, with their messages
  (tables, results cohort, filter trees, custom filters including the raw
  person/death tables of a person_level output, the baseline person-column
  contract), then the IR's typed checks over the column names the v1
  executors accept. A v1 event over a present table without an event role
  (`event_level` over `person`) is a legacy row source; it is never a native
  event table. A v1 plan-declaration error (an output that needs a cohort)
  keeps the executor's untyped error.
- (A-11) Every default is expanded by the frozen normaliser shared with
  dsOMOPClient, `.planNormalizeV2()` (`R/plan_normalize_v2.R`), for language
  2.0 plans and lowered v1 plans alike; grain and collapse rules use its
  indexedness rule (`intersect`/`setdiff` follow their first member). WS-2's
  interim `R/ir_defaults.R` is removed from both packages.
- (A-10) v1 plans lower to the compatibility IR of design section 5 with
  every result-affecting v1 field in the IR document: the legacy variants of
  section 4.5 plus `legacy_columns`, `legacy_temporal`,
  `legacy_automatic_features`, `legacy_single_outcome`, `legacy_states` /
  `legacy_state_step`, `legacy_episodes` / `legacy_index_anchor`,
  `legacy_containing_period`, `legacy_names` and `legacy_concept_scope`, and
  amendments A-15 (the inline-spec occurrence: the effective `{type, count}`
  object, the type matched exactly as the executor does) and A-16
  (`legacy_raw_filter`; `legacy_anchor_offset` only for a non-zero offset
  under `event_select = "nearest"`, other offsets advisory; the inline-spec
  `cohort_definition_id >= 0` as supplied, passed to `.cohortCreate()` as
  `cohort_id` by the legacy-spec adapter; `scope.legacy_cohort_sources` with
  the materialised `combine` and `scope.cohort` as its first source; the
  sparse automatic builder). One shared `.planSemanticDigest()` binds them; advisory
  v1 fields go to a server-private annex that explain lists
  (`legacy_annex`) and no digest covers. The `legacy_residue` attribute and
  `.irSemanticDigest()` are retired. v1 plans keep running on the v1
  executors in this release stage; a lowered v1 plan names no publication
  roots (they are the outputs the execution maps, as in 2.10.2).
- Validation runs on the plan as it arrived, before the server injects the
  resolved scope frames and before the execution context and the DP seal
  exist. The context of a language 2.0 plan carries its validated,
  normalised IR (`ctx$ir`, read by the native publication and DP
  contracts); a v1 plan's carries the plan its executors and the legacy
  publication contracts read, with the lowered IR in `ctx$validation`; the
  resolved frames are `ctx$scopes`.
- `R/roles.R`: `.roleOf(handle, table)`, the role registry of design 6.2;
  role records keep each column's value type for typed site checks.
- New aggregate method `omopPlanExplainDS(omop_symbol, plan)`: the normalised
  plan, role records, column classes (exact-date-preserving reducers are
  class 2), effective defaults, publication roots, the advisory annex and
  the dialect preflight; no counts, no SQL.
- (A-E7) `omopGetCapabilitiesDS()` reports `recipe_language`: version 2,
  semantic version 2.0.0, the schema id, the operations and reducers this
  server executes and the dialect block. New option
  `dsomop.recipe_operations_disabled` (none by default) withdraws operations.
- `tests/testthat/fixtures/ir-v1-corpus.json`: every distinct v1 plan of the
  pinned 2.10.2 suites, bound to its frozen corpus class; `ir-v1-golden.json`
  pins their normalised IR documents as regression snapshots.
  `ir-v1-results.json` pins the 2.10.2 results of the safe-class plans the
  baseline suite executed on the default fixture; `test-ir-results.R`
  re-executes them with this code and requires identical results, except
  the two reviewed F-26 age-band corrections, checked against the design's
  rule (independent captures compared every suite call against the baseline).

## Contracts shipped by WS-0

- `inst/schema/plan-v2.json`, `ir-v2.json`, `mutate-v1.json`, the canonical
  examples, the probe corpus, the semantic-digest vectors and the normalised
  fixtures (`normalized/`, `normalized-vectors.json`); `R/plan_normalize_v2.R`;
  `inst/contracts/reducers.csv`, `column_classes.csv`;
  `inst/ohdsi/operator_classes.csv`, `episode_event_fields.csv`,
  `cost_domains.csv`; `inst/boundaries.csv` (audited WS-1 publication boundaries;
  WS-2/WS-9 entries remain pending);
  `inst/plans/acceptance/` (the fifteen acceptance recipes with validated
  plans and hand-computed expected results); `R/types.R`,
  `R/json_schema.R`, `R/semantic_digest.R`; the adversarial extension of
  the reach fixture and the synthetic CDM generator under `tests/fixtures/`
  (PostgreSQL loads with typed dates through `conn`/`schema`).
- `inst/plans/acceptance/score-reference.json`: paired v1/v2 Charlson, CHADS2
  and CHA2DS2-VASc expectations with fixed and index-resolved reference dates
  (CR-2 / A-2); `tests/testthat/fixtures/v1-corpus-classes.csv`: one explicit
  reviewed disposition per test block of both 2.10.2 suites (helper-built
  plans included, mixed blocks split; `tests/fixtures/contracts/corpus_decisions.csv`), keyed
  by `package:file:<test description>` against the pinned 2.10.2 commits of
  `tests/fixtures/contracts/corpus_baseline.json` (CR-7): live test edits never move or break
  the corpus; a reclassification is a decisions-file change.
- Semantic digest: the ECMAScript shortest round-trip decimal is found for
  every finite double (powers of two have asymmetric rounding intervals;
  `2^-24` serialises as `5.960464477539063e-8`), checked against the Python
  reference on 11,045 doubles including every power of two and its neighbours.
- `R/types.R`: roster-mode publication candidates must agree with the
  fragment's declared person lineage and key roles; the roster fragment name
  (`person_lineage$via_roster`) and the roster namespace (`lineage$roster_id`)
  stay distinct.

## SQL dialect layer

- (A-E8) New SQL never relies on regex translation of `DATEADD`/`DATEDIFF`,
  which handles only literal offsets and identifier operands and passes
  column or arithmetic forms through untranslated (SQLite then fails on
  `DATEADD(day, t.days_supply - 1, t.start)`). The typed helpers of
  `R/sql_expr.R` (`.sqlDateAddDays`, `.sqlDateDiffDays`, `.sqlYear`,
  `.sqlMonthKey`, `.sqlCalendarFloor`, `.sqlCalendarAdvance`, `.sqlMakeDate`,
  `.sqlDateLiteral`, `.sqlIntegerLiteral`, `.sqlLeast`, `.sqlGreatest`,
  `.sqlNullsLast`, `.sqlRowNumber`, `.sqlLosslessKey`, `.sqlSha256Hex`, with
  `.sqlWindow`, `.sqlMonth`, `.sqlDateText` and `.sqlLosslessKeyText`)
  accept expressions as operands and have one semantics in every family:
  NULL-ignoring `LEAST`/`GREATEST`, NULL (never an error or a normalised
  date) for invalid date components, explicit window frames only. The
  built-in translator leaves their output unchanged, and
  `.sqlAssertTypedSql()` refuses the OHDSI spellings in new statements. The
  v1 SQL paths, their helpers and the translator are unchanged.
- Required support (design section 9): executable on PostgreSQL, SQLite,
  DuckDB, MySQL >= 8.0 and MariaDB >= 10.2; SQL Server/Synapse/PDW, Oracle,
  Redshift, BigQuery, Snowflake and Spark/Databricks are implemented and
  verified by rendered-SQL snapshots (SQL contract only). The dialect profile
  (`.sqlDialectProfile()`) gives the capability `dialect` block its family,
  temporary materialisation, SHA-256 and window-frame availability and the
  runtime version, and records the driver for the conformance report.
- MariaDB servers whose version string carries a distribution suffix, such as
  Ubuntu 22.04's `10.6.23-MariaDB-0ubuntu0.22.04.1`, are no longer refused
  as below MariaDB 10.2: the version tagged `-MariaDB` is read instead of the
  last dotted number (`0.22.04`). This affected every MariaDB connection and
  the longitudinal SQL floor.

# dsOMOP 2.10.2

- Reads every OMOP CDM version label. `cdm_source.cdm_version` values with a
  patch number ("v5.3.1", as in Eunomia GiBleed and OHDSI Broadsea's demo CDM,
  or "5.4.2") use their minor version's specification, as the OHDSI tools read
  them; 2.10.1 and earlier refused such databases with "No supported OHDSI CDM
  specification is available for version 'v5.3.1'". A label with no available
  specification (an older 5.x, a custom label, 6.0 without CommonDataModel) is
  read with the specification its table structure matches (5.3 or 5.4), and an
  empty label is inferred from the structure.
- PostgreSQL through RPostgreSQL works: R servers without RPostgres fell back
  to RPostgreSQL, which does not implement `DBI::dbIsValid()`, and every OMOP
  handle failed to initialise and to close. Connections of such drivers are now
  checked with a trivial query.
- README: on Opal 6, "Allow R packages management" (Administration > General
  Settings > Configuration) must be enabled before installing DataSHIELD
  packages from the GUI. Verified end to end on Opal 6.1.3 with Rock and
  Eunomia GiBleed.

# dsOMOP 2.10.1

Plug and play on Opal, Armadillo and DSLite: install, create a resource,
connect.

- No database connection requires TLS any more. A resource that leaves its
  TLS settings empty connects the way the driver does by default, as dsOMOP
  1.x did: PostgreSQL receives no `sslmode` (libpq's "prefer": TLS only when
  the database offers it), MySQL/MariaDB do not require TLS, and Microsoft's
  SQL Server ODBC drivers get `Encrypt=no` and `TrustServerCertificate=yes`.
  2.10.0 required verified TLS (`verify-full`) for every database that was not
  on localhost, so a database on the same machine or Docker network without
  TLS (OHDSI Broadsea's atlasdb, a plain postgres container) failed with
  "server does not support SSL, but SSL was required". A resource that names
  a TLS mode still gets exactly that mode.
- Resources created with the dsOMOP 1.x form (format `omop.cdm.db`,
  `postgresql://host:port/db//dsomop::/schema:cdm/vocabulary_schema:vocab`,
  also mysql and mariadb) open again: the resolver rewrites their URL into the
  2.x form and they are validated and connected exactly like 2.x resources.
  The resource and its pseudonymization identity are unchanged. The resource
  form still only creates 2.x resources (`omop.dbi.db`).
- A resource that names no CDM schema uses the engine's default schema when
  that holds the `person` table, and otherwise the single schema that does
  (Broadsea keeps its CDM in `demo_cdm`); the vocabulary follows, or the single
  schema holding `concept`. Several candidates are never guessed between: the
  error lists them so the data owner can name one.
- Upgrading on Opal: Opal publishes a package's DataSHIELD methods when it is
  first installed, not when an installed package is upgraded. After upgrading
  dsOMOP, publish its settings again (Administration > DataSHIELD > Packages >
  dsOMOP > Publish) or analysts get "No such DataSHIELD 'ASSIGN' method with
  name: omopInitDS". dsOMOPClient 2.10.1 reports this case by name
  (`ds.omop.server.version()`).

# dsOMOP 2.10.0

- Seed-only DP: the first-answer store of 2.7.1 to 2.9.x is removed. Every
  answer is a deterministic function of the secret noise root, the canonical
  question, the protected statistic and a private automatic database version
  (the largest identifier of each present clinical table, keyed with the root
  and never released). Nothing but the root is stored: no store, capacity
  limit, lock or scaling cost. Answers are identical after restarts and on
  every R server that shares the root (`DSOMOP_DP_NOISE_ROOT` /
  `dsomop.dp.noise_root`), and a reload that adds rows re-draws every answer
  at once, without an epoch bump. In-place edits that add no row with a larger
  identifier still need an epoch bump (README, isglobal-brge/dsOMOP#20).
- Status reports `release_binding = "seed_data_versioned_v1"`,
  `persistent_state = "noise_root_only"`, `service_capacity = "none"`,
  `history_dependent = FALSE` and privacy contract
  `fixed_per_release_seed_data_versioned_v1` (protocol `dsomop-dp-release-v3`,
  sampler and mechanism unchanged). Explicit DP releases need dsOMOPClient
  2.10.0; the analysis-catalog DP questions work with any client.
- Upgrading re-draws previously asked questions once. Existing
  `release-bindings/` files are no longer read and can be archived.
  `omopInitializeReleaseStore()` is deprecated and does nothing; the options
  `dsomop.dp.release_store_id` and `dsomop.dp.release_store_bytes` and their
  DataSHIELD profile defaults are removed.
- The noise root is created on first use with a custodian message, and a
  damaged, unsafe or substituted root fails closed (one stable analyst error,
  the reason in the server log) instead of being replaced.
- Fallback snapshot identities no longer warn: the database version tracks
  reloads.
- `omopDpReleaseDS()` binds the session's OMOP resource when no community
  tool has, so the database version is always available.

# dsOMOP 2.9.2

- Fix federated pooling of the reviewed QueryLibrary questions (2.9.0 and
  2.9.1): their pooling contracts declared every non-count column as a label,
  so a federation whose servers returned more than one row (every DP
  histogram and partition, and multi-row summaries) failed with "group keys
  are not unique". Concept, unit, currency, gender and visit ids, bins and
  partition cells are now grouping keys; names and bin bounds remain labels.
  Pooled DP counts are the sums of the per-server noisy counts.

# dsOMOP 2.9.1

- New community-tool assign method `omopDpPlanExecuteDS()`: prepares
  person-local tables for sticky DP releases from the same typed plans and
  recipes as `omopPlanExecuteDS()`. It runs the unchanged core plan engine and
  then seals each person-local output with the authenticated DP provenance
  `omopDpReleaseDS()` requires (canonical plan lineage and resource dataset
  identity). Ordinary loading with `omopPlanExecuteDS()` still never involves
  DP. It needs the community tools and an available DP service, creates
  in-memory tables only, and refuses outputs that are not person-local, with
  the reason (for example a baseline `age_at_index`, whose protection depends
  on other persons' ages: use an age at a public reference year instead).
  Filtering or otherwise manipulating a prepared table drops its provenance,
  so the release population must be defined in the plan.

# dsOMOP 2.9.0

- Automatic protection for the OHDSI community tools, with nothing to
  configure: the new custodial option `dsomop.tools.mode` (default `"auto"`).
  The core is unchanged and never uses DP.
- The 18 query-library questions that were blocked because they release exact
  person-level distributions are answered again, by reviewed server-owned
  replacements (their raw SQL still never runs; `person.load` stays blocked):
  - per-person durations and counts (`condition.duration_stats`,
    `drug.duration_stats`, `drug.days_supply_stats`,
    `drug_era.exposure_count_stats`, `condition_era.eras_per_person_stats`,
    `visit.duration_stats`, `observation_period.length_by_gender`) are released
    in auto mode as histograms of one value per person (the mean of the
    person's records, or their count) over fixed public bins, with sticky
    discrete-Laplace noise of sensitivity 1 person;
  - demographic distributions (`person.year_of_birth_distribution`,
    `person.birth_month_distribution`, `person.gender_by_age_decade`) as
    complete public partitions with the same noise;
  - values, quantities and costs (`measurement.value_stats`, now per unit;
    `drug.quantity_stats`; `drug_cost.*`, now per currency) and the
    all-concept or by-year length summaries use the standard person-supported
    summary (both the record and the person count must reach
    `dsomop.nfilter.dist`).
  When the DP service is disabled or unavailable, auto mode releases the same
  tables under the standard controls (`standard_fallback`). `"standard"` mode
  returns the original summaries under the standard controls only, and `"dp"`
  mode (also selected by `dsomop.dp.exclusive = TRUE` with DP enabled) refuses
  every standard statistic of the tools.
- Every analysis-catalog result carries the attribute `dsomop_protection`
  (`"standard"`, `"dp"` or `"standard_fallback"`, the estimand and, for DP,
  epsilon, sensitivity, adjacency and the noise standard deviation).
- Disclosure repairs in the community tools:
  - released rows are ordered from released (banded) values and public keys,
    so the order of QueryLibrary and live Achilles results no longer reveals
    the order of counts inside one band;
  - Patient-Level Prediction false-positive and false-negative cells are
    suppressed below `nfilter.tab` like the other confusion cells;
  - CohortMethod outcome counts and the MDRR, the CohortMethod interaction
    estimates, and the SCCS incidence-rate ratio require `nfilter.tab`
    distinct persons with an outcome (per arm or window), not only enough
    persons in the arm; the first SCCS attrition step requires
    `nfilter.tab` persons with an observation period for its observation
    metrics;
  - the Patient-Level Prediction and propensity models apply the DataSHIELD
    `glm` admission rules before fitting: each binary covariate needs
    `nfilter.tab` persons with and without it, and the number of parameters
    stays within `nfilter.glm` (default 0.33) times the number of persons;
  - Achilles status and catalog report the reviewed analyses the present
    result tables can serve instead of which analyses a site populated, and
    the OHDSI status and summary no longer release result-table row counts.
- New DataSHIELD options: `default.dsomop.tools.mode="auto"` and
  `nfilter.glm=0.33`. `omopDpStatusDS()` reports `tools_mode`.

# dsOMOP 2.8.0

- The core no longer depends on differential privacy (DP). Connecting, loading
  tables through plans and recipes, filters, concept factors, merges and row
  binding, cohorts and dsOMOP's own exploration statistics work as they did
  before DP was added, under the standard DataSHIELD disclosure controls only.
  On the same database, plans, filters, selections, merges and row binds load
  tables identical to dsOMOP 2.2.34 (values, column types and person tokens).
  Removed from the core: the DP-exclusive gate on dsOMOP's own statistics,
  plan preview, cohort list and definitions, factor-level discovery and the
  capabilities population count; DP provenance sealing of plan outputs and of
  filter, select, merge, bind and factor results; the DP runtime bootstrap in
  `omopInitDS()`; the merge DP preflight; the DP-era restrictions on merge keys
  (the episode aliases `row_id`, `rowid` and `rowId`, and compatible key
  storage types, work again) and on row binding (compatible column types and
  differently ordered factor levels bind again); the DP lineage canonicalizer
  in derived-column execution (extra fields such as `label`, and policies in
  any case, work again); and DP helpers in staged-output descriptors, which now
  use their own canonical fingerprint. Disclosure settings report the pre-DP
  constant flags again.
- Integer `*_concept_id` columns can be filtered by equality and membership,
  like factor columns and under the same categorical controls.
- The OHDSI community tools (Achilles results, OHDSI results tables, the
  analysis catalog and the query library) stay enabled by default under the
  standard controls; custodians can disable them with
  `dsomop.tools.enabled = FALSE`. `dsomop.dp.exclusive` now defaults to
  `FALSE` and applies only to these tools. DP releases accept only
  outputs of the community tools. Their DP lineage keeps the 2.7.x canonical
  identities, so existing first answers are unchanged.
- DP-era fixes to the core are kept: concept-factor safety checks, merge
  suffix protection, the filter's missing-value exclusion, identifier
  sanitization, staged streaming and the Opal cohort transport fixes.

# dsOMOP 2.7.2

- Install on any R server without extra system libraries. The exact
  discrete-Laplace sampler no longer uses `gmp`, whose source build needs the
  GNU MP headers (`libgmp-dev`). On R servers that install CRAN source
  packages (for example Rock images whose repository is
  `https://cloud.r-project.org`), 2.7.0 and 2.7.1 could not be installed
  (`configure: error: Header file gmp.h not found`, then `dependency 'gmp' is
  not available`), and the Opal administration UI showed no error. The exact
  arithmetic is now plain R (`R/privacy_bigint.R`) and draws exactly the same
  noise as before: the sampler protocol, the self-test answers and sticky
  release identities are unchanged. `gmp` is only a suggested package, used by
  tests that compare both implementations.
- Package loading no longer runs the DP self-test or validates pseudonym
  settings. R test-loads every package while installing it, so any failing
  check there made the package impossible to install. The DP bootstrap still
  runs the canonical-encoder and sampler self-test before the first release and
  refuses releases if it fails; pseudonym settings are validated when first
  used.

# dsOMOP 2.7.1

- Resolve the conditional temporal equality oracle in
  [isglobal-brge/dsOMOP#20](https://github.com/isglobal-brge/dsOMOP/issues/20)
  with one permanent first answer per public request, snapshot and privacy
  epoch. Valid repeats return the entire stored canonical response, even after
  resealing one or many changed persons or restarting R; hits do not fingerprint
  private contents or evaluate the payload again. Provenance/MAC and typed
  admission remain mandatory.
- Validate public DP specifications before private input processing or stored
  answer lookup. First/last reducers require `order_by` even on empty or
  all-missing data; public column types, levels, bounds and reducer requirements
  are checked during parsing for every primitive. Empty categorical inputs now
  prepare zero counts instead of failing before lookup.
- Add an authenticated, atomically committed persistent binding store under
  `DSOMOP_STATE_DIR`. Fresh state and 2.7.0-style state automatically initialize
  on first use when no store, configured UUID or local pin exists, with a
  custodian message and a synced owner-only `release-store-id` pin outside the
  store directory. Keep `omopInitializeReleaseStore()` for explicit setup.
  Configured UUIDs take precedence and must match the pin and authenticated
  header. Missing/corrupt established state or root fails closed; roots are no
  longer silently regenerated. Injected roots require bindings too. Replicas
  and backups must retain the consistent root/pin/store/lock set.
- Recommend external UUID pinning: without it, deleting the whole state root
  permits a fresh installation (new root/domain with the file-backed provider),
  and deleting both store and pin while retaining the noise root is not detected.
  Whole-state rollback remains an operator/storage trust assumption.
- Reserve public capacity once per new request identity, default 1 GiB through
  `dsomop.dp.release_store_bytes` / `DSOMOP_DP_RELEASE_STORE_BYTES`. Keep existing
  answers readable at capacity with no eviction or privacy call quota.
- Known scaling limitation: every request authenticates the full first-answer
  inventory in O(entries). A review benchmark measured about 25 seconds for an
  existing-answer replay at 40,000 entries; concurrent requests may time out.
  Size reservation capacity accordingly, or lower `dsomop.dp.release_store_bytes`
  before the inventory grows. Incremental authentication is future work.
- Answers stay stale until explicit custodian snapshot/epoch rotation and session
  restart. Different requests against a mutable source need not reflect one
  coherent database snapshot. This repeated-payload guarantee is not a finite
  cumulative budget or a full temporal-transcript DP guarantee.
- Publish release protocol v3 and the snapshot-first-answer status contract;
  pair with dsOMOPClient 2.7.4, whose legacy-server transition option is opt-in
  with warnings and per-server contract metadata. Old stateless answers cannot
  be reconstructed; plan the publication migration even though store setup is
  automatic. Keep all seven
  primitives, QueryLibrary paths, exact sampler, sensitivities, contribution
  bounds, epsilon/delta defaults, component allocation and clipping unchanged.

# dsOMOP 2.7.0

- Make the typed DP channel exclusive by default while DP is enabled. The
  custodial `dsomop.dp.exclusive` option and its DataSHIELD fallback
  `default.dsomop.dp.exclusive` default to `TRUE`; custodians can set `FALSE`
  to restore standard population statistics. Analysts cannot bypass this
  policy through a client option.
- A shared interface policy refuses 28 standard statistical routes, including
  profiling, query/analysis results, result inventories and observed factor
  levels, and directs analysts to `ds.omop.dp.release`. Structural capabilities
  remain available without `total_persons`; schema, vocabulary metadata and
  server-side DP input preparation remain available.
- Report the configured `exclusive` flag in DP status, including when DP is
  disabled. Switching exclusivity does not change the mechanism, policy hash
  or sticky releases. dsOMOPClient 2.7.3 automatically skips observed factor
  discovery during exclusive-mode plan preparation and displays exclusivity.
- Replace the finite-precision inverse-CDF noise sampler with the exact
  integer/rational discrete-Laplace algorithm in *The Discrete Gaussian for Differential Privacy*
  (2020), driven by the deterministic keyed HMAC bit stream. The sampler
  protocol is `dsomop-dp-exact-discrete-laplace-v1`, the mechanism identifier is
  `dsomop-sticky-discrete-laplace-prf-v2`, and the hashed policy schema is 3.
- DP noise calibration, contribution bounds and output clipping are unchanged.
  The implemented sampler now has the exact ideal
  distribution: pure DP with delta 0 holds with independent random bits;
  deployment through keyed HMAC relies on its cryptographic pseudorandomness
  assumption. This is still a per-release guarantee, without a cumulative
  privacy budget.
- Add `gmp` for exact arithmetic. Epsilon and sensitivity retain the exact
  binary rational values of the supplied R numbers, with no decimal rounding.
  New sampler metadata changes sticky release identities; upgrading can draw
  new noise and does not repair previous disclosures. dsOMOPClient 2.7.2 accepts
  the new metadata and delta 0 unchanged, and rejects mixed sampler versions
  within one federated release. See `DISCLOSURE_CONTROL.md` for the algorithm and reproduced defect.

# dsOMOP 2.6.0

- The DP release channel is enabled by default since 2.6.0. Custodians may opt
  out with `dsomop.dp.enabled = FALSE` or `DSOMOP_DP_ENABLED=0`.
- Unconfigured domain and snapshot identifiers are derived from hashed canonical
  database coordinates and CDM source metadata; explicit configuration wins.
  Precedence: explicit configuration → complete `cdm_source` → fallback.
  Multiple complete source rows are canonically sorted and hashed; the original
  single-row hash is unchanged. Missing/empty/incomplete source metadata falls
  back to sorted vocabulary ID/version pairs plus resource identity, or resource
  identity alone when vocabulary metadata is unavailable. One warning per R
  process reminds custodians to bump `dsomop.dp.privacy_epoch` after each reload:
  unchanged snapshots allow differencing releases across reloads. Bump the epoch
  whenever data change without metadata changes, then restart sessions.
  Unresolvable resource identity and conflicting configuration still fail closed.
- The default noise root requires a persistent private state directory
  (`DSOMOP_STATE_DIR` / `dsomop.state_dir`), shared across replicas. The ephemeral
  state override remains test-only. DSLite sessions isolate their DP policies.
- Epsilon (default 0.1, maximum 8), delta (0), discrete-Laplace mechanism and
  contribution caps are unchanged. Ordinary aggregate contracts are unchanged.
