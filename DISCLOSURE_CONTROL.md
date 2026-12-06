# Disclosure control in 2.11.3

The analyst release standard is dsBase/DataSHIELD. Every community analysis,
query template, imported result table and core aggregate has an explicit entry
in [the disclosure inventory](inst/disclosure-inventory.csv). A SAFE entry names
its dsBase function and method. DISCLOSIVE entries refuse unconditionally.
The inventory distinguishes an original physical result table from a native
analysis that computes an admitted statistic from private source data.

## Counts, proportions and distributions

`nfilter.tab` defaults to 3; `nfilter.subset` defaults to 3. Counts use distinct
people as their disclosure basis. Record totals require a companion count of
distinct people in the same stratum. A nonzero count below the applicable
threshold suppresses the **whole requested table or stratum**, including its
margins and derived ratios. Zero cells remain zero. A missing or unverifiable
person basis cannot authorize a result. Limits, ranking and output projections
are applied after these checks. Counts that pass are exact. Rates use admitted numerators and denominators.
A share of persons (persons with an outcome among persons at risk, a percentage of
a cohort, attempts that succeeded) is a two-cell table: the complement
`denominator - numerator` needs the same support, otherwise the whole result is
withheld, as `dsBase::tableDS` withholds a table with one small cell. Event rates
per person or per person-time are not partitions and keep the count rules above.
Every released calendar-derived cell, category, level or window uses calendar
months or coarser periods. Date and UTC datetime histogram breaks must start a
calendar month at midnight UTC. Other typed statistics on exact dates/datetimes
refuse, including mean, distinct, binary rate and categorical histogram. Derived
day/week labels retain their grain through publication, table verbs and staging
and cannot be released through summaries or factor-level reports. Categorical
CDM profilers refuse date columns; date counts require whole calendar periods,
including the last day for datetime columns. No threshold setting relaxes this.
Relative durations from a private index are durations, not calendar dates; their
supported day/week bins remain available, as with dsBase duration histograms.

Count relations are declared in `.omopAnalysisDisclosure()` and checked by the
common gate before any result is released. Partitions name total/part pairs;
sequences name ordered steps (including summed treatment layers); references
name a total row such as all CDM persons. Each difference must be zero or reach
`nfilter.tab`. Internal denominators are gated and removed before release. A
SAFE output with multiple counts or a ratio cannot enter the registry without
relations or an explicit reviewed reason for independent counts. The inventory
records these declarations for catalogue, physical and core outputs.
Every numeric field actually returned must have a reviewed count, ratio,
statistic, key, metadata or private-basis role. An extra numeric field is refused
regardless of its name or an existing independent-count exception.
Refusal diagnostics, including those of the external analysis-pack output
contract, omit the result's own column names. The catalogue
and physical gates enforce the schema; every registered core aggregate checks
its actual return, including early returns. Package loading also checks that
all registered core aggregates have a schema and a return guard.

MDRR and its CM result aliases retain a private outcome-person basis for each
arm, so even recurrent-event outputs check the non-case complement. The Achilles
results and distribution readers read one analysis per request: person-unit
analyses nest by definition (partitions of all persons or of persons with an
observation period, 2002 within 2000, 200 within 2003, 402 within 400), so they
are never combined in one result. Legacy plan previews compare every listed
person-keyed table with the CDM's persons, read privately when the plan does
not list the person table. A concept drilldown releases each part beside its
summary (calendar years, people with a numeric value, records with a categorical
value) only when the part's people and records differ from the concept's by zero
or at least `nfilter.tab`; otherwise that part is withheld. A small difference
withholds the combined result. Cohort-list sizes refer to independently selected
cohorts: no nesting is asserted, and cross-request overlapping subsets remain the
ordinary dsBase residual.

Assign loaders and derived entries record each date column's grain after date
handling: absolute dates are day-grain, bins retain their calendar width, and
relative values retain duration semantics. Legacy calendar-domain metadata is
checked even on untyped columns. A date grain is never coarsened: table verbs
(bind, merge, filter, select, mutate) record the finest grain of their inputs,
including tags, calendar domains and column contracts, and keep a column contract
or calendar domain only when every input agrees. A mutated column derived from a
calendar column has day grain. Legacy plans with weekly date bins now fail
at execution when their calendar levels would be published; weekly calendar
categories cannot be used to bypass the monthly release floor.

Means and sample SDs require the dsBase minimum support. The item definition states its value unit and any within-person reducer;
record-based statistics also require a distinct-person support basis. Quantiles call
`dsBase::quantileMeanDS`: type 7 at the fixed probabilities 0.05, 0.10, 0.25,
0.50, 0.75, 0.90 and 0.95. Arbitrary quantiles and exact extrema are closed.
The numerical range endpoint calls rangeDS; histogram preparation calls histogramDS1 with the same method as the second pass.
The typed `range` summary calls `dsBase::rangeDS`: minimum multiplied by
U(0.95, 1), maximum by U(1, 1.05), with `datashield.seed`. Extreme dates stay closed.
Imported Achilles percentiles cannot establish this calculation; the distribution
reader executes the corresponding reviewed native analysis against the CDM.

Histograms call `dsBase::histogramDS1` and `histogramDS2`. The defaults match
`ds.histogram`: `method = "smallCellsRule"`, 10 bins, `k = 3`, `noise = 0.25`.
The deterministic method uses dsBase's nearest-neighbour centroids; the
probabilistic method uses its noise implementation. `nfilter.kNN` defaults to 3,
`nfilter.noise` to 0.25 and `nfilter.levels.density` to 0.33. Methods use
`datashield.seed` and preserve the caller's RNG state exactly as dsBase does.
If the small-cell method detects a hidden bin, dsOMOP withholds the whole
histogram. Public fixed breaks use the corresponding cut-and-table small-cell
rule and account for omitted values. Masked histograms are site-specific.

Categorical outputs retain `nfilter.levels.max` (40),
`nfilter.levels.density` (0.33), `nfilter.string` (80) and
`nfilter.stringShort` (20). Native model outputs retain their input population,
parameter-density (`nfilter.glm`, 0.33) and event-support checks. Every model fitted
in the server session applies dsBase's saturation rule to its final design before any
estimate leaves it: the number of estimated regression parameters (intercept
included) may not exceed `nfilter.glm` times the number of observations. A Cox
baseline hazard and the case strata of a self-controlled conditional Poisson model are
conditioned out, as in DataSHIELD's survival models, and are not released. Imported
model internals without those verifiable bases are closed.

Binary response classes, binary predictor columns and binary offsets must each
reach `nfilter.tab` on the design actually fitted, for every model family.
Poisson comparative effects count intercept plus arm (two parameters); Cox counts
one arm coefficient. SCCS deliberately counts one exposure coefficient against
case-period rows: its case strata are conditioned out, following dsSurvival's
`coxphSLMADS`/`strata()` precedent. This is an explicit exception to applying
`glmDS1` literally to the fallback's case-indicator columns; it does not count
those nuisance strata as released regression parameters.
The fallback still checks its explicitly fitted case-indicator columns for small
binary classes; the parameter-count exception does not exempt that check.

## Rigid admission

`R/disclosure_policy.R` is the literal decision for each catalogue ID.
`R/disclosure_admission.R` checks it before computation. Unknown entries have
no release permission. Closed entries have a refusal compute function as well
as the dispatcher check, so a permissive threshold or changed cached metadata
cannot reopen them. Listing methods expose the classification and reason.
The physical-results reader checks a separate fixed table/field contract before
SQL, including prefixed result tables. Client wrappers also reject known closed
items before contacting a server. Achilles Heel is always closed.

Person-level aggregate rows, identifiers, exact individual dates or values,
rare-cell listings and unverified physical model tables are not released.
Original row-listing or source-value QueryLibrary questions are closed rather
than advertised as answered by an unrelated aggregate. The item-by-item CSV
is the authority for the full list and safe alternatives.

There is no option, environment variable, resource setting, profile flag or
administrator switch that changes a closed decision. Old permissive query
settings cannot enable raw SQL or an unreviewed output. The public aggregate
API accepts only its fixed methods and schemas.

## Private assignments and pseudonymisation

Recipe/plan outputs and assigned tables remain inside the DataSHIELD server.
They are not analyst row releases. Publication validates genuine-person lineage,
checks each patient component against `nfilter.subset`, tokenises identifiers
and commits complete families atomically. Staging and federation rollback retain
their existing contract. Class-1 text and identifier protections remain in force.
An assigned object is subsequently summarised only through an admitted aggregate
or dsBase method. `dsomop.allow_sensitive_columns` (default FALSE) only lets a
custodian admit source values, free text, provider identifiers or geography into
assigned tables, the same choice as exposing a variable in an Opal table; every
release from them still passes the aggregate rules above. The pseudonymisation key, provider, epoch and existing tokens
are unchanged; retain their persistent storage when upgrading.

## Data quality and institutional metadata

Each pinned DQD check is a two-cell table: violating and not violating.
Every nonzero cell needs `nfilter.tab` rows and, for record checks, distinct
people. Otherwise both counts, the percentage and the decision are unavailable.
Table- and field-level clean checks can report zero and pass. Concept checks
keep zero and small counts indistinguishable. Thresholds and plausibility
bounds are fixed; duplicate references use deterministic per-key reductions.
The output contains no SQL, errors, notes or timings. `dsomop.dqd` defaults to
TRUE; FALSE hides DQD as an institutional choice and never relaxes a check.

`omopCdmSourceDS` returns only standard CDM_SOURCE fields as institutional
metadata. Free text is capped by `nfilter.string`; there is no patient gate.

## Federation and migration

Upgrade both packages together to 2.11.3 and regenerate the profile from
DESCRIPTION. The package is pure R. Its first load removes the obsolete secret
file from an existing state directory; it never creates that file. Keep the
pseudonymisation key and the persistent state directory.

Use `recipe_execute()` or `ds.omop.plan.execute()` to prepare private tables,
then `ds.omop.table.summary()` with `omop_summary()`. QueryLibrary uses the
`querylibrary.summary` family. Review each closed item in the inventory.

A suppressed table is unavailable. The client pools only values that centres
released. Strict pooling requires all centres for each stratum. Explicit partial
catalogue pooling names contributing and suppressed centres. The DQD network
view lists pass, fail, suppressed and not-served centres, with a named partial
violation share when necessary. Means and rates use released denominators;
quantiles use ds.quantileMean's weighted approximation. Masked histograms with
different edges and distinct-category cardinalities remain site-specific.
No pooled margin fills in a centre's suppressed cell.

The legacy `dsomop.query_strict` option affects partial publication of private
assignment families only. Aggregate admission is always strict, independently
of this option.

The reference implementation tested here is dsBase 6.3.5. See the
[dsBase source](https://github.com/datashield/dsBase) and
[ds.histogram documentation](https://cran.datashield.org/web/dsBaseClient/ds.histogram.html).

Public measurement conversions can be configured through
`dsomop.measurement_conversions`: a list of `concept_id`, target
`unit_concept_id`, and `convert` entries with source `unit_concept_id`, finite
nonzero `factor`, and finite `offset`. Conversion applies `factor * value +
offset` on the server before aggregation. It changes units, never disclosure
thresholds or admission; every resulting table still passes the same controls.

As with dsBase, supported results from separate overlapping cohorts, concepts or
relative-time requests can be differenced. These controls address disclosure
within one released result and do not track cumulative disclosure across
requests. Relative one-day or one-week duration bins do not claim to prevent that
residual.
