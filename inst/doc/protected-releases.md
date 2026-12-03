# Protected releases and server state

This guide explains protected-release mechanisms and persistent server state.
Read it with the authoritative
[disclosure-control contract](https://github.com/isglobal-brge/dsOMOP/blob/main/DISCLOSURE_CONTROL.md) and the
[administration guide](administration.md). For migration history, see
[NEWS](https://github.com/isglobal-brge/dsOMOP/blob/main/NEWS.md).

## Core functionality and differential privacy

dsOMOP's core works exactly as it did before differential privacy (DP) was
added: connecting, loading tables into the DataSHIELD session through plans and
recipes, filters, concept factors, merges and row binding, cohorts, and
dsOMOP's own exploration statistics. It runs under the standard DataSHIELD
disclosure controls (`nfilter.*`) only, and never initializes, consults or
depends on DP in any configuration.

The protected-release service concerns the integrated OHDSI community tools:
Achilles results, OHDSI results tables, the analysis catalog, query library and
typed release channel. Tools and protection are enabled by default and need no
privacy configuration. The default `"auto"` mode selects the registered
protected route; known-disclosive exact fallbacks are unavailable.

Supported complete public bases use `fixed_synopsis`; flexible scopes use
`realised_sticky`, a heuristic disclosure control without a finite transcript-DP
guarantee. Results identify their route, effective public grid, contribution
bounds and unavailable fields. Standard fields retain their DataSHIELD controls;
`"standard"` is an optional mode, while `"dp"` accepts only supported fixed
synopses. Neither mode changes the independent controls on core operations.

The typed release channel accepts only approved, sealed person-local inputs.
Private preparation remains permissive; final publication applies the relevant
`nfilter` and protected-release gates. There are no call limits, budgets,
privacy accountants or history-dependent answers. The only persistent secret
state is the pseudonymisation key and DP noise root. See
[disclosure guarantees and limits](https://github.com/isglobal-brge/dsOMOP/blob/main/DISCLOSURE_CONTROL.md).

## Sticky noise

Pseudonym identity remains separate from differential privacy. dsOMOP provides
a dedicated DP path through `omopDpStatusDS()` and `omopDpReleaseDS()` and never
silently adds noise to ordinary loads, assignments or aggregates. Preparing a
longitudinal dataset and releasing a noisy statistic are distinct operations.
`nfilter.noise` and `datashield.seed` are not DP key material, epsilon settings
or reroll controls.

The DP path accepts only server-created, person-tokened `omop.table` objects
produced by an OHDSI community tool (for example an analysis-catalog loader)
with an authenticated, content-bound, person-local provenance capsule. A copied
class or attribute is not sufficient. Ordinary plan/recipe loads do not carry
DP provenance. The dedicated `omopDpPlanExecuteDS()` preparation path seals
approved person-local plan outputs; final releases validate that provenance
and apply their disclosure gates.

Before adding noise, dsOMOP deterministically collapses or caps repeated
longitudinal records for each person. A release uses one of seven reviewed
person-bounded primitives:

- distinct-person count;
- bounded record count;
- fixed-domain categorical histogram;
- fixed-break numeric, date or datetime histogram;
- bounded distinct-category cardinality;
- bounded mean from bounded, quantized sufficient statistics; or
- binary rate from bounded numerator and denominator statistics.

The statistic specification makes public domains, levels, breaks, bounds,
longitudinal reducer, ordering rule and contribution cap explicit; none is
learned from an exact result. Reducers such as presence, records, first, last,
minimum, maximum, mean, median, mode, any and all are admitted only where their
primitive defines deterministic person-level bounding.

The reference calibration is a fixed server-owned value
(`dsomop.dp.release_epsilon` / `DSOMOP_DP_RELEASE_EPSILON`, default 0.1).
Canonical components receive fixed allocations; this is not an independent
epsilon for every request or cell. The client cannot submit epsilon, delta, a
seed, nonce, epoch, reset or force-reroll flag. Metadata reports the complete
component contract and distinguishes fixed-vector guarantees from heuristic
reuse.

The noise sampler `dsomop-dp-exact-discrete-laplace-v1` uses an exact
integer/rational discrete-noise algorithm, with arbitrary-precision integer
arithmetic in plain R. See [NEWS](https://github.com/isglobal-brge/dsOMOP/blob/main/NEWS.md)
for the earlier sampler and dependency changes. Epsilon and sensitivity are the exact
binary rationals represented by their R numbers; there is no decimal rounding
or floating-point probability transform. The noise calibration and output
clipping are unchanged. With independent random bits this implemented
mechanism is pure DP, with delta 0. Its keyed HMAC deployment relies on the
cryptographic pseudorandomness assumption for those bits; this is not a claim
that a finite key supplies information-theoretic infinite randomness. See
[DISCLOSURE_CONTROL.md](https://github.com/isglobal-brge/dsOMOP/blob/main/DISCLOSURE_CONTROL.md) for the sampler protocol and
exactness argument and the original defect.

The only persistent DP secret is the noise root (the core also
retains its pseudonymisation key). Protected components are determined by the
root, their public owner/profile and bounded contribution fingerprints; fixed
routes additionally use a person-membership digest recomputed inside each
request's database snapshot. No per-handle/session generation or failed-read
cache selects answers. Equivalent supported formulations replay under the same
current data, corpus and secrets. Changes to membership globally redraw fixed
components; clinical edits with unchanged membership redraw changed components.
Change/equality patterns remain informative and have no joint transcript-DP
claim. See [DISCLOSURE_CONTROL.md](https://github.com/isglobal-brge/dsOMOP/blob/main/DISCLOSURE_CONTROL.md).

Display names, request spelling, scope names, row order and lineage cosmetics
are part of no key. Contribution fingerprints, person tokens and raw PRF
material are never returned. Protection labels report the owner, effective
parameters, allocations, sensitivities, noise scales and guarantee scope.

There is no cumulative epsilon budget, privacy call quota or history-dependent
admission. A repeated question returns its answer instead of fresh noise, so
averaging repeats gains nothing; different questions compose as usual, and the
realised-contribution route is a heuristic disclosure control, not a joint
differential-privacy guarantee. Invalid inputs, unproved provenance, a damaged
root and requests outside the reviewed primitives still fail closed.

The DP service protocol remains `dsomop-dp-release-v3` (policy schema 4, exact
sampler `dsomop-dp-exact-discrete-laplace-v1`, mechanism
`dsomop-sticky-discrete-laplace-prf-v2`). The privacy contract is
`protected_release_fixed_basis_or_realised_v1`; status reports
`release_protocol = "dsomop-protected-release-v1"`,
`release_binding = "fixed_basis_or_realised_contributions_v1"`,
`persistent_state = "noise_root_only"`, `service_capacity = "none"`,
`history_dependent = FALSE`, `history_based_admission = FALSE` and
`privacy_call_quota = "none"`. Use matching dsOMOP and dsOMOPClient releases; see
[NEWS](https://github.com/isglobal-brge/dsOMOP/blob/main/NEWS.md) for historical
client compatibility and the retirement of the first-answer store.

Public compatibility labels and client-side packaging of one release do not
mint new noise. Reviewed commutative filters, Boolean aliases and set-valued
arguments are canonicalized. Arbitrary mathematical equivalence between two
different recipes or relational plans is not assumed: distinct authenticated
semantic lineages deliberately receive distinct PRF identities unless dsOMOP
has a reviewed normalization proving them equivalent.

OHDSI QueryLibrary integration is an algorithmic allowlist rather than an SQL
escape hatch. [`dp_redesign_registry.json`](../queries/dp_redesign_registry.json) pins reviewed upstream
questions and maps each admissible question to one of the bounded primitives.
The mapping authorizes the bounded algorithm and its typed parameters, never
the upstream SQL text verbatim. Arbitrary SQL remains blocked and cannot create
an authenticated DP provenance capsule or a new release mechanism.

The DP release channel serves the OHDSI community tools only. It is enabled
by default (`dsomop.dp.enabled`); custodians can opt out with
`options(dsomop.dp.enabled = FALSE)` or `DSOMOP_DP_ENABLED=0`. Explicit option
and environment settings must agree. The custodial option
`dsomop.dp.exclusive` defaults to `FALSE` (profile fallback
`default.dsomop.dp.exclusive = FALSE`) and, when a custodian sets it, applies
only to the community-tool endpoints. With DP enabled, exclusive mode admits
registered fixed-synopsis catalogue/query routes and eligible typed releases;
it refuses standard, realised-only and unsupported tool routes. dsOMOP's own
standard statistics retain their separate controls. Analysts cannot set this
policy or bypass the noise through a client option. `omopDpStatusDS()` reports the configured `exclusive` flag; the
flag is read on each request and does not change the DP mechanism, policy
hash, sticky noise, or release identity.

dsOMOP's own statistics, capabilities (including the banded population size),
structural and vocabulary metadata, and observed concept-factor levels are
always available under the standard controls, whatever the DP settings. See
[DISCLOSURE_CONTROL.md](https://github.com/isglobal-brge/dsOMOP/blob/main/DISCLOSURE_CONTROL.md) for the endpoint list and the
scope of the gate.

## Automatic release state and freshness

No privacy setting needs configuring. When `dsomop.dp.domain` /
`DSOMOP_DP_DOMAIN` is unset or has an empty package default, initialization
derives it from the connected resource; an explicitly configured value takes
precedence. The public `snapshot_id` status label is a digest of that domain;
the deprecated `dsomop.dp.snapshot_id` / `DSOMOP_DP_SNAPSHOT_ID` only replaces
that display label, and no answer or admission depends on it. The domain is a SHA-256
hash of versioned, canonical database coordinates: normalized DBMS, lowercase
host, effective port, database (canonical absolute file path for SQLite/DuckDB),
and effective CDM and vocabulary schemas. Credentials, transport settings,
resource display names, results schemas and temporary schemas are excluded.
SQLite's implicit and explicit `main` schema have the same identity.

An optional explicit `snapshot_id` is printed as display metadata. With no
valid label, status derives one from the canonical corpus domain only. No
metadata query, noise key, provenance admission or identity decision depends on
the label. Clearing or changing it during a session or after restoring a sealed
table changes neither protection nor values.

Unscoped questions over complete registered public bases use a generation
computed from canonical person membership inside each request's pinned database
snapshot. It detects insertions, withdrawals and balanced replacement of person
identifiers without clinical COUNT/MAX scans or cross-request state. Clinical
edits with unchanged membership retain a component-change residual: the
fingerprint prevents intentional reuse of old noise for changed bounded inputs,
but does not hide which components changed or establish evolving-data DP.
`snapshot_id` has no security or answer effect. Epoch rotation is optional
administrative hardening, never required after a load. Record summaries with
data-enumerated strata use the honestly labelled heuristic route, retain
weighted histograms without scales, and are unavailable in DP-exclusive mode.
See [DISCLOSURE_CONTROL.md](https://github.com/isglobal-brge/dsOMOP/blob/main/DISCLOSURE_CONTROL.md#the-automatic-data-generation-of-the-fixed-synopses).

Protected recurrent event-time views retain both events and distinct contributors
among the same K=10 kept occurrences. Their complete interval-presence vector has
sensitivity 3K; static epsilon fractions are N/R .2 each, A/B/C .1 each and P .3.
Coarse person counts select their own canonical intervals, never sums of daily
person counts. A versioned radial projection enforces feasible event/person
bounds and interval relationships; retreat toward its event-mass anchor can add
bias. First-event requests remain a separate estimand with unchanged allocations.

Without a configured domain, in-memory databases and unavailable/ambiguous
resource coordinates fail closed because no unambiguous identity is available.
An explicit domain is an optional identity override for those special resources.
Conflicting option and environment values still fail closed. No generic shared fallback domain is used.
Connecting (`omopInitDS()`) never initializes DP; DP binds to the connected
resource when a community tool first uses it. Policy changes during a session
fail closed. Different derived resources have separate sessions; DSLite
server sessions keep separate policies within their shared R process. Optional
explicit identities represent replicas or aliases whose canonical coordinates
differ.

The only DP state is the noise root, automatically created at
`~/.dsomop/secrets/dp_noise_root` under the R service user's home (or an
optional configured state directory). First use draws from the operating-system
CSPRNG, creates private directories/files and logs creation once. A damaged,
unsafe or substituted root fails closed with a stable analyst error and a reason
in the server log. Root continuity follows the service filesystem; loss of the
root changes future draws. The test-only ephemeral-state override is not a
production setting.

Optional injection through `dsomop.dp.noise_root` / `DSOMOP_DP_NOISE_ROOT`
accepts exactly 32 raw CSPRNG bytes or 64 hexadecimal characters, never a
passphrase. With injection, no DP secret file is written. The same root, domain,
epoch, mechanism and data reproduce the same answers. Automatically created
roots separate independent nodes; root bytes never enter handles or responses.

The guarantee is conditional: within one root, domain and epoch, and on
unchanged data, a repeated valid question returns the same canonical bytes,
so repeats add no observation. Different questions, data changes and
rotations compose; there is no finite lifetime privacy accountant or full
temporal-transcript DP claim. Administrative timing, validation failures,
availability and other DataSHIELD outputs remain outside this repeated-payload
guarantee. Method allowlists, person contribution bounds and reviewed output
contracts remain part of the security boundary.

Non-secret configuration is available through matching `dsomop.dp.*` options
and `DSOMOP_DP_*` environment variables, including enablement, domain, the
fixed release epsilon, privacy epoch and the
server caps
for levels, contributions and numeric quantization. Explicit option and
environment values must agree. `omopDpStatusDS()` is suitable as a production
readiness check for the active service and published profile.

The DataSHIELD method allowlist is part of the security boundary. An
`omop.table` class or a `dsomop_protected` attribute protects calls handled by
`dsOMOP`; it cannot make arbitrary methods from other server packages safe.
The effective server-wide method allowlist and privacy options define this
boundary across packages.

`c=base::c` and `list=base::list` are unsafe **aggregate** methods and are
absent from dsOMOP's manifest. In
particular, an aggregate `list` alias lets a caller evaluate `list(x)` and
return an arbitrary server object without passing through a dsOMOP disclosure
gate. dsOMOP transports multiple cohort references through bounded scalar
`scope_cohort_1`, `scope_cohort_2`, ... arguments and multiple analysis tables
through strictly typed `scope_table_1`, `scope_table_2`, ... arguments instead.
An assign-only constructor can be reviewed separately because it does not
itself return its result, but dsOMOP does not require generic constructors for
this workflow.

The boundary covers the effective allowlist for the whole DataSHIELD server,
including methods from other packages. Installing another package
that exposes either generic constructor in aggregate mode reopens the same
server-wide exfiltration path even though dsOMOP omits it. The client
connection preflight refuses these aliases; direct DSI callers remain outside
that client-side defense.

Third-party analysis packs are a separate administrator trust boundary and are
disabled by default. Optional enablement uses an exact package/version pin,
for example `options(dsomop.analysis_pack_allowlist = c(myPack = "1.2.3"))`.
Discovery ignores every unpinned or version-mismatched package. Enabled entries
must declare a closed versioned output contract; both raw and final aggregate
or assign results pass the external-pack firewall. This controls catalog
outputs, but does not sandbox deliberately malicious R code installed with the
server process's own privileges.
