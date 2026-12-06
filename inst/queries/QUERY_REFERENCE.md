# Query library release contract

The package pins all 201 OHDSI QueryLibrary templates in
`upstream_querylibrary_audit.json`. Each template has an immutable disclosure
decision in `inst/disclosure-inventory.csv`, alongside the 80 local query templates.

SAFE items execute their reviewed native summary under dsBase controls. Counts
are exact, and any nonzero small cell suppresses the complete table or stratum.
Record counts require distinct-person support in the same cell. Distributions
use fixed dsBase quantiles and means; histograms use dsBase methods.

Person and event rows, identifiers, individual dates and source values, rare-cell
listings and unreviewed output schemas are closed. No setting enables them.
Catalogue metadata includes the decision, reason and dsBase equivalent. Unknown
items fail closed. Private assignment remains separate from analyst results.

Use `ds.omop.analysis.list()` and `ds.omop.analysis.get()` to inspect definitions,
then `ds.omop.analysis.run()` or the `querylibrary.summary` helper family. Pooled
results use only per-centre releases; incomplete contributions remain unavailable
or are explicitly labelled with the contributing centres.

Upstream: [OHDSI QueryLibrary](https://github.com/OHDSI/QueryLibrary).
