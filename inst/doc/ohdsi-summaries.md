# OHDSI summaries with DataSHIELD controls

Consult `ds.omop.analysis.list()` for each item's classification, reason and
dsBase equivalent. Closed items cannot be enabled by server settings. The
complete item list is shipped in dsOMOP's `disclosure-inventory.csv`.

```r
recipe_execute(recipe, out = c(people = "D"), datasources = conns)
ds.omop.table.summary("D", omop_summary("count"), datasources = conns)
ds.omop.table.summary("D", omop_summary("mean", variable = "age"),
                      datasources = conns)
ds.omop.table.summary("D", omop_summary("quantiles", variable = "age"),
                      datasources = conns)
ds.omop.table.summary("D", omop_summary("numeric_histogram", variable = "age",
                      method = "smallCellsRule", bins = 10), datasources = conns)
```

Quantiles use dsBase's fixed probabilities. Histograms support dsBase's
`smallCellsRule`, `deterministic` and `probabilistic` methods, defaults and
`datashield.seed`. For explicit public breaks, the small-cell rule applies.

Any nonzero small cell suppresses the whole requested table or stratum. Zero
cells remain zero. Record totals need distinct-person support in the same cell.
Admitted counts are exact. The standard nfilter.tab threshold also governs distributions.
Means and rates pool with admitted exact counts; quantiles and masked histograms
stay site-specific. Never replace suppressed outputs with zeros.

`omop_querylibrary_summary_catalog()` lists available typed mappings and direct
catalogue equivalents. `omop_querylibrary_summary()` binds a reviewed question
to the private variable and reducer. `ds.omop.querylibrary.summary()` prepares
and summarises it. Original patient-row and identifier questions are closed.

See the [disclosure contract](https://github.com/isglobal-brge/dsOMOP/blob/main/DISCLOSURE_CONTROL.md)
for the item inventory, methods and migration rules.
