# Elixhauser / van Walraven reference

`elixhauser.csv` contains the published Quan ICD-10 category prefix lists and
van Walraven integer weights (including zero and negative weights).

- Quan et al., Medical Care 2005;43:1130–1139, doi:10.1097/01.mlr.0000182534.19832.83.
- van Walraven et al., Medical Care 2009;47:626–633, doi:10.1097/MLR.0b013e31819432e5.
- Machine-readable reference: https://github.com/ellessenne/comorbidity,
  commit 8f5f79d379c3198b807e824b0f2d703688818fda,
  data-raw/make-mapping.R and data-raw/make-weights.R (GPL-3).
  The table is reformatted into CSV; upstream licence is reproduced at
  ../growth/GPL-3.txt. No upstream implementation code is included.
- Existing OHDSI roots for CHF (316139) and chronic pulmonary disease (4063381):
  https://github.com/OHDSI/FeatureExtraction/blob/53266f0233c2ee7cae127e8669ad35b0d60406ae/inst/sql/sql_server/CharlsonIndex.sql

Source codes with and without dots resolve through valid local ICD10/ICD10CM
`Maps to` relationships to standard SNOMED; descendants expand locally.
Diabetes and hypertension have zero weights in this weighting; both original
subcategories remain in the data. A metastatic tumour excludes the solid-tumour
points, and complicated disease excludes its uncomplicated category.

This adapts the categories to OMOP condition history on/before the reference.
It does not reproduce inpatient discharge/DRG/POA exclusions, and does not use
the different later AHRQ refined mortality/readmission weight sets. An absence
of condition records scores zero; missing source tables or no mappings refuse.
Clinical data and vocabulary completeness remain necessary for interpretation.
