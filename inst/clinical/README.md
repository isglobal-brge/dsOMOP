# Elixhauser / van Walraven reference

`elixhauser.csv` is dsOMOP's independent transcription of published clinical
coding and scoring facts, under the package's MIT licence. Rebuild it with
`Rscript tools/build-elixhauser-reference.R` from the package root. The script
contains the manually transcribed ranges and points; it reads no other package.

- Quan et al., Medical Care 2005;43:1130–1139,
  <https://doi.org/10.1097/01.mlr.0000182534.19832.83>:
  Table 2, ICD-10 column, pp. 1134–1135. Consulted the
  [University of Calgary copy](https://cumming.ucalgary.ca/sites/default/files/teams/30/resources/Pub_ICD10%E2%80%93ICD9_ElixhauserCharlson_coding_Coding_Algorithm_for_Defining_Comorbidities_in_ICD9-CM_and%20ICD10_Admin_Data.pdf).
- van Walraven et al., Medical Care 2009;47:626–633,
  <https://doi.org/10.1097/MLR.0b013e31819432e5>:
  the comorbidity table's Points column, including zero and negative weights.
  Consulted the original table reproduced as Appendix 3, p. 128, in
  [In-Se Kim's LMU dissertation](https://edoc.ub.uni-muenchen.de/29641/1/Kim_In-Se.pdf#page=128)
  because the publisher's full text was inaccessible. The table image, article
  prose and third-party software/data files are not redistributed.
- Existing OHDSI roots for CHF (316139) and chronic pulmonary disease (4063381):
  https://github.com/OHDSI/FeatureExtraction/blob/53266f0233c2ee7cae127e8669ad35b0d60406ae/inst/sql/sql_server/CharlsonIndex.sql

The build script expands inclusive ranges, removes decimal points and sorts
prefixes. An `x` in the publication means all subcodes, represented here by a
prefix. All 31 Quan categories are retained; van Walraven's single hypertension
category supplies zero points to each hypertension subcategory. The
`exclude_if` column records dsOMOP's condition-history hierarchy.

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
