# HIP pregnancy definitions

The three `pregnancy_hip_*.csv` definition files were transformed from
PregnancyIdentifier commit `47666d6043b483dc12cfe45a7d051f391a3c594d`:

<https://github.com/darwin-eu/PregnancyIdentifier/tree/47666d6043b483dc12cfe45a7d051f391a3c594d>

- `inst/concepts/HIP_concepts_reviewed_12032026.xlsx`: 1,552 source rows,
  normalized to 1,551 unique concept IDs,
  outcome categories and gestational weeks. Vocabulary concept names are
  intentionally omitted; IDs are sorted numerically and surrounding whitespace
  is stripped (upstream IDs 37018878 and 40480278 contain non-breaking spaces).
  The resulting identical duplicate for 40480278 is removed.
  No descendant expansion
  is applied: these are the upstream enumerated concepts.
- `inst/concepts/Matcho_outcome_limits.xlsx`: all 36 directional spacing rules.
- `inst/concepts/Matcho_term_durations.xlsx`: all six outcome duration ranges
  and postpartum retry intervals, including the upstream 308-day upper bound.

The upstream repository is distributed under Apache-2.0; the license is
included in `pregnancy_hip_APACHE-2.0.md`. Its `R/HIP.R` and `R/initPregnancies.R`
also contain a Copyright (c) 2024 Louisa Smith MIT notice, retained in our
adaptation in `R/derived_pregnancy.R`. This is a changed, in-memory base-R
adaptation of the HIP stages, not an unmodified upstream distribution.

Definition lineage:

- Jones et al., *Who is pregnant? Defining real-world data-based pregnancy
  episodes in the National COVID Cohort Collaborative (N3C)*,
  JAMIA Open 2023;6(3):ooad067. <https://doi.org/10.1093/jamiaopen/ooad067>
- Original HIP implementation:
  <https://github.com/jonessarae/n3c_pregnancy_cohort/blob/54d8ea3ec42f36cd6812e12dc909a40e167b80c9/3_Define_pregnancy_episodes_with_HIP_algorithm.py>.
  This repository has no explicit license; its code/spreadsheets were not
  redistributed here. The licensed maintained implementation above supplies
  this adaptation and the definition files.
- Matcho et al., *Inferring pregnancy episodes and outcomes within a network of
  observational databases*, PLoS ONE 2018;13(2):e0192033.
  <https://doi.org/10.1371/journal.pone.0192033>
- Maintained HIP stage documentation:
  <https://darwin-eu.github.io/PregnancyIdentifier/articles/hip.html>.

Algorithm conventions and deliberate differences:

- The outcome hierarchy is LB, SB, ECT, AB/SA, DELIV. Same-group outcome visits
  use the upstream gap from the preceding recorded visit, not the preceding
  retained episode. AB/SA records on the same day use the lowest concept ID,
  matching the maintained implementation.
- The kernel retains outcome-specific directional spacing, earlier delivery
  date adjustment, gestation trajectory splitting (70 days; 28-day buffer),
  min/max gestation start bounds, invalid-outcome reclassification to PREG,
  overlap removal and previous-outcome retry intervals.
- `include_gestation_only = FALSE` is the default for this outcome-anchored
  API, equivalent to upstream `justGestation = FALSE`. An anchored episode may
  still become PREG when its outcome is inconsistent with gestation evidence.
  TRUE also includes unmatched gestation-only episodes.
- Ties that the upstream database `slice_min(..., with_ties = FALSE)` leaves
  unordered are resolved deterministically. Outcome ties use hierarchy and
  concept ID; gestation/outcome pairing ties use absolute date distance, then
  chronology. The upstream overlap-ranking expression is retained, including
  its equal scores for most candidate pairs.
- No episode is lost merely because a person has gestational evidence outside
  that episode (an upstream final left-join/filter can drop such episodes).
  Non-finite/invalid dates and impossible intervals with end before start are
  excluded. Micro-tests cover invalid evidence and retention of unmatched
  outcome episodes.
- Default demographics follow the maintained initialization: gender concept
  8532, age in days / 365.25 between 15 inclusive and 56 exclusive at each
  event; missing birth month/day become 1. Pure kernel callers may supply
  already eligible records without a person frame; the CDM reader always
  applies demographics.
- The CDM reader's `start_date` / `end_date` restrict evidence event dates
  before inference (as in upstream initialization), not the inferred start.
  An inferred episode may start before `start_date`. `outcome` selects a fixed
  category after inference, so it cannot change the outcome hierarchy.
- Numeric gestational-age values are accepted from measurement and observation
  for concept IDs 3002209, 3048230 and 3012266, following the original HIP
  domain extraction; the maintained initialization currently discards
  observation values. Values represent weeks (greater than 0 and at most 44).
  Concept-encoded weeks work in all four HIP domains. Effective week values
  follow the maintained numeric/coalesce behavior rather than the original
  integer cast of those three measurement values.
- The implementation does not execute PPS, HIP/PPS merging, or ESD. It does
  not write upstream intermediate database tables, logs, counts, or RDS files.
  Episodes remain in server memory and are available only to existing assign
  and cohort workflows; disclosure is handled by those workflows.
