# Closed, release-pinned Achilles catalogue extension. Upstream SQL is provenance,
# never executable input. Private substrates contain person keys; only the
# contracted aggregate columns reach the unified release gate.

.omopAchillesUpstream <- function() {
  utils::read.csv(system.file("catalogues", "achilles.csv", package = "dsOMOP"),
                  stringsAsFactors = FALSE, na.strings = "")
}

.omopAchillesCompleteDomains <- function() {
  make <- function(table, concept, date, end = date, key = paste0(table, "_id"))
    list(table = table, concept = concept, date = date, end = end, key = key)
  list(
    `2` = make("visit_occurrence", "visit_concept_id", "visit_start_date", "visit_end_date"),
    `4` = make("condition_occurrence", "condition_concept_id", "condition_start_date", "condition_end_date"),
    `5` = make("death", "cause_concept_id", "death_date", key = "person_id"),
    `6` = make("procedure_occurrence", "procedure_concept_id", "procedure_date"),
    `7` = make("drug_exposure", "drug_concept_id", "drug_exposure_start_date", "drug_exposure_end_date"),
    `8` = make("observation", "observation_concept_id", "observation_date"),
    `9` = make("drug_era", "drug_concept_id", "drug_era_start_date", "drug_era_end_date"),
    `10` = make("condition_era", "condition_concept_id", "condition_era_start_date", "condition_era_end_date"),
    `13` = make("visit_detail", "visit_detail_concept_id", "visit_detail_start_date", "visit_detail_end_date"),
    `18` = make("measurement", "measurement_concept_id", "measurement_date"),
    `21` = make("device_exposure", "device_concept_id", "device_exposure_start_date", "device_exposure_end_date"),
    `22` = make("note", "note_type_concept_id", "note_date")
  )
}

# Shared by the original live ports and their protected twins. Achilles event
# analyses admit starts inside observation periods; EXISTS also keeps duplicate
# or overlapping periods from multiplying records or lending false support.
.omopAchillesObservedTable <- function(handle, table) {
  domains <- .omopAchillesCompleteDomains()
  spec <- Filter(function(x) identical(x$table, table), domains)
  if (length(spec) != 1L) stop("Unreviewed Achilles event table.", call. = FALSE)
  date <- spec[[1L]]$date
  paste0("(SELECT ae.* FROM ", .qualifyTable(handle, table), " ae WHERE EXISTS ",
    "(SELECT 1 FROM ", .qualifyTable(handle, "person"),
    " ap WHERE ap.person_id = ae.person_id) AND EXISTS ",
    "(SELECT 1 FROM ", .qualifyTable(handle, "observation_period"),
    " aop WHERE aop.person_id = ae.person_id AND ae.", date,
    " >= aop.observation_period_start_date AND ae.", date,
    " <= aop.observation_period_end_date))")
}

# These are actual release restrictions, not a way to label an unimplemented
# statistic as safe. Orphan records cannot establish a distinct-person basis;
# local source strings/concepts and geographical labels have no public domain.
.omopAchillesCompleteRestriction <- function(row) {
  id <- row$analysis_id
  if (id == 0L) return("Source names are custodian metadata; no analyst release.")
  if (!id %in% c(226L, 1326L) &&
      grepl("source_concept_id|source_value", paste(row, collapse = " ")))
    return("Local source identifiers are private; use the standard-concept counterpart.")
  if (grepl("invalid person|without valid person", row$analysis_name, ignore.case = TRUE))
    return("Orphan records have no verifiable distinct-person support; controller diagnostic only.")
  NULL
}

.omopAchillesCompleteColumns <- function(dist = FALSE) {
  c("analysis_id", paste0("stratum_", 1:5), "count_value", "n_persons",
    if (dist) .DSOMOP_RELEASE_DIST_FIELDS)
}

.omopAchillesCompleteEmpty <- function(dist = FALSE) {
  columns <- .omopAchillesCompleteColumns(dist)
  as.data.frame(stats::setNames(lapply(columns, function(n)
    if (startsWith(n, "stratum_")) character() else numeric()), columns))
}

# SQL reducers and a bounded contribution stream share the catalogue gate.
.omopAchillesCompleteStandard <- function(row) {
  force(row)
  function(handle, ctx, params) {
    if (row$analysis_id %% 100L == 24L) return(.omopAchillesSqlPairs(handle, ctx, row))
    if (row$analysis_id == 1833L) return(.omopAchillesSqlMissing(handle, ctx, row))
    if (row$analysis_id %% 100L %in% c(31L, 32L)) return(.omopAchillesSqlQuality(handle, ctx, row))
    .omopAchillesSqlCounts(handle, ctx, row)
  }
}

.omopAchillesCompleteRelease <- function(row) {
  force(row)
  function(handle, ctx, params, route, snap) .omopAchillesStreamRelease(handle, ctx, row, route)
}

.omopAchillesCompleteEntries <- function(handle, existing) {
  upstream <- .omopAchillesUpstream()
  out <- list()
  for (i in seq_len(nrow(upstream))) {
    row <- upstream[i, , drop = FALSE]
    name <- paste0("dsomop:achilles.", row$analysis_id)
    if (name %in% names(existing)) next
    blocked <- .omopAchillesCompleteRestriction(row)
    dist <- row$distribution == 1L
    disc <- .omopAnalysisDisclosure(if (dist) "dist" else "record",
      c("count_value", "n_persons"), person_id_col = "n_persons",
      dist_count_col = "n_persons", min_max = dist)
    disc$class <- if (!is.null(blocked)) "private_metadata_or_unverifiable_support" else
      if (dist) "record_distribution" else "person_supported_counts"
    disc$protection <- if (!is.null(blocked)) "withhold_private_output" else
      if (dist) "capped_record_histogram" else "distinct_person_suppression_and_banding"
    disc$rationale <- blocked %||% if (dist)
      "Repeated records are capped per person before deterministic noise; no raw moments or extrema are released." else
      "Every stratum is supported by distinct people; event or entity counts never substitute for people."
    variant <- .omopAchillesCompleteDefinition(row)
    out[[name]] <- .omopAnalysisEntry(name, paste(row$analysis_name, variant),
      tolower(gsub(" ", "_", row$category)), list(),
      list(kind = "r", fn = .omopAchillesCompleteStandard(row)),
      list(tables = character(), packages = character()), disc,
      .omopAnalysisScope(max_tables = 1L), meta = list(
        adapter = "achilles_complete", analysis_id = row$analysis_id,
        upstream = list(repository = "OHDSI/Achilles", release = "v1.7.2",
          commit = row$source_commit, path = row$source_path, sha256 = row$sha256),
        availability = if (is.null(blocked)) "supported" else "private_only",
        definition = list(upstream = as.list(row[1L, ]), protected_variant = variant),
        route_instructions = blocked %||% variant,
        catalogue_pooling = .omopPoolingNotPoolable(
          "Release-pinned Achilles extension: keep per-site protected strata and histogram labels.")))
  }
  out
}

.omopAchillesCompleteDefinition <- function(row) {
  id <- row$analysis_id
  notes <- c(
    "Native release variant: valid person support on every patient-derived stratum; small cells suppressed and counts banded.",
    if (row$distribution == 1L)
      "The automatic protected route uses at most 10 finite eligible values per person, ordered by event date and record ID. A deterministic signed 1-2-5 histogram and interval quantiles are in the protection label. The standard fallback returns uncapped, banded finite-value row/person counts only. Neither route returns exact moments or extrema.",
    if (id %in% c(300L, 301L, 1202L))
      "Entity totals include only entities linked to valid people in the requested population.",
    if (id == 11L) "Birth years are grouped into fixed decades.",
    if (id %in% 1100:1103)
      "Location ZIP is coarsened to a fixed leading digit (0 through 9 or Unknown); care-site totals require linked person support. Raw ZIP and state labels never leave the database.",
    if (id %in% c(1101L, 1103L))
      "The state-distribution question is served as the same fixed ZIP-leading-digit geography variant as analysis 1100 or 1102, respectively; this does not estimate a state distribution.",
    if (id %in% c(110:117, 1406:1415))
      "Coverage uses fixed calendar boundaries from 1900 through the current reference year; first-period ties use the period ID.",
    if (id %% 100L == 24L)
      "Directed co-occurrence pairs exclude concept zero. Both person and Cartesian event-pair counts are banded before top-10 ranking; rank ties use concept ID.",
    if (id %% 100L == 91L)
      "Frequency is a disjoint public count-per-person histogram; cumulative frequencies may be derived from its admitted bins.",
    if (id %% 100L %in% c(31L, 32L))
      "Proportions use banded numerator and denominator with person support for both outside and exclusive inside groups. count_value is the supported numerator, replacing the upstream presence flag.",
    if (id == 1833L)
      "The missing-value proportion uses banded counts; both missing and present groups require person support.",
    if (id %in% c(1502:1511, 1602:1608))
      "OMOP 5.4 cost records are separated by concept and currency.",
    if (id == 2004L)
      "Domain intersections are disjoint seven-bit presence patterns, ordered condition/drug/device/measurement/death/procedure/observation.")
  paste(notes, collapse = " ")
}
