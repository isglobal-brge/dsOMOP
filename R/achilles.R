# Module: Achilles Query Functions
# Internal functions for querying pre-computed Achilles aggregate statistics.

# Analysis Catalog

#' Static catalog of known Achilles analysis IDs (fallback)
#' @return data.frame with analysis_id, analysis_name, domain, stratum_1_name,
#'   stratum_2_name, result_table
#' @keywords internal
.achilles_catalog_static <- function() {
  data.frame(
    analysis_id = c(
      1L, 2L, 3L, 4L, 5L, 10L, 12L, 101L, 102L, 103L, 104L, 105L, 106L, 107L,
      108L, 109L, 113L, 200L, 201L, 202L, 203L, 206L, 220L, 221L, 400L, 401L,
      402L, 403L, 406L, 420L, 500L, 502L, 505L, 506L, 600L, 601L, 602L, 603L,
      606L, 620L, 700L, 701L, 702L, 703L, 706L, 715L, 716L, 717L, 720L, 800L,
      801L, 802L, 803L, 806L, 820L, 1800L, 1801L, 1802L, 1803L, 1806L, 1818L,
      1820L, 2000L, 2001L, 2002L, 2003L, 2100L, 2101L, 2102L, 2106L
    ),
    analysis_name = c(
      "Number of persons", "Number of persons by gender",
      "Number of persons by year of birth", "Number of persons by race",
      "Number of persons by ethnicity",
      "Number of persons by year of birth by gender",
      "Number of persons by race and ethnicity",
      "Number of persons by age at first observation period",
      "Number of persons by gender by age at first observation period",
      "Distribution of age at first observation period",
      "Distribution of age at first observation period by gender",
      "Length of observation (days) of first observation period",
      "Length of observation (days) of first observation period by gender",
      "Length of observation (days) of first observation period by age decile",
      "Number of persons by observation period length, 30d increments",
      "Number of persons with continuous observation in each year",
      "Number of persons by number of observation periods",
      "Number of persons with at least one visit, by visit_concept_id",
      "Number of visit records, by visit_concept_id",
      "Number of persons by visit start month, by visit_concept_id",
      "Number of distinct visit concepts per person",
      "Distribution of age by visit_concept_id",
      "Number of visit records by visit start month",
      "Number of persons by visit start year",
      "Number of persons with at least one condition, by condition_concept_id",
      "Number of condition records, by condition_concept_id",
      "Number of persons by condition start month, by condition_concept_id",
      "Number of distinct condition concepts per person",
      "Distribution of age by condition_concept_id",
      "Number of condition records by condition start month",
      "Number of persons with death, by cause_concept_id",
      "Number of persons by death month",
      "Number of death records, by death_type_concept_id",
      "Distribution of age at death by gender",
      "Number of persons with at least one procedure, by procedure_concept_id",
      "Number of procedure records, by procedure_concept_id",
      "Number of persons by procedure start month, by procedure_concept_id",
      "Number of distinct procedure concepts per person",
      "Distribution of age by procedure_concept_id",
      "Number of procedure records by procedure start month",
      "Number of persons with at least one drug, by drug_concept_id",
      "Number of drug records, by drug_concept_id",
      "Number of persons by drug start month, by drug_concept_id",
      "Number of distinct drug concepts per person",
      "Distribution of age by drug_concept_id",
      "Distribution of days_supply by drug_concept_id",
      "Distribution of refills by drug_concept_id",
      "Distribution of quantity by drug_concept_id",
      "Number of drug records by drug start month",
      "Number of persons with at least one observation, by observation_concept_id",
      "Number of observation records, by observation_concept_id",
      "Number of persons by observation start month, by observation_concept_id",
      "Number of distinct observation concepts per person",
      "Distribution of age by observation_concept_id",
      "Number of observation records by observation start month",
      "Number of persons with at least one measurement, by measurement_concept_id",
      "Number of measurement records, by measurement_concept_id",
      "Number of persons by measurement start month, by measurement_concept_id",
      "Number of distinct measurement concepts per person",
      "Distribution of age by measurement_concept_id",
      "Number of measurement records below/within/above normal range, by measurement_concept_id and unit_concept_id",
      "Number of measurement records by measurement start month",
      "Number of patients with at least 1 Dx and 1 Rx",
      "Number of patients with at least 1 Dx and 1 Proc",
      "Number of patients with at least 1 Meas, 1 Dx and 1 Rx",
      "Number of patients with at least 1 Visit",
      "Number of persons with at least one device, by device_concept_id",
      "Number of device records, by device_concept_id",
      "Number of persons by device exposure start month, by device_concept_id",
      "Distribution of age by device_concept_id"
    ),
    domain = c(
      "person", "person", "person", "person", "person", "person", "person",
      "observation_period", "observation_period", "observation_period",
      "observation_period", "observation_period", "observation_period",
      "observation_period", "observation_period", "observation_period",
      "observation_period", "visit", "visit", "visit", "visit", "visit",
      "visit", "visit", "condition", "condition", "condition", "condition",
      "condition", "condition", "death", "death", "death", "death",
      "procedure", "procedure", "procedure", "procedure", "procedure",
      "procedure", "drug", "drug", "drug", "drug", "drug", "drug", "drug",
      "drug", "drug", "observation", "observation", "observation",
      "observation", "observation", "observation", "measurement",
      "measurement", "measurement", "measurement", "measurement",
      "measurement", "measurement", "general", "general", "general",
      "general", "device", "device", "device", "device"
    ),
    stratum_1_name = c(
      NA, "gender_concept_id", "year_of_birth", "race_concept_id",
      "ethnicity_concept_id", "year_of_birth", "race_concept_id", "age",
      "gender_concept_id", NA, "gender_concept_id", NA, "gender_concept_id",
      "age decile", "obs period length 30d", "calendar year",
      "number of observation periods", "visit_concept_id", "visit_concept_id",
      "visit_concept_id", NA, "visit_concept_id", "calendar month",
      "calendar year", "condition_concept_id", "condition_concept_id",
      "condition_concept_id", NA, "condition_concept_id", "calendar month",
      "cause_concept_id", "calendar month", "death_type_concept_id",
      "gender_concept_id", "procedure_concept_id", "procedure_concept_id",
      "procedure_concept_id", NA, "procedure_concept_id", "calendar month",
      "drug_concept_id", "drug_concept_id", "drug_concept_id", NA,
      "drug_concept_id", "drug_concept_id", "drug_concept_id",
      "drug_concept_id", "calendar month", "observation_concept_id",
      "observation_concept_id", "observation_concept_id", NA,
      "observation_concept_id", "calendar month", "measurement_concept_id",
      "measurement_concept_id", "measurement_concept_id", NA,
      "measurement_concept_id", "measurement_concept_id", "calendar month",
      NA, NA, NA, NA, "device_concept_id", "device_concept_id",
      "device_concept_id", "device_concept_id"
    ),
    stratum_2_name = c(
      NA, NA, NA, NA, NA, "gender_concept_id", "ethnicity_concept_id", NA,
      "age", NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, "calendar month", NA,
      "gender_concept_id", NA, NA, NA, NA, "calendar month", NA,
      "gender_concept_id", NA, NA, NA, NA, NA, NA, NA, "calendar month", NA,
      "gender_concept_id", NA, NA, NA, "calendar month", NA,
      "gender_concept_id", NA, NA, NA, NA, NA, NA, "calendar month", NA,
      "gender_concept_id", NA, NA, NA, "calendar month", NA,
      "gender_concept_id", "unit_concept_id", NA, NA, NA, NA, NA, NA, NA,
      "calendar month", "gender_concept_id"
    ),
    result_table = c(
      "achilles_results", "achilles_results", "achilles_results",
      "achilles_results", "achilles_results", "achilles_results",
      "achilles_results", "achilles_results", "achilles_results",
      "achilles_results_dist", "achilles_results_dist", "achilles_results_dist",
      "achilles_results_dist", "achilles_results_dist", "achilles_results",
      "achilles_results", "achilles_results", "achilles_results",
      "achilles_results", "achilles_results", "achilles_results_dist",
      "achilles_results_dist", "achilles_results", "achilles_results",
      "achilles_results", "achilles_results", "achilles_results",
      "achilles_results_dist", "achilles_results_dist", "achilles_results",
      "achilles_results", "achilles_results", "achilles_results",
      "achilles_results_dist", "achilles_results", "achilles_results",
      "achilles_results", "achilles_results_dist", "achilles_results_dist",
      "achilles_results", "achilles_results", "achilles_results",
      "achilles_results", "achilles_results_dist", "achilles_results_dist",
      "achilles_results_dist", "achilles_results_dist", "achilles_results_dist",
      "achilles_results", "achilles_results", "achilles_results",
      "achilles_results", "achilles_results_dist", "achilles_results_dist",
      "achilles_results", "achilles_results", "achilles_results",
      "achilles_results", "achilles_results_dist", "achilles_results_dist",
      "achilles_results", "achilles_results", "achilles_results",
      "achilles_results", "achilles_results", "achilles_results",
      "achilles_results", "achilles_results", "achilles_results",
      "achilles_results_dist"
    ),
    unit = c(
      "person", "person", "person", "person", "person", "person", "person",
      "person", "person", "dist", "dist", "dist", "dist", "dist", "person",
      "person", "person", "person", "record", "person", "dist", "dist",
      "record", "person", "person", "record", "person", "dist", "dist",
      "record", "person", "person", "record", "dist", "person", "record",
      "person", "dist", "dist", "record", "person", "record", "person",
      "dist", "dist", "dist", "dist", "dist", "record", "person", "record",
      "person", "dist", "dist", "record", "person", "record", "person",
      "dist", "dist", "record", "record", "person", "person", "person",
      "person", "person", "record", "person", "dist"
    ),
    stringsAsFactors = FALSE
  )
}

# Core query functions

#' Validate the release contract for Achilles count analyses
#'
#' Unknown/custom analyses fail closed. Standard record-count analyses are
#' accepted only when a distinct-person sibling/companion gate exists. Exact
#' birth-year and exact-age strata are excluded in favour of dsOMOP's protected
#' age bands.
#'
#' @keywords internal
.achillesCountContract <- function(analysis_ids) {
  ids <- .conceptIdList(analysis_ids)
  if (length(ids) == 0L) {
    stop("At least one reviewed Achilles count analysis is required.",
         call. = FALSE)
  }
  catalog <- .achilles_catalog_static()
  rows <- catalog[catalog$analysis_id %in% ids &
                    catalog$result_table == "achilles_results", , drop = FALSE]
  if (!setequal(ids, rows$analysis_id)) {
    stop("Achilles count analysis is unknown or has no reviewed release ",
         "contract.", call. = FALSE)
  }
  record_ids <- rows$analysis_id[rows$unit == "record"]
  if (!all(record_ids %in% .achillesRecordGatedIds())) {
    stop("Achilles record analysis lacks a reviewed distinct-person gate.",
         call. = FALSE)
  }
  ids
}


#' Check Achilles availability
#'
#' @param handle CDM handle
#' @return list(available, tables, n_analyses, n_heel_warnings)
#' @keywords internal
.achillesStatus <- function(handle) {
  achilles_tables <- c("achilles_analysis", "achilles_results",
                        "achilles_results_dist", "achilles_heel_results")

  # Check which tables exist
  bp <- .buildBlueprint(handle)
  found <- intersect(
    achilles_tables,
    bp$tables$table_name[bp$tables$present_in_db]
  )

  # At minimum need achilles_results to be considered available
  if (!"achilles_results" %in% found && !"achilles_results_dist" %in% found) {
    return(list(available = FALSE, tables = character(0),
                n_analyses = 0L, n_heel_warnings = 0L,
                has_analysis_table = FALSE))
  }

  # Which analyses a site has populated is patient-derived occupancy without a
  # person gate (an analysis of a rare event is populated when one person has
  # it). Status therefore reports the reviewed analyses this server can serve
  # from its present result tables, which depends on configuration only.
  n_analyses <- nrow(.achillesReviewedCatalog(found))
  # Fired Heel rules are data-derived record metadata without a person-level
  # contribution contract, so their exact number is not part of this status.
  n_heel <- NA_integer_

  list(available = TRUE, tables = found,
       n_analyses = n_analyses, n_heel_warnings = n_heel,
       has_analysis_table = "achilles_analysis" %in% found)
}

#' List available Achilles analyses
#'
#' @param handle CDM handle
#' @param domain Character; optional domain filter
#' @return data.frame from the analysis catalog, filtered by domain if given
#' @keywords internal
.achillesListAnalyses <- function(handle, domain = NULL) {
  catalog <- .achilles_catalog_static()
  upstream <- .omopAchillesUpstream()
  extra <- upstream[!upstream$analysis_id %in% catalog$analysis_id, , drop = FALSE]
  extra$domain <- tolower(gsub(" ", "_", extra$category))
  extra$result_table <- ifelse(extra$distribution == 1L, "achilles_results_dist", "achilles_results")
  extra$unit <- ifelse(extra$distribution == 1L, "dist", "record")
  catalog <- rbind(catalog, extra[, names(catalog)])
  catalog$catalogue_id <- paste0("dsomop:achilles.", catalog$analysis_id)
  catalog$execution_route <- ifelse(catalog$analysis_id %in% extra$analysis_id,
                                    "analysis.run", "analysis.run_or_reviewed_reader")
  entries <- .omopAttachReleaseDecisions(.omopAnalysisAttachDisclosureClasses(.omopAnalysisAchillesEntries(handle)))
  catalog$disclosure_class <- vapply(catalog$catalogue_id,
    function(id) entries[[id]]$disclosure$class, character(1))
  catalog$release_rule_route <- vapply(catalog$catalogue_id,
    function(id) entries[[id]]$disclosure$release_rule, character(1))
  catalog$availability <- vapply(catalog$catalogue_id,
    function(id) entries[[id]]$meta$availability %||% "supported", character(1))

  catalog$classification <- vapply(catalog$catalogue_id, function(id) .omopCatalogueDecision(id)$classification, "")
  catalog$reason <- vapply(catalog$catalogue_id, function(id) .omopCatalogueDecision(id)$reason, "")
  catalog$dsbase_equivalent <- vapply(catalog$catalogue_id, function(id) .omopCatalogueDecision(id)$dsbase_equivalent, "")

  if (!is.null(domain)) {
    domain <- tolower(trimws(domain))
    catalog <- catalog[tolower(catalog$domain) == domain, , drop = FALSE]
  }

  rownames(catalog) <- NULL
  catalog
}

#' Get Achilles results (count-based analyses)
#'
#' Returns count-based Achilles results for the requested analysis IDs.
#'
#' @section Probing Prevention:
#' Achilles results are pre-computed aggregates (e.g., "n_persons by condition").
#' A probing attack would repeatedly call this function with different analysis
#' IDs and stratum values to reverse-engineer individual-level data. To prevent
#' this:
#' \itemize{
#'   \item \strong{No stratum filtering}: the function accepts only analysis IDs,
#'     not arbitrary stratum conditions. All strata for requested analyses are
#'     returned at once.
#'   \item \strong{Row-dropping suppression}: rows with
#'     \code{count_value < nfilter.tab} are dropped entirely (not returned as
#'     NA). This prevents the attacker from inferring that a rare subgroup
#'     exists but was suppressed.
#' }
#'
#' @param handle CDM handle
#' @param analysis_ids Integer vector; which analysis IDs to retrieve
#' @return data.frame with analysis_id, stratum_1..5, count_value
#' @keywords internal
.achillesGetResults <- function(handle, analysis_ids) {
  for (id in .conceptIdList(analysis_ids)) .omopAssertCatalogueRelease(paste0("dsomop:achilles.", id))
  bp <- .buildBlueprint(handle)
  empty <- data.frame(analysis_id = integer(0), stratum_1 = character(0),
                      stratum_2 = character(0), stratum_3 = character(0),
                      stratum_4 = character(0), stratum_5 = character(0),
                      count_value = numeric(0), stringsAsFactors = FALSE)

  if (!"achilles_results" %in% bp$tables$table_name[bp$tables$present_in_db]) {
    return(empty)
  }

  qualified <- .qualifyTable(handle, "achilles_results",
                              .resolveResultsSchema(handle))
  analysis_ids <- .achillesCountContract(analysis_ids)

  id_list <- paste(analysis_ids, collapse = ", ")

  sql <- paste0(
    "SELECT analysis_id, stratum_1, stratum_2, stratum_3, stratum_4, ",
    "stratum_5, count_value FROM ", qualified,
    " WHERE analysis_id IN (", id_list, ")",
    " ORDER BY analysis_id, stratum_1, stratum_2"
  )

  result <- tryCatch(.executeQuery(handle, sql), error = function(e) empty)
  if (nrow(result) == 0) return(result)

  # Disclosure control, in two orthogonal passes:
  # (1) Cell-value suppression: drop any row whose own count_value < nfilter.tab.
  #     For person-unit analyses the count IS the person count, so this fully
  #     gates them; it also removes record cells with trivially small counts.
  result <- .suppressSmallCounts(result, "count_value")

  # Person-unit rows must also clear the DataSHIELD subset threshold. This
  # matters when nfilter.subset is configured above nfilter.tab.
  if (nrow(result) > 0L) {
    settings <- .omopDisclosureSettings()
    release_floor <- max(settings$nfilter_tab, settings$nfilter_subset)
    catalog <- .achilles_catalog_static()
    person_ids <- catalog$analysis_id[catalog$unit == "person"]
    person_row <- result$analysis_id %in% person_ids
    count <- suppressWarnings(as.numeric(result$count_value))
    result <- .omopWholeTable(result, !person_row | .omopNonzeroSupport(count, release_floor))
  }

  # (2) Person-gating: record-unit analyses (e.g. 401) count RECORDS, so a large
  #     count_value can still hide a sub-threshold PERSON count. Drop record
  #     cells whose underlying distinct-person count (a precomputed sibling x00
  #     row, or a targeted companion CDM query) is < nfilter.tab. Person- and
  #     distribution-unit rows are untouched. Runs after (1) so a record cell
  #     survives only if BOTH its record count and its person count clear the
  #     threshold. Guarded so the common path (no record analyses) is free.
  if (nrow(result) > 0 && any(result$analysis_id %in% .achillesRecordGatedIds())) {
    result <- .achillesPersonGate(handle, result)
  }

  if (nrow(result) > 0L) {

    result$count_value <- as.numeric(result$count_value)
  }

  result
}

#' Get Achilles distribution results
#'
#' Returns distribution statistics from achilles_results_dist with three
#' layers of disclosure control applied:
#'
#' @section Security Controls:
#' \enumerate{
#'   \item \strong{Extreme value exclusion}: \code{min_value} and
#'     \code{max_value} are never selected from the database. These values
#'     identify outlier individuals (e.g., "maximum age = 115 years").
#'   \item \strong{Row-dropping suppression}: Rows with
#'     \code{count_value < nfilter.tab} are dropped entirely. The "no hints"
#'     policy means suppressed rows are absent (not NA), preventing
#'     subtraction attacks.
#'   \item \strong{Small-sample summary-stat suppression}: When
#'     \code{count_value < nfilter_tab}, ALL summary-statistic columns
#'     (\code{avg_value}, \code{stdev_value} and every percentile) are set to
#'     NA. With very few observations, even p25/p75 — or a mean plus its SD —
#'     approximate individual values.
#' }
#'
#' @param handle CDM handle
#' @param analysis_ids Integer vector
#' @return data.frame with analysis_id, stratum_1..5, count_value,
#'   avg/stdev/median/p10/p25/p75/p90 (no min/max)
#' @keywords internal
.achillesGetDistributions <- function(handle, analysis_ids) {
  ids <- .conceptIdList(analysis_ids)
  upstream <- .omopAchillesUpstream()
  if (!length(ids) || any(!ids %in% upstream$analysis_id[upstream$distribution == 1L]))
    .omopDisclosureRefuse("Achilles distributions", "Only reviewed distribution analysis IDs are admitted.")
  for (id in ids) .omopAssertCatalogueRelease(paste0("dsomop:achilles.", id))
  # Imported percentiles do not establish dsBase's type-7 calculation. Execute
  # the reviewed native port against private source values instead.
  parts <- lapply(ids, function(id) {
    out <- .omopAnalysisRun(handle, paste0("dsomop:achilles.", id))
    if (!"analysis_id" %in% names(out)) out$analysis_id <- rep(id, nrow(out))
    out
  })
  columns <- unique(unlist(lapply(parts, names)))
  parts <- lapply(parts, function(x) {
    for (name in setdiff(columns, names(x))) x[[name]] <- rep(NA, nrow(x))
    x[, columns, drop = FALSE]
  })
  do.call(rbind, parts)
}

#' Get Achilles Heel warnings
#'
#' @param handle CDM handle
#' @return data.frame with analysis_id, achilles_heel_warning, rule_id,
#'   record_count
#' @keywords internal
.achillesGetHeelResults <- function(handle) {
  .omopDisclosureRefuse("Achilles Heel", "Free-text warnings and record counts have no verified person support.")
}

# Dynamic Catalog Discovery

#' Get the reviewed Achilles analysis catalog for the present result tables
#'
#' Database-supplied names and stratum descriptions are free text, and custom
#' analysis IDs have no dsOMOP release review. This helper therefore returns
#' the static OHDSI metadata shipped by dsOMOP for the analyses the present
#' result tables can serve; populated analysis IDs are not released.
#'
#' @param handle CDM handle
#' @return data.frame with analysis_id, analysis_name, domain, stratum_*_name, result_table
#' @keywords internal
.achillesDiscoverCatalog <- function(handle) {
  bp <- .buildBlueprint(handle)
  present <- bp$tables$table_name[bp$tables$present_in_db]
  .achillesReviewedCatalog(present)
}

#' Reviewed Achilles analyses served by the present result tables
#'
#' Public configuration metadata: the static OHDSI catalog shipped by dsOMOP,
#' restricted to analyses whose result table exists. Whether a site populated
#' an analysis is not released (it has no person gate).
#'
#' @param tables Character vector of present table names.
#' @return data.frame of reviewed catalog rows ordered by analysis_id.
#' @keywords internal
.achillesReviewedCatalog <- function(tables) {
  static <- .achilles_catalog_static()
  found <- static[static$result_table %in% tables, , drop = FALSE]
  found <- found[order(found$analysis_id), , drop = FALSE]
  rownames(found) <- NULL
  found
}

#' Query distinct analysis_ids from achilles_results
#'
#' Scans both achilles_results and achilles_results_dist tables to discover
#' which analysis IDs have been populated.
#'
#' @param handle CDM handle object.
#' @return Sorted integer vector of unique analysis IDs found in the database.
#' @keywords internal
.achillesDiscoverIds <- function(handle) {
  bp <- .buildBlueprint(handle)
  ids <- integer(0)
  for (tbl in c("achilles_results", "achilles_results_dist")) {
    if (tbl %in% bp$tables$table_name[bp$tables$present_in_db]) {
      qualified <- .qualifyTable(handle, tbl,
                                  .resolveResultsSchema(handle))
      sql <- paste0("SELECT DISTINCT analysis_id FROM ", qualified)
      res <- tryCatch(.executeQuery(handle, sql), error = function(e) NULL)
      if (!is.null(res)) ids <- c(ids, as.integer(res$analysis_id))
    }
  }
  sort(unique(ids))
}

#' Classify analysis domain from analysis_id range
#'
#' Maps Achilles analysis IDs to their OMOP CDM domain based on the standard
#' numbering convention (e.g., 0-99 = person, 100-199 = observation_period).
#'
#' @param analysis_ids Integer vector of Achilles analysis IDs to classify.
#' @return Character vector of domain names, one per input ID.
#' @keywords internal
.achillesAnalysisDomain <- function(analysis_ids) {
  vapply(analysis_ids, function(id) {
    if (id < 100) return("person")
    if (id < 200) return("observation_period")
    if (id < 300) return("visit")
    if (id < 400) return("provider")
    if (id < 500) return("condition")
    if (id < 600) return("death")
    if (id < 700) return("procedure")
    if (id < 800) return("drug")
    if (id < 900) return("observation")
    if (id < 1000) return("location")
    if (id < 1100) return("care_site")
    if (id < 1800) return("other")
    if (id < 1900) return("measurement")
    if (id < 2000) return("cohort")
    if (id < 2200) return("device")
    "other"
  }, character(1))
}

#' Determine result table from analysis_id
#'
#' Identifies whether each analysis ID stores results in achilles_results
#' or achilles_results_dist based on the Achilles suffix convention.
#'
#' @param analysis_ids Integer vector of Achilles analysis IDs.
#' @return Character vector of table names ("achilles_results" or
#'   "achilles_results_dist").
#' @keywords internal
.achillesAnalysisResultTable <- function(analysis_ids) {
  # Distribution analyses (by Achilles convention): xx03, xx04, xx07, xx08
  dist_suffix <- analysis_ids %% 100
  ifelse(dist_suffix %in% c(3L, 4L, 7L, 8L), "achilles_results_dist", "achilles_results")
}
