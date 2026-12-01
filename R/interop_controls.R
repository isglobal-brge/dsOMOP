# Closed outcome definitions for the existing CohortMethod protected path.
.omopControlOutcome <- function(x) {
  fail <- function() stop("Invalid outcome_definition: use a concept set or cohort ID with documented fields.", call. = FALSE)
  if (is.character(x) && length(x) == 1L && !is.na(x) && nchar(x) <= 100000L)
    x <- tryCatch(jsonlite::fromJSON(x, simplifyVector = TRUE), error = function(e) fail())
  if (!is.list(x) || is.object(x) || is.null(names(x)) || anyDuplicated(names(x)) ||
      any(!names(x) %in% c("concepts", "exclude", "descendants", "exclude_descendants", "domain", "cohort_id"))) fail()
  ids <- function(v, empty = FALSE) {
    if (is.null(v) && empty) return(integer())
    if (is.list(v) && length(v) == 0L && empty) return(integer())
    if (!is.numeric(v) || is.object(v) || anyNA(v) || any(!is.finite(v)) ||
        any(v != floor(v) | v < 0 | v > 2147483647) || (!empty && !length(v))) fail()
    sort(unique(as.integer(v)))
  }
  if (!is.null(x$cohort_id)) {
    if (!identical(names(x), "cohort_id")) fail()
    v <- ids(x$cohort_id)
    if (length(v) != 1L) fail()
    return(list(cohort_id = v))
  }
  flag <- function(v, default) {
    v <- v %||% default
    if (!is.logical(v) || length(v) != 1L || is.na(v)) fail()
    v
  }
  domain <- x$domain %||% "condition_occurrence"
  if (!is.character(domain) || length(domain) != 1L || !domain %in%
      c("condition_occurrence", "drug_exposure", "procedure_occurrence", "measurement", "observation")) fail()
  list(concepts = ids(x$concepts), exclude = ids(x$exclude, TRUE),
    descendants = flag(x$descendants, TRUE), exclude_descendants = flag(x$exclude_descendants, TRUE), domain = domain)
}

.omopInteropOutcomeSource <- function(handle, params) {
  if (is.null(params$outcome_definition))
    return(.omopOutcomeSource(handle, params$outcome_concept_id, params$outcome_domain_code %||% "0"))
  if (!is.null(params$outcome_concept_id)) stop("Supply outcome_definition or outcome_concept_id, not both.", call. = FALSE)
  x <- .omopControlOutcome(params$outcome_definition)
  if (!is.null(x$cohort_id)) return(list(table_name = "cohort",
    table = .qualifyTable(handle, "cohort", handle$cohort_schema), person_col = "subject_id",
    date_col = "cohort_start_date", concept_col = "cohort_definition_id",
    id_list = as.character(x$cohort_id), identity_domain = "cohort"))
  expand <- function(ids, descendants) {
    if (!length(ids)) return(integer())
    if (descendants) .resolveConceptSetNode(handle,
      list(concepts = as.list(ids), include_descendants = TRUE))$ids else ids
  }
  ids <- setdiff(expand(x$concepts, x$descendants), expand(x$exclude, x$exclude_descendants))
  domain <- match(x$domain, c("condition_occurrence", "drug_exposure", "procedure_occurrence", "measurement", "observation")) - 1L
  cols <- list(c("condition_concept_id", "condition_start_date"),
    c("drug_concept_id", "drug_exposure_start_date"), c("procedure_concept_id", "procedure_date"),
    c("measurement_concept_id", "measurement_date"), c("observation_concept_id", "observation_date"))[[domain + 1L]]
  spec <- list(table_name = x$domain, table = .qualifyTable(handle, x$domain),
    person_col = "person_id", date_col = cols[[2L]], concept_col = cols[[1L]])
  # Empty resolution remains empty; it must never become an all-event outcome.
  spec$id_list <- if (length(ids)) paste(sort(unique(ids)), collapse = ", ") else "NULL"
  spec$identity_domain <- as.character(domain)
  spec
}

.omopInteropOutcomeKey <- function(source, domain = "0") {
  .omopReleaseOutcomeKey(source$id_list, source$identity_domain %||% domain)
}
