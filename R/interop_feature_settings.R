# Shared definition-only parser. No supplied function, template or SQL executes.
# FeatureExtraction 3.14.0, 53266f0233c2ee7cae127e8669ad35b0d60406ae.
.fe_catalogue <- function() {
  package <- "dsOMOP"
  dir <- if (package == "dsOMOP") "catalogues" else "interop"
  jsonlite::fromJSON(system.file(dir, "feature-extraction.json", package = package), simplifyVector = FALSE)
}

.fe_integer <- function(x, name, min = -2147483647, max = 2147483647, empty = FALSE) {
  if (is.null(x) && empty) return(numeric())
  if (is.list(x) && is.null(names(x))) x <- unlist(x, use.names = FALSE)
  if (empty && !length(x)) return(numeric())
  if (!is.numeric(x) || is.object(x) || anyNA(x) || any(!is.finite(x)) ||
      any(x != floor(x) | x < min | x > max) || (!empty && length(x) != 1L))
    stop("FeatureExtraction: invalid ", name, ".", call. = FALSE)
  as.numeric(x)
}

.fe_flag <- function(x, default = FALSE) {
  x <- x %||% default
  if (!is.logical(x) || length(x) != 1L || is.na(x))
    stop("FeatureExtraction flags must be Boolean.", call. = FALSE)
  x
}

.fe_settings <- function(settings, allow_file = FALSE) {
  if (inherits(settings, "omop_fe_settings")) settings <- settings$source
  strip <- function(x) {
    if (inherits(x, c("covariateSettings", "analysisDetail"))) x <- unclass(x)
    if (is.list(x)) x <- lapply(x, strip)
    x
  }
  settings <- strip(settings)
  if (is.character(settings) && length(settings) == 1L && !is.na(settings)) {
    if (allow_file && nchar(settings) < 4096L && file.exists(settings))
      settings <- paste(readLines(settings, warn = FALSE), collapse = "\n")
    if (nchar(settings) > 1048576L) stop("FeatureExtraction settings exceed 1 MiB.", call. = FALSE)
    settings <- tryCatch(jsonlite::fromJSON(settings, simplifyVector = FALSE),
      error = function(e) stop("Invalid FeatureExtraction JSON.", call. = FALSE))
  }
  object <- function(x) is.list(x) && !is.object(x) && !is.null(names(x)) &&
    !anyNA(names(x)) && !anyDuplicated(names(x)) && all(nzchar(names(x)))
  if (!object(settings)) stop("Supply a FeatureExtraction settings object or JSON.", call. = FALSE)
  temporal <- .fe_flag(settings[["temporal"]])
  sequence <- .fe_flag(settings[["temporalSequence"]])
  annual <- .fe_flag(settings[["temporalAnnual"]])
  if (temporal && sequence) stop("Temporal and sequence settings are mutually exclusive.", call. = FALSE)
  if (annual && (temporal || sequence))
    stop("FeatureExtraction annual settings cannot be combined with temporal or sequence settings.", call. = FALSE)
  ns <- if (temporal) "PrespecTemporalAnalyses" else if (sequence) "PrespecTemporalSequenceAnalyses" else "PrespecAnalyses"
  rows <- Filter(function(x) x$namespace == ns, .fe_catalogue())
  defs <- lapply(rows, `[[`, "definition")
  defs <- stats::setNames(defs, vapply(defs, `[[`, "", "analysisName"))
  defaults <- list(longTermStartDays = -365, mediumTermStartDays = -180,
    shortTermStartDays = -30, endDays = 0, temporalStartDays = -365:-1,
    temporalEndDays = -365:-1, timePart = "month", timeInterval = 1,
    sequenceStartDay = -730, sequenceEndDay = -1)
  common <- c("includedCovariateConceptIds", "excludedCovariateConceptIds",
    "includedCovariateIds", "addDescendantsToInclude", "addDescendantsToExclude")
  allowed <- c("temporal", "temporalSequence", "temporalAnnual", "description", "analyses",
    names(defaults), common, names(defs), paste0("use", names(defs)))
  if (length(setdiff(names(settings), allowed))) stop("Unknown FeatureExtraction setting.", call. = FALSE)
  values <- utils::modifyList(defaults, settings[intersect(names(defaults), names(settings))])
  for (n in setdiff(names(defaults), c("temporalStartDays", "temporalEndDays", "timePart")))
    values[[n]] <- .fe_integer(values[[n]], n)
  values$timePart <- match.arg(tolower(values$timePart), c("day", "month", "year"))
  if (values$timeInterval < 1 || values$sequenceStartDay > values$sequenceEndDay)
    stop("Invalid FeatureExtraction sequence interval.", call. = FALSE)
  time <- NULL
  if (temporal) {
    start <- .fe_integer(values$temporalStartDays, "temporalStartDays", empty = TRUE)
    end <- .fe_integer(values$temporalEndDays, "temporalEndDays", empty = TRUE)
    if (!length(start) || length(start) != length(end) || any(start > end))
      stop("Temporal start/end arrays must have matching ordered intervals.", call. = FALSE)
    time <- data.frame(timeId = seq_along(start), startDay = start, endDay = end)
  }
  if (sequence) time <- as.data.frame(values[c("timePart", "timeInterval", "sequenceStartDay", "sequenceEndDay")],
    stringsAsFactors = FALSE)
  filters <- function(x) list(
    included = .fe_integer(x$includedCovariateConceptIds, "included concepts", min = 0, empty = TRUE),
    excluded = .fe_integer(x$excludedCovariateConceptIds, "excluded concepts", min = 0, empty = TRUE),
    covariates = .fe_integer(x$includedCovariateIds, "included covariates", min = 0, max = 9007199254740991, empty = TRUE),
    include_descendants = .fe_flag(x$addDescendantsToInclude),
    exclude_descendants = .fe_flag(x$addDescendantsToExclude))
  analyses <- list()
  add <- function(d, f, id = as.numeric(d$analysisId), resolve_symbols = TRUE) {
    d$analysisId <- .fe_integer(id, "analysisId", 0, 999)
    if (annual && d$sqlFileName != "DomainConcept.sql")
      stop("FeatureExtraction temporalAnnual supports only the DomainConcept template.", call. = FALSE)
    d$anyTimePrior <- identical(d$startDay, "anyTimePrior")
    for (n in c("startDay", "endDay")) {
      v <- d[[n]] %||% ""
      if (n == "endDay" && identical(v, "anyTimePrior"))
        stop("FeatureExtraction endDay requires an integer offset.", call. = FALSE)
      d[[n]] <- if (v == "" || v == "anyTimePrior") NULL else if (resolve_symbols && v %in% names(values)) values[[v]] else .fe_integer(suppressWarnings(as.numeric(v)), n)
    }
    if (!temporal && !sequence && nzchar(d$domainTable %||% "") &&
        (is.null(d$endDay) || (is.null(d$startDay) && !d$anyTimePrior) ||
         (d$sqlFileName == "ConceptCounts.sql" && d$anyTimePrior)))
      stop("This FeatureExtraction template requires explicit numeric window bounds.", call. = FALSE)
    if (!is.null(d$startDay) && !is.null(d$endDay) && d$startDay > d$endDay)
      stop("FeatureExtraction startDay exceeds endDay.", call. = FALSE)
    d$filters <- f
    analyses[[length(analyses) + 1L]] <<- d
  }
  if (!is.null(settings$analyses)) {
    detailed <- settings$analyses
    if (object(detailed) && !is.null(detailed$analysisId)) detailed <- list(detailed)
    if (!is.list(detailed) || !is.null(names(detailed))) stop("analyses must be an array.", call. = FALSE)
    if (any(names(settings) %in% c(names(defs), paste0("use", names(defs)))))
      stop("Do not mix prespecified and detailed analyses.", call. = FALSE)
    for (a in detailed) {
      if (!object(a) || length(setdiff(names(a), c("analysisId", "sqlFileName", "parameters", common))) ||
          !object(a$parameters)) stop("Invalid detailed FeatureExtraction analysis.", call. = FALSE)
      p <- a$parameters
      required <- c("analysisId", "analysisName", "domainId")
      fields <- switch(a$sqlFileName,
        DomainConcept.sql = , DomainConceptGroup.sql = , ConceptCounts.sql =
          c("domainTable", "domainConceptId", "domainStartDate", "domainEndDate", "subType"),
        DomainValueAsNumber.sql = , MeasObsValueAsConcept.sql =
          c("domainTable", "domainConceptId", "domainStartDate"),
        DemographicsTime.sql = "subType", character())
      windowed <- a$sqlFileName %in% c("DomainConcept.sql", "DomainConceptGroup.sql", "ConceptCounts.sql",
        "DomainValueAsNumber.sql", "MeasurementRangeGroup.sql", "MeasObsValueAsConcept.sql")
      scored <- a$sqlFileName %in% c("CharlsonIndex.sql", "Dcsi.sql", "Chads2.sql", "Chads2Vasc.sql", "Hfrs.sql")
      if (!temporal && !sequence && windowed) required <- c(required, "startDay", "endDay")
      if (!temporal && scored) required <- c(required, "endDay")
      if (sequence) required <- c(required, "timePart", "timeInterval", "sequenceStartDay", "sequenceEndDay")
      if (length(setdiff(c(required, fields), names(p))))
        stop("Detailed analyses require all pinned template parameters, including explicit window bounds.", call. = FALSE)
      if (!is.character(p$analysisName) || length(p$analysisName) != 1L || is.na(p$analysisName) || !nzchar(p$analysisName))
        stop("Detailed analysisName must be one nonempty string.", call. = FALSE)
      candidates <- Filter(function(d) identical(d$sqlFileName, a$sqlFileName) &&
        all(vapply(intersect(c("domainId", "domainTable", "domainConceptId", "domainStartDate", "domainEndDate", "subType"), names(p)),
          function(k) identical(p[[k]], d[[k]]), logical(1))), defs)
      if (!length(candidates) || length(setdiff(names(p), c("analysisId", "analysisName", "startDay", "endDay",
          "domainId", "domainTable", "domainConceptId", "domainStartDate", "domainEndDate", "subType",
          if (sequence) c("timePart", "timeInterval", "sequenceStartDay", "sequenceEndDay")))))
        stop("Detailed analyses require a pinned FeatureExtraction template and domain parameters.", call. = FALSE)
      if (sequence) for (k in c("timePart", "timeInterval", "sequenceStartDay", "sequenceEndDay")) {
        value <- if (k == "timePart") tolower(p[[k]]) else .fe_integer(p[[k]], k)
        if (!identical(value, values[[k]]))
          stop("Detailed sequence parameters must match the shared timeRef settings.", call. = FALSE)
      }
      d <- candidates[[1L]]
      for (k in intersect(c("analysisName", "startDay", "endDay"), names(p))) d[[k]] <- p[[k]]
      if (!is.null(p$analysisId) && p$analysisId != a$analysisId) stop("Conflicting analysis IDs.", call. = FALSE)
      add(d, filters(a), a$analysisId, resolve_symbols = FALSE)
    }
  } else {
    for (n in intersect(names(settings), c(names(defs), paste0("use", names(defs)))))
      if (.fe_flag(settings[[n]])) add(defs[[sub("^use", "", n)]], filters(settings))
  }
  ids <- vapply(analyses, `[[`, numeric(1), "analysisId")
  if (anyDuplicated(ids)) stop("FeatureExtraction analysis IDs must be unique within a settings namespace.", call. = FALSE)
  structure(list(namespace = ns, analyses = analyses, timeRef = time,
    temporal = temporal, temporalSequence = sequence, temporalAnnual = annual,
    sequence = values[c("timePart", "timeInterval", "sequenceStartDay", "sequenceEndDay")],
    source = settings), class = c("omop_fe_settings", "list"))
}

# Multiplication modulo 2^32 using exact small double products, independent of
# signed R integer overflow (upstream post-coordinated concept hash).
.fe_hash32 <- function(x) {
  a <- 2654435769
  ((x %% 65536) * (a %% 65536) +
    ((floor(x / 65536) * (a %% 65536) + (x %% 65536) * floor(a / 65536)) %% 65536) * 65536) %% 4294967296
}

.fe_id <- function(analysis_id, concept_id = 0, kind = "concept", unit_concept_id = NULL,
                   range_group = NULL, value_as_concept_id = NULL, value_id = NULL) {
  a <- .fe_integer(analysis_id, "analysis_id", 0, 999)
  c <- .fe_integer(concept_id, "concept_id", 0)
  switch(kind,
    concept = c * 1000 + a,
    constant = 1000 + a,
    category = .fe_integer(value_id, "value_id", 0) * 1000 + a,
    numeric = c * 1000000 + (.fe_integer(unit_concept_id, "unit_concept_id", 0) %% 1000) * 1000 + a,
    range = c * 10000 + .fe_integer(range_group, "range_group", 1, 3) * 1000 + a,
    value_concept = floor(.fe_hash32(c) / 4096) * 4194304000 +
      floor(.fe_hash32(.fe_integer(value_as_concept_id, "value_as_concept_id", 0)) / 1024) * 1000 + a,
    stop("Unknown FeatureExtraction ID kind.", call. = FALSE))
}

.fe_kind <- function(d) {
  switch(d$sqlFileName,
    DomainValueAsNumber.sql = "numeric", MeasurementRangeGroup.sql = "range",
    MeasObsValueAsConcept.sql = "value_concept", DemographicsAge.sql = "constant",
    DemographicsTime.sql = "constant", CharlsonIndex.sql = "constant", Dcsi.sql = "constant",
    Chads2.sql = "constant", Chads2Vasc.sql = "constant", Hfrs.sql = "constant",
    ConceptCounts.sql = if (identical(d$subType, "stratified")) "concept" else "constant",
    DemographicsAgeGroup.sql = , DemographicsYear.sql = , DemographicsMonth.sql = ,
    DemographicsYearMonth.sql = , CareSite.sql = "category", "concept")
}
