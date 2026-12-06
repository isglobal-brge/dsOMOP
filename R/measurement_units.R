# Public affine unit conversions used by clinical summaries.
.omopMeasurementConversions <- function() {
  entries <- getOption("dsomop.measurement_conversions",
    getOption("default.dsomop.measurement_conversions", list()))
  if (!is.list(entries) || !all(vapply(entries, is.list, logical(1))))
    stop("dsomop.measurement_conversions must be a list of conversions.", call. = FALSE)
  integer_id <- function(value) {
    if (!is.numeric(value) || length(value) != 1L || !is.finite(value) ||
        value < 0 || value != floor(value) || value > .Machine$integer.max)
      stop("A measurement conversion requires valid concept and unit IDs.", call. = FALSE)
    as.integer(value)
  }
  entries <- lapply(entries, function(entry) {
    concept <- integer_id(entry$concept_id); unit <- integer_id(entry$unit_concept_id)
    convert <- lapply(entry$convert %||% list(), function(cv) {
      from <- integer_id(cv$unit_concept_id)
      factor <- cv$factor %||% 1; offset <- cv$offset %||% 0
      if (!is.numeric(factor) || length(factor) != 1L || !is.finite(factor) || factor == 0 ||
          !is.numeric(offset) || length(offset) != 1L || !is.finite(offset) || from == unit)
        stop("A measurement conversion needs a finite nonzero factor, finite offset and different source unit.", call. = FALSE)
      list(unit_concept_id = from, factor = factor, offset = offset)
    })
    list(concept_id = concept, unit_concept_id = unit, convert = convert)
  })
  keys <- vapply(entries, function(e) paste(e$concept_id, e$unit_concept_id, sep = ":"), "")
  entries[!duplicated(keys, fromLast = TRUE)]
}

.omopHasMeasurementUnit <- function(handle, src) {
  cols <- tryCatch(
    .buildBlueprint(handle)$columns[[tolower(src$table_name %||% "")]]$column_name,
    error = function(e) NULL)
  is.null(cols) || "unit_concept_id" %in% tolower(cols)
}

# SQL expressions applying the registry's public conversions (value and
# effective unit) to records of the alias (default e).
.omopUnitConversionSql <- function(src, scales, alias = "e",
                                          has_unit = TRUE) {
  a <- paste0(.validateIdentifier(alias, "alias"), ".")
  value <- paste0(a, src$value_col)
  if (!isTRUE(has_unit)) {
    return(list(value = paste0("CAST(", value, " AS FLOAT)"), unit = "0"))
  }
  unit <- paste0("COALESCE(", a, "unit_concept_id, 0)")
  cases_v <- character(0)
  cases_u <- character(0)
  for (s in scales) {
    for (cv in s$convert) {
      cond <- paste0(a, src$concept_col, " = ", s$concept_id,
                     " AND ", a, "unit_concept_id = ", cv$unit_concept_id)
      cases_v <- c(cases_v, paste0("WHEN ", cond, " THEN ",
                                   format(cv$factor, digits = 17), " * ",
                                   "CAST(", value, " AS FLOAT) + ",
                                   format(cv$offset, digits = 17)))
      cases_u <- c(cases_u, paste0("WHEN ", cond, " THEN ",
                                   s$unit_concept_id))
    }
  }
  if (length(cases_v)) {
    value <- paste0("(CASE ", paste(cases_v, collapse = " "),
                    " ELSE CAST(", value, " AS FLOAT) END)")
    unit <- paste0("(CASE ", paste(cases_u, collapse = " "), " ELSE ", unit,
                   " END)")
  } else {
    value <- paste0("CAST(", value, " AS FLOAT)")
  }
  list(value = value, unit = unit)
}
