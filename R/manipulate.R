# Module: Disclosure-Gated Data Manipulation (Assign)
#
# Client-driven data-manipulation verbs that operate on the token-keyed,
# disclosure-controlled data.frames produced by the dsOMOP assign methods
# (every such frame carries the `omop.table` class, stamped by
# .pseudonymizeIdentifiers). Each verb:
#   (a) admits ONLY omop.table inputs (.is_omop.table), so a client cannot
#       smuggle an arbitrary data.frame into the gated path;
#   (b) re-gates the RESULT on the number of DISTINCT person tokens via the
#       shared publication boundary (it stops below nfilter.subset and
#       rejects malformed person lineage);
#   (c) re-stamps the omop.table class additively and restores the
#       `dsomop_protected` / `omop_concept_cols` attributes that base-R
#       subsetting (`[`) and `merge()` drop.
#
# Gating on DISTINCT person tokens — never on row counts — is what defeats the
# rbind-doubling bypass: duplicating rows cannot raise the distinct-person
# count, so a 1-person frame stays a 1-person frame and is blocked.

#' Canonical pseudonymization contract carried by an omop.table
#'
#' Old or manually constructed workspaces can carry the class without the key
#' identity needed to prove that person tokens are compatible. Such objects are
#' rejected rather than guessed or migrated; recreate them through dsOMOP.
#'
#' @param x An omop.table.
#' @param caller Operation name used in the error message.
#' @return Canonical public pseudonymization contract.
#' @keywords internal
.omopTablePseudonymization <- function(x, caller = "dsOMOP") {
  contract <- attr(x, "dsomop_pseudonymization", exact = TRUE)
  if (is.null(contract)) {
    stop(caller, ": input lacks its public pseudonymization contract; ",
         "recreate the omop.table under the current dsOMOP version.",
         call. = FALSE)
  }
  tryCatch(
    .validateStagedPseudonymization(contract),
    error = function(e) stop(
      caller, ": input has an invalid public pseudonymization contract; ",
      "recreate the omop.table under the current dsOMOP version.",
      call. = FALSE
    )
  )
}

#' Require exact person-token compatibility across omop.table inputs
#'
#' Equality covers protocol, key-contract version, key id, epoch and resource
#' scoping. Matching token strings are not accepted as evidence on their own.
#'
#' @param ... omop.table inputs.
#' @param caller Operation name used in the error message.
#' @return The shared canonical contract.
#' @keywords internal
.assertOmopTablePseudonymization <- function(..., caller = "dsOMOP") {
  sources <- list(...)
  if (length(sources) < 1L) {
    stop(caller, ": no omop.table inputs were supplied.", call. = FALSE)
  }
  contracts <- lapply(
    sources, .omopTablePseudonymization, caller = caller
  )
  if (length(contracts) > 1L &&
      any(!vapply(contracts[-1L], identical, logical(1L), contracts[[1L]]))) {
    stop(caller, ": inputs use incompatible pseudonymization contracts ",
         "(key, epoch, protocol, or scope differs).", call. = FALSE)
  }
  contracts[[1L]]
}

#' The person/subject token column(s) present in a frame
#'
#' @param x A data.frame.
#' @return Character vector of person-key columns present (subset of
#'   \code{.PERSON_KEY_COLS()}).
#' @keywords internal
.omopPersonKeys <- function(x) intersect(.PERSON_KEY_COLS(), names(x))

#' Distinct-person token count used for gating
#'
#' The gate is always on \code{person_id} when present (the canonical person
#' token), falling back to \code{subject_id} (cohort frames key the person on
#' \code{subject_id}). Counting distinct tokens — not rows — is the property
#' that makes the rbind/union path non-bypassable.
#'
#' @param x A data.frame carrying a person/subject token column.
#' @return Integer count of distinct non-NA person tokens.
#' @keywords internal
.omopDistinctPersons <- function(x) {
  keys <- .omopPersonKeys(x)
  if (length(keys) == 0L) {
    stop("Disclosive: object has no person key; refusing to operate.",
         call. = FALSE)
  }
  key <- if ("person_id" %in% keys) "person_id" else keys[[1]]
  vals <- x[[key]]
  length(unique(vals[!is.na(vals)]))
}

#' Re-stamp the omop.table class and restore protected attributes
#'
#' \code{merge()} drops both the class and the \code{dsomop_protected} /
#' \code{omop_concept_cols} attributes; \code{[}-subsetting drops the
#' attributes. This restores them so a manipulated frame stays a fully tagged,
#' guard-carrying omop.table (the factor/level layer keys off
#' \code{dsomop_protected}).
#'
#' @param result The manipulated data.frame to tag.
#' @param ... One or more source omop.table frames whose protected/concept
#'   attributes should carry over (only columns still present in
#'   \code{result} are kept).
#' @return \code{result} with the omop.table class and restored attributes.
#' @keywords internal
.retagOmopTable <- function(result, ...) {
  sources <- list(...)
  allow_sensitive <- getOption("dsomop.allow_sensitive_columns",
    getOption("default.dsomop.allow_sensitive_columns", FALSE))
  if (!isTRUE(allow_sensitive) &&
      any(vapply(names(result), .assignmentBlockedColumn, logical(1L)))) {
    stop("Disclosive: assigned result contains blocked columns.", call. = FALSE)
  }
  pseudonymization <- do.call(
    .assertOmopTablePseudonymization,
    c(sources, list(caller = ".retagOmopTable"))
  )
  protected <- character(0)
  concept_cols <- character(0)
  concept_codes <- character(0)
  for (s in sources) {
    protected <- union(protected, attr(s, "dsomop_protected"))
    concept_cols <- union(concept_cols, attr(s, "omop_concept_cols"))
    concept_codes <- union(concept_codes, attr(s, "omop_concept_codes"))
  }
  protected <- intersect(protected, names(result))
  # The person key is always protected, even if a source lost the attribute.
  protected <- union(protected, .omopPersonKeys(result))
  concept_cols <- intersect(concept_cols, names(result))

  if (length(protected) > 0L) {
    attr(result, "dsomop_protected") <- protected
  }
  if (length(concept_cols) > 0L) {
    attr(result, "omop_concept_cols") <- concept_cols
  }
  # Catalog loader text codes stay codes through row verbs (merge suffixes too).
  concept_codes <- names(result)[sub("[.][xy]$", "", names(result)) %in% concept_codes]
  attr(result, "omop_concept_codes") <- if (length(concept_codes)) concept_codes else NULL
  attr(result, "dsomop_pseudonymization") <- pseudonymization
  # A verb over published sources: their factors are already presented.
  if (any(vapply(sources, function(s) !is.null(attr(s, "omop_concepts", exact = TRUE)), logical(1))))
    attr(result, "omop_republished") <- TRUE
  # Each column keeps the finest date grain any source records for it (tag,
  # calendar domain or column contract; typed dates are days): stacking or
  # joining never coarsens a date. Merge suffixes map back to source names.
  grains <- list()
  for (col in names(result)) {
    keys <- unique(c(col, sub("[.][xy]$", "", col)))
    found <- unlist(lapply(sources, function(source) lapply(intersect(keys, names(source)),
      function(key) c(.omopFrameDateGrain(source, key),
        if (inherits(source[[key]], c("Date", "POSIXct", "POSIXlt"))) "day"))), use.names = FALSE)
    grain <- .omopFinestDateGrain(found)
    if (!is.null(grain)) grains[[col]] <- grain
  }
  attr(result, "dsomop_date_grains") <- if (length(grains)) grains else NULL
  # A column contract or calendar domain kept by the base operation (row
  # subsets and rbind keep the first source's) must describe every source;
  # otherwise the result carries none and its date tags above are the record.
  carried <- c("omop_column_contract", "omop_category_columns")
  agree <- all(vapply(carried, function(which) {
    kept <- attr(result, which, exact = TRUE)
    if (is.null(kept)) return(TRUE)
    columns <- intersect(names(kept), names(result))
    all(vapply(sources, function(source) {
      own <- attr(source, which, exact = TRUE) %||% list()
      shared <- intersect(columns, names(source))
      identical(own[shared], kept[shared])
    }, logical(1)))
  }, logical(1)))
  for (which in carried) {
    kept <- attr(result, which, exact = TRUE)
    if (is.null(kept)) next
    kept <- kept[intersect(names(kept), names(result))]
    attr(result, which) <- if (agree && length(kept)) kept else NULL
  }
  class(result) <- union("omop.table", class(result))
  result
}

# Row verbs over published outputs keep each contract's per-row identities
# aligned with the rows they keep or stack; contracts that cannot be aligned
# are dropped (later concept reports then refuse instead of misreading rows).
.conceptDropContracts <- function(result) {
  attr(result, "omop_concepts") <- NULL
  attr(result, "dsomop_levels_shared") <- NULL
  result
}
.conceptRowsContracts <- function(result, source, rows) {
  contracts <- attr(source, "omop_concepts", exact = TRUE)
  if (!length(contracts)) return(result)
  for (col in names(contracts)) {
    if (length(contracts[[col]]$ids) != nrow(source)) return(.conceptDropContracts(result))
    contracts[[col]]$ids <- contracts[[col]]$ids[rows]
  }
  attr(result, "omop_concepts") <- contracts
  result
}
.conceptBindContracts <- function(result, x, y) {
  cx <- attr(x, "omop_concepts", exact = TRUE)
  cy <- attr(y, "omop_concepts", exact = TRUE)
  if (!length(cx) && !length(cy)) return(result)
  if (!setequal(names(cx), names(cy))) return(.conceptDropContracts(result))
  for (col in names(cx)) {
    a <- cx[[col]]; b <- cy[[col]]
    same <- identical(a[setdiff(names(a), "ids")], b[setdiff(names(b), "ids")])
    if (!same || length(a$ids) != nrow(x) || length(b$ids) != nrow(y)) return(.conceptDropContracts(result))
    cx[[col]]$ids <- c(a$ids, b$ids)
  }
  attr(result, "omop_concepts") <- cx
  if (!isTRUE(attr(x, "dsomop_levels_shared", exact = TRUE)) || !isTRUE(attr(y, "dsomop_levels_shared", exact = TRUE)))
    attr(result, "dsomop_levels_shared") <- NULL
  result
}

#' Merge two omop.table frames on the person key (Assign)
#'
#' @description
#' Inner or left join of two server-side, token-keyed omop.table frames. Joining
#' is restricted to the person/subject token so a client cannot use \code{by}
#' to pivot on a protected identifier other than the person key. The joined
#' result is re-gated on its distinct-person token count (fail-closed) before it
#' can become a symbol.
#'
#' @param x,y Server-side omop.table data.frames (resolved from symbols by
#'   DataSHIELD).
#' @param by Character vector of join columns. Must be the person key
#'   (\code{"person_id"} / \code{"subject_id"}); may not include any other
#'   protected/identifier column.
#' @param type Character; \code{"inner"} (default) or \code{"left"}.
#' @return The joined omop.table (re-assigned to the caller's symbol).
#' @export
omopMergeDS <- function(x, y, by = "person_id", type = "inner") {
  if (!.is_omop.table(x) || !.is_omop.table(y)) {
    stop("omopMergeDS: both inputs must be dsOMOP tables (omop.table).",
         call. = FALSE)
  }
  .assertOmopTablePseudonymization(x, y, caller = "omopMergeDS")
  by <- .ds_arg(by)
  type <- .ds_arg(type)
  type <- match.arg(as.character(type), c("inner", "left"))
  by <- as.character(by)
  for (b in by) .validateIdentifier(b, "join column")
  .omopAuditLog("omopMergeDS", list(by = by, type = type))

  if (length(by) == 0L) {
    stop("omopMergeDS: 'by' must name the person key.", call. = FALSE)
  }
  if (!all(by %in% names(x)) || !all(by %in% names(y))) {
    stop("omopMergeDS: every 'by' column must exist in both inputs.",
         call. = FALSE)
  }
  # Join grain is explicit: a person key is mandatory; the only optional extra
  # is the synthetic cohort-episode key used by longitudinal outputs.
  person_keys <- .PERSON_KEY_COLS()
  if (length(intersect(by, person_keys)) != 1L ||
      !all(by %in% c(person_keys, .EPISODE_KEY_COLS())) || anyDuplicated(by)) {
    stop("omopMergeDS: 'by' must contain one person key and may additionally ",
         "contain only a cohort episode key.", call. = FALSE)
  }
  person_by <- intersect(by, person_keys)[[1]]
  if (length(by) == 1L && anyDuplicated(x[[person_by]]) &&
      anyDuplicated(y[[person_by]])) {
    stop("omopMergeDS: both inputs have repeated rows per person; join by ",
         "person_id plus cohort_row_id (episode grain), or reduce one side ",
         "before merging.", call. = FALSE)
  }

  overlap <- setdiff(intersect(names(x), names(y)), by)
  protected_overlap <- intersect(
    overlap,
    union(attr(x, "dsomop_protected") %||% character(0),
          attr(y, "dsomop_protected") %||% character(0))
  )
  if (length(protected_overlap) > 0L) {
    stop("omopMergeDS: protected non-key columns overlap across inputs: ",
         paste(protected_overlap, collapse = ", "), ".", call. = FALSE)
  }

  key_string <- function(df) {
    do.call(paste, c(lapply(df[by], as.character), sep = "\r"))
  }
  nx <- table(key_string(x))
  ny <- table(key_string(y))
  common <- intersect(names(nx), names(ny))
  projected <- sum(as.numeric(nx[common]) * as.numeric(ny[common]))
  if (identical(type, "left")) {
    projected <- projected + sum(nx[setdiff(names(nx), common)])
  }
  cap <- suppressWarnings(as.numeric(
    getOption("dsomop.max_memory_rows", 1000000L)
  ))
  if (length(cap) != 1L || is.na(cap) || !is.finite(cap) || cap < 1L ||
      projected > cap) {
    stop("omopMergeDS: projected join exceeds the server row cap.",
         call. = FALSE)
  }

  result <- merge(x, y, by = by, all.x = (type == "left"), all.y = FALSE)

  result <- .retagOmopTable(result, x, y)
  # Base merge suffixes overlapping non-key columns. Preserve concept metadata
  # on the landed names so downstream harmonization cannot lose its allow-list.
  suffixed_concepts <- c(
    paste0(intersect(overlap,
                     attr(x, "omop_concept_cols") %||% character(0)), ".x"),
    paste0(intersect(overlap,
                     attr(y, "omop_concept_cols") %||% character(0)), ".y")
  )
  suffixed_concepts <- intersect(suffixed_concepts, names(result))
  if (length(suffixed_concepts) > 0L) {
    attr(result, "omop_concept_cols") <- union(
      attr(result, "omop_concept_cols") %||% character(0),
      suffixed_concepts
    )
  }
  .publishStandalone(result, caller = "omopMergeDS",
                     already_tokenized = TRUE)
}

#' Filter the rows of an omop.table (Assign)
#'
#' @description
#' Applies a membership/equality filter (\code{var}, \code{op}, \code{value})
#' or, from 2.10.3, a closed language-2 predicate (\code{expr}, design
#' section 2.11) to a server-side omop.table. The predicate is data: it is
#' validated against the frozen plan-v2 predicate grammar and type-checked
#' against the frame's columns before any row is read, and evaluated with
#' three-valued logic (only rows where it is TRUE are kept). The publication
#' boundary validates the result's exact person lineage and final support. The
#' excluded rows stay private. Protected identifiers cannot be used as filter
#' columns.
#'
#' @param x A server-side omop.table data.frame.
#' @param var Character; an existing, non-protected column to filter on.
#' @param op Character; one of \code{"=="}, \code{"!="}, \code{"in"}, or
#'   \code{"not_in"}.
#' @param value Category value(s).
#' @param expr A JSON-encoded predicate tree of the plan-v2 grammar
#'   (\code{==}, \code{!=}, \code{<}, \code{<=}, \code{>}, \code{>=},
#'   \code{in}, \code{not_in}, \code{is_null}, \code{not_null},
#'   \code{between}, \code{and}, \code{or}, \code{not}) instead of
#'   \code{var}/\code{op}/\code{value}.
#' @return The filtered omop.table (re-assigned to the caller's symbol).
#' @export
omopFilterDS <- function(x, var = NULL, op = NULL, value = NULL, expr = NULL) {
  if (!.is_omop.table(x)) {
    stop("omopFilterDS: input must be a dsOMOP table (omop.table).",
         call. = FALSE)
  }
  .omopTablePseudonymization(x, caller = "omopFilterDS")
  if (!is.null(expr)) {
    if (!is.null(var) || !is.null(op) || !is.null(value)) {
      stop("omopFilterDS: give expr or var/op/value, not both.", call. = FALSE)
    }
    result <- .retagOmopTable(.omopFilterExpr(x, expr), x)
    return(.publishStandalone(result, caller = "omopFilterDS", already_tokenized = TRUE))
  }
  if (is.null(var) || is.null(op) || is.null(value)) {
    stop("omopFilterDS: give var, op and value (or expr).", call. = FALSE)
  }
  var <- .validateIdentifier(.ds_arg(var), "filter column")
  op <- .ds_arg(op)
  op <- match.arg(as.character(op), c("==", "!=", "in", "not_in"))
  value <- .ds_arg(value)
  .omopAuditLog("omopFilterDS", list(var = var, op = op))

  if (!var %in% names(x)) {
    stop("omopFilterDS: column '", var, "' not found.", call. = FALSE)
  }
  protected <- union(attr(x, "dsomop_protected"),
                     c(.PERSON_KEY_COLS(), .EPISODE_KEY_COLS()))
  if (var %in% protected) {
    stop("omopFilterDS: cannot filter on a protected/identifier column ('",
         var, "').", call. = FALSE)
  }

  if (op %in% c("==", "!=") &&
      length(unlist(value, use.names = FALSE)) != 1L) {
    stop("omopFilterDS: equality operators require one scalar value.",
         call. = FALSE)
  }
  if (op %in% c("in", "not_in") &&
      length(unlist(value, use.names = FALSE)) < 1L) {
    stop("omopFilterDS: in/not_in require at least one value.", call. = FALSE)
  }

  col <- x[[var]]
  # Coerce the comparison value to the column's type so a string-typed value
  # cannot silently coerce a numeric column to character (which would change
  # comparison semantics). Character/factor columns validate value length.
  value <- .omopCoerceFilterValue(col, value, var)

  keep <- switch(op,
    "=="     = col == value,
    "!="     = col != value,
    "in"     = col %in% value,
    "not_in" = !(col %in% value)
  )
  # NA comparisons are dropped (treated as non-matching), consistent with the
  # fail-closed "no hints" policy elsewhere in the disclosure layer.
  keep[is.na(keep) | is.na(col)] <- FALSE
  result <- x[keep, , drop = FALSE]
  rownames(result) <- NULL
  result <- .conceptRowsContracts(result, x, keep)

  result <- .retagOmopTable(result, x)
  .publishStandalone(result, caller = "omopFilterDS",
                     already_tokenized = TRUE)
}

#' Coerce/validate a filter value against the target column type
#'
#' @param col The column vector being filtered.
#' @param value The user-supplied comparison value(s).
#' @param var Column name (for error messages).
#' @return The value coerced to a type compatible with \code{col}.
#' @keywords internal
.omopCoerceFilterValue <- function(col, value, var) {
  if (is.numeric(col)) {
    out <- suppressWarnings(as.numeric(unlist(value, use.names = FALSE)))
    if (any(is.na(out)) && !all(is.na(unlist(value)))) {
      stop("omopFilterDS: value for numeric column '", var,
           "' is not numeric.", call. = FALSE)
    }
    return(out)
  }
  if (is.logical(col)) {
    return(as.logical(unlist(value, use.names = FALSE)))
  }
  # Character/factor: validate each value against the string-length limit.
  vals <- as.character(unlist(value, use.names = FALSE))
  vapply(vals, .validateString, character(1), USE.NAMES = FALSE)
}

#' Keep a subset of columns of an omop.table (Assign)
#'
#' @description
#' Projects a server-side omop.table to \code{cols} (intersected with the
#' frame's columns), always retaining the person/subject token so the result
#' stays a valid, joinable omop.table. Selecting columns never lowers the
#' person count; the gate is re-run only for uniformity with the other verbs.
#'
#' @param x A server-side omop.table data.frame.
#' @param cols Character vector of columns to keep.
#' @return The projected omop.table (re-assigned to the caller's symbol).
#' @export
omopSelectDS <- function(x, cols) {
  if (!.is_omop.table(x)) {
    stop("omopSelectDS: input must be a dsOMOP table (omop.table).",
         call. = FALSE)
  }
  .omopTablePseudonymization(x, caller = "omopSelectDS")
  cols <- as.character(.ds_arg(cols))
  for (c in cols) .validateIdentifier(c, "column")
  .omopAuditLog("omopSelectDS", list(cols = cols))

  # Always retain the person key so the projection remains a joinable,
  # gate-able omop.table.
  keep <- union(.omopPersonKeys(x), intersect(cols, names(x)))
  if (length(keep) == 0L) {
    stop("omopSelectDS: no requested column exists.", call. = FALSE)
  }
  result <- x[, keep, drop = FALSE]

  result <- .retagOmopTable(result, x)
  .publishStandalone(result, caller = "omopSelectDS",
                     already_tokenized = TRUE)
}

#' Row-bind two schema-identical omop.table frames (Assign)
#'
#' @description
#' Stacks two server-side omop.table frames that share an identical set of
#' column names, then re-gates the result on its DISTINCT person token count.
#' Because the gate counts distinct persons (not rows), binding a frame to
#' itself — or any duplicate-row inflation — cannot raise the count, so the
#' classic rbind-doubling bypass of a per-row count gate is defeated here.
#'
#' @param x,y Server-side omop.table data.frames with identical column names.
#' @return The row-bound omop.table (re-assigned to the caller's symbol).
#' @export
omopBindRowsDS <- function(x, y) {
  if (!.is_omop.table(x) || !.is_omop.table(y)) {
    stop("omopBindRowsDS: both inputs must be dsOMOP tables (omop.table).",
         call. = FALSE)
  }
  .assertOmopTablePseudonymization(x, y, caller = "omopBindRowsDS")
  .omopAuditLog("omopBindRowsDS", list(nx = nrow(x), ny = nrow(y)))

  # Safe simple option: require identical column NAMES (set-equal). Aligning
  # mismatched schemas would risk silently introducing NA columns that change
  # the person/identifier surface.
  if (!setequal(names(x), names(y))) {
    stop("omopBindRowsDS: inputs must have identical column names.",
         call. = FALSE)
  }
  # Both must carry the same person key so the bound frame has a single,
  # well-defined person token to gate on.
  if (!setequal(.omopPersonKeys(x), .omopPersonKeys(y))) {
    stop("omopBindRowsDS: inputs must share the same person key.",
         call. = FALSE)
  }
  # Align y's column order to x before binding.
  source_y <- y
  y <- y[, names(x), drop = FALSE]
  # Shared concept factors bind only with identical levels; rbind keeps their
  # codes but drops their classes, which row verbs require.
  shared <- c("dsomop_concept_factor", "dsomop_category_factor", "dsomop_date_factor", "dsomop_ordered_factor")
  concept_cols <- names(x)[vapply(names(x), function(col)
    inherits(x[[col]], shared) || inherits(y[[col]], shared), logical(1))]
  for (col in concept_cols) {
    if (!identical(class(x[[col]]), class(y[[col]])) || !identical(levels(x[[col]]), levels(y[[col]]))) {
      stop("omopBindRowsDS: concept column '", col, "' has different shared levels in the two ",
           "inputs; publish both from one plan.", call. = FALSE)
    }
  }
  result <- rbind(x, y)
  rownames(result) <- NULL
  for (col in concept_cols) class(result[[col]]) <- class(x[[col]])
  result <- .conceptBindContracts(result, x, source_y)

  result <- .retagOmopTable(result, x, source_y)
  .publishStandalone(result, caller = "omopBindRowsDS",
                     already_tokenized = TRUE)
}
