# Module: Unified Analysis Catalog
#
# A single backbone that unifies the three previously-divergent analysis
# surfaces — the curated QueryLibrary SQL templates, the pre-computed Achilles
# analytics, and the generic OHDSI result tables — behind ONE registry, ONE
# fail-closed run path, and ONE disclosure gate.
#
# Why this exists: each surface had its own listing function, its own run
# function, and (critically) its own divergent post-run disclosure pass:
#   * QueryLibrary  : .query_exec()       -> .suppressSmallCounts on declared
#                                            sensitive_fields + a person-count
#                                            heuristic + strict-mode reject.
#   * Achilles      : .achillesGetResults -> .suppressSmallCounts(count_value)
#                                            + .achillesPersonGate (record gate).
#   * OHDSI         : .ohdsiGetResults    -> .suppressSmallCounts(count_cols)
#                                            + .ohdsiPersonGate.
# The three gates implement the SAME per-patient invariant (a returned row must
# rest on >= nfilter persons; distributions must rest on >= nfilter_dist values;
# every count is small-cell suppressed then banded) by three different code
# paths. This module funnels all three through .omopAnalysisGate(), so the
# invariant lives in exactly one place.
#
# Live-compute ports: the Achilles catalog family no longer READS precomputed
# achilles_results rows — every "dsomop:achilles.<id>" entry now computes its
# metric live from the CDM (assembled from the pack_achilles_*.R registrars), and
# the OHDSI families compute live wherever a single-site CDM metric is definable
# (ohdsi_pack_*.R). The only catalog entries that still read a precomputed table
# are OHDSI results with no single-site live definition (fitted-model PLP, cross-
# site evidence-synthesis, and pure definition/settings reference tables).
#
# The catalog entry contract (see .omopAnalysisEntry) is deliberately uniform so
# a future plotting layer (6b) and additional compute kinds can be added without
# touching the run path or the gate.

# --- Entry contract ----------------------------------------------------------

#' Construct one analysis-catalog entry
#'
#' A catalog entry is the uniform description of a single runnable analysis,
#' regardless of which adapter produced it. Every field has a stable meaning so
#' the run path (\code{\link{.omopAnalysisRun}}) and the unified gate
#' (\code{\link{.omopAnalysisGate}}) can operate on any entry without knowing its
#' origin.
#'
#' @param name Character; the pack-prefixed stable id. Native entries are
#'   \code{"dsomop:<id>"} (e.g. \code{"dsomop:achilles.401"}).
#' @param description Character; human-readable description.
#' @param domain Character; OMOP-ish domain ("condition", "person", "general").
#' @param params List of parameter specs, each a list with \code{name},
#'   \code{type} (one of int|number|concept_id|concept_set|enum|date|bool),
#'   \code{required}, \code{default}, and optional \code{min}/\code{max}/
#'   \code{choices}.
#' @param compute List describing how to produce the result: \code{kind} is
#'   "sql", "r", or "sql+r"; \code{sql} is a template (kind "sql"); \code{fn} is
#'   a \code{function(handle, ctx, params)} returning a data.frame (kind "r").
#'   An unused \code{plot=NULL} slot is carried for the future plotting layer.
#' @param dependencies List with \code{tables} and \code{packages}; missing
#'   dependencies WARN (never fail) at registry-build time.
#' @param disclosure List describing the per-patient gate for this entry:
#'   \code{person_id_col}, \code{count_cols}, \code{unit} (person|record|dist),
#'   \code{min_max} (logical), and \code{gate} ("distinct_person").
#' @param scope List describing how scoping applies: \code{accepts_cohort},
#'   \code{accepts_tables}, \code{max_tables}.
#' @param mode Character; "aggregate" (default) or "assign" (QueryLibrary
#'   loaders). Only "aggregate" entries may run through the aggregate run path.
#' @param meta Optional named list of adapter-private state the gate/run path
#'   needs (e.g. an Achilles gate spec, an OHDSI tool id, a query id).
#' @return A named list with class \code{omop_analysis_entry}.
#' @keywords internal
.omopAnalysisEntry <- function(name, description, domain, params, compute,
                               dependencies, disclosure, scope,
                               mode = "aggregate", meta = list()) {
  entry <- list(
    name         = name,
    description  = description %||% "",
    domain       = domain %||% "general",
    params       = params %||% list(),
    compute      = compute,
    dependencies = dependencies %||% list(tables = character(0),
                                          packages = character(0)),
    disclosure   = disclosure,
    scope        = scope,
    mode         = mode %||% "aggregate",
    meta         = meta %||% list()
  )
  # Carry an (unused) plot slot for the future plotting layer (6b) without
  # forcing every adapter to set it.
  if (is.null(entry$compute$plot)) entry$compute$plot <- NULL
  class(entry) <- c("omop_analysis_entry", "list")
  entry
}

#' Default scope spec for an entry
#'
#' \code{requires_cohort} marks an entry whose result is only meaningful over a
#' scoped population (the cohort IS the analysis population, e.g. the native
#' diagnostics) so the run path raises a clear error when it is run un-scoped,
#' rather than letting the entry's \code{compute$fn} silently return an empty
#' (gate-safe) frame. Cohort-OPTIONAL entries (SQL templates, the demo entry)
#' leave it \code{FALSE} and run cohort-wide when un-scoped.
#'
#' @param accepts_cohort Logical; whether cohort-reference scoping is supported.
#' @param accepts_tables Logical; whether workspace-table scoping is supported.
#' @param max_tables Integer; maximum number of workspace tables in the scope.
#' @param requires_cohort Logical; whether an explicit cohort scope is required.
#' @keywords internal
.omopAnalysisScope <- function(accepts_cohort = TRUE, accepts_tables = TRUE,
                               max_tables = 2L, requires_cohort = FALSE) {
  list(accepts_cohort  = isTRUE(accepts_cohort),
       accepts_tables  = isTRUE(accepts_tables),
       max_tables      = as.integer(max_tables),
       requires_cohort = isTRUE(requires_cohort))
}

#' Default disclosure spec for an entry
#'
#' @param unit Character; disclosure unit (person, record, or distribution).
#' @param count_cols Character vector of count-valued result columns.
#' @param person_id_col Character; person identifier column, or NULL.
#' @param dist_count_col Character vector; for distribution outputs, every
#'   count-basis column that must clear \code{nfilter.dist}.
#' @param min_max Logical; whether minimum/maximum outputs require protection.
#' @param gate Character; disclosure-gate strategy.
#' @keywords internal
.omopAnalysisDisclosure <- function(unit = "person", count_cols = character(0),
                                    person_id_col = NULL,
                                    dist_count_col = NULL, min_max = FALSE,
                                    gate = "distinct_person") {
  list(person_id_col = person_id_col,
       count_cols    = count_cols %||% character(0),
       dist_count_col = dist_count_col,
       unit          = unit,
       min_max       = isTRUE(min_max),
       gate          = gate)
}

# --- Pack-facing constructors (re-exported) ----------------------------------
#
# A third-party analysis pack (see .omopAnalysisPackEntries) cannot reach the
# dotted internals, so these thin wrappers re-export the constructors the native
# adapters use. A pack's registrar builds entries with
# omopAnalysisEntry()/omopAnalysisScope()/omopAnalysisDisclosure() and returns
# them as a named list. Discovery then requires meta$output_contract, replaces
# privileged adapter metadata, and sends raw and final outputs through the
# external-pack firewall in addition to the ONE statistical gate.

#' Construct an analysis-catalog entry (for third-party analysis packs)
#'
#' Public re-export of the internal entry constructor for packages contributing
#' analyses via \code{Config/dsOMOP/AnalysisCollection}. See
#' \code{\link{.omopAnalysisEntry}} for the field contract. The returned entry's
#' \code{meta$output_contract} must contain \code{version = 1}, a positive
#' \code{max_rows}, and a named \code{columns} list. Each column declares one
#' semantic role (count, metric, ratio, concept_id, closed category/date_band,
#' logical, relative_day/duration, or assign-only person_key/measure). Aggregate
#' metrics declare count \code{basis}; ratios declare count
#' \code{numerator}/\code{denominator}; categories declare closed
#' \code{levels}. Raw and final outputs are checked against this contract and
#' the package cannot select a privileged native gate adapter.
#'
#' @inheritParams .omopAnalysisEntry
#' @return A \code{omop_analysis_entry} object.
#' @export
omopAnalysisEntry <- function(name, description, domain, params, compute,
                              dependencies, disclosure, scope,
                              mode = "aggregate", meta = list()) {
  .omopAnalysisEntry(name = name, description = description, domain = domain,
                     params = params, compute = compute,
                     dependencies = dependencies, disclosure = disclosure,
                     scope = scope, mode = mode, meta = meta)
}

#' Build a scope spec for a pack analysis entry
#'
#' Public re-export of \code{\link{.omopAnalysisScope}}. Set
#' \code{max_tables = 2L} for a two-population entry (overlap / SMD /
#' covariate-balance) so the run path resolves \code{scope} into two
#' independently re-gated cohorts. Set \code{requires_cohort = TRUE} for an entry
#' that is only meaningful over a scoped population, so an un-scoped run fails
#' with a clear error instead of returning an empty frame.
#'
#' @inheritParams .omopAnalysisScope
#' @return A scope spec list.
#' @export
omopAnalysisScope <- function(accepts_cohort = TRUE, accepts_tables = TRUE,
                              max_tables = 2L, requires_cohort = FALSE) {
  .omopAnalysisScope(accepts_cohort = accepts_cohort,
                     accepts_tables = accepts_tables, max_tables = max_tables,
                     requires_cohort = requires_cohort)
}

#' Build a disclosure spec for a pack analysis entry
#'
#' Public re-export of \code{\link{.omopAnalysisDisclosure}}. The \code{unit}
#' (person/record/dist) selects which branch of the single gate applies to the
#' entry's result.
#'
#' @inheritParams .omopAnalysisDisclosure
#' @return A disclosure spec list.
#' @export
omopAnalysisDisclosure <- function(unit = "person", count_cols = character(0),
                                   person_id_col = NULL,
                                   dist_count_col = NULL, min_max = FALSE,
                                   gate = "distinct_person") {
  .omopAnalysisDisclosure(unit = unit, count_cols = count_cols,
                          person_id_col = person_id_col,
                          dist_count_col = dist_count_col, min_max = min_max,
                          gate = gate)
}

#' Reconcile a derived ratio over banded counts (for pack analysis entries)
#'
#' Public re-export of \code{\link{.omopAnalysisReconcileRatio}} for record-unit
#' pack \code{compute$fn}s that return a rate/percentage: recomputes it from the
#' BANDED numerator+denominator (or NAs it when either is suppressed) so a raw
#' ratio over banded counts is never released.
#'
#' @inheritParams .omopAnalysisReconcileRatio
#' @return \code{df} with banded counts and a reconciled (or NA) ratio column.
#' @export
omopAnalysisReconcileRatio <- function(df, numerator_col, denominator_col,
                                       ratio_col, scale = 1) {
  .omopAnalysisReconcileRatio(df = df, numerator_col = numerator_col,
                              denominator_col = denominator_col,
                              ratio_col = ratio_col, scale = scale)
}

# --- Param typing ------------------------------------------------------------

#' Map a QueryLibrary inferred parameter type to a catalog param type
#'
#' The QueryLibrary infers only "integer"/"numeric"/"unknown" from the template
#' example value (\code{\link{.inferParamType}}). Catalog params use a richer
#' vocabulary; we narrow integer->int, numeric->number, and treat unknown
#' (which the sanitizer still forces to be numeric) as "int" so the param is
#' typed consistently with how it is sanitized.
#'
#' @param inferred Character from \code{\link{.inferParamType}}.
#' @return Character catalog param type.
#' @keywords internal
.omopAnalysisParamType <- function(inferred) {
  switch(inferred,
    integer = "int",
    numeric = "number",
    "int"
  )
}

#' Build catalog param specs from a QueryLibrary inputs table
#'
#' One spec per row of the template's parsed inputs data.frame. Type is inferred
#' via \code{\link{.inferParamType}} (the same source the sanitizer trusts);
#' \code{required} comes from the Mandatory column; \code{default} from the
#' Example column.
#'
#' @param inputs_df Data frame; parsed template inputs (may be NULL/empty).
#' @return List of param specs.
#' @keywords internal
.omopAnalysisParamsFromInputs <- function(inputs_df) {
  if (is.null(inputs_df) || !is.data.frame(inputs_df) || nrow(inputs_df) == 0) {
    return(list())
  }
  param_col <- intersect(c("parameter", "param", "name"), names(inputs_df))
  example_col <- intersect(c("example", "default"), names(inputs_df))
  mand_col <- intersect(c("mandatory", "required"), names(inputs_df))
  if (length(param_col) == 0) return(list())

  specs <- list()
  for (i in seq_len(nrow(inputs_df))) {
    pname <- trimws(as.character(inputs_df[[param_col[1]]][i]))
    if (is.na(pname) || nchar(pname) == 0) next
    default_val <- if (length(example_col) > 0) {
      trimws(as.character(inputs_df[[example_col[1]]][i]))
    } else ""
    if (is.na(default_val) || nchar(default_val) == 0) default_val <- NULL
    required <- FALSE
    if (length(mand_col) > 0) {
      m <- tolower(trimws(as.character(inputs_df[[mand_col[1]]][i])))
      required <- m %in% c("yes", "true", "y", "1", "required")
    }
    specs[[length(specs) + 1L]] <- list(
      name     = pname,
      type     = .omopAnalysisParamType(.inferParamType(pname, inputs_df)),
      required = required,
      default  = default_val
    )
  }
  specs
}

# --- Adapter 1: QueryLibrary -------------------------------------------------

#' Infer table dependencies from QueryLibrary schema placeholders
#'
#' @param sql Character SQL template.
#' @return Lower-case table names in first-occurrence order.
#' @keywords internal
.omopQueryTableDependencies <- function(sql) {
  if (is.null(sql) || length(sql) != 1L || is.na(sql)) return(character(0))
  matches <- regmatches(
    sql,
    gregexpr("@(cdm|vocab|results)\\.[A-Za-z_][A-Za-z0-9_]*", sql,
             ignore.case = TRUE, perl = TRUE)
  )[[1]]
  if (length(matches) == 0L) return(character(0))
  unique(tolower(sub("^@(cdm|vocab|results)\\.", "", matches,
                     ignore.case = TRUE, perl = TRUE)))
}

#' Infer the disclosure contract for a QueryLibrary distribution query
#'
#' Curated SQL that returns AVG/SD/quantiles/min/max is a distribution even when
#' it also returns n_persons. Longitudinal OMOP rows are not independent people,
#' so the disclosure basis includes both the number of contributing values or
#' records and the distinct-person count whenever both are declared. A large
#' number of repeated records from a few people must never satisfy
#' \code{nfilter_dist} by itself.
#'
#' @param query Parsed QueryLibrary entry.
#' @param count_cols Declared sensitive count columns.
#' @return List with is_dist, count_col, summary_cols, and extreme_cols.
#' @keywords internal
.omopQueryDistributionSpec <- function(query, count_cols) {
  sql <- query$sql %||% ""
  is_dist <- grepl(
    paste0("\\b(avg|average|mean|stddev(_pop|_samp)?|stdev|sd|variance|",
           "var_pop|var_samp|median|percentile(_cont|_disc)?|min|max)\\s*\\("),
    sql, ignore.case = TRUE, perl = TRUE
  )
  if (!is_dist) {
    return(list(is_dist = FALSE, count_col = NULL,
                summary_cols = character(0), extreme_cols = character(0)))
  }

  outputs <- query$outputs
  fields <- descriptions <- character(0)
  if (is.data.frame(outputs) && nrow(outputs) > 0L) {
    field_col <- intersect(c("field", "column", "name"), names(outputs))
    desc_col <- intersect(c("description", "notes"), names(outputs))
    if (length(field_col) > 0L) {
      fields <- as.character(outputs[[field_col[1]]])
      descriptions <- if (length(desc_col) > 0L) {
        as.character(outputs[[desc_col[1]]])
      } else {
        rep("", length(fields))
      }
    }
  }

  stat_name <- grepl(
    "(^|_)(avg|average|mean|sd|std|stdev|stddev|median|p[0-9]{1,3})(_|$)",
    fields, ignore.case = TRUE, perl = TRUE
  ) | grepl("^(avg|average|mean|sd|std|stdev|stddev|median|p[0-9]{1,3})[A-Z]",
            fields, perl = TRUE)
  stat_desc <- grepl(
    "mean|average|standard deviation|median|percentile|quantile|variance",
    descriptions, ignore.case = TRUE
  )
  extreme_name <- grepl("(^|_)(min|max)(_|$)", fields,
                        ignore.case = TRUE, perl = TRUE) |
    grepl("^(min|max)[A-Z]|[a-z0-9](Min|Max)$", fields, perl = TRUE)
  extreme_desc <- grepl("\\b(minimum|maximum)\\b", descriptions,
                        ignore.case = TRUE, perl = TRUE)

  count_lookup <- stats::setNames(count_cols, tolower(count_cols))
  value_order <- c("n_values", "n_records", "count_value", "countvalue")
  person_order <- c("n_persons", "num_persons", "n_total", "n")
  value_key <- intersect(value_order, names(count_lookup))
  person_key <- intersect(person_order, names(count_lookup))
  count_col <- unique(c(
    if (length(value_key) > 0L) unname(count_lookup[[value_key[1]]]),
    if (length(person_key) > 0L) unname(count_lookup[[person_key[1]]])
  ))
  if (length(count_col) == 0L) count_col <- NULL

  list(
    is_dist = TRUE,
    count_col = count_col,
    summary_cols = fields[(stat_name | stat_desc) & !(extreme_name | extreme_desc)],
    extreme_cols = fields[extreme_name | extreme_desc]
  )
}

#' Return the SQL dialects a curated query can execute on
#'
#' QueryLibrary templates predate a single canonical SqlRender source and use a
#' small mixture of ANSI/PostgreSQL constructs.  Until every template is moved
#' to an OHDSI SqlRender contract, advertise only dialects whose semantics are
#' known for the constructs present.  This is deliberately conservative: an
#' omitted query is preferable to listing an analysis that fails or, worse,
#' computes a date duration with backend-specific coercion semantics.
#'
#' @param sql Curated query SQL.
#' @return Character vector of target dialect names.
#' @keywords internal
.omopQuerySupportedDialects <- function(sql) {
  dialects <- c("postgresql", "sql server", "oracle", "redshift",
                "bigquery", "snowflake", "spark", "sqlite", "duckdb",
                "mysql")
  if (!is.character(sql) || length(sql) != 1L || is.na(sql)) {
    return(character(0))
  }
  if (grepl("\\bEXTRACT\\s*\\(", sql, ignore.case = TRUE, perl = TRUE)) {
    dialects <- setdiff(dialects, c("sqlite", "sql server"))
  }
  if (grepl("\\bSTDDEV\\s*\\(", sql, ignore.case = TRUE, perl = TRUE)) {
    dialects <- setdiff(dialects, c("sqlite", "sql server"))
  }
  if (grepl("\\bLIMIT\\s+(?:@[A-Za-z_][A-Za-z0-9_]*|[0-9]+)\\b",
            sql, ignore.case = TRUE, perl = TRUE)) {
    dialects <- setdiff(dialects, c("sql server", "oracle"))
  }
  date_column <- paste0(
    "(?:[A-Za-z_][A-Za-z0-9_]*\\.)?",
    "[A-Za-z_][A-Za-z0-9_]*(?:_date|_datetime)"
  )
  if (grepl(paste0(date_column, "\\s*-\\s*", date_column), sql,
            ignore.case = TRUE, perl = TRUE)) {
    # These engines require a dedicated date-difference function. Plain
    # subtraction is either rejected or coerces ISO strings/numbers wrongly.
    dialects <- setdiff(dialects, c("sqlite", "bigquery", "spark", "mysql"))
  }
  dialects
}

#' Emit catalog entries for the curated QueryLibrary templates
#'
#' One \code{kind="sql"} entry per allowlist-eligible template. Reuses the
#' existing QueryLibrary loading, allowlist, and strict-mode policy verbatim:
#' templates absent from the allowlist are skipped in strict mode, and BLOCKED
#' templates are never emitted. The entry's \code{compute$sql} is the raw
#' template (schema + \code{@param} placeholders intact); the run path renders
#' and sanitizes it exactly as \code{\link{.query_exec}} does.
#'
#' Disclosure: \code{count_cols} are the template's declared sensitive fields;
#' \code{unit} is "person" when a person-count column is identifiable among them
#' (or via the conventional person-column names \code{.query_exec} gates on),
#' else "record". \code{person_id_col} is the conventional person-count column
#' name when present, so the record-unit branch of the gate has a declared
#' sibling count to gate on.
#'
#' @param handle CDM handle. Its target dialect filters incompatible templates.
#' @return List of \code{omop_analysis_entry} objects keyed by entry name.
#' @keywords internal
.omopAnalysisQueryEntries <- function(handle) {
  queries <- .ql_load_queries()
  allowlist <- .ql_load_allowlist()
  strict <- isTRUE(.omopDisclosureSettings()$query_strict)
  dialect <- tolower(handle$target_dialect %||% "")
  reviewed <- .dsomopToolsReviewedQueries()
  tools_mode <- .dsomopToolsMode()

  entries <- list()
  for (qid in names(queries)) {
    q <- queries[[qid]]
    safe_top_n <- .qlStripRawTopN(q$sql)
    query_sql <- safe_top_n$sql
    al <- allowlist[[qid]]
    if (strict && is.null(al)) next
    # Distribution templates are answered by reviewed, server-owned
    # replacements (see tools_auto.R) instead of their raw SQL.
    if (!is.null(reviewed[[qid]])) {
      entries[[paste0("dsomop:", qid)]] <- .dsomopToolsAutoEntry(
        qid, q, reviewed[[qid]], tools_mode
      )
      next
    }

    safety <- if (!is.null(al)) al else .ql_classify(q$sql, q$mode)
    safety <- .ql_effective_safety(q, safety)
    safety_class <- safety$class %||% safety[["class"]]
    if (identical(safety_class, "BLOCKED")) next
    supported_dialects <- .omopQuerySupportedDialects(query_sql)
    if (!dialect %in% supported_dialects) next

    # Sensitive count columns: declared by the template (preferred), else
    # auto-detected by the static classifier — the same fields .query_exec
    # suppresses.
    count_cols <- q$sensitive_fields
    if (length(count_cols) == 0) {
      count_cols <- .ql_classify(q$sql, q$mode)$sensitive_fields_detected
    }

    # Person basis: the conventional person-count column .query_exec gates on.
    person_pat <- "(^|_)(n_persons|num_persons|n_total|n_deaths|person_id)$"
    person_col <- grep(person_pat, count_cols, ignore.case = TRUE, value = TRUE)
    person_col <- if (length(person_col) > 0) person_col[[1]] else NULL
    dist_spec <- .omopQueryDistributionSpec(q, count_cols)
    unit <- if (isTRUE(dist_spec$is_dist)) {
      "dist"
    } else if (!is.null(person_col)) {
      "person"
    } else {
      "record"
    }

    mode <- tolower(q$mode %||% "aggregate")

    # A template is cohort/table-scopable ONLY if its author placed a
    # person-level @cohort hook in the SQL AND declared the person column that
    # hook filters on. Anything else is honestly non-scopable: scoping it would
    # require wrapping aggregated output (which has no person_id), so we never
    # claim a capability we cannot honour. See .omopAnalysisInjectCohort.
    scope_col <- q$scope_column
    scopable <- !is.null(scope_col) && nzchar(scope_col) &&
      grepl("@cohort\\b", query_sql)

    name <- paste0("dsomop:", qid)
    query_disclosure <- .omopAnalysisDisclosure(
      unit = if (identical(mode, "assign")) "person" else unit,
      count_cols = count_cols,
      person_id_col = person_col,
      min_max = isTRUE(dist_spec$is_dist)
    )
    query_disclosure$dist_count_col <- dist_spec$count_col
    query_disclosure$summary_cols <- dist_spec$summary_cols
    query_disclosure$extreme_cols <- dist_spec$extreme_cols
    entries[[name]] <- .omopAnalysisEntry(
      name        = name,
      description = q$description,
      domain      = tolower(q$group %||% "general"),
      params      = .omopAnalysisParamsFromInputs(q$inputs),
      compute     = list(kind = "sql", sql = query_sql, fn = NULL),
      dependencies = list(
        tables = .omopQueryTableDependencies(query_sql),
        packages = character(0)
      ),
      disclosure  = query_disclosure,
      scope = .omopAnalysisScope(accepts_cohort = scopable,
                                 accepts_tables = scopable,
                                 max_tables = if (scopable) 2L else 0L),
      mode  = if (identical(mode, "assign")) "assign" else "aggregate",
      meta  = list(adapter = "query", query_id = qid,
                   inputs_df = q$inputs, strict = strict,
                   output_fields = as.character(q$outputs$field),
                   scope_column = scope_col,
                   post_gate_top_n = safe_top_n$post_gate_top_n,
                   cdm_version = q$cdm_version,
                   supported_dialects = supported_dialects,
                   target_dialect = dialect)
    )
  }
  entries
}

# --- Adapter 2: Achilles (live-computing native ports) -----------------------

#' Emit catalog entries for the Achilles analyses (all live-computing)
#'
#' One entry per legacy Achilles analysis id, named \code{"dsomop:achilles.<id>"},
#' but every entry now COMPUTES its metric LIVE from the CDM rather than reading a
#' precomputed \code{achilles_results}/\code{achilles_results_dist} row. The
#' read-precomputed catalog compute path (the old wrappers around
#' \code{.achillesGetResults}/\code{.achillesGetDistributions}) has been removed:
#' the entire family is now assembled by aggregating the per-group live registrars
#' in the \code{pack_achilles_*.R} files. Each registrar returns its entries keyed
#' by the SAME stable id, so existing references keep resolving — only the compute
#' changed (read-results -> live-compute, scopable, disclosure-safe through the
#' single \code{\link{.omopAnalysisGate}}).
#'
#' The standalone Achilles results API (\code{omopAchillesResultsDS} /
#' \code{omopAchillesDistributionDS} and their \code{.achilles*} backends) is a
#' SEPARATE feature for reading a site's own precomputed Achilles tables and is
#' untouched by this catalog change.
#'
#' The five groups cover disjoint id sets whose union is exactly the legacy
#' Achilles catalog, so concatenation needs no overlay/dedup:
#' \itemize{
#'   \item ACH-A person-domain counts (1/2/3/4/5/10/12 + 2000..2003) —
#'     \code{pack_achilles_person.R};
#'   \item ACH-B/ACH-C observation-period counts (101/102/108/109/113) +
#'     distributions (103..107) — \code{pack_achilles_obsperiod.R};
#'   \item ACH-D persons-with->=1 / by-month / by-year + death (person-unit) —
#'     \code{pack_achilles_counts.R};
#'   \item ACH-E record counts (x01/xx20/505/1818, record-unit) —
#'     \code{pack_achilles_records.R};
#'   \item ACH-F/ACH-G/ACH-H distinct-concepts-per-person + age + drug-field
#'     distributions (dist-unit) — \code{pack_achilles_dist.R}.
#' }
#'
#' @param handle CDM handle (passed to each registrar; no DB I/O at build time).
#' @return List of \code{omop_analysis_entry} objects keyed by entry name.
#' @keywords internal
.omopAnalysisAchillesEntries <- function(handle) {
  existing <- c(
    .omopAchillesPersonEntries(handle),
    .omopAchillesObsPeriodEntries(handle),
    .omopAchillesConceptCountEntries(handle),
    .omopAchillesRecordCountEntries(handle),
    .omopAchillesDistEntries(handle)
  )
  c(existing, .omopAchillesCompleteEntries(handle, existing))
}

# --- Adapter 3: OHDSI result tables ------------------------------------------

#' Emit catalog entries for the generic OHDSI result tables
#'
#' One entry per (tool, table) pair in \code{\link{.ohdsi_tool_registry}}, named
#' \code{"dsomop:ohdsi.<tool>.<table>"}. \code{count_cols} and the person basis
#' come from the registry entry verbatim (so they stay in sync with the registry
#' the rest of the OHDSI path uses), and the entry carries the tool id in
#' \code{meta} so the unified gate can delegate to \code{\link{.ohdsiPersonGate}}.
#' Compute is \code{kind="r"} wrapping \code{\link{.ohdsiGetResults}} for the one
#' table. Its disclosure unit and exact output/count columns come from the
#' reviewed per-table contract. Registered tables without a public contract are
#' omitted in strict mode; non-strict mode labels them \code{unit="admin"} and
#' is an administrator/development surface, not a disclosure-safe release.
#'
#' Pre-computed result tables have no per-row person key, so the entry's scope
#' rejects cohort/table scoping (enforced in the run path).
#'
#' @param handle CDM handle (signature parity; not queried at build time).
#' @return List of \code{omop_analysis_entry} objects keyed by entry name.
#' @keywords internal
.omopAnalysisOhdsiEntries <- function(handle) {
  registry <- .ohdsi_tool_registry()
  strict <- isTRUE(.omopDisclosureSettings()$query_strict)

  entries <- list()
  for (tid in names(registry)) {
    tool <- registry[[tid]]
    for (tbl in tool$table_names) {
      contract <- tool$contracts[[tbl]]
      if (strict && !identical(contract$release, "public")) next
      name <- paste0("dsomop:ohdsi.", tid, ".", tbl)
      entries[[name]] <- .omopAnalysisEntry(
        name        = name,
        description = paste0(tool$tool_name, " result table: ", tbl),
        domain      = "general",
        params      = list(),
        compute     = list(
          kind = "r", sql = NULL,
          fn = function(handle, ctx, params) {
            .ohdsiGetResults(handle, ctx$table_name, tool_id = ctx$tool_id)
          }
        ),
        dependencies = list(tables = tbl, packages = character(0)),
        disclosure = .omopAnalysisDisclosure(
          unit = contract$unit,
          count_cols = if (identical(contract$release, "public")) {
            contract$count_columns
          } else {
            tool$count_columns %||% character(0)
          }
        ),
        scope = .omopAnalysisScope(accepts_cohort = FALSE,
                                   accepts_tables = FALSE, max_tables = 0L),
        mode  = "aggregate",
        meta  = list(adapter = "ohdsi", tool_id = tid, table_name = tbl,
                     person_columns = contract$person_columns %||% character(0),
                     release = contract$release, precomputed = TRUE)
      )
    }
  }

  # Native live-compute ports OVERLAY the precomputed entries by id: each ported
  # group returns entries keyed by the SAME "dsomop:ohdsi.<tool>.<table>" so it
  # replaces the read-results version above with one that COMPUTES the metric live
  # from the CDM (this is the single aggregation point; the L2834 c(...) list
  # stays as-is). Per-group registrars live in their own ohdsi_pack_*.R files
  # (groups port in parallel with no shared-file contention); further groups
  # overlay here as they are ported (id sets are disjoint, so overlay order is
  # immaterial).
  # OHDSI-B1 (result tables whose metric a canonical native diagnostic already
  # computes live -> thin delegates) lives in ohdsi_pack_aliases.R.
  alias_live <- .ohdsiPackAliasEntries(handle)
  entries[names(alias_live)] <- alias_live
  # OHDSI-B2 (CohortDiagnostics cohort_count / temporal prevalence + dist /
  # time_series / included_source_concepts + Characterization c_cohort_counts)
  # lives in ohdsi_pack_cohortdx.R. It overlays the precomputed registry ids with
  # live-compute versions AND adds the new canonical natives (dsomop:cohortdx.*)
  # those registry ids alias.
  cohortdx_live <- .ohdsiPackCohortDxEntries(handle)
  entries[names(cohortdx_live)] <- cohortdx_live
  # OHDSI-B2-cohortmethod (CohortMethod cm_attrition + cm_result substrate+MDRR +
  # cm_diagnostics_summary scalar study-quality metrics) lives in
  # ohdsi_pack_cohortmethod.R. It overlays the precomputed cohort_method registry
  # ids with live-compute versions (the read-precomputed cm_result / cm_attrition /
  # cm_diagnostics_summary path is now dead for these three ids); the new canonical
  # short ids dsomop:cm.attrition / dsomop:cm.mdrr / dsomop:cm.diagnostics_summary
  # are registered in .omopAnalysisDiagnosticEntries (which owns the dsomop:cm.*
  # family).
  cohortmethod_live <- .ohdsiPackCohortMethodEntries(handle)
  entries[names(cohortmethod_live)] <- cohortmethod_live
  # OHDSI-B2-characterization-new (Characterization c_dechallenge_rechallenge ->
  # live attempt/success person counts + reconciled percentages) lives in
  # ohdsi_pack_characterization.R. It overlays the precomputed registry id with a
  # live-compute alias of the new canonical dsomop:char.dechallenge_rechallenge
  # (registered in .omopAnalysisDiagnosticEntries, which owns the dsomop:char.*
  # family); the read-precomputed c_dechallenge_rechallenge path is now dead.
  characterization_live <- .ohdsiPackCharacterizationEntries(handle)
  entries[names(characterization_live)] <- characterization_live
  # OHDSI-B2-plp (plp_attrition -> live population-construction attrition; a thin
  # delegate to the new canonical dsomop:plp.attrition registered in
  # .omopAnalysisDiagnosticEntries). The other plp_* tables need a fitted-model
  # predicted-risk column the federation cannot produce and stay on the legacy
  # read-precomputed adapter (untouched), so this overlays ONLY plp_attrition.
  plp_live <- .ohdsiPackPlpEntries(handle)
  entries[names(plp_live)] <- plp_live
  # OHDSI-B2-treatmentpatterns-new (the TreatmentPatterns treatment-sequence
  # pathways / percentage-treated / era-duration analyses) lives in
  # ohdsi_pack_treatmentpatterns.R. TreatmentPatterns has no precomputed registry
  # result table, so these are NEW canonical natives (dsomop:txpath.*) the overlay
  # simply ADDS (their ids are disjoint from the precomputed registry ids).
  txpath_live <- .ohdsiPackTreatmentPatternsEntries(handle)
  entries[names(txpath_live)] <- txpath_live
  # OHDSI-B2-sccs-new (SelfControlledCaseSeries sccs_attrition / sccs_result /
  # sccs_covariate_result / sccs_diagnostics_summary -> live descriptive substrate)
  # lives in ohdsi_pack_sccs.R. It overlays the precomputed sccs registry ids with
  # live-compute aliases (the read-precomputed sccs_* path -- which returned the
  # FITTED Poisson IRR + CI -- is now dead for these ids) AND adds the new canonical
  # natives (dsomop:sccs.*) those aliases delegate to.
  sccs_live <- .ohdsiPackSccsEntries(handle)
  entries[names(sccs_live)] <- sccs_live
  # OHDSI-B2-evidence-synthesis (the cross-database meta-analysis result tables
  # es_cm_result / es_sccs_result / es_cm_diagnostics_summary /
  # es_sccs_diagnostics_summary) lives in ohdsi_pack_evidence_synthesis.R. A
  # single site cannot compute a POOLED cross-site estimate, so each id is
  # overlaid with a live delegate onto the per-site PLR port whose log-estimate +
  # SE the CLIENT meta-analyzes (dsOMOPClient::ds.omop.meta.effect_estimate); the
  # read-precomputed es_* path is now dead for these ids.
  es_live <- .ohdsiPackEvidenceSynthesisEntries(handle)
  entries[names(es_live)] <- es_live
  entries
}

# --- Adapter 4 (native reference): r-in-session aggregates -------------------

#' Emit native r-in-session reference analyses
#'
#' A minimal, ALWAYS-present \code{kind="r"} entry that exercises the
#' r-in-session scoped path end-to-end: it computes its aggregate over the
#' SCOPED cohort using OUR connection and gated SQL, and returns it through the
#' ONE gate — the template every natively re-implemented OHDSI aggregate
#' (FeatureExtraction-style covariate counts, etc.) follows, with no dependency
#' on those packages being installed.
#'
#' \code{"dsomop:demo.person_count_by_gender"}: distinct-person counts by gender
#' over the scoped cohort (cohort-wide when no scope). It honours the
#' \code{compute$fn} contract documented in \code{\link{.omopAnalysisRun}}:
#' joins \code{ctx$scoped_cohort} on \code{subject_id} when non-NULL, calls
#' \code{\link{.assertMinPersons}} on the scoped+filtered population BEFORE
#' materialising, and returns an aggregate-only frame (no person key). Gender is
#' translated to its concept name (translation default ON). \code{unit="person"}
#' so the gate small-cell-suppresses and bands the returned counts.
#'
#' @param handle CDM handle (signature parity; not queried at build time).
#' @return List with the single reference \code{omop_analysis_entry}.
#' @keywords internal
.omopAnalysisDemoEntries <- function(handle) {
  name <- "dsomop:demo.person_count_by_gender"
  fn <- function(handle, ctx, params) {
    person <- .qualifyTable(handle, "person")
    concept <- .qualifyTable(handle, "concept",
                             handle$vocab_schema %||% handle$cdm_schema)

    # Restrict to the scoped cohort with an INNER JOIN on subject_id (the cohort
    # keys its person on subject_id); cohort-wide when no scope was supplied.
    join_clause <- ""
    if (!is.null(ctx$scoped_cohort)) {
      cohort <- .validateIdentifier(ctx$scoped_cohort, "cohort")
      join_clause <- paste0(" INNER JOIN ", cohort,
                            " coh ON coh.subject_id = p.person_id")
    }

    # Gate the scoped+filtered population BEFORE pulling any rows into R.
    count_sql <- .sql_translate(
      paste0("SELECT COUNT(DISTINCT p.person_id) AS n FROM ", person, " p",
             join_clause),
      handle$target_dialect)
    .assertMinPersons(handle = handle, sql = count_sql)

    sql <- .sql_translate(
      paste0("SELECT p.gender_concept_id, c.concept_name AS gender_name, ",
             "COUNT(DISTINCT p.person_id) AS n_persons FROM ", person, " p",
             join_clause,
             " LEFT JOIN ", concept,
             " c ON c.concept_id = p.gender_concept_id",
             " GROUP BY p.gender_concept_id, c.concept_name",
             " ORDER BY p.gender_concept_id"),
      handle$target_dialect)
    .executeQuery(handle, sql)
  }

  list(`dsomop:demo.person_count_by_gender` = .omopAnalysisEntry(
    name        = name,
    description = "Distinct-person counts by gender over the scoped cohort.",
    domain      = "person",
    params      = list(),
    compute     = list(kind = "r", sql = NULL, fn = fn),
    dependencies = list(tables = c("person", "concept"),
                        packages = character(0)),
    disclosure  = .omopAnalysisDisclosure(unit = "person",
                                          count_cols = "n_persons"),
    scope = .omopAnalysisScope(accepts_cohort = TRUE, accepts_tables = TRUE,
                               max_tables = 1L),
    mode  = "aggregate",
    meta  = list(adapter = "demo", accepts_cohort = TRUE)
  ))
}

# --- Adapter 5 (native): re-implemented OHDSI diagnostics --------------------
#
# Native re-implementations of OHDSI/HADES diagnostics (CohortIncidence,
# CohortDiagnostics, Characterization, CohortMethod) as kind="r" catalog entries.
# We do NOT depend on those packages: each entry computes its aggregate over OUR
# connection with gated SQL, restricted to the SCOPED cohort (the cohort IS the
# analysis population), and returns an aggregate-only frame that the ONE gate
# (.omopAnalysisGate) small-cell-suppresses + bands. The cohort temp table the
# run path hands the fn via ctx$scoped_cohort always carries subject_id +
# cohort_start_date (see .cohortMaterialize / .cohortFromTokenFrame), so
# index-date-relative computations (incidence, time-to-event, follow-up,
# visit-context) are expressible against the scope. cohort_end_date is present on
# the canonical OMOP cohort table and the observation-period-backed token-frame
# cohorts, but a cohort materialised from a source table without an _end_date
# column (measurement/observation) has only the index date; the TAR-based
# diagnostics resolve the end column via .omopCohortEndDateCol and fall back to
# cohort_start_date there (a single-day window) rather than emit broken SQL.

#' Dialect-aware whole-day difference expression
#'
#' Day count between two generated date expressions. The reviewed local SQL
#' translator also supports canonical \code{DATEDIFF(day, start, end)} when the
#' operands are identifiers; this helper accepts more general expressions and
#' therefore constructs the date difference explicitly for each dialect.
#'
#' @param handle CDM handle (selects the dialect).
#' @param end_expr Character; SQL date expression for the later date.
#' @param start_expr Character; SQL date expression for the earlier date.
#' @return Character; a SQL scalar expression evaluating to an integer day count.
#' @keywords internal
.omopDateDiffDays <- function(handle, end_expr, start_expr) {
  dialect <- handle$target_dialect %||% ""
  if (identical(dialect, "sqlite")) {
    paste0("CAST(julianday(", end_expr, ") - julianday(", start_expr,
           ") AS INTEGER)")
  } else if (dialect %in% c("sql server", "redshift", "snowflake")) {
    paste0("DATEDIFF(day, ", start_expr, ", ", end_expr, ")")
  } else if (dialect %in% c("mysql", "spark")) {
    paste0("DATEDIFF(", end_expr, ", ", start_expr, ")")
  } else if (identical(dialect, "bigquery")) {
    paste0("DATE_DIFF(CAST(", end_expr, " AS DATE), CAST(", start_expr,
           " AS DATE), DAY)")
  } else if (identical(dialect, "oracle")) {
    paste0("CAST(TRUNC(", end_expr, ") - TRUNC(", start_expr,
           ") AS INTEGER)")
  } else {
    # PostgreSQL DATEADD yields a timestamp (date + interval). Cast each bound
    # back to DATE before subtraction so the result is a calendar-day integer,
    # never an interval that PostgreSQL cannot cast to INTEGER.
    paste0("CAST(", end_expr, " AS DATE) - CAST(", start_expr, " AS DATE)")
  }
}

#' Dialect-aware year-of-event expression (for calendar-year strata)
#' @keywords internal
.omopYearExpr <- function(handle, date_expr) {
  dialect <- handle$target_dialect %||% ""
  if (identical(dialect, "sqlite")) {
    paste0("CAST(strftime('%Y', ", date_expr, ") AS INTEGER)")
  } else if (dialect %in% c("mysql", "sql server", "spark")) {
    paste0("YEAR(", date_expr, ")")
  } else {
    .omopIntegerCastSql(handle, paste0("EXTRACT(YEAR FROM ", date_expr, ")"))
  }
}

#' Resolve the outcome population SQL for a re-implemented diagnostic
#'
#' The OHDSI diagnostics that need an OUTCOME (incidence rate, time-to-event)
#' take it as a single \code{outcome_concept_id} (descendants expanded
#' server-side via \code{\link{.resolveConceptSet}} so a phenotype concept like
#' "Type 2 diabetes" pulls its whole sub-tree). The outcome is matched in an
#' OMOP event table chosen by \code{domain_code} (default condition). Returns the
#' qualified table, its person/date/concept columns, and the concept-id IN-list
#' (or NULL when no valid concept id was supplied).
#'
#' @param handle CDM handle.
#' @param outcome_concept_id Integer-ish scalar (sanitized literal) or NULL.
#' @param domain_code Character/int code selecting the event domain
#'   (0 condition, 1 drug, 2 procedure, 3 measurement, 4 observation).
#' @return list(table, person_col, date_col, concept_col, id_list) or NULL.
#' @keywords internal
.omopOutcomeSource <- function(handle, outcome_concept_id, domain_code = "0") {
  if (is.null(outcome_concept_id)) return(NULL)
  ids <- .resolveConceptSet(handle,
                            list(concepts = as.integer(outcome_concept_id),
                                 include_descendants = TRUE))
  if (length(ids) == 0) {
    ids <- suppressWarnings(as.integer(outcome_concept_id))
    ids <- ids[!is.na(ids)]
  }
  if (length(ids) == 0) return(NULL)

  dom <- as.character(domain_code %||% "0")
  spec <- switch(dom,
    "1" = list("drug_exposure", "drug_concept_id", "drug_exposure_start_date"),
    "2" = list("procedure_occurrence", "procedure_concept_id", "procedure_date"),
    "3" = list("measurement", "measurement_concept_id", "measurement_date"),
    "4" = list("observation", "observation_concept_id", "observation_date"),
    list("condition_occurrence", "condition_concept_id", "condition_start_date"))

  list(
    table_name  = spec[[1]],
    table       = .qualifyTable(handle, spec[[1]]),
    person_col  = "person_id",
    date_col    = spec[[3]],
    concept_col = spec[[2]],
    id_list     = paste(ids, collapse = ", ")
  )
}

#' INNER JOIN clause onto the scoped cohort (or "" when cohort-wide)
#'
#' Every native diagnostic restricts its population to the distinct persons in
#' \code{ctx$scoped_cohort}. Recurrent cohort episodes therefore filter
#' membership without multiplying source records. NULL scope -> "" (cohort-wide).
#' The cohort identifier is re-validated here as defence-in-depth.
#'
#' @param ctx Run-path ctx.
#' @param alias Character; the alias of the table being joined to the cohort.
#' @param person_col Character; that table's person column (default person_id).
#' @return list(join = "...", cohort = "<validated table or NULL>").
#' @keywords internal
.omopScopeJoin <- function(ctx, alias, person_col = "person_id") {
  if (is.null(ctx$scoped_cohort)) return(list(join = "", cohort = NULL))
  cohort <- .validateIdentifier(ctx$scoped_cohort, "cohort")
  list(
    join = paste0(
      " INNER JOIN (SELECT DISTINCT subject_id FROM ", cohort,
      ") coh ON coh.subject_id = ", alias, ".", person_col
    ),
    cohort = cohort
  )
}

#' Pre-pull person-count self-gate over the scoped + filtered population
#'
#' The mandatory defence-in-depth every native diagnostic fn runs BEFORE pulling
#' any rows into R: assert the scoped population (optionally further restricted by
#' \code{where_sql}) rests on >= nfilter.subset distinct persons, so a fn can
#' never "pull 2 people and summarise". Reuses \code{\link{.assertMinPersons}}.
#'
#' @param handle CDM handle.
#' @param ctx Run-path ctx (for the scope join).
#' @param base_table Character; qualified table to count persons over.
#' @param alias Character; alias for base_table.
#' @param person_col Character; person column on base_table.
#' @param where_sql Character; optional extra WHERE predicate (no leading AND).
#' @return invisible(TRUE) or stops fail-closed.
#' @keywords internal
.omopDiagAssertPersons <- function(handle, ctx, base_table, alias,
                                   person_col = "person_id", where_sql = NULL) {
  sj <- .omopScopeJoin(ctx, alias, person_col)
  where <- if (!is.null(where_sql) && nzchar(where_sql)) {
    paste0(" WHERE ", where_sql)
  } else ""
  sql <- .sql_translate(
    paste0("SELECT COUNT(DISTINCT ", alias, ".", person_col, ") AS n FROM ",
           base_table, " ", alias, sj$join, where),
    handle$target_dialect)
  .assertMinPersons(handle = handle, sql = sql)
}

#' Resolve the scoped cohort's end-date column (falling back to the index date)
#'
#' The TAR-based diagnostics (incidence, follow-up, time-in-cohort) anchor a
#' window on the cohort end date. The canonical OMOP \code{cohort} table and the
#' observation-period-backed token-frame cohorts always carry
#' \code{cohort_end_date}, but a cohort materialised by \code{\link{.cohortCreate}}
#' from a source table without an \code{_end_date} column (e.g. measurement or
#' observation) carries only \code{subject_id} + \code{cohort_start_date}. Rather
#' than emit broken SQL (\code{no such column: cohort_end_date}) for such a
#' cohort, resolve the end-date column once here: return \code{"cohort_end_date"}
#' when the scoped cohort actually has it, else fall back to
#' \code{"cohort_start_date"} (a zero-length, single-day window — the standard
#' OHDSI convention when no exit date is defined). The probe is a
#' \code{WHERE 1=0} metadata-only SELECT (no rows read), so it is cheap and
#' dialect-agnostic.
#'
#' @param handle CDM handle.
#' @param cohort Character; the validated scoped cohort table name.
#' @return Character; \code{"cohort_end_date"} or \code{"cohort_start_date"}.
#' @keywords internal
.omopCohortEndDateCol <- function(handle, cohort) {
  has_end <- tryCatch({
    .executeQuery(handle, paste0(
      "SELECT cohort_end_date FROM ", cohort, " WHERE 1 = 0"))
    TRUE
  }, error = function(e) FALSE)
  if (isTRUE(has_end)) "cohort_end_date" else "cohort_start_date"
}

#' Build the canonical first cohort episode for person-level OHDSI analyses
#'
#' General dsOMOP longitudinal extraction preserves every cohort episode. Some
#' OHDSI analyses, however, require exactly one index episode per person. This
#' helper makes that reduction explicit and deterministic: exact duplicate eras
#' are collapsed and the earliest start/end pair is selected per subject. A
#' start-only cohort is treated as a one-day episode.
#'
#' @param handle CDM handle.
#' @param cohort Validated cohort table name.
#' @return SQL for a derived table with one row per subject.
#' @keywords internal
.omopFirstCohortEpisodeSql <- function(handle, cohort) {
  cohort <- .validateIdentifier(cohort, "cohort")
  end_col <- .omopCohortEndDateCol(handle, cohort)
  end_select <- if (identical(end_col, "cohort_end_date")) {
    "cohort_end_date"
  } else {
    "cohort_start_date AS cohort_end_date"
  }
  paste0(
    "(SELECT ranked.subject_id, ranked.cohort_start_date, ",
    "ranked.cohort_end_date FROM (",
    "SELECT episodes.subject_id, episodes.cohort_start_date, ",
    "episodes.cohort_end_date, ROW_NUMBER() OVER (PARTITION BY ",
    "episodes.subject_id ORDER BY episodes.cohort_start_date, ",
    "episodes.cohort_end_date) AS dsomop_episode_order FROM (",
    "SELECT DISTINCT subject_id, cohort_start_date, ", end_select,
    " FROM ", cohort, ") episodes) ranked ",
    "WHERE ranked.dsomop_episode_order = 1)"
  )
}

#' Build one person-level TAR/outcome row from the canonical index episode
#'
#' The returned relation has one row per person and pre-aggregates outcome rows
#' inside that person's observed time-at-risk window
#' (\code{\link{.omopObservedTarSql}}: the requested window intersected with
#' the observation period containing the index, half-open). Consequently,
#' repeated outcome events increase `outcomes` but can never fan out
#' `person_days`, outcomes outside observation never count, and persons whose
#' index lies outside every observation period, or whose observed window is
#' empty, are omitted.
#'
#' @param handle CDM handle.
#' @param cohort Validated cohort table name.
#' @param out_src Outcome source returned by `.omopOutcomeSource`, or NULL.
#' @param tar_start,tar_end Integer TAR offsets.
#' @param anchor_start,anchor_end Either `"start"` or `"end"`.
#' @param horizon Public contribution horizon in days of protected releases
#'   (NULL: the whole observed window).
#' @return SQL for a derived person-level outcome substrate.
#' @keywords internal
.omopPersonOutcomeSubstrateSql <- function(handle, cohort, out_src,
                                           tar_start, tar_end,
                                           anchor_start = "start",
                                           anchor_end = "end",
                                           horizon = NULL) {
  observed <- .omopObservedTarSql(handle, cohort, list(
    start = tar_start, end = tar_end, anchor_start = anchor_start,
    anchor_end = anchor_end), horizon = horizon)
  pdays <- .omopDateDiffDays(handle, "w.tar_hi", "w.tar_lo")

  outcomes <- "0"
  person_outcomes <- "0"
  if (!is.null(out_src)) {
    # Event eligibility and time use exactly the same observed half-open
    # window [tar_lo, tar_hi).
    predicate <- paste0(
      "o.", out_src$person_col, " = w.subject_id AND o.",
      out_src$concept_col, " IN (", out_src$id_list, ") AND o.",
      out_src$date_col, " >= w.tar_lo AND o.", out_src$date_col,
      " < w.tar_hi")
    outcomes <- paste0("(SELECT COUNT(o.", out_src$concept_col, ") FROM ",
                       out_src$table, " o WHERE ", predicate, ")")
    person_outcomes <- paste0(
      "CASE WHEN EXISTS (SELECT 1 FROM ", out_src$table,
      " o WHERE ", predicate, ") THEN 1 ELSE 0 END")
  }

  paste0(
    "(SELECT w.subject_id, w.cohort_start_date, w.cohort_end_date, ",
    pdays, " AS person_days, ", outcomes, " AS outcomes, ",
    person_outcomes, " AS person_outcomes FROM ", observed, " w)"
  )
}

#' Coalesced observation-period islands of every person
#'
#' Overlapping or adjacent observation periods merge into one island; disjoint
#' periods stay separate (a gap is never bridged with \code{MAX(end)}). Each
#' island is half-open \code{[op_start, op_end)}: the inclusive OMOP end date
#' is converted once by adding one day. Periods with a missing start or end
#' contribute no observed time.
#'
#' @param handle CDM handle.
#' @return SQL for a derived table (person_id, op_start, op_end).
#' @keywords internal
.omopObservationIslandsSql <- function(handle) {
  obs <- .qualifyTable(handle, "observation_period")
  paste0(
    "(SELECT g.person_id, MIN(g.s) AS op_start, MAX(g.e) AS op_end FROM (",
    "SELECT f.person_id, f.s, f.e, SUM(f.new_island) OVER (PARTITION BY ",
    "f.person_id ORDER BY f.s, f.e ROWS UNBOUNDED PRECEDING) AS island FROM (",
    "SELECT o.person_id, o.s, o.e, CASE WHEN MAX(o.e) OVER (PARTITION BY ",
    "o.person_id ORDER BY o.s, o.e ROWS BETWEEN UNBOUNDED PRECEDING AND 1 ",
    "PRECEDING) >= o.s THEN 0 ELSE 1 END AS new_island FROM (",
    # DISTINCT: exact duplicate periods collapse, so the (s, e) window order
    # has no ties and every engine numbers the islands alike.
    "SELECT DISTINCT op.person_id, op.observation_period_start_date AS s, ",
    "DATEADD(day, 1, op.observation_period_end_date) AS e FROM ", obs, " op ",
    "WHERE op.observation_period_start_date IS NOT NULL AND ",
    "op.observation_period_end_date IS NOT NULL) o) f) g ",
    "GROUP BY g.person_id, g.island)"
  )
}

#' Observed time-at-risk window of each person's canonical first episode
#'
#' The shared observed-time helper of the CohortMethod, incidence and
#' interaction ports (2.10.3). The requested window is the closed day interval
#' \code{[anchor_start + start, anchor_end + end]}, converted once to the
#' half-open \code{[lo, hi)} with \code{hi = anchor_end + end + 1}. It is
#' intersected with the coalesced observation-period island that contains the
#' canonical first cohort index; a person whose index lies in no observation
#' period has no risk contribution, and a window that is empty after the
#' intersection is omitted. Event eligibility and time must both use the
#' returned \code{tar_lo}/\code{tar_hi}. Released person-time is additionally
#' bounded by the public horizon (\code{.DSOMOP_RELEASE_TIME_CAP} days) in
#' protected releases; internal fits may use the whole observed window.
#'
#' @param handle CDM handle.
#' @param cohort Validated cohort table.
#' @param tar List with \code{start}, \code{end} (integer day offsets) and
#'   \code{anchor_start}, \code{anchor_end} ("start" or "end").
#' @param horizon Protected releases pass their public contribution horizon
#'   in days (\code{.DSOMOP_RELEASE_TIME_CAP}): the window becomes
#'   \code{[tar_lo, min(tar_hi, tar_lo + horizon))}, so event eligibility and
#'   person-time share the same bounded interval. \code{NULL} (internal
#'   in-session fits) keeps the whole observed window.
#' @return SQL for a derived table (subject_id, cohort_start_date,
#'   cohort_end_date, tar_lo, tar_hi).
#' @keywords internal
.omopObservedTarSql <- function(handle, cohort, tar, horizon = NULL) {
  first <- .omopFirstCohortEpisodeSql(handle, cohort)
  anchor <- function(value) {
    if (identical(value, "end")) "cohort_end_date" else "cohort_start_date"
  }
  start <- as.integer(tar$start %||% 0L)
  end <- as.integer(tar$end %||% 0L)
  if (is.na(start) || is.na(end)) {
    stop("Time-at-risk offsets must be integers.", call. = FALSE)
  }
  requested_lo <- paste0("DATEADD(day, ", start, ", coh.",
                         anchor(tar$anchor_start %||% "start"), ")")
  requested_hi <- paste0("DATEADD(day, ", end + 1L, ", coh.",
                         anchor(tar$anchor_end %||% "end"), ")")
  islands <- .omopObservationIslandsSql(handle)
  hi_expr <- "c.tar_hi"
  if (!is.null(horizon)) {
    horizon <- as.integer(horizon)
    if (length(horizon) != 1L || is.na(horizon) || horizon < 1L) {
      stop("The protected horizon must be a positive number of days.",
           call. = FALSE)
    }
    capped <- paste0("DATEADD(day, ", horizon, ", c.tar_lo)")
    hi_expr <- paste0("CASE WHEN ", capped, " < c.tar_hi THEN ", capped,
                      " ELSE c.tar_hi END")
  }
  paste0(
    "(SELECT c.subject_id, c.cohort_start_date, c.cohort_end_date, ",
    "c.tar_lo, ", hi_expr, " AS tar_hi FROM (",
    "SELECT r.subject_id, r.cohort_start_date, r.cohort_end_date, ",
    "CASE WHEN r.req_lo > isl.op_start THEN r.req_lo ELSE isl.op_start END ",
    "AS tar_lo, CASE WHEN r.req_hi < isl.op_end THEN r.req_hi ELSE ",
    "isl.op_end END AS tar_hi FROM (",
    "SELECT coh.subject_id, coh.cohort_start_date, coh.cohort_end_date, ",
    requested_lo, " AS req_lo, ", requested_hi, " AS req_hi FROM ", first,
    " coh) r INNER JOIN ", islands, " isl ON isl.person_id = r.subject_id ",
    "AND isl.op_start <= r.cohort_start_date AND r.cohort_start_date < ",
    "isl.op_end) c WHERE c.tar_hi > c.tar_lo)"
  )
}

#' Select top-N groups without exposing within-band rank
#'
#' Ordering directly by an exact support count lets callers vary `top_n` to
#' learn rank differences that count banding was meant to hide. Rank on the
#' same server-owned count bands used for release, then use only public group
#' keys as deterministic tie-breakers. Returned counts remain untouched for the
#' normal disclosure gate.
#'
#' @param df Aggregate data frame.
#' @param support_cols Count columns defining support.
#' @param top_n Maximum number of rows.
#' @param key_cols Public grouping columns used as stable tie-breakers.
#' @param priority_cols Optional public columns ordered before banded support.
#' @return A deterministically ordered subset of `df`.
#' @keywords internal
.omopBandedTopN <- function(df, support_cols, top_n, key_cols,
                            priority_cols = character(0)) {
  if (!is.data.frame(df) || nrow(df) == 0L) return(df)
  required <- unique(c(support_cols, key_cols, priority_cols))
  if (length(support_cols) == 0L || any(!required %in% names(df))) {
    stop("Internal top-N contract is missing support or key columns.",
         call. = FALSE)
  }
  top_n <- max(as.integer(top_n)[1], 1L)
  band_width <- .omopDisclosureSettings()$nfilter_band
  banded <- vapply(support_cols, function(col) {
    vapply(as.numeric(df[[col]]), .bandCount, numeric(1),
           band_width = band_width)
  }, numeric(nrow(df)))
  if (is.null(dim(banded))) banded <- matrix(banded, ncol = 1L)
  score <- apply(banded, 1L, function(x) {
    if (all(is.na(x))) -Inf else max(x, na.rm = TRUE)
  })
  priorities <- lapply(priority_cols, function(col) df[[col]])
  keys <- lapply(key_cols, function(col) as.character(df[[col]]))
  ord <- do.call(order, c(priorities, list(-score), keys,
                          list(na.last = TRUE, method = "radix")))
  keep <- ord[seq_len(min(length(ord), top_n))]
  out <- df[keep, , drop = FALSE]
  rownames(out) <- NULL
  out
}

#' Apply a QueryLibrary top-N only after the unified disclosure gate
#' @keywords internal
.omopAnalysisPostGateTopN <- function(df, entry, sanitized) {
  if (!isTRUE(entry$meta$post_gate_top_n) || !is.data.frame(df) ||
      nrow(df) == 0L) {
    return(df)
  }
  spec <- Filter(function(p) identical(p$name, "top_n"), entry$params)
  default <- if (length(spec) == 1L) spec[[1L]]$default else NULL
  top_n <- suppressWarnings(as.integer(sanitized$top_n %||% default))
  if (length(top_n) != 1L || is.na(top_n) || top_n < 1L) {
    stop("QueryLibrary top_n is missing after parameter validation.",
         call. = FALSE)
  }

  person_support <- intersect(
    entry$disclosure$person_id_col %||% character(0), names(df)
  )
  support <- if (length(person_support) > 0L) {
    person_support
  } else {
    intersect(entry$disclosure$count_cols %||% character(0), names(df))
  }
  count_cols <- intersect(
    entry$disclosure$count_cols %||% character(0), names(df)
  )
  key_cols <- setdiff(names(df), count_cols)
  key_cols <- key_cols[!grepl(
    "(^|_)(avg|average|mean|rate|ratio|proportion|sd|std|median|p[0-9]+)(_|$)",
    key_cols, ignore.case = TRUE, perl = TRUE
  )]
  if (length(support) == 0L || length(key_cols) == 0L) {
    stop("QueryLibrary top-N has no reviewed public support/key contract.",
         call. = FALSE)
  }
  .omopBandedTopN(
    df, support_cols = support, top_n = top_n, key_cols = key_cols
  )
}

#' Parse the final ORDER BY clause of a QueryLibrary template
#'
#' Returns the ordered output columns with their direction, or an empty list
#' when the template has no top-level ORDER BY of plain columns.
#'
#' @param sql Template SQL.
#' @return List of \code{list(col, desc)}.
#' @keywords internal
.omopSqlOrderSpec <- function(sql) {
  if (!is.character(sql) || length(sql) != 1L || is.na(sql)) return(list())
  hits <- gregexpr("\\bORDER\\s+BY\\b", sql, ignore.case = TRUE,
                   perl = TRUE)[[1L]]
  if (identical(hits[[1L]], -1L)) return(list())
  last <- hits[[length(hits)]]
  tail <- substr(sql, last + attr(hits, "match.length")[[length(hits)]],
                 nchar(sql))
  tail <- sub("\\bLIMIT\\b.*$", "", tail, ignore.case = TRUE, perl = TRUE)
  tail <- trimws(sub(";\\s*$", "", tail))
  # An ORDER BY inside OVER(...) or a sub-select is not the final order.
  if (!nzchar(tail) || grepl("[()]", tail)) return(list())
  items <- trimws(strsplit(tail, ",", fixed = TRUE)[[1L]])
  spec <- list()
  for (item in items) {
    m <- regmatches(item, regexec(
      "^(?:[A-Za-z_][A-Za-z0-9_]*\\.)?([A-Za-z_][A-Za-z0-9_]*)(?:\\s+(ASC|DESC))?$",
      item, ignore.case = TRUE, perl = TRUE))[[1L]]
    if (length(m) == 0L) return(list())
    spec[[length(spec) + 1L]] <- list(col = tolower(m[[2L]]),
                                      desc = identical(toupper(m[[3L]]), "DESC"))
  }
  spec
}

#' Record the order contract of a raw analysis frame
#'
#' Rows ordered by a count before banding would reveal the order of counts
#' that banding makes equal. QueryLibrary templates declare their order in SQL;
#' live Achilles frames are ordered by \code{count_value} when it does not
#' increase. The released order is rebuilt from released values afterwards.
#'
#' @param df Raw frame before the gate.
#' @param entry Catalog entry.
#' @return An order spec (list of \code{list(col, desc)}) or NULL.
#' @keywords internal
.omopAnalysisRawOrder <- function(df, entry) {
  if (!is.data.frame(df) || nrow(df) < 2L) return(NULL)
  adapter <- entry$meta$adapter %||% ""
  count_cols <- c(entry$disclosure$count_cols %||% character(0), "count_value")
  if (identical(adapter, "query")) {
    spec <- .omopSqlOrderSpec(entry$compute$sql)
    uses_counts <- any(vapply(spec, function(x) x$col %in% count_cols,
                              logical(1L)))
    return(if (uses_counts) spec else NULL)
  }
  if (adapter %in% c("achilles", "achilles_live") &&
      "count_value" %in% names(df)) {
    value <- suppressWarnings(as.numeric(df$count_value))
    if (!anyNA(value) && !is.unsorted(rev(value))) {
      return(list(list(col = "count_value", desc = TRUE)))
    }
  }
  NULL
}

#' Order a released frame from released values and public keys only
#'
#' @param df Frame after the gate.
#' @param entry Catalog entry.
#' @param spec Order spec from \code{\link{.omopAnalysisRawOrder}}.
#' @return \code{df}, deterministically ordered.
#' @keywords internal
.omopAnalysisReleasedOrder <- function(df, entry, spec) {
  if (is.null(spec) || !is.data.frame(df) || nrow(df) < 2L) return(df)
  spec <- Filter(function(x) x$col %in% names(df), spec)
  if (length(spec) == 0L) return(df)
  count_cols <- c(entry$disclosure$count_cols %||% character(0), "count_value")
  ordered <- vapply(spec, function(x) x$col, character(1L))
  keys <- setdiff(names(df), c(count_cols, ordered))
  keys <- keys[!grepl(paste0(
    "(^|_)(avg|average|mean|rate|ratio|proportion|percent|pct|sd|std|",
    "stdev|stddev|median|p[0-9]+|min|max)(_|$)"), keys,
    ignore.case = TRUE, perl = TRUE)]
  direction <- function(value, desc) {
    if (!is.numeric(value)) {
      value <- match(as.character(value),
                     sort(unique(as.character(value)), method = "radix"))
    }
    if (isTRUE(desc)) -value else value
  }
  args <- c(
    lapply(spec, function(x) direction(df[[x$col]], x$desc)),
    lapply(keys, function(k) {
      value <- df[[k]]
      if (is.numeric(value)) value else as.character(value)
    }),
    list(na.last = TRUE, method = "radix")
  )
  out <- df[do.call(order, args), , drop = FALSE]
  rownames(out) <- NULL
  out
}

# --- Native diagnostic 1: incidence rate -------------------------------------

#' \code{dsomop:incidence.rate} entry (CohortIncidence, re-implemented)
#' @keywords internal
.omopDiagIncidenceRate <- function() {
  name <- "dsomop:incidence.rate"
  plot_code <- paste(
    "function(df, params) {",
    "  ggplot2::ggplot(df, ggplot2::aes(x = stratum, y = rate)) +",
    "    ggplot2::geom_col() +",
    "    ggplot2::labs(x = 'Stratum', y = 'Incidence rate (per person-time)')",
    "}", sep = "\n")

  fn <- function(handle, ctx, params) {
    person  <- .qualifyTable(handle, "person")
    concept <- .qualifyTable(handle, "concept",
                             handle$vocab_schema %||% handle$cdm_schema)

    outcome_id   <- params$outcome_concept_id
    domain_code  <- params$domain_code %||% "0"
    tar_start    <- as.integer(params$tar_start_offset %||% "0")
    tar_end      <- as.integer(params$tar_end_offset %||% "0")
    anchor_start <- params$tar_anchor_start %||% "start"  # start|end of cohort
    anchor_end   <- params$tar_anchor_end %||% "end"
    by_age       <- identical(params$strat_by_age %||% "0", "1")
    by_gender    <- identical(params$strat_by_gender %||% "0", "1")
    by_year      <- identical(params$strat_by_year %||% "0", "1")
    age_band     <- max(as.integer(params$age_band_years %||% "10"), 1L)

    # The scoped cohort IS the at-risk population; an un-scoped run has no
    # population to compute over, so return an empty (gate-safe) frame.
    if (is.null(ctx$scoped_cohort)) return(data.frame())
    cohort <- .validateIdentifier(ctx$scoped_cohort, "cohort")

    # Self-gate the at-risk population before materialising.
    .assertMinPersons(handle = handle, sql = .sql_translate(paste0(
      "SELECT COUNT(DISTINCT subject_id) AS n FROM ", cohort),
      handle$target_dialect))

    anchor <- function(a) {
      if (identical(a, "end")) "cohort_end_date" else "cohort_start_date"
    }

    # Strata expressions.
    strata_sel <- c("'all' AS stratum")
    grp <- character(0)
    if (by_gender) {
      strata_sel <- "gc.concept_name AS stratum"
      grp <- "gc.concept_name"
    }
    if (by_age) {
      age_at <- .omopDateDiffDays(handle, paste0("c.", anchor(anchor_start)),
                                  "p.birth_dt")
      age_years <- .omopFloorDivideSql(age_at, 365L)
      ageband <- .omopFloorBinSql(age_years, age_band)
      strata_sel <- if (by_gender) {
        paste0(.omopConcatSql(
          handle, "gc.concept_name", "'|'",
          .omopTextCastSql(handle, ageband)
        ), " AS stratum")
      } else paste0(.omopTextCastSql(handle, ageband), " AS stratum")
      grp <- c(grp, ageband)
    }
    if (by_year) {
      yr <- .omopYearExpr(handle, paste0("c.", anchor(anchor_start)))
      strata_sel <- if (length(grp) > 0) {
        paste0(.omopConcatSql(
          handle, sub(" AS stratum$", "", strata_sel), "'|'",
          .omopTextCastSql(handle, yr)
        ), " AS stratum")
      } else paste0(.omopTextCastSql(handle, yr), " AS stratum")
      grp <- c(grp, yr)
    }
    group_by <- if (length(grp) > 0) paste0(" GROUP BY ", paste(grp, collapse = ", ")) else ""

    # person birth date (year-01-01) for age; gender concept name.
    birth_dt <- .omopYearStartDateSql(handle, "p.year_of_birth")

    out_src <- .omopOutcomeSource(handle, outcome_id, domain_code)
    substrate <- .omopPersonOutcomeSubstrateSql(
      handle, cohort, out_src, tar_start, tar_end, anchor_start, anchor_end)

    sql <- .sql_translate(paste0(
      "SELECT ", strata_sel, ", ",
      "COUNT(DISTINCT c.subject_id) AS persons_at_risk, ",
      "SUM(c.person_days) AS person_days, ",
      "SUM(c.outcomes) AS outcomes, ",
      "SUM(c.person_outcomes) AS person_outcomes ",
      "FROM ", substrate, " c ",
      "INNER JOIN ", person, " p ON p.person_id = c.subject_id ",
      "LEFT JOIN ", concept, " gc ON gc.concept_id = p.gender_concept_id",
      group_by,
      " ORDER BY stratum"),
      handle$target_dialect)
    # Splice the dialect-specific birth-date expression in last (it is author SQL,
    # not user input, and is kept out of @param substitution).
    sql <- gsub("p.birth_dt", birth_dt, sql, fixed = TRUE)

    df <- .executeQuery(handle, sql)
    if (!is.data.frame(df) || nrow(df) == 0) return(df)

    # Both derived ratios — proportion = person_outcomes / persons_at_risk
    # (cumulative incidence) and rate = person_outcomes / person_days — must be
    # recomputed from BANDED inputs (or NA'd when a side is suppressed) so a raw
    # high-precision ratio over banded counts can never re-derive an un-banded
    # numerator. The shared numerator (person_outcomes) is banded ONCE here and
    # used for BOTH ratios; the gate's own band pass over the count columns is
    # idempotent on these already-banded values.
    settings <- .omopDisclosureSettings()
    bw  <- settings$nfilter_band
    thr <- settings$nfilter_tab
    suppress <- function(raw) {
      v <- vapply(as.numeric(raw), .bandCount, numeric(1), band_width = bw)
      v[is.na(raw) | as.numeric(raw) < thr] <- NA_real_
      v
    }
    b_outc <- suppress(df$person_outcomes)
    b_risk <- suppress(df$persons_at_risk)
    b_days <- suppress(df$person_days)
    prop <- b_outc / b_risk
    prop[is.na(b_outc) | is.na(b_risk) | b_risk == 0] <- NA_real_
    rate <- b_outc / b_days
    rate[is.na(b_outc) | is.na(b_days) | b_days == 0] <- NA_real_
    df$person_outcomes <- b_outc
    df$persons_at_risk <- b_risk
    df$person_days     <- b_days
    df$proportion      <- prop
    df$rate            <- rate
    df
  }

  .omopAnalysisEntry(
    name        = name,
    description = paste0("Descriptive first-target-episode incidence: persons with an event ",
                         "over full-window person-days (no clean-period subtraction). ",
                         "Recurrent event counts are separate; protected contribution caps ",
                         "are not scientific risk-window limits. Ordinary time/rate ",
                         "masking and protected contracts remain route-specific."),
    domain      = "general",
    params      = list(
      list(name = "outcome_concept_id", type = "concept_id", required = FALSE,
           default = NULL,
           description = "Outcome concept id (descendants expanded)."),
      list(name = "domain_code", type = "enum", required = FALSE, default = "0",
           choices = c("0", "1", "2", "3", "4"),
           description = "Outcome domain (0 condition,1 drug,2 procedure,3 measurement,4 observation)."),
      list(name = "tar_start_offset", type = "int", required = FALSE, default = "0"),
      list(name = "tar_end_offset", type = "int", required = FALSE, default = "0"),
      list(name = "tar_anchor_start", type = "enum", required = FALSE,
           default = "start", choices = c("start", "end")),
      list(name = "tar_anchor_end", type = "enum", required = FALSE,
           default = "end", choices = c("start", "end")),
      list(name = "clean_window", type = "int", required = FALSE, default = "0",
           choices = "0", description = "Only 0: descriptive first episode, no clean-period subtraction."),
      list(name = "strat_by_age", type = "bool", required = FALSE, default = "0"),
      list(name = "strat_by_gender", type = "bool", required = FALSE, default = "0"),
      list(name = "strat_by_year", type = "bool", required = FALSE, default = "0"),
      list(name = "age_band_years", type = "int", required = FALSE, default = "10")
    ),
    compute = list(
      kind = "r", sql = NULL, fn = fn,
      plot = list(type = "bar", code = plot_code)
    ),
    dependencies = list(tables = c("person", "concept", "condition_occurrence"),
                        packages = character(0)),
    disclosure = .omopAnalysisDisclosure(
      unit = "record",
      count_cols = c("outcomes", "persons_at_risk", "person_outcomes",
                     "person_days"),
      person_id_col = "person_outcomes"),
    scope = .omopAnalysisScope(accepts_cohort = TRUE, accepts_tables = TRUE,
                               max_tables = 1L),
    mode  = "aggregate",
    meta  = list(adapter = "diagnostic", accepts_cohort = TRUE)
  )
}

# --- Native diagnostic 2: index-event breakdown ------------------------------

#' \code{dsomop:cohortdx.index_event_breakdown} entry (CohortDiagnostics)
#' @keywords internal
.omopDiagIndexEventBreakdown <- function() {
  name <- "dsomop:cohortdx.index_event_breakdown"
  plot_code <- paste(
    "function(df, params) {",
    "  ggplot2::ggplot(df, ggplot2::aes(x = stats::reorder(concept_name, concept_count),",
    "                                   y = concept_count)) +",
    "    ggplot2::geom_col() + ggplot2::coord_flip() +",
    "    ggplot2::labs(x = 'Index concept', y = 'Records at index')",
    "}", sep = "\n")

  fn <- function(handle, ctx, params) {
    if (is.null(ctx$scoped_cohort)) return(data.frame())
    cohort <- .validateIdentifier(ctx$scoped_cohort, "cohort")
    concept <- .qualifyTable(handle, "concept",
                             handle$vocab_schema %||% handle$cdm_schema)
    top_n   <- max(as.integer(params$top_n %||% "25"), 1L)
    dom <- as.character(params$domain_code %||% "0")
    spec <- switch(dom,
      "1" = list("drug_exposure", "drug_concept_id", "drug_exposure_start_date"),
      "2" = list("procedure_occurrence", "procedure_concept_id", "procedure_date"),
      "3" = list("measurement", "measurement_concept_id", "measurement_date"),
      "4" = list("observation", "observation_concept_id", "observation_date"),
      list("condition_occurrence", "condition_concept_id", "condition_start_date"))
    tbl <- .qualifyTable(handle, spec[[1]])
    event_id_col <- .eventPrimaryKeyColumn(.buildBlueprint(handle), spec[[1]])
    if (is.null(event_id_col)) {
      stop("Index-event breakdown requires a stable OMOP event key.",
           call. = FALSE)
    }
    ranked <- .rankedCohortSql(cohort, handle)

    # Events occurring ON the cohort index date, per concept.
    on_index <- paste0("e.", spec[[3]], " = c.cohort_start_date")
    .omopDiagAssertPersons(handle, ctx, tbl, "e", "person_id")

    matched <- paste0(
      "SELECT DISTINCT e.", event_id_col, " AS event_id, e.", spec[[2]],
      " AS concept_id, e.person_id FROM ", tbl, " e INNER JOIN ", ranked,
      " c ON c.subject_id = e.person_id AND ", on_index
    )
    sql <- .sql_translate(paste0(
      "SELECT m.concept_id, cc.concept_name, COUNT(*) AS concept_count, ",
      "COUNT(DISTINCT m.person_id) AS subject_count FROM (", matched, ") m ",
      "LEFT JOIN ", concept, " cc ON cc.concept_id = m.concept_id",
      " GROUP BY m.concept_id, cc.concept_name",
      " ORDER BY concept_count DESC"),
      handle$target_dialect)

    df <- .executeQuery(handle, sql)
    .omopBandedTopN(df, support_cols = "subject_count", top_n = top_n,
                    key_cols = "concept_id")
  }

  .omopAnalysisEntry(
    name        = name,
    description = paste0("Per-concept record count and distinct-subject count of",
                         " the events occurring on the cohort index date."),
    domain      = "general",
    params      = list(
      list(name = "domain_code", type = "enum", required = FALSE, default = "0",
           choices = c("0", "1", "2", "3", "4"),
           description = "Index event domain (0 condition,1 drug,2 procedure,3 measurement,4 observation)."),
      list(name = "top_n", type = "int", required = FALSE, default = "25")
    ),
    compute = list(
      kind = "r", sql = NULL, fn = fn,
      plot = list(type = "bar", code = plot_code)
    ),
    dependencies = list(tables = c("condition_occurrence", "concept"),
                        packages = character(0)),
    disclosure = .omopAnalysisDisclosure(
      unit = "record",
      count_cols = c("concept_count", "subject_count"),
      person_id_col = "subject_count"),
    scope = .omopAnalysisScope(accepts_cohort = TRUE, accepts_tables = TRUE,
                               max_tables = 1L),
    mode  = "aggregate",
    meta  = list(adapter = "diagnostic", accepts_cohort = TRUE)
  )
}

#' Reduce recurrent episode values to one equally weighted value per person
#'
#' The returned support retains both the number of valid episode values and the
#' number of distinct people, while summary statistics use each person's mean
#' episode value. This prevents one person with many recurrent episodes from
#' dominating a released distribution.
#'
#' @param values Data frame containing person_id and v.
#' @return List with values, count_value and n_persons.
#' @keywords internal
.omopPersonWeightedDistributionValues <- function(values) {
  if (!is.data.frame(values) ||
      !all(c("person_id", "v") %in% names(values))) {
    stop("Distribution values require person_id and v.", call. = FALSE)
  }
  numeric_v <- suppressWarnings(as.numeric(values$v))
  person_id <- as.character(values$person_id)
  keep <- !is.na(numeric_v) & !is.na(person_id) & nzchar(person_id)
  if (!any(keep)) {
    return(list(values = numeric(0), count_value = 0L, n_persons = 0L))
  }
  valid <- data.frame(
    person_id = person_id[keep], v = numeric_v[keep],
    stringsAsFactors = FALSE
  )
  per_person <- stats::aggregate(v ~ person_id, data = valid, FUN = mean)
  list(
    values = as.numeric(per_person$v),
    count_value = nrow(valid),
    n_persons = nrow(per_person)
  )
}

# --- Native diagnostic 3: time distribution ----------------------------------

#' \code{dsomop:cohortdx.time_distribution} entry (CohortDiagnostics)
#' @keywords internal
.omopDiagTimeDistribution <- function() {
  name <- "dsomop:cohortdx.time_distribution"
  plot_code <- paste(
    "function(df, params) {",
    "  ggplot2::ggplot(df, ggplot2::aes(x = metric, y = median_value)) +",
    "    ggplot2::geom_boxplot(ggplot2::aes(lower = p25_value, upper = p75_value,",
    "      middle = median_value, ymin = p10_value, ymax = p90_value),",
    "      stat = 'identity') +",
    "    ggplot2::labs(x = 'Metric', y = 'Days')",
    "}", sep = "\n")

  fn <- function(handle, ctx, params) {
    if (is.null(ctx$scoped_cohort)) return(data.frame())
    cohort <- .validateIdentifier(ctx$scoped_cohort, "cohort")
    metric <- params$metric %||% "time_in_cohort"

    .assertMinPersons(handle = handle, sql = .sql_translate(paste0(
      "SELECT COUNT(DISTINCT subject_id) AS n FROM ", cohort),
      handle$target_dialect))

    # OMOP permits several non-overlapping observation periods per person.
    # Prior/post observation is episode-specific: use only the unique period
    # covering that episode's index date, never every period for the person.
    if (metric %in% c("prior_observation", "post_observation")) {
      observation <- .temporalObservationSqlContract(handle, cohort)
      invalid <- suppressWarnings(as.numeric(
        .executeQuery(handle, observation$invalid)[[1L]][[1L]]
      ))
      if (length(invalid) != 1L || is.na(invalid) || !is.finite(invalid) ||
          invalid != 0) {
        stop("Every cohort episode must have exactly one observation_period ",
             "covering its index date.", call. = FALSE)
      }
      source_sql <- observation$observed
      value_expr <- if (identical(metric, "prior_observation")) {
        .omopDateDiffDays(
          handle, "c.cohort_start_date", "c.observation_period_start_date"
        )
      } else {
        .omopDateDiffDays(
          handle, "c.observation_period_end_date", "c.cohort_start_date"
        )
      }
    } else {
      ranked <- .rankedCohortSql(cohort, handle)
      source_sql <- paste0(
        "SELECT r.cohort_row_id, r.subject_id AS person_id, ",
        "r.cohort_start_date, r.cohort_end_date FROM ", ranked, " r"
      )
      value_expr <- .omopDateDiffDays(
        handle, "c.cohort_end_date", "c.cohort_start_date"
      )
    }

    values_sql <- paste0(
      "SELECT c.person_id, ", value_expr, " AS v FROM (", source_sql, ") c"
    )
    vsql <- .sql_translate(paste0(
      "SELECT x.person_id, x.v FROM (", values_sql,
      ") x WHERE x.v IS NOT NULL"),
      handle$target_dialect)
    vals <- .executeQuery(handle, vsql)
    support <- .omopPersonWeightedDistributionValues(vals)
    v <- support$values
    if (length(v) == 0) {
      return(data.frame(metric = character(0), count_value = integer(0),
                        n_persons = integer(0),
                        stringsAsFactors = FALSE))
    }
    qs <- stats::quantile(v, c(.10, .25, .5, .75, .90), names = FALSE, type = 7)
    data.frame(
      metric       = metric,
      count_value  = support$count_value,
      n_persons    = support$n_persons,
      min_value    = min(v),   # stripped by the gate
      max_value    = max(v),   # stripped by the gate
      avg_value    = mean(v),
      stdev_value  = stats::sd(v),
      p10_value    = qs[1], p25_value = qs[2], median_value = qs[3],
      p75_value    = qs[4], p90_value = qs[5],
      stringsAsFactors = FALSE
    )
  }

  disclosure <- .omopAnalysisDisclosure(
    unit = "dist", count_cols = c("count_value", "n_persons"),
    dist_count_col = c("count_value", "n_persons"), min_max = TRUE
  )

  .omopAnalysisEntry(
    name        = name,
    description = paste0("Distribution (days) of prior-observation, ",
                         "post-observation, or time-in-cohort over the scoped ",
                         "cohort. Summary statistics give every person equal ",
                         "weight across recurrent episodes."),
    domain      = "general",
    params      = list(
      list(name = "metric", type = "enum", required = FALSE,
           default = "time_in_cohort",
           choices = c("prior_observation", "post_observation", "time_in_cohort"))
    ),
    compute = list(
      kind = "r", sql = NULL, fn = fn,
      plot = list(type = "box", code = plot_code)
    ),
    dependencies = list(tables = c("observation_period"),
                        packages = character(0)),
    disclosure = disclosure,
    scope = .omopAnalysisScope(accepts_cohort = TRUE, accepts_tables = TRUE,
                               max_tables = 1L),
    mode  = "aggregate",
    meta  = list(adapter = "diagnostic", accepts_cohort = TRUE)
  )
}

# --- Native diagnostic 4: follow-up distribution -----------------------------

#' \code{dsomop:cm.followup_distribution} entry (CohortMethod)
#' @keywords internal
.omopDiagFollowupDistribution <- function() {
  name <- "dsomop:cm.followup_distribution"
  plot_code <- paste(
    "function(df, params) {",
    "  q <- data.frame(p = c(.10,.25,.5,.75,.90),",
    "    v = c(df$p10_value, df$p25_value, df$median_value,",
    "          df$p75_value, df$p90_value))",
    "  ggplot2::ggplot(q, ggplot2::aes(x = v, y = p)) +",
    "    ggplot2::geom_step() +",
    "    ggplot2::labs(x = 'Time at risk (days)', y = 'Cumulative proportion')",
    "}", sep = "\n")

  fn <- function(handle, ctx, params) {
    if (is.null(ctx$scoped_cohort)) return(data.frame())
    cohort <- .validateIdentifier(ctx$scoped_cohort, "cohort")
    tar_start    <- as.integer(params$tar_start_offset %||% "0")
    tar_end      <- as.integer(params$tar_end_offset %||% "0")
    anchor_start <- params$tar_anchor_start %||% "start"
    anchor_end   <- params$tar_anchor_end %||% "end"
    end_col <- .omopCohortEndDateCol(handle, cohort)
    anchor <- function(a) if (identical(a, "end")) end_col else "cohort_start_date"

    .assertMinPersons(handle = handle, sql = .sql_translate(paste0(
      "SELECT COUNT(DISTINCT subject_id) AS n FROM ", cohort),
      handle$target_dialect))

    tar_lo <- paste0("DATEADD(day, ", tar_start, ", c.", anchor(anchor_start), ")")
    tar_hi <- paste0("DATEADD(day, ", tar_end, ", c.", anchor(anchor_end), ")")
    tar    <- .omopDateDiffDays(handle, tar_hi, tar_lo)

    vsql <- .sql_translate(paste0(
      "SELECT c.subject_id AS person_id, ", tar, " AS v FROM ", cohort, " c"),
      handle$target_dialect)
    vals <- .executeQuery(handle, vsql)
    support <- .omopPersonWeightedDistributionValues(vals)
    v <- support$values
    if (length(v) == 0) {
      return(data.frame(metric = character(0), count_value = integer(0),
                        n_persons = integer(0),
                        stringsAsFactors = FALSE))
    }
    # p10..p90 ONLY — NEVER native 0%/100% (those ARE min/max).
    qs <- stats::quantile(v, c(.10, .25, .5, .75, .90), names = FALSE, type = 7)
    data.frame(
      metric       = "time_at_risk",
      count_value  = support$count_value,
      n_persons    = support$n_persons,
      avg_value    = mean(v),
      stdev_value  = stats::sd(v),
      p10_value    = qs[1], p25_value = qs[2], median_value = qs[3],
      p75_value    = qs[4], p90_value = qs[5],
      stringsAsFactors = FALSE
    )
  }

  .omopAnalysisEntry(
    name        = name,
    description = paste0("Quantiles (p10-p90) of time-at-risk (days) over the ",
                         "scoped cohort. Recurrent episodes are averaged within ",
                         "person before the quantiles; min/max are never emitted."),
    domain      = "general",
    params      = list(
      list(name = "tar_start_offset", type = "int", required = FALSE, default = "0"),
      list(name = "tar_end_offset", type = "int", required = FALSE, default = "0"),
      list(name = "tar_anchor_start", type = "enum", required = FALSE,
           default = "start", choices = c("start", "end")),
      list(name = "tar_anchor_end", type = "enum", required = FALSE,
           default = "end", choices = c("start", "end"))
    ),
    compute = list(
      kind = "r", sql = NULL, fn = fn,
      plot = list(type = "step", code = plot_code)
    ),
    dependencies = list(tables = character(0), packages = character(0)),
    disclosure = .omopAnalysisDisclosure(
      unit = "dist", count_cols = c("count_value", "n_persons"),
      dist_count_col = c("count_value", "n_persons"), min_max = TRUE),
    scope = .omopAnalysisScope(accepts_cohort = TRUE, accepts_tables = TRUE,
                               max_tables = 1L),
    mode  = "aggregate",
    meta  = list(adapter = "diagnostic", accepts_cohort = TRUE)
  )
}

# --- Native diagnostic 5: time to event --------------------------------------

#' \code{dsomop:char.time_to_event} entry (Characterization)
#' @keywords internal
.omopDiagTimeToEvent <- function() {
  name <- "dsomop:char.time_to_event"
  plot_code <- paste(
    "function(df, params) {",
    "  ggplot2::ggplot(df, ggplot2::aes(x = day_offset, y = num_events)) +",
    "    ggplot2::geom_col() +",
    "    ggplot2::labs(x = 'Days from index', y = 'Outcome events')",
    "}", sep = "\n")

  fn <- function(handle, ctx, params) {
    if (is.null(ctx$scoped_cohort)) return(data.frame())
    cohort <- .validateIdentifier(ctx$scoped_cohort, "cohort")
    outcome_id  <- params$outcome_concept_id
    domain_code <- params$domain_code %||% "0"
    out_src <- .omopOutcomeSource(handle, outcome_id, domain_code)
    # No outcome supplied -> nothing to histogram; return a gate-safe empty frame.
    if (is.null(out_src)) return(data.frame())
    scale <- as.integer(params$time_scale %||% "1")  # bin width in days
    if (!scale %in% c(1L, 30L, 365L)) scale <- 1L
    first_only <- identical(params$first_occurrence_only %||% "0", "1")
    event_id_col <- .eventPrimaryKeyColumn(
      .buildBlueprint(handle), out_src$table_name
    )
    if (is.null(event_id_col)) {
      stop("Time-to-event analysis requires a stable OMOP event key.",
           call. = FALSE)
    }

    .omopDiagAssertPersons(handle, ctx, out_src$table, "o", out_src$person_col,
                           where_sql = paste0("o.", out_src$concept_col,
                                              " IN (", out_src$id_list, ")"))

    # Day-offset from each cohort episode's index, binned by `scale`. A physical
    # OMOP event may legitimately occupy different relative bins for different
    # episodes, but is deduplicated within each person's bin. Contributions are
    # capped per person/bin using the server policy before aggregation.
    ranked <- .rankedCohortSql(cohort, handle)
    offset_expr <- .omopDateDiffDays(handle, paste0("o.", out_src$date_col),
                                     "c.cohort_start_date")
    bin_expr <- .omopFloorBinSql(offset_expr, scale)
    event_rank <- paste0(
      "ROW_NUMBER() OVER (PARTITION BY c.cohort_row_id ORDER BY o.",
      out_src$date_col, ", o.", event_id_col, ")"
    )
    matched_base <- paste0(
      "SELECT c.cohort_row_id, c.subject_id AS person_id, o.",
      event_id_col, " AS event_id, ", bin_expr, " AS day_offset, ",
      event_rank, " AS event_rank FROM ", ranked, " c INNER JOIN ",
      out_src$table, " o ON c.subject_id = o.", out_src$person_col,
      " AND o.", out_src$concept_col, " IN (", out_src$id_list, ")"
    )
    matched <- paste0(
      "SELECT mb.person_id, mb.event_id, mb.day_offset FROM (", matched_base,
      ") mb", if (first_only) " WHERE mb.event_rank = 1" else ""
    )
    per_person_bin <- paste0(
      "SELECT m.person_id, m.day_offset, COUNT(DISTINCT m.event_id) AS n ",
      "FROM (", matched, ") m GROUP BY m.person_id, m.day_offset"
    )
    cap <- as.integer(.omopDisclosureSettings()$max_events_per_group)
    capped <- paste0("CASE WHEN p.n > ", cap, " THEN ", cap,
                     " ELSE p.n END")

    sql <- .sql_translate(paste0(
      "SELECT p.day_offset, SUM(", capped, ") AS num_events, ",
      "COUNT(*) AS persons FROM (", per_person_bin, ") p ",
      "GROUP BY p.day_offset",
      " ORDER BY day_offset"),
      handle$target_dialect)

    .executeQuery(handle, sql)
  }

  .omopAnalysisEntry(
    name        = name,
    description = paste0("Outcome-event histogram by day-offset from the cohort ",
                         "index date (1/30/365-day bins) over the scoped cohort ",
                         "and an outcome concept."),
    domain      = "general",
    params      = list(
      list(name = "outcome_concept_id", type = "concept_id", required = FALSE,
           default = NULL,
           description = "Outcome concept id (descendants expanded)."),
      list(name = "domain_code", type = "enum", required = FALSE, default = "0",
           choices = c("0", "1", "2", "3", "4")),
      list(name = "time_scale", type = "enum", required = FALSE, default = "1",
           choices = c("1", "30", "365"),
           description = "Bin width in days (1, 30, or 365)."),
      list(name = "first_occurrence_only", type = "bool", required = FALSE,
           default = "0")
    ),
    compute = list(
      kind = "r", sql = NULL, fn = fn,
      plot = list(type = "line", code = plot_code)
    ),
    dependencies = list(tables = c("condition_occurrence"),
                        packages = character(0)),
    disclosure = .omopAnalysisDisclosure(
      unit = "record", count_cols = c("num_events", "persons"),
      person_id_col = "persons"),
    scope = .omopAnalysisScope(accepts_cohort = TRUE, accepts_tables = TRUE,
                               max_tables = 1L),
    mode  = "aggregate",
    meta  = list(adapter = "diagnostic", accepts_cohort = TRUE)
  )
}

# --- Native diagnostic 6: visit context --------------------------------------

#' \code{dsomop:cohortdx.visit_context} entry (CohortDiagnostics)
#' @keywords internal
.omopDiagVisitContext <- function() {
  name <- "dsomop:cohortdx.visit_context"
  plot_code <- paste(
    "function(df, params) {",
    "  ggplot2::ggplot(df, ggplot2::aes(x = concept_name, y = subjects,",
    "                                   fill = position)) +",
    "    ggplot2::geom_col() + ggplot2::coord_flip() +",
    "    ggplot2::labs(x = 'Visit concept', y = 'Subjects', fill = 'Index')",
    "}", sep = "\n")

  fn <- function(handle, ctx, params) {
    if (is.null(ctx$scoped_cohort)) return(data.frame())
    cohort <- .validateIdentifier(ctx$scoped_cohort, "cohort")
    visit <- .qualifyTable(handle, "visit_occurrence")
    concept <- .qualifyTable(handle, "concept",
                             handle$vocab_schema %||% handle$cdm_schema)
    top_n <- max(as.integer(params$top_n %||% "25"), 1L)

    .omopDiagAssertPersons(handle, ctx, visit, "v", "person_id")

    # Position of the visit relative to the cohort index date.
    pos <- paste0(
      "CASE WHEN v.visit_end_date < c.cohort_start_date THEN 'before' ",
      "WHEN v.visit_start_date > c.cohort_start_date THEN 'after' ",
      "WHEN v.visit_start_date = c.cohort_start_date THEN 'on' ",
      "ELSE 'during' END")

    sql <- .sql_translate(paste0(
      "SELECT v.visit_concept_id AS concept_id, vc.concept_name, ",
      pos, " AS position, ",
      "COUNT(DISTINCT v.person_id) AS subjects ",
      "FROM ", visit, " v ",
      "INNER JOIN ", cohort, " c ON c.subject_id = v.person_id",
      " LEFT JOIN ", concept, " vc ON vc.concept_id = v.visit_concept_id",
      " GROUP BY v.visit_concept_id, vc.concept_name, ", pos,
      " ORDER BY subjects DESC"),
      handle$target_dialect)

    df <- .executeQuery(handle, sql)
    .omopBandedTopN(df, support_cols = "subjects", top_n = top_n,
                    key_cols = c("concept_id", "position"))
  }

  .omopAnalysisEntry(
    name        = name,
    description = paste0("Distinct subjects per (visit concept x position ",
                         "before/during/on/after the cohort index date)."),
    domain      = "general",
    params      = list(
      list(name = "top_n", type = "int", required = FALSE, default = "25")
    ),
    compute = list(
      kind = "r", sql = NULL, fn = fn,
      plot = list(type = "bar", code = plot_code)
    ),
    dependencies = list(tables = c("visit_occurrence", "concept"),
                        packages = character(0)),
    disclosure = .omopAnalysisDisclosure(
      unit = "person", count_cols = "subjects"),
    scope = .omopAnalysisScope(accepts_cohort = TRUE, accepts_tables = TRUE,
                               max_tables = 1L),
    mode  = "aggregate",
    meta  = list(adapter = "diagnostic", accepts_cohort = TRUE)
  )
}

# --- Native FeatureExtraction / Characterization helpers ---------------------
#
# The six FeatureExtraction-/Characterization-/PatientLevelPrediction-style ports
# below all summarise covariates over the SCOPED cohort. They share two compute
# kernels so the per-covariate prevalence (binary) and per-covariate continuous
# statistics are produced identically wherever they appear (Table 1 reuses both).
# Both kernels self-gate the scoped population BEFORE materialising and return an
# aggregate-only frame the ONE gate (.omopAnalysisGate) then suppresses + bands.

#' Map a covariate domain code to its OMOP event table + concept/date columns
#'
#' The binary/continuous covariate kernels select their event source by the same
#' \code{domain_code} vocabulary the diagnostics use (0 condition, 1 drug,
#' 2 procedure, 3 measurement, 4 observation), so a caller scopes a covariate
#' family with one parameter. Returns the qualified table and its person/concept/
#' date columns (and, for measurement, the numeric value column).
#'
#' @param handle CDM handle.
#' @param domain_code Character/int domain selector.
#' @return list(table_name, table, person_col, concept_col, date_col, value_col).
#' @keywords internal
.omopCovariateSource <- function(handle, domain_code = "0") {
  dom <- as.character(domain_code %||% "0")
  spec <- switch(dom,
    "1" = list("drug_exposure", "drug_concept_id", "drug_exposure_start_date", NA),
    "2" = list("procedure_occurrence", "procedure_concept_id", "procedure_date", NA),
    "3" = list("measurement", "measurement_concept_id", "measurement_date",
               "value_as_number"),
    "4" = list("observation", "observation_concept_id", "observation_date",
               "value_as_number"),
    list("condition_occurrence", "condition_concept_id", "condition_start_date",
         NA))
  list(
    table_name  = spec[[1]],
    table       = .qualifyTable(handle, spec[[1]]),
    person_col  = "person_id",
    concept_col = spec[[2]],
    date_col    = spec[[3]],
    value_col   = spec[[4]]
  )
}

#' Per-covariate distinct-person prevalence over the scoped cohort (binary kernel)
#'
#' One row per concept in the chosen domain: \code{sum_value} = distinct persons
#' in the scoped cohort with >= 1 record of that concept, \code{average} =
#' \code{sum_value / cohort_size} (the cohort denominator is a single distinct-
#' person count, so the gate's binary-prevalence coupling NAs \code{average}
#' wherever \code{sum_value} is suppressed). Concepts are translated to their
#' names (translation default ON). \code{unit="person"}: the returned count IS a
#' distinct-person count, so small-cell suppression + banding fully gate it.
#'
#' @param handle CDM handle.
#' @param ctx Run-path ctx (carries \code{scoped_cohort}).
#' @param domain_code Character/int domain selector.
#' @param top_n Integer; keep the top-N concepts by prevalence.
#' @return Data frame (covariate_id, covariate_name, domain, sum_value, average).
#' @keywords internal
.omopCovariatePrevalence <- function(handle, ctx, domain_code = "0", top_n = 50L) {
  if (is.null(ctx$scoped_cohort)) return(data.frame())
  cohort  <- .validateIdentifier(ctx$scoped_cohort, "cohort")
  concept <- .qualifyTable(handle, "concept",
                           handle$vocab_schema %||% handle$cdm_schema)
  src     <- .omopCovariateSource(handle, domain_code)
  top_n   <- max(as.integer(top_n %||% 50L), 1L)

  .omopDiagAssertPersons(handle, ctx, src$table, "e", src$person_col)

  # Cohort denominator (distinct persons) as a scalar sub-select reused per row.
  denom_sql <- paste0("(SELECT COUNT(DISTINCT subject_id) FROM ", cohort, ")")
  sql <- .sql_translate(paste0(
    "SELECT e.", src$concept_col, " AS covariate_id, cc.concept_name AS ",
    "covariate_name, COUNT(DISTINCT e.", src$person_col, ") AS sum_value, ",
    "CAST(COUNT(DISTINCT e.", src$person_col, ") AS FLOAT) / ", denom_sql,
    " AS average, ", denom_sql, " AS cohort_size ",
    "FROM ", src$table, " e ",
    "INNER JOIN (SELECT DISTINCT subject_id FROM ", cohort,
    ") c ON c.subject_id = e.", src$person_col,
    " LEFT JOIN ", concept, " cc ON cc.concept_id = e.", src$concept_col,
    " GROUP BY e.", src$concept_col, ", cc.concept_name",
    " ORDER BY sum_value DESC"),
    handle$target_dialect)

  df <- .executeQuery(handle, sql)
  if (!is.data.frame(df) || nrow(df) == 0) return(df)
  df <- .omopBandedTopN(df, support_cols = "sum_value", top_n = top_n,
                        key_cols = "covariate_id")
  df$average <- NA_real_
  df <- .omopAnalysisReconcileRatio(
    df, numerator_col = "sum_value", denominator_col = "cohort_size",
    ratio_col = "average", scale = 1
  )
  df$domain <- as.character(domain_code %||% "0")
  df
}

#' Per-covariate continuous statistics over the scoped cohort (continuous kernel)
#'
#' Pulls one numeric value per (covariate, unit, person) into R and summarises
#' each covariate x unit into a dist row: \code{count_value} (persons
#' contributing), min/max (stripped by the gate), avg/sd, and
#' p10/p25/median/p75/p90 (masked by the gate below nfilter_dist). snake_case
#' column names so the gate's dist branch handles them. \code{value_kind}
#' selects the value: \code{"value"} (measurement \code{value_as_number},
#' requires a measurement/observation domain; values of one concept in
#' different or unknown units are separate rows and are never averaged
#' together, after the public unit conversions of the measurement scale
#' registry) or \code{"count"} (per-person record count of the concept; no
#' unit).
#'
#' @param handle CDM handle.
#' @param ctx Run-path ctx (carries \code{scoped_cohort}).
#' @param domain_code Character/int domain selector.
#' @param value_kind Character; "value" or "count".
#' @param top_n Integer; keep the top-N covariates by person count.
#' @return Data frame of dist rows (one per covariate).
#' @keywords internal
.omopCovariateContinuous <- function(handle, ctx, domain_code = "3",
                                     value_kind = "value", top_n = 50L) {
  if (is.null(ctx$scoped_cohort)) return(data.frame())
  cohort  <- .validateIdentifier(ctx$scoped_cohort, "cohort")
  concept <- .qualifyTable(handle, "concept",
                           handle$vocab_schema %||% handle$cdm_schema)
  src     <- .omopCovariateSource(handle, domain_code)
  top_n   <- max(as.integer(top_n %||% 50L), 1L)

  .omopDiagAssertPersons(handle, ctx, src$table, "e", src$person_col)

  with_unit <- identical(value_kind, "value") && !is.na(src$value_col)
  if (with_unit) {
    # One numeric value per (covariate, unit, person): the per-person mean of
    # the concept's measurements in that unit, so each person contributes one
    # value to each covariate x unit distribution.
    conv <- .omopReleaseUnitConversionSql(
      src, .dsomopReleaseMeasurementScales(),
      has_unit = .omopReleaseHasUnit(handle, src))
    per_person <- paste0(
      "SELECT e.", src$concept_col, " AS covariate_id, ", conv$unit,
      " AS unit_concept_id, e.", src$person_col,
      " AS person_id, AVG(", conv$value, ") AS v ",
      "FROM ", src$table, " e ",
      "INNER JOIN (SELECT DISTINCT subject_id FROM ", cohort,
      ") c ON c.subject_id = e.", src$person_col,
      " WHERE e.", src$value_col, " IS NOT NULL",
      " GROUP BY e.", src$concept_col, ", ", conv$unit, ", e.",
      src$person_col)
  } else {
    # Per-person record count of each concept (a count distribution).
    per_person <- paste0(
      "SELECT e.", src$concept_col, " AS covariate_id, e.", src$person_col,
      " AS person_id, COUNT(*) AS v ",
      "FROM ", src$table, " e ",
      "INNER JOIN (SELECT DISTINCT subject_id FROM ", cohort,
      ") c ON c.subject_id = e.", src$person_col,
      " GROUP BY e.", src$concept_col, ", e.", src$person_col)
  }
  vsql <- .sql_translate(paste0(
    "SELECT pp.covariate_id, cc.concept_name AS covariate_name, ",
    if (with_unit) "pp.unit_concept_id, uu.concept_name AS unit_name, " else "",
    "pp.person_id, pp.v ",
    "FROM (", per_person, ") pp",
    " LEFT JOIN ", concept, " cc ON cc.concept_id = pp.covariate_id",
    if (with_unit) paste0(" LEFT JOIN ", concept,
                          " uu ON uu.concept_id = pp.unit_concept_id") else ""),
    handle$target_dialect)
  raw <- .executeQuery(handle, vsql)
  if (!is.data.frame(raw) || nrow(raw) == 0) return(data.frame())

  raw$v <- suppressWarnings(as.numeric(raw$v))
  raw <- raw[!is.na(raw$v), , drop = FALSE]
  if (nrow(raw) == 0) return(data.frame())
  if (!with_unit) {
    raw$unit_concept_id <- NA_real_
    raw$unit_name <- NA_character_
  } else {
    raw$unit_concept_id <- suppressWarnings(as.numeric(raw$unit_concept_id))
    raw$unit_concept_id[is.na(raw$unit_concept_id)] <- 0
    raw$unit_name <- ifelse(raw$unit_concept_id == 0, "unknown",
                            as.character(raw$unit_name))
  }

  parts <- split(raw, paste(raw$covariate_id, raw$unit_concept_id))
  rows <- lapply(parts, function(p) {
    v  <- p$v
    qs <- stats::quantile(v, c(.10, .25, .5, .75, .90), names = FALSE, type = 7)
    data.frame(
      covariate_id   = p$covariate_id[1],
      covariate_name = p$covariate_name[1],
      unit_concept_id = p$unit_concept_id[1],
      unit_name      = p$unit_name[1],
      count_value    = length(v),
      n_persons      = length(unique(as.character(p$person_id))),
      min_value      = min(v),   # stripped by the gate
      max_value      = max(v),   # stripped by the gate
      avg_value      = mean(v),
      stdev_value    = stats::sd(v),
      p10_value      = qs[1], p25_value = qs[2], median_value = qs[3],
      p75_value      = qs[4], p90_value = qs[5],
      stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  out$unit_order <- ifelse(is.na(out$unit_concept_id), -1,
                           out$unit_concept_id)
  out <- .omopBandedTopN(out, support_cols = "n_persons", top_n = top_n,
                         key_cols = c("covariate_id", "unit_order"))
  out$unit_order <- NULL
  out
}

#' Demographic prevalence rows (gender / age-group / race / ethnicity)
#'
#' The binary demographic block shared by Table 1 / prevalence: one row per
#' demographic level, \code{sum_value} = distinct persons in the scoped cohort at
#' that level, \code{average} = proportion of the cohort. Age-group is banded into
#' decades from \code{year_of_birth} relative to the cohort index date. Gender /
#' race / ethnicity are translated to concept names. \code{unit="person"}.
#'
#' @param handle CDM handle.
#' @param ctx Run-path ctx (carries \code{scoped_cohort}).
#' @return Data frame (characteristic, level, sum_value, average).
#' @keywords internal
.omopDemographicPrevalence <- function(handle, ctx) {
  if (is.null(ctx$scoped_cohort)) return(data.frame())
  cohort  <- .validateIdentifier(ctx$scoped_cohort, "cohort")
  person  <- .qualifyTable(handle, "person")
  concept <- .qualifyTable(handle, "concept",
                           handle$vocab_schema %||% handle$cdm_schema)

  .assertMinPersons(handle = handle, sql = .sql_translate(paste0(
    "SELECT COUNT(DISTINCT subject_id) AS n FROM ", cohort),
    handle$target_dialect))

  denom_sql <- paste0("(SELECT COUNT(DISTINCT subject_id) FROM ", cohort, ")")
  cohort_person <- paste0(
    "(SELECT subject_id, MIN(cohort_start_date) AS cohort_start_date FROM ",
    cohort, " GROUP BY subject_id)"
  )
  age_at <- .omopDateDiffDays(handle, "c.cohort_start_date", "p.birth_dt")
  age_years <- .omopFloorDivideSql(age_at, 365L)
  age_grp <- .omopFloorBinSql(age_years, 10L)

  # Three concept-named demographics + one derived age band, unioned into one
  # (characteristic, level, person-count, proportion) frame.
  blocks <- list(
    list("gender", "gc.concept_name", "p.gender_concept_id"),
    list("race", "rc.concept_name", "p.race_concept_id"),
    list("ethnicity", "ec.concept_name", "p.ethnicity_concept_id"))

  parts <- lapply(blocks, function(b) {
    label_join <- switch(b[[1]],
      gender    = paste0(" LEFT JOIN ", concept, " gc ON gc.concept_id = p.gender_concept_id"),
      race      = paste0(" LEFT JOIN ", concept, " rc ON rc.concept_id = p.race_concept_id"),
      ethnicity = paste0(" LEFT JOIN ", concept, " ec ON ec.concept_id = p.ethnicity_concept_id"))
    sql <- .sql_translate(paste0(
      "SELECT '", b[[1]], "' AS characteristic, ", b[[2]], " AS level, ",
      "COUNT(DISTINCT p.person_id) AS sum_value, ",
      "CAST(COUNT(DISTINCT p.person_id) AS FLOAT) / ", denom_sql,
      " AS average, ", denom_sql, " AS cohort_size ",
      "FROM ", person, " p ",
      "INNER JOIN ", cohort_person, " c ON c.subject_id = p.person_id",
      label_join,
      " GROUP BY ", b[[2]]),
      handle$target_dialect)
    .executeQuery(handle, sql)
  })

  birth_dt <- .omopYearStartDateSql(handle, "p.year_of_birth")
  age_sql <- .sql_translate(paste0(
    "SELECT 'age_group' AS characteristic, ",
    .omopTextCastSql(handle, age_grp),
    " AS level, COUNT(DISTINCT p.person_id) AS sum_value, ",
    "CAST(COUNT(DISTINCT p.person_id) AS FLOAT) / ", denom_sql,
    " AS average, ", denom_sql, " AS cohort_size ",
    "FROM ", person, " p ",
    "INNER JOIN ", cohort_person, " c ON c.subject_id = p.person_id",
    " GROUP BY ", age_grp),
    handle$target_dialect)
  age_sql <- gsub("p.birth_dt", birth_dt, age_sql, fixed = TRUE)
  parts[[length(parts) + 1L]] <- .executeQuery(handle, age_sql)

  out <- do.call(rbind, parts)
  if (!is.data.frame(out) || nrow(out) == 0) return(data.frame())
  out$average <- NA_real_
  out <- .omopAnalysisReconcileRatio(
    out, numerator_col = "sum_value", denominator_col = "cohort_size",
    ratio_col = "average", scale = 1
  )
  out$cohort_size <- NULL
  rownames(out) <- NULL
  out
}

# --- Native FE 1: standardized Table 1 ---------------------------------------

#' \code{dsomop:fe.table1} entry (FeatureExtraction createDefaultTable1)
#' @keywords internal
.omopFeTable1 <- function() {
  name <- "dsomop:fe.table1"
  plot_code <- paste(
    "function(df, params) {",
    "  bin <- df[df$unit == 'person', , drop = FALSE]",
    "  ggplot2::ggplot(bin, ggplot2::aes(x = stats::reorder(level, average),",
    "                                    y = average)) +",
    "    ggplot2::geom_col() + ggplot2::coord_flip() +",
    "    ggplot2::facet_wrap(~ characteristic, scales = 'free_y') +",
    "    ggplot2::labs(x = NULL, y = 'Prevalence')",
    "}", sep = "\n")

  fn <- function(handle, ctx, params) {
    if (is.null(ctx$scoped_cohort)) return(data.frame())
    top_cond <- max(as.integer(params$top_n_condition %||% "20"), 1L)
    top_drug <- max(as.integer(params$top_n_drug %||% "20"), 1L)

    # Block 1 — demographic prevalence (gender/age-group/race/ethnicity).
    demo <- .omopDemographicPrevalence(handle, ctx)

    # Block 2/3 — condition-group + drug-group prevalence (top-N each).
    cond <- .omopCovariatePrevalence(handle, ctx, domain_code = "0", top_n = top_cond)
    drug <- .omopCovariatePrevalence(handle, ctx, domain_code = "1", top_n = top_drug)

    bin_parts <- list()
    if (is.data.frame(demo) && nrow(demo) > 0) {
      demo$unit <- "person"
      bin_parts[[length(bin_parts) + 1L]] <- demo[, c(
        "characteristic", "level", "sum_value", "average", "unit")]
    }
    cov_to_bin <- function(df, characteristic) {
      if (!is.data.frame(df) || nrow(df) == 0) return(NULL)
      data.frame(characteristic = characteristic,
                 level = as.character(df$covariate_name),
                 sum_value = df$sum_value, average = df$average,
                 unit = "person", stringsAsFactors = FALSE)
    }
    bin_parts[[length(bin_parts) + 1L]] <- cov_to_bin(cond, "condition")
    bin_parts[[length(bin_parts) + 1L]] <- cov_to_bin(drug, "drug")
    bin_parts <- Filter(Negate(is.null), bin_parts)
    binary <- if (length(bin_parts) > 0) do.call(rbind, bin_parts) else NULL

    # Block 4 — comorbidity (Charlson) + age distributions (dist rows, clamped).
    como <- .omopComorbidityDistribution(handle, ctx, index_type = "charlson")
    aged <- .omopAgeDistribution(handle, ctx)
    dist_parts <- Filter(function(d) is.data.frame(d) && nrow(d) > 0,
                         list(como, aged))
    dist <- if (length(dist_parts) > 0) do.call(rbind, dist_parts) else NULL

    # Mixed-unit frame: person-unit prevalence rows + dist-unit rows in ONE
    # returned frame. The single gate keys its person branch on ONE count column
    # (sum_value) and DROPS any row whose declared count is NA, so the two
    # populations cannot each declare a different count column. We therefore make
    # sum_value the UNIFIED person-basis column across both populations (binary =
    # prevalence numerator; dist = distinct contributing persons) and pre-apply
    # the dist disclosure controls here so the dist rows are already gate-
    # consistent under the person branch: strip min/max, mask sub-nfilter_dist
    # stats, and band count_value in-fn (the gate then suppresses+bands sum_value
    # uniformly). No row is left with an NA in the single gated column.
    if (!is.null(dist)) {
      if (!all(c("count_value", "n_persons") %in% names(dist))) {
        stop("Table 1 distribution rows lack a distinct-person support basis.",
             call. = FALSE)
      }
      settings <- .omopDisclosureSettings()
      nfd <- settings$nfilter_dist %||% 10L
      bw  <- settings$nfilter_band
      thr <- settings$nfilter_tab
      value_count <- suppressWarnings(as.numeric(dist$count_value))
      person_count <- suppressWarnings(as.numeric(dist$n_persons))
      dist$min_value <- NULL
      dist$max_value <- NULL
      stat_cols <- intersect(c("avg_value", "stdev_value", "p10_value",
                               "p25_value", "median_value", "p75_value",
                               "p90_value"), names(dist))
      small <- is.na(value_count) | is.na(person_count) |
        value_count < nfd | person_count < nfd
      if (any(small)) dist[small, stat_cols] <- NA_real_
      # Unified distinct-person basis plus a separately banded value/episode
      # count. n_persons is internal and is dropped by all_cols below.
      dist$sum_value <- vapply(person_count, .bandCount,
                               numeric(1), band_width = bw)
      dist$count_value <- vapply(value_count, .bandCount,
                                 numeric(1), band_width = bw)
      dist$sum_value[is.na(person_count) | person_count < thr] <- NA_real_
      dist$count_value[is.na(value_count) | value_count < thr] <- NA_real_
      dist$average <- NA_real_
      dist$characteristic <- dist$metric
      dist$level <- dist$metric
      dist$unit <- "dist"
    }

    # Bind into one long frame; columns present per unit, NA elsewhere.
    all_cols <- c("characteristic", "level", "unit", "sum_value", "average",
                  "count_value", "avg_value", "stdev_value", "p10_value",
                  "p25_value", "median_value", "p75_value", "p90_value")
    pad <- function(df) {
      if (is.null(df) || nrow(df) == 0) return(NULL)
      for (cc in setdiff(all_cols, names(df))) df[[cc]] <- NA
      df[, all_cols, drop = FALSE]
    }
    out <- do.call(rbind, Filter(Negate(is.null), list(pad(binary), pad(dist))))
    if (is.null(out) || nrow(out) == 0) return(data.frame())
    rownames(out) <- NULL
    out
  }

  .omopAnalysisEntry(
    name        = name,
    description = paste0("Standardized Table 1 over the scoped cohort: ",
                         "gender / age-group / race / ethnicity prevalence, ",
                         "top condition- and drug-group prevalence (unit=person), ",
                         "and Charlson-comorbidity / age distributions ",
                         "(unit=dist, clamped). Mixed-unit rows."),
    domain      = "person",
    params      = list(
      list(name = "top_n_condition", type = "int", required = FALSE,
           default = "20"),
      list(name = "top_n_drug", type = "int", required = FALSE, default = "20")
    ),
    compute = list(
      kind = "r", sql = NULL, fn = fn,
      plot = list(type = "forest", code = plot_code)
    ),
    dependencies = list(
      tables = c("person", "concept", "condition_occurrence", "drug_exposure"),
      packages = character(0)),
    disclosure = .omopAnalysisDisclosure(
      unit = "person", count_cols = "sum_value"),
    scope = .omopAnalysisScope(accepts_cohort = TRUE, accepts_tables = TRUE,
                               max_tables = 1L),
    mode  = "aggregate",
    meta  = list(adapter = "diagnostic", accepts_cohort = TRUE)
  )
}

# --- Native FE 2: covariate prevalence ---------------------------------------

#' \code{dsomop:fe.prevalence} entry (FeatureExtraction binary covariates)
#' @keywords internal
.omopFePrevalence <- function() {
  name <- "dsomop:fe.prevalence"
  plot_code <- paste(
    "function(df, params) {",
    "  ggplot2::ggplot(df, ggplot2::aes(x = stats::reorder(covariate_name,",
    "                                                       average),",
    "                                   y = average)) +",
    "    ggplot2::geom_col() + ggplot2::coord_flip() +",
    "    ggplot2::labs(x = 'Covariate', y = 'Prevalence')",
    "}", sep = "\n")

  fn <- function(handle, ctx, params) {
    .omopCovariatePrevalence(handle, ctx,
                             domain_code = params$domain_code %||% "0",
                             top_n = as.integer(params$top_n %||% "50"))
  }

  .omopAnalysisEntry(
    name        = name,
    description = paste0("Per-covariate distinct-person count and proportion ",
                         "over all-history events among scoped cohort members, with no cohort-relative date predicate, for a selectable domain ",
                         "(condition/drug/procedure/measurement/observation). ",
                         "Proportion is coupled to the suppressed numerator."),
    domain      = "general",
    params      = list(
      list(name = "domain_code", type = "enum", required = FALSE, default = "0",
           choices = c("0", "1", "2", "3", "4"),
           description = "Covariate domain (0 condition,1 drug,2 procedure,3 measurement,4 observation)."),
      list(name = "time_windows", type = "int", required = FALSE, default = "0",
           choices = "0", description = "Only 0: all-history events among scoped members; no cohort-relative date predicate."),
      list(name = "top_n", type = "int", required = FALSE, default = "50")
    ),
    compute = list(
      kind = "r", sql = NULL, fn = fn,
      plot = list(type = "bar", code = plot_code)
    ),
    dependencies = list(tables = c("condition_occurrence", "concept"),
                        packages = character(0)),
    disclosure = .omopAnalysisDisclosure(
      unit = "person", count_cols = c("sum_value", "cohort_size")),
    scope = .omopAnalysisScope(accepts_cohort = TRUE, accepts_tables = TRUE,
                               max_tables = 1L),
    mode  = "aggregate",
    meta  = list(adapter = "diagnostic", accepts_cohort = TRUE)
  )
}

# --- Native FE 3: continuous covariates --------------------------------------

#' \code{dsomop:fe.continuous} entry (FeatureExtraction continuous covariates)
#' @keywords internal
.omopFeContinuous <- function() {
  name <- "dsomop:fe.continuous"
  plot_code <- paste(
    "function(df, params) {",
    "  ggplot2::ggplot(df, ggplot2::aes(x = covariate_name)) +",
    "    ggplot2::geom_boxplot(ggplot2::aes(lower = p25_value, upper = p75_value,",
    "      middle = median_value, ymin = p10_value, ymax = p90_value),",
    "      stat = 'identity') + ggplot2::coord_flip() +",
    "    ggplot2::labs(x = 'Covariate', y = 'Value')",
    "}", sep = "\n")

  fn <- function(handle, ctx, params) {
    metric <- params$metric %||% "measurement_value"
    out <- if (identical(metric, "age")) {
      .omopAgeDistribution(handle, ctx)
    } else if (identical(metric, "time_in_cohort")) {
      # Reuse the time-in-cohort dist (single covariate row).
      .omopTimeInCohortDistribution(handle, ctx)
    } else {
      # Default: per-measurement-concept value distributions.
      .omopCovariateContinuous(handle, ctx,
                               domain_code = params$domain_code %||% "3",
                               value_kind = "value",
                               top_n = as.integer(params$top_n %||% "50"))
    }
    if (!is.data.frame(out) || nrow(out) == 0L) return(out)
    out$metric <- metric
    if (!"covariate_id" %in% names(out)) out$covariate_id <- NA_integer_
    if (!"covariate_name" %in% names(out)) out$covariate_name <- metric
    # Values are per concept x unit; age and time in cohort carry their
    # public unit name only.
    if (!"unit_concept_id" %in% names(out)) out$unit_concept_id <- NA_real_
    if (!"unit_name" %in% names(out)) {
      out$unit_name <- switch(metric, age = "years", time_in_cohort = "days",
                              NA_character_)
    }
    out[, c("metric", "covariate_id", "covariate_name", "unit_concept_id",
            "unit_name", "count_value", "n_persons", "min_value",
            "max_value", "avg_value", "stdev_value", "p10_value",
            "p25_value", "median_value", "p75_value", "p90_value"),
        drop = FALSE]
  }

  .omopAnalysisEntry(
    name        = name,
    description = paste0("Per-covariate count and avg/sd/median/p10-p90 over the ",
                         "scoped cohort: measurement value distributions, age, ",
                         "or time-in-cohort. Min/max stripped; stats below ",
                         "nfilter_dist masked."),
    domain      = "general",
    params      = list(
      list(name = "metric", type = "enum", required = FALSE,
           default = "measurement_value",
           choices = c("measurement_value", "age", "time_in_cohort")),
      list(name = "domain_code", type = "enum", required = FALSE, default = "3",
           choices = c("3", "4"),
           description = "Value domain for measurement_value (3 measurement,4 observation)."),
      list(name = "top_n", type = "int", required = FALSE, default = "50")
    ),
    compute = list(
      kind = "r", sql = NULL, fn = fn,
      plot = list(type = "box", code = plot_code)
    ),
    dependencies = list(tables = c("measurement", "person", "concept"),
                        packages = character(0)),
    disclosure = .omopAnalysisDisclosure(
      unit = "dist", count_cols = c("count_value", "n_persons"),
      dist_count_col = c("count_value", "n_persons"), min_max = TRUE),
    scope = .omopAnalysisScope(accepts_cohort = TRUE, accepts_tables = TRUE,
                               max_tables = 1L),
    mode  = "aggregate",
    meta  = list(adapter = "diagnostic", accepts_cohort = TRUE)
  )
}

# --- Native FE 4: comorbidity index ------------------------------------------

#' Per-person comorbidity / risk score distribution over the scoped cohort
#'
#' Computes a dsOMOP component-burden approximation: one point for each local
#' condition-concept group with at least one record. It does not reproduce the
#' published weights, tiers, exclusions, event source or cohort-relative
#' windows of the named FeatureExtraction analyses and is therefore not
#' upstream-equivalent. Component groups are resolved as local concept sets
#' with descendants expanded. Returns one dist row that the gate clamps and
#' masks.
#'
#' @param handle CDM handle.
#' @param ctx Run-path ctx (carries \code{scoped_cohort}).
#' @param index_type Character; charlson|dcsi|chads2|cha2ds2vasc|hfrs.
#' @return Data frame with one dist row (metric = the index name).
#' @keywords internal
.omopComorbidityDistribution <- function(handle, ctx, index_type = "charlson") {
  if (is.null(ctx$scoped_cohort)) return(data.frame())
  cohort <- .validateIdentifier(ctx$scoped_cohort, "cohort")
  cond   <- .qualifyTable(handle, "condition_occurrence")
  index_type <- tolower(index_type %||% "charlson")

  # Locally selected component seeds per named index. Descendants are expanded
  # server-side, so each seed stands for one condition sub-tree and contributes
  # one point. An unresolvable seed contributes no component.
  seeds <- switch(index_type,
    "dcsi"        = c(443767L, 4209145L, 4271003L, 321822L, 4030518L),
    "chads2"      = c(316139L, 320128L, 201820L, 381591L, 313217L),
    "cha2ds2vasc" = c(316139L, 320128L, 201820L, 381591L, 313217L, 321822L),
    "hfrs"        = c(316139L, 4182210L, 201820L, 192671L, 198199L),
    # charlson (default) — 17 component roots (myocardial infarction, CHF,
    # cerebrovascular, dementia, COPD, diabetes, renal, malignancy, etc.).
    c(4329847L, 316139L, 381591L, 4182210L, 4063381L, 255573L, 201820L,
      192671L, 4030518L, 443392L, 4178338L, 432851L, 4212540L, 439727L))

  .assertMinPersons(handle = handle, sql = .sql_translate(paste0(
    "SELECT COUNT(DISTINCT subject_id) AS n FROM ", cohort),
    handle$target_dialect))

  # One component-membership sub-select per seed, summed per person into a score;
  # cohort members with no component get a 0 (LEFT JOIN / COALESCE).
  comp_exprs <- character(0)
  for (s in seeds) {
    ids <- .resolveConceptSet(handle, list(concepts = s,
                                           include_descendants = TRUE))
    if (length(ids) == 0) ids <- s
    idlist <- paste(ids, collapse = ", ")
    comp_exprs <- c(comp_exprs, paste0(
      "(CASE WHEN EXISTS (SELECT 1 FROM ", cond, " co WHERE co.person_id = ",
      "c.subject_id AND co.condition_concept_id IN (", idlist,
      ")) THEN 1 ELSE 0 END)"))
  }
  score_expr <- paste(comp_exprs, collapse = " + ")

  vsql <- .sql_translate(paste0(
    "SELECT ", score_expr, " AS v FROM (SELECT DISTINCT subject_id FROM ",
    cohort, ") c"),
    handle$target_dialect)
  vals <- .executeQuery(handle, vsql)
  v <- suppressWarnings(as.numeric(vals$v))
  v <- v[!is.na(v)]
  if (length(v) == 0) {
    return(data.frame(metric = character(0), count_value = integer(0),
                      n_persons = integer(0),
                      stringsAsFactors = FALSE))
  }
  qs <- stats::quantile(v, c(.10, .25, .5, .75, .90), names = FALSE, type = 7)
  data.frame(
    metric       = paste0(index_type, "_index"),
    count_value  = length(v),
    n_persons    = length(v),
    min_value    = min(v),   # stripped by the gate
    max_value    = max(v),   # stripped by the gate
    avg_value    = mean(v),
    stdev_value  = stats::sd(v),
    p10_value    = qs[1], p25_value = qs[2], median_value = qs[3],
    p75_value    = qs[4], p90_value = qs[5],
    stringsAsFactors = FALSE)
}

#' Per-person age distribution over the scoped cohort (dist row helper)
#' @keywords internal
.omopAgeDistribution <- function(handle, ctx) {
  if (is.null(ctx$scoped_cohort)) return(data.frame())
  cohort <- .validateIdentifier(ctx$scoped_cohort, "cohort")
  person <- .qualifyTable(handle, "person")

  .assertMinPersons(handle = handle, sql = .sql_translate(paste0(
    "SELECT COUNT(DISTINCT subject_id) AS n FROM ", cohort),
    handle$target_dialect))

  age_at <- .omopDateDiffDays(handle, "c.cohort_start_date", "p.birth_dt")
  birth_dt <- .omopYearStartDateSql(handle, "p.year_of_birth")
  vsql <- .sql_translate(paste0(
    "SELECT c.subject_id AS person_id, ",
    .omopFloorDivideSql(age_at, 365L), " AS v FROM ", cohort, " c ",
    "INNER JOIN ", person, " p ON p.person_id = c.subject_id"),
    handle$target_dialect)
  vsql <- gsub("p.birth_dt", birth_dt, vsql, fixed = TRUE)
  vals <- .executeQuery(handle, vsql)
  support <- .omopPersonWeightedDistributionValues(vals)
  v <- support$values
  if (length(v) == 0) {
    return(data.frame(metric = character(0), count_value = integer(0),
                      n_persons = integer(0),
                      stringsAsFactors = FALSE))
  }
  qs <- stats::quantile(v, c(.10, .25, .5, .75, .90), names = FALSE, type = 7)
  data.frame(
    metric = "age", count_value = support$count_value,
    n_persons = support$n_persons,
    min_value = min(v), max_value = max(v),
    avg_value = mean(v), stdev_value = stats::sd(v),
    p10_value = qs[1], p25_value = qs[2], median_value = qs[3],
    p75_value = qs[4], p90_value = qs[5],
    stringsAsFactors = FALSE)
}

#' Per-person time-in-cohort distribution over the scoped cohort (dist helper)
#' @keywords internal
.omopTimeInCohortDistribution <- function(handle, ctx) {
  if (is.null(ctx$scoped_cohort)) return(data.frame())
  cohort  <- .validateIdentifier(ctx$scoped_cohort, "cohort")
  end_col <- .omopCohortEndDateCol(handle, cohort)

  .assertMinPersons(handle = handle, sql = .sql_translate(paste0(
    "SELECT COUNT(DISTINCT subject_id) AS n FROM ", cohort),
    handle$target_dialect))

  diff <- .omopDateDiffDays(handle, paste0("c.", end_col), "c.cohort_start_date")
  vsql <- .sql_translate(paste0(
    "SELECT c.subject_id AS person_id, ", diff, " AS v FROM ", cohort, " c"),
    handle$target_dialect)
  vals <- .executeQuery(handle, vsql)
  support <- .omopPersonWeightedDistributionValues(vals)
  v <- support$values
  if (length(v) == 0) {
    return(data.frame(metric = character(0), count_value = integer(0),
                      n_persons = integer(0),
                      stringsAsFactors = FALSE))
  }
  qs <- stats::quantile(v, c(.10, .25, .5, .75, .90), names = FALSE, type = 7)
  data.frame(
    metric = "time_in_cohort", count_value = support$count_value,
    n_persons = support$n_persons,
    min_value = min(v), max_value = max(v),
    avg_value = mean(v), stdev_value = stats::sd(v),
    p10_value = qs[1], p25_value = qs[2], median_value = qs[3],
    p75_value = qs[4], p90_value = qs[5],
    stringsAsFactors = FALSE)
}

#' \code{dsomop:fe.comorbidity_index} dsOMOP component-burden entry
#' @keywords internal
.omopFeComorbidityIndex <- function() {
  name <- "dsomop:fe.comorbidity_index"
  plot_code <- paste(
    "function(df, params) {",
    "  q <- data.frame(p = c(.10,.25,.5,.75,.90),",
    "    v = c(df$p10_value, df$p25_value, df$median_value,",
    "          df$p75_value, df$p90_value))",
    "  ggplot2::ggplot(q, ggplot2::aes(x = factor(p), y = v)) +",
    "    ggplot2::geom_col() +",
    "    ggplot2::labs(x = 'Quantile', y = 'Comorbidity score')",
    "}", sep = "\n")

  fn <- function(handle, ctx, params) {
    .omopComorbidityDistribution(handle, ctx,
                                 index_type = params$index_type %||% "charlson")
  }

  .omopAnalysisEntry(
    name        = name,
    description = paste0("Distribution of a dsOMOP component-burden ",
                         "approximation labelled by Charlson / DCSI / CHADS2 / ",
                         "CHA2DS2-VASc / HFRS. It is not equivalent to OHDSI ",
                         "FeatureExtraction. Min/max clamped; stats below ",
                         "nfilter_dist masked."),
    domain      = "condition",
    params      = list(
      list(name = "index_type", type = "enum", required = FALSE,
           default = "charlson",
           choices = c("charlson", "dcsi", "chads2", "cha2ds2vasc", "hfrs"))
    ),
    compute = list(
      kind = "r", sql = NULL, fn = fn,
      plot = list(type = "histogram", code = plot_code)
    ),
    dependencies = list(tables = c("condition_occurrence"),
                        packages = character(0)),
    disclosure = .omopAnalysisDisclosure(
      unit = "dist", count_cols = c("count_value", "n_persons"),
      dist_count_col = c("count_value", "n_persons"), min_max = TRUE),
    scope = .omopAnalysisScope(accepts_cohort = TRUE, accepts_tables = TRUE,
                               max_tables = 1L),
    mode  = "aggregate",
    meta  = list(
      adapter = "diagnostic",
      accepts_cohort = TRUE,
      method = "component_burden_approximation",
      upstream = "OHDSI/FeatureExtraction",
      upstream_release = "v3.14.0",
      upstream_commit = "53266f0233c2ee7cae127e8669ad35b0d60406ae",
      upstream_equivalent = FALSE
    )
  )
}

# --- Native Characterization 5: target covariates ----------------------------

#' \code{dsomop:char.target_covariates} entry (Characterization aggregate covariates)
#' @keywords internal
.omopCharTargetCovariates <- function() {
  name <- "dsomop:char.target_covariates"
  plot_code <- paste(
    "function(df, params) {",
    "  bin <- df[df$kind == 'binary', , drop = FALSE]",
    "  ggplot2::ggplot(bin, ggplot2::aes(x = stats::reorder(covariate_name,",
    "                                                        average),",
    "                                   y = average)) +",
    "    ggplot2::geom_col() + ggplot2::coord_flip() +",
    "    ggplot2::labs(x = 'Covariate', y = 'Prevalence')",
    "}", sep = "\n")

  fn <- function(handle, ctx, params) {
    if (is.null(ctx$scoped_cohort)) return(data.frame())
    domain   <- params$domain_code %||% "0"
    top_n    <- as.integer(params$top_n %||% "50")
    min_mean <- suppressWarnings(as.numeric(params$min_mean %||% "0"))
    min_count <- suppressWarnings(as.integer(params$min_count %||% "0"))

    # Binary (prevalence) covariates of the target.
    bin <- .omopCovariatePrevalence(handle, ctx, domain_code = domain,
                                    top_n = top_n)
    bin_out <- NULL
    if (is.data.frame(bin) && nrow(bin) > 0) {
      keep <- !is.na(bin$average) & bin$average >= (min_mean %||% 0)
      bin <- bin[keep, , drop = FALSE]
      if (nrow(bin) > 0) {
        bin_out <- data.frame(
          kind = "binary", covariate_id = bin$covariate_id,
          covariate_name = as.character(bin$covariate_name),
          unit_concept_id = NA_real_, unit_name = NA_character_,
          sum_value = bin$sum_value, average = bin$average,
          count_value = NA_real_, avg_value = NA_real_, stdev_value = NA_real_,
          p10_value = NA_real_, p25_value = NA_real_, median_value = NA_real_,
          p75_value = NA_real_, p90_value = NA_real_,
          stringsAsFactors = FALSE)
      }
    }

    # Continuous covariates of the target (measurement value distributions).
    cont <- .omopCovariateContinuous(handle, ctx, domain_code = "3",
                                     value_kind = "value", top_n = top_n)
    cont_out <- NULL
    if (is.data.frame(cont) && nrow(cont) > 0) {
      cont_out <- data.frame(
          kind = "continuous", covariate_id = cont$covariate_id,
          covariate_name = as.character(cont$covariate_name),
          unit_concept_id = cont$unit_concept_id,
          unit_name = as.character(cont$unit_name),
          # sum_value is the UNIFIED person-basis column the single gate keys on
          # (see fe.table1): for a continuous covariate it IS the contributing-
          # person count_value, so a binary and a continuous row both carry a
          # non-NA sum_value and neither population is dropped for an NA count.
          sum_value = cont$count_value, average = NA_real_,
          count_value = cont$count_value, avg_value = cont$avg_value,
          stdev_value = cont$stdev_value, p10_value = cont$p10_value,
          p25_value = cont$p25_value, median_value = cont$median_value,
          p75_value = cont$p75_value, p90_value = cont$p90_value,
          stringsAsFactors = FALSE)
      # Pre-strip the continuous block so the person-unit gate (which does NOT
      # run the dist mask) still releases gate-consistent stats: mask sub-
      # nfilter_dist rows' stats (min/max already absent here) and band the
      # count in-fn (the gate bands sum_value; keep count_value consistent).
      settings <- .omopDisclosureSettings()
      nfd <- settings$nfilter_dist %||% 10L
      bw  <- settings$nfilter_band
      thr <- settings$nfilter_tab
      sc <- c("avg_value", "stdev_value", "p10_value", "p25_value",
              "median_value", "p75_value", "p90_value")
      raw_count <- suppressWarnings(as.numeric(cont_out$count_value))
      small <- !is.na(raw_count) & raw_count < nfd
      if (any(small)) cont_out[small, sc] <- NA_real_
      banded <- vapply(raw_count, .bandCount, numeric(1), band_width = bw)
      banded[is.na(raw_count) | raw_count < thr] <- NA_real_
      cont_out$count_value <- banded
      cont_out$sum_value <- banded
      # min_count is user-controlled, so apply it only to the already-banded
      # support count; otherwise repeated calls can binary-search an exact N.
      keep <- !is.na(banded) & banded >= (min_count %||% 0)
      cont_out <- cont_out[keep, , drop = FALSE]
      if (nrow(cont_out) == 0L) cont_out <- NULL
    }

    out <- do.call(rbind, Filter(Negate(is.null), list(bin_out, cont_out)))
    if (is.null(out) || nrow(out) == 0) return(data.frame())
    rownames(out) <- NULL
    out
  }

  .omopAnalysisEntry(
    name        = name,
    description = paste0("Binary (prevalence) and continuous ",
                         "(count/avg/sd/median/p10-p90) covariates of the scoped ",
                         "cohort, honoring min_mean / min_count thresholds."),
    domain      = "general",
    params      = list(
      list(name = "domain_code", type = "enum", required = FALSE, default = "0",
           choices = c("0", "1", "2", "3", "4"),
           description = "Binary covariate domain (0 condition,1 drug,2 procedure,3 measurement,4 observation)."),
      list(name = "min_mean", type = "number", required = FALSE, default = "0",
           description = "Minimum prevalence for a binary covariate to be returned."),
      list(name = "min_count", type = "int", required = FALSE, default = "0",
           description = "Minimum contributing persons for a continuous covariate."),
      list(name = "top_n", type = "int", required = FALSE, default = "50")
    ),
    compute = list(
      kind = "r", sql = NULL, fn = fn,
      plot = list(type = "bar", code = plot_code)
    ),
    dependencies = list(
      tables = c("condition_occurrence", "measurement", "concept"),
      packages = character(0)),
    disclosure = .omopAnalysisDisclosure(
      unit = "person", count_cols = "sum_value"),
    scope = .omopAnalysisScope(accepts_cohort = TRUE, accepts_tables = TRUE,
                               max_tables = 1L),
    mode  = "aggregate",
    meta  = list(adapter = "diagnostic", accepts_cohort = TRUE)
  )
}

# --- Native PLP 6: covariate summary (prevalence by outcome status) ----------

#' \code{dsomop:plp.covariate_summary} entry (PatientLevelPrediction CovariateSummary)
#' @keywords internal
.omopPlpCovariateSummary <- function() {
  name <- "dsomop:plp.covariate_summary"
  plot_code <- paste(
    "function(df, params) {",
    "  w <- stats::reshape(df[, c('covariate_name','outcome','average')],",
    "    idvar = 'covariate_name', timevar = 'outcome', direction = 'wide')",
    "  names(w) <- make.names(names(w))",
    "  ggplot2::ggplot(w, ggplot2::aes(x = average.0, y = average.1)) +",
    "    ggplot2::geom_point() +",
    "    ggplot2::geom_abline(slope = 1, intercept = 0, linetype = 2) +",
    "    ggplot2::labs(x = 'Prevalence (outcome = 0)',",
    "                  y = 'Prevalence (outcome = 1)')",
    "}", sep = "\n")

  fn <- function(handle, ctx, params) {
    if (is.null(ctx$scoped_cohort)) return(data.frame())
    cohort  <- .validateIdentifier(ctx$scoped_cohort, "cohort")
    concept <- .qualifyTable(handle, "concept",
                             handle$vocab_schema %||% handle$cdm_schema)
    domain  <- params$domain_code %||% "0"
    top_n   <- max(as.integer(params$top_n %||% "50"), 1L)
    out_src <- .omopOutcomeSource(handle, params$outcome_concept_id,
                                  params$outcome_domain_code %||% "0")
    # No outcome -> no split to summarise; return a gate-safe empty frame.
    if (is.null(out_src)) return(data.frame())
    cov_src <- .omopCovariateSource(handle, domain)

    # Per-person outcome status (1 if >= 1 outcome record at/after index, else 0),
    # then per-(covariate, outcome-status) distinct-person prevalence. Both group
    # sizes are distinct-person counts (unit="person"), so the gate suppresses +
    # bands them and couples the proportion to the suppressed numerator.
    cohort_person <- paste0(
      "(SELECT subject_id, MIN(cohort_start_date) AS cohort_start_date FROM ",
      cohort, " GROUP BY subject_id)"
    )
    status <- paste0(
      "(SELECT c.subject_id, (CASE WHEN EXISTS (SELECT 1 FROM ", out_src$table,
      " o WHERE o.", out_src$person_col, " = c.subject_id AND o.",
      out_src$concept_col, " IN (", out_src$id_list, ") AND o.",
      out_src$date_col, " >= c.cohort_start_date) THEN 1 ELSE 0 END) AS outcome ",
      "FROM ", cohort_person, " c)")

    .omopDiagAssertPersons(handle, ctx, cov_src$table, "e", cov_src$person_col)

    # Per-outcome-arm denominators (distinct persons) for the proportion.
    sql <- .sql_translate(paste0(
      "SELECT e.", cov_src$concept_col, " AS covariate_id, ",
      "cc.concept_name AS covariate_name, s.outcome AS outcome, ",
      "COUNT(DISTINCT e.", cov_src$person_col, ") AS sum_value, ",
      "CAST(COUNT(DISTINCT e.", cov_src$person_col, ") AS FLOAT) / ",
      "(SELECT COUNT(*) FROM ", status, " s2 WHERE s2.outcome = s.outcome) ",
      "AS average, (SELECT COUNT(*) FROM ", status,
      " s3 WHERE s3.outcome = s.outcome) AS group_size ",
      "FROM ", cov_src$table, " e ",
      "INNER JOIN ", status, " s ON s.subject_id = e.", cov_src$person_col,
      " LEFT JOIN ", concept, " cc ON cc.concept_id = e.", cov_src$concept_col,
      " GROUP BY e.", cov_src$concept_col, ", cc.concept_name, s.outcome",
      " ORDER BY sum_value DESC"),
      handle$target_dialect)

    df <- .executeQuery(handle, sql)
    if (!is.data.frame(df) || nrow(df) == 0) return(df)
    # Keep the top-N covariates (by max prevalence across arms) — both arms of a
    # kept covariate are retained so the scatter pairs are complete.
    if (length(unique(df$covariate_id)) > top_n) {
      ord <- stats::aggregate(sum_value ~ covariate_id, data = df, FUN = max)
      ord <- .omopBandedTopN(
        ord, support_cols = "sum_value", top_n = top_n,
        key_cols = "covariate_id")
      keep_ids <- ord$covariate_id
      df <- df[df$covariate_id %in% keep_ids, , drop = FALSE]
    }
    df$average <- NA_real_
    df <- .omopAnalysisReconcileRatio(
      df, numerator_col = "sum_value", denominator_col = "group_size",
      ratio_col = "average", scale = 1
    )
    rownames(df) <- NULL
    df
  }

  .omopAnalysisEntry(
    name        = name,
    description = paste0("Per-covariate distinct-person prevalence split by ",
                         "outcome status (cohort split by an outcome concept ",
                         "set; NO model needed) over the scoped cohort."),
    domain      = "general",
    params      = list(
      list(name = "outcome_concept_id", type = "concept_id", required = FALSE,
           default = NULL,
           description = "Outcome concept id (descendants expanded) splitting the cohort."),
      list(name = "outcome_domain_code", type = "enum", required = FALSE,
           default = "0", choices = c("0", "1", "2", "3", "4")),
      list(name = "domain_code", type = "enum", required = FALSE, default = "0",
           choices = c("0", "1", "2", "3", "4"),
           description = "Covariate domain (0 condition,1 drug,2 procedure,3 measurement,4 observation)."),
      list(name = "top_n", type = "int", required = FALSE, default = "50")
    ),
    compute = list(
      kind = "r", sql = NULL, fn = fn,
      plot = list(type = "scatter", code = plot_code)
    ),
    dependencies = list(tables = c("condition_occurrence", "concept"),
                        packages = character(0)),
    disclosure = .omopAnalysisDisclosure(
      unit = "person", count_cols = c("sum_value", "group_size")),
    scope = .omopAnalysisScope(accepts_cohort = TRUE, accepts_tables = TRUE,
                               max_tables = 1L),
    mode  = "aggregate",
    meta  = list(adapter = "diagnostic", accepts_cohort = TRUE)
  )
}

# --- Native two-population helpers --------------------------------------------
#
# TWO-POPULATION ports compare two independently scoped arms. The run path
# resolves their
# scope PER ELEMENT into ctx$scoped_cohorts (a length-2 vector of two
# independently re-gated cohort temp tables; see .omopAnalysisResolveScopePair)
# rather than folding into one cohort. Each fn reads that pair, self-gates BOTH
# arms BEFORE materialising, and returns an aggregate-only frame the ONE gate
# (.omopAnalysisGate) then suppresses + bands. No entry registers its own gate.

#' Resolve, OHDSI-normalise, and self-gate a two-population analysis
#'
#' Reads \code{ctx$scoped_cohorts} (the length-2 vector the run path resolves for
#' a \code{max_tables == 2} kind="r" entry), validates and self-gates each raw
#' arm, then by default creates disjoint effective CohortMethod populations
#' using OHDSI's first-treatment / truncate-to-second rule and re-gates both
#' effective arms before any patient-level frame is pulled. The explicit
#' \code{"preserve"} policy leaves the raw pair intact for overlap diagnostics.
#' Returns NULL when scope was not two-population.
#'
#' @param handle CDM handle.
#' @param ctx Run-path ctx (carries \code{scoped_cohorts}).
#' @param overlap_policy Internal two-arm population policy. The default,
#'   \code{"ohdsi_first"}, mirrors CohortMethod's public default: assign a
#'   person to whichever arm starts first, exclude same-day ties, and truncate
#'   the winning era immediately before the other arm starts. Use
#'   \code{"preserve"} only for diagnostics whose estimand is the overlap.
#' @return list(a = "<validated effective arm A>",
#'   b = "<validated effective arm B>") or NULL.
#' @keywords internal
.omopTwoPopCohorts <- function(handle, ctx,
                               overlap_policy = c("ohdsi_first", "preserve")) {
  overlap_policy <- match.arg(overlap_policy)
  pair <- ctx$scoped_cohorts
  if (is.null(pair) || length(pair) != 2) return(NULL)
  a <- .validateIdentifier(pair[[1]], "cohort")
  b <- .validateIdentifier(pair[[2]], "cohort")
  for (ct in c(a, b)) {
    .assertMinPersons(handle = handle, sql = .sql_translate(paste0(
      "SELECT COUNT(DISTINCT subject_id) AS n FROM ", ct),
      handle$target_dialect))
  }
  if (identical(overlap_policy, "preserve")) return(list(a = a, b = b))

  # OHDSI CohortMethod source audited at commit
  # dd1a2a856ef608547a99d3db2d60d5c872f80dc6:
  # R/SettingsObjects.R (public default) and inst/sql/CreateOrCountCohorts.sql
  # (keep-first / truncate-to-second implementation). The official vignette
  # states the same contract at vignettes/SingleStudies.Rmd lines 209-211:
  # https://github.com/OHDSI/CohortMethod/tree/dd1a2a856ef608547a99d3db2d60d5c872f80dc6
  #
  # Always materialise the effective arms. In particular, do not first COUNT or
  # branch on the intersection: a special "overlap present" failure would turn
  # even a one-person intersection into an observable oracle. Only the ordinary,
  # generic minimum-population gate below can reject an effective arm.
  first_a <- .omopFirstCohortEpisodeSql(handle, a)
  first_b <- .omopFirstCohortEpisodeSql(handle, b)
  effective_sql <- function(first, other) {
    .sql_translate(paste0(
      "SELECT f.subject_id, f.cohort_start_date, ",
      "CASE WHEN o.subject_id IS NOT NULL AND o.cohort_start_date < ",
      "f.cohort_end_date THEN DATEADD(day, -1, o.cohort_start_date) ",
      "ELSE f.cohort_end_date END AS cohort_end_date ",
      "FROM ", first, " f LEFT JOIN ", other,
      " o ON o.subject_id = f.subject_id ",
      "WHERE o.subject_id IS NULL OR ",
      "f.cohort_start_date < o.cohort_start_date"),
      handle$target_dialect)
  }

  created <- character(0)
  complete <- FALSE
  on.exit({
    if (!complete) {
      for (ct in rev(created)) {
        try(.dropTempTable(handle, ct), silent = TRUE)
      }
    }
  }, add = TRUE)

  effective_a <- .reserveTempTableName(handle, "dsomop_cm_effective_a")
  effective_a <- .createTempTable(
    handle, effective_a, effective_sql(first_a, first_b))
  created <- c(created, effective_a)
  effective_b <- .reserveTempTableName(handle, "dsomop_cm_effective_b")
  effective_b <- .createTempTable(
    handle, effective_b, effective_sql(first_b, first_a))
  created <- c(created, effective_b)

  # Re-gate AFTER assignment/truncation. Raw arms may both clear nfilter while
  # one effective arm does not; no patient-level frame or model may be built in
  # that case. .assertMinPersons deliberately emits one generic message without
  # an overlap flag, count, arm label, or attrition detail.
  for (ct in c(effective_a, effective_b)) {
    .assertMinPersons(handle = handle, sql = .sql_translate(paste0(
      "SELECT COUNT(DISTINCT subject_id) AS n FROM ", ct),
      handle$target_dialect))
  }
  complete <- TRUE
  list(a = effective_a, b = effective_b)
}

#' Standardized mean difference between two binary prevalences
#'
#' For a binary covariate the standardized mean difference is
#' \code{(p1 - p2) / sqrt((p1 (1 - p1) + p2 (1 - p2)) / 2)} (the classic
#' Cohen-style SMD on the pooled binomial SD). Computed elementwise; returns
#' \code{NA} where either prevalence is \code{NA} (a suppressed arm) or the
#' pooled SD is zero. Both prevalences MUST already be derived from BANDED
#' counts so the SMD never rests on un-banded inputs.
#'
#' @param p1 Numeric vector; prevalence in arm 1 (from banded counts).
#' @param p2 Numeric vector; prevalence in arm 2 (from banded counts).
#' @return Numeric vector of SMDs (NA where either side is suppressed).
#' @keywords internal
.omopBinarySmd <- function(p1, p2) {
  p1 <- as.numeric(p1); p2 <- as.numeric(p2)
  pooled_sd <- sqrt((p1 * (1 - p1) + p2 * (1 - p2)) / 2)
  smd <- (p1 - p2) / pooled_sd
  smd[is.na(p1) | is.na(p2) | is.na(pooled_sd) | pooled_sd == 0] <- NA_real_
  smd
}

#' Per-covariate two-arm prevalence + SMD over banded counts (shared kernel)
#'
#' The compute kernel shared by \code{char.risk_factor_smd} and
#' \code{cm.covariate_balance}: for each concept in the chosen domain it counts
#' distinct persons in arm A and arm B of the scoped cohort pair, BANDS each arm
#' count + each arm size, recomputes each arm's prevalence from the banded
#' numerator / banded arm size, and computes the SMD from those banded
#' prevalences. Both arm counts are returned (and declared as the entry's
#' \code{count_cols}) so the ONE gate drops any covariate where EITHER arm is
#' below threshold (require both group N >= nfilter) and its idempotent band pass
#' is consistent with the in-fn banding; the SMD is already NA wherever an arm is
#' suppressed. Concepts are translated to names (translation default ON).
#'
#' @param handle CDM handle.
#' @param cohort_a,cohort_b Validated arm cohort temp tables.
#' @param domain_code Character/int domain selector.
#' @param top_n Integer; keep the top-N covariates by max arm count.
#' @param a_label,b_label Character; column-name stems for the two arms
#'   (e.g. "case"/"non_case" or "target"/"comparator").
#' @param smd_col Character; name of the SMD output column.
#' @return Data frame (covariate_id, covariate_name, <a>_sum_value,
#'   <b>_sum_value, <a>_average, <b>_average, <smd_col>).
#' @keywords internal
.omopTwoArmCovariateSmd <- function(handle, cohort_a, cohort_b,
                                    domain_code = "0", top_n = 50L,
                                    a_label = "a", b_label = "b",
                                    smd_col = "smd") {
  concept <- .qualifyTable(handle, "concept",
                           handle$vocab_schema %||% handle$cdm_schema)
  src   <- .omopCovariateSource(handle, domain_code)
  top_n <- max(as.integer(top_n %||% 50L), 1L)

  # Distinct-person count per concept per arm, plus each arm size, in one frame.
  arm_sql <- function(cohort, arm) .sql_translate(paste0(
    "SELECT e.", src$concept_col, " AS covariate_id, cc.concept_name AS ",
    "covariate_name, '", arm, "' AS arm, ",
    "COUNT(DISTINCT e.", src$person_col, ") AS sum_value, ",
    "(SELECT COUNT(DISTINCT subject_id) FROM ", cohort, ") AS arm_n ",
    "FROM ", src$table, " e ",
    "INNER JOIN ", cohort, " c ON c.subject_id = e.", src$person_col,
    " LEFT JOIN ", concept, " cc ON cc.concept_id = e.", src$concept_col,
    " GROUP BY e.", src$concept_col, ", cc.concept_name"),
    handle$target_dialect)
  da <- .executeQuery(handle, arm_sql(cohort_a, "a"))
  db <- .executeQuery(handle, arm_sql(cohort_b, "b"))
  if ((!is.data.frame(da) || nrow(da) == 0) &&
      (!is.data.frame(db) || nrow(db) == 0)) {
    return(data.frame())
  }

  settings <- .omopDisclosureSettings()
  bw  <- settings$nfilter_band
  thr <- settings$nfilter_tab
  band <- function(x) {
    v <- vapply(as.numeric(x), .bandCount, numeric(1), band_width = bw)
    v[is.na(as.numeric(x)) | as.numeric(x) < thr] <- NA_real_
    v
  }

  # Union the concept universe; an arm with no record of a concept => 0 persons.
  ids <- union(da$covariate_id, db$covariate_id)
  names_map <- stats::setNames(
    c(as.character(da$covariate_name), as.character(db$covariate_name)),
    c(da$covariate_id, db$covariate_id))
  a_cnt <- stats::setNames(da$sum_value, da$covariate_id)
  b_cnt <- stats::setNames(db$sum_value, db$covariate_id)
  a_n <- band(if (nrow(da) > 0) da$arm_n[1] else 0L)
  b_n <- band(if (nrow(db) > 0) db$arm_n[1] else 0L)

  a_raw <- as.numeric(a_cnt[as.character(ids)]); a_raw[is.na(a_raw)] <- 0
  b_raw <- as.numeric(b_cnt[as.character(ids)]); b_raw[is.na(b_raw)] <- 0
  a_b <- band(a_raw)
  b_b <- band(b_raw)
  pa <- a_b / a_n; pa[is.na(a_b) | is.na(a_n) | a_n == 0] <- NA_real_
  pb <- b_b / b_n; pb[is.na(b_b) | is.na(b_n) | b_n == 0] <- NA_real_

  out <- data.frame(
    covariate_id   = ids,
    covariate_name = as.character(names_map[as.character(ids)]),
    a_sum_value    = a_b,
    b_sum_value    = b_b,
    a_average      = pa,
    b_average      = pb,
    smd            = .omopBinarySmd(pa, pb),
    stringsAsFactors = FALSE)
  out <- .omopBandedTopN(
    out, support_cols = c("a_sum_value", "b_sum_value"), top_n = top_n,
    key_cols = "covariate_id")
  names(out)[names(out) == "a_sum_value"] <- paste0(a_label, "_sum_value")
  names(out)[names(out) == "b_sum_value"] <- paste0(b_label, "_sum_value")
  names(out)[names(out) == "a_average"]   <- paste0(a_label, "_average")
  names(out)[names(out) == "b_average"]   <- paste0(b_label, "_average")
  names(out)[names(out) == "smd"]         <- smd_col
  rownames(out) <- NULL
  out
}

# --- Native two-population 1: cohort overlap ---------------------------------

#' \code{dsomop:cohortdx.cohort_overlap} entry (CohortDiagnostics)
#' @keywords internal
.omopDiagCohortOverlap <- function() {
  name <- "dsomop:cohortdx.cohort_overlap"
  plot_code <- paste(
    "function(df, params) {",
    "  d <- df[df$category %in% c('a_only','both','b_only'), , drop = FALSE]",
    "  d$category <- factor(d$category, levels = c('a_only','both','b_only'))",
    "  ggplot2::ggplot(d, ggplot2::aes(x = '', y = n, fill = category)) +",
    "    ggplot2::geom_col() +",
    "    ggplot2::labs(x = NULL, y = 'Distinct persons', fill = 'Region')",
    "}", sep = "\n")

  fn <- function(handle, ctx, params) {
    cohorts <- .omopTwoPopCohorts(
      handle, ctx, overlap_policy = "preserve")
    if (is.null(cohorts)) return(data.frame())
    a <- cohorts$a; b <- cohorts$b

    # Distinct-person counts of the three MUTUALLY EXCLUSIVE overlap regions,
    # each a COUNT(DISTINCT subject_id) over a set predicate, returned LONG (one
    # count per row) so the ONE gate suppresses + bands each region. Banding
    # alone does not stop arithmetic: a redundant union row ('either') next to
    # its parts used to pin a suppressed region (54 A-only, 54 B-only and 2 in
    # both released 50 / 50 / either 110, so both = 110 - 54 - 54 = 2). The
    # union is therefore never released; a caller who needs it sums the
    # released regions (the same values, so it adds no information). Other
    # routes that release the cohorts' own sizes stay subject to the usual
    # DataSHIELD differencing qualification.
    in_a <- paste0("subject_id IN (SELECT subject_id FROM ", a, ")")
    in_b <- paste0("subject_id IN (SELECT subject_id FROM ", b, ")")
    union_sql <- paste0(
      "SELECT subject_id FROM ", a, " UNION SELECT subject_id FROM ", b)

    count_of <- function(where_sql) {
      v <- .executeQuery(handle, .sql_translate(paste0(
        "SELECT COUNT(DISTINCT subject_id) AS n FROM (", union_sql,
        ") u WHERE ", where_sql), handle$target_dialect))
      as.numeric(v$n[1])
    }
    both   <- count_of(paste0(in_a, " AND ", in_b))
    a_only <- count_of(paste0(in_a, " AND NOT ", in_b))
    b_only <- count_of(paste0(in_b, " AND NOT ", in_a))

    data.frame(
      category = c("both", "a_only", "b_only"),
      n        = c(both, a_only, b_only),
      stringsAsFactors = FALSE)
  }

  .omopAnalysisEntry(
    name        = name,
    description = paste0("Distinct-person overlap of two scoped populations: ",
                         "the three disjoint regions both / A-only / B-only. ",
                         "unit=person; every region is suppressed + banded. ",
                         "The redundant union is not released (it would pin ",
                         "a suppressed region); sum the released regions ",
                         "for it."),
    domain      = "general",
    params      = list(),
    compute = list(
      kind = "r", sql = NULL, fn = fn,
      plot = list(type = "bar", code = plot_code)
    ),
    dependencies = list(tables = character(0), packages = character(0)),
    disclosure = .omopAnalysisDisclosure(unit = "person", count_cols = "n"),
    scope = .omopAnalysisScope(accepts_cohort = TRUE, accepts_tables = TRUE,
                               max_tables = 2L),
    mode  = "aggregate",
    meta  = list(adapter = "diagnostic", accepts_cohort = TRUE)
  )
}

# --- Native two-population 2: risk-factor SMD --------------------------------

#' \code{dsomop:char.risk_factor_smd} entry (Characterization RiskFactor)
#' @keywords internal
.omopCharRiskFactorSmd <- function() {
  name <- "dsomop:char.risk_factor_smd"
  plot_code <- paste(
    "function(df, params) {",
    "  ggplot2::ggplot(df, ggplot2::aes(x = case_average, y = non_case_average)) +",
    "    ggplot2::geom_point() +",
    "    ggplot2::geom_abline(slope = 1, intercept = 0, linetype = 2) +",
    "    ggplot2::labs(x = 'Prevalence (cases)',",
    "                  y = 'Prevalence (non-cases)')",
    "}", sep = "\n")

  fn <- function(handle, ctx, params) {
    # This characterization entry receives explicitly defined case/non-case
    # populations; it is not a CohortMethod new-user treatment estimand.
    cohorts <- .omopTwoPopCohorts(
      handle, ctx, overlap_policy = "preserve")
    if (is.null(cohorts)) return(data.frame())
    domain <- params$domain_code %||% "0"
    top_n  <- as.integer(params$top_n %||% "50")
    # Arm A = cases (the target/outcome population); arm B = non-cases (the
    # comparison population). Both arm counts are banded, both prevalences are
    # recomputed from banded inputs, and the SMD is NA wherever either arm is
    # suppressed (computed inside the shared kernel).
    out <- .omopTwoArmCovariateSmd(handle, cohorts$a, cohorts$b,
                                   domain_code = domain, top_n = top_n,
                                   a_label = "case", b_label = "non_case",
                                   smd_col = "smd")
    if (!is.data.frame(out) || nrow(out) == 0) return(out)
    min_smd <- suppressWarnings(as.numeric(params$min_smd %||% "0"))
    if (!is.na(min_smd) && min_smd > 0) {
      keep <- is.na(out$smd) | abs(out$smd) >= min_smd
      out <- out[keep, , drop = FALSE]
    }
    rownames(out) <- NULL
    out
  }

  .omopAnalysisEntry(
    name        = name,
    description = paste0("Per-covariate case-vs-non-case distinct-person ",
                         "prevalence and standardized mean difference over two ",
                         "scoped populations (target + outcome). unit=person; ",
                         "both arms gated; SMD suppressed if either side is."),
    domain      = "general",
    params      = list(
      list(name = "domain_code", type = "enum", required = FALSE, default = "0",
           choices = c("0", "1", "2", "3", "4"),
           description = "Covariate domain (0 condition,1 drug,2 procedure,3 measurement,4 observation)."),
      list(name = "min_smd", type = "number", required = FALSE, default = "0",
           description = "Keep only covariates with |SMD| >= this (0 = all)."),
      list(name = "top_n", type = "int", required = FALSE, default = "50")
    ),
    compute = list(
      kind = "r", sql = NULL, fn = fn,
      plot = list(type = "scatter", code = plot_code)
    ),
    dependencies = list(tables = c("condition_occurrence", "concept"),
                        packages = character(0)),
    disclosure = .omopAnalysisDisclosure(
      unit = "person", count_cols = c("case_sum_value", "non_case_sum_value")),
    scope = .omopAnalysisScope(accepts_cohort = TRUE, accepts_tables = TRUE,
                               max_tables = 2L),
    mode  = "aggregate",
    meta  = list(adapter = "diagnostic", accepts_cohort = TRUE)
  )
}

# --- Native two-population 3: covariate balance (before matching) ------------

#' \code{dsomop:cm.covariate_balance} entry (CohortMethod, before matching)
#' @keywords internal
.omopCmCovariateBalance <- function() {
  name <- "dsomop:cm.covariate_balance"
  plot_code <- paste(
    "function(df, params) {",
    "  ggplot2::ggplot(df, ggplot2::aes(x = target_average,",
    "                                   y = comparator_average)) +",
    "    ggplot2::geom_point() +",
    "    ggplot2::geom_abline(slope = 1, intercept = 0, linetype = 2) +",
    "    ggplot2::labs(x = 'Prevalence (target)',",
    "                  y = 'Prevalence (comparator)')",
    "}", sep = "\n")

  fn <- function(handle, ctx, params) {
    cohorts <- .omopTwoPopCohorts(handle, ctx)
    if (is.null(cohorts)) return(data.frame())
    domain <- params$domain_code %||% "0"
    top_n  <- as.integer(params$top_n %||% "50")
    # Arm A = target, arm B = comparator. BEFORE-matching balance only (the
    # federation runs no PS model / matching, so there is no honest "after"
    # column). Std-mean-diff is recomputed from banded inputs in the shared
    # kernel; both arm counts are gated.
    .omopTwoArmCovariateSmd(handle, cohorts$a, cohorts$b,
                            domain_code = domain, top_n = top_n,
                            a_label = "target", b_label = "comparator",
                            smd_col = "std_mean_diff")
  }

  .omopAnalysisEntry(
    name        = name,
    description = paste0("Per-covariate distinct-person prevalence per group and ",
                         "standardized mean difference (BEFORE matching) over a ",
                         "target + comparator scoped pair. unit=person; both ",
                         "groups gated; SMD recomputed from banded inputs."),
    domain      = "general",
    params      = list(
      list(name = "domain_code", type = "enum", required = FALSE, default = "0",
           choices = c("0", "1", "2", "3", "4"),
           description = "Covariate domain (0 condition,1 drug,2 procedure,3 measurement,4 observation)."),
      list(name = "top_n", type = "int", required = FALSE, default = "50")
    ),
    compute = list(
      kind = "r", sql = NULL, fn = fn,
      plot = list(type = "scatter", code = plot_code)
    ),
    dependencies = list(tables = c("condition_occurrence", "concept"),
                        packages = character(0)),
    disclosure = .omopAnalysisDisclosure(
      unit = "person",
      count_cols = c("target_sum_value", "comparator_sum_value")),
    scope = .omopAnalysisScope(accepts_cohort = TRUE, accepts_tables = TRUE,
                               max_tables = 2L),
    mode  = "aggregate",
    meta  = list(adapter = "diagnostic", accepts_cohort = TRUE)
  )
}

#' Emit the native re-implemented OHDSI diagnostic entries
#'
#' All kind="r", scope via \code{ctx$scoped_cohort} (the cohort IS the
#' analysis population), and funnel through the ONE gate
#' (\code{\link{.omopAnalysisGate}}). No entry registers its own gate.
#'
#' @param handle CDM handle (signature parity; not queried at build time).
#' @return Named list of \code{omop_analysis_entry} objects keyed by name.
#' @keywords internal
.omopAnalysisDiagnosticEntries <- function(handle) {
  entries <- list(
    .omopDiagIncidenceRate(),
    .omopDiagIndexEventBreakdown(),
    .omopDiagTimeDistribution(),
    .omopDiagFollowupDistribution(),
    .omopDiagTimeToEvent(),
    .omopDiagVisitContext(),
    # FeatureExtraction / Characterization / PLP single-cohort ports.
    .omopFeTable1(),
    .omopFePrevalence(),
    .omopFeContinuous(),
    .omopFeComorbidityIndex(),
    .omopCharTargetCovariates(),
    # Characterization dechallenge/rechallenge (canonical native port; lives in
    # ohdsi_pack_characterization.R, which also exposes the legacy OHDSI-id alias).
    .omopCharDechallengeRechallenge(),
    .omopPlpCovariateSummary(),
    # PLP target-population attrition + the four fitted-model PLP natives (all
    # canonical; live in ohdsi_pack_plp.R, which also exposes the legacy OHDSI-id
    # delegates). The fitted-model entries fit a logistic model IN-SESSION over the
    # scoped target population and emit ONLY disclosure-safe aggregates (the
    # R-in-session principle, same shape as .omopCmPropensityEntry below). Like the
    # other PLP/diagnostic ports they are meaningless un-scoped (return an empty
    # frame), so they are marked requires_cohort by the forcing pass below.
    .omopPlpAttrition(),
    .omopPlpPerformance(),
    .omopPlpCalibration(),
    .omopPlpThreshold(),
    .omopPlpDiagnostic(),
    # Two-population ports (max_tables = 2; resolved via ctx$scoped_cohorts).
    .omopDiagCohortOverlap(),
    .omopCharRiskFactorSmd(),
    .omopCmCovariateBalance(),
    # CohortMethod propensity-score distribution: a NEW canonical entry (no OHDSI
    # twin) that FITS a propensity glm in-session over the scoped pair and emits
    # only the gated PS histogram + equipoise + AUC. It is the disclosure-safe PS
    # substrate cm_diagnostics_summary defers its equipoise / ps_auc to. Lives in
    # ohdsi_pack_cohortmethod.R; gated empty un-scoped, so requires_cohort below.
    .omopCmPropensityEntry()
  )
  # Every native diagnostic computes over the SCOPED cohort (the cohort IS the
  # analysis population): its fn returns an empty frame when un-scoped. Mark them
  # all requires_cohort so the run path turns an un-scoped run into a CLEAR error
  # instead of a silently empty (gate-safe) frame (see .omopAnalysisRun). This is
  # the single place that knows the whole diagnostic family, so the flag never
  # drifts from the fn guard.
  entries <- lapply(entries, function(e) {
    e$scope$requires_cohort <- TRUE
    e
  })
  # Canonical short-id aliases of the live OHDSI CohortMethod ports
  # (ohdsi_pack_cohortmethod.R). They are FAITHFUL re-labels of their
  # "dsomop:ohdsi.cohort_method.*" twins — same compute$fn / disclosure / scope —
  # so they MUST preserve their twin's requires_cohort (cm_attrition keeps the
  # whole-DB requires_cohort=FALSE semantics, cm_result returns a gate-safe empty
  # frame un-scoped). Appended AFTER the forcing pass above so they retain exactly
  # the scope their builders set, never diverging from the twin.
  cm_aliases <- list(
    .omopCmAttritionCanonicalEntry(),
    .omopCmMdrrCanonicalEntry(),
    # PLR-4-cm-interaction (lives in ohdsi_pack_cm_interaction.R): the live
    # R-in-session effect-MODIFICATION estimate (per-subgroup HR/RR + CI). Like
    # cm.mdrr it returns a gate-safe empty frame un-scoped, so it is appended here
    # (after the forcing pass) to keep its builder's requires_cohort = FALSE.
    .omopCmInteractionCanonicalEntry(),
    .omopCmDiagnosticsSummaryCanonicalEntry(),
    # Live R-in-session Kaplan-Meier curve (cm_kaplan_meier_dist twin): a coarse
    # fixed-grid per-arm survival curve fit by survival::survfit over the scoped
    # pair, with banded at-risk/event counts and a survival_probability rebuilt
    # from those banded counts. Like cm.mdrr it returns a gate-safe empty frame
    # un-scoped, so it is appended here (after the forcing pass) to keep its
    # builder's requires_cohort = FALSE.
    .omopCmKaplanMeierCanonicalEntry(),
    # The FITTED comparative effect (HR via survival::coxph / RR via Poisson glm)
    # cm.mdrr declared out-of-scope: a NEW canonical native (no OHDSI twin) that
    # fits the model IN-SESSION over the scoped pair and emits only the gated
    # estimate + CI + log-estimate/SE alongside the per-arm count substrate. Like
    # cm.mdrr it returns a gate-safe empty frame un-scoped, so it is appended here
    # (after the forcing pass) to keep its builder's requires_cohort = FALSE.
    .omopCmEffectEstimateCanonicalEntry()
  )
  entries <- c(entries, cm_aliases)
  stats::setNames(entries, vapply(entries, function(e) e$name, character(1)))
}

# --- Registry (build-once + cache) -------------------------------------------

#' Warn (never fail) about missing entry dependencies
#'
#' Mirrors the "warn-if-missing" dependency contract: an entry whose declared
#' tables are absent from the DB, or whose declared packages are not installed,
#' is still registered (so it is discoverable), but a single grouped warning is
#' emitted at build time so a data controller sees what is non-runnable.
#'
#' @param handle CDM handle.
#' @param entries List of entries.
#' @return invisible(NULL); emits at most one warning.
#' @keywords internal
.omopAnalysisWarnDeps <- function(handle, entries) {
  bp <- tryCatch(.buildBlueprint(handle), error = function(e) NULL)
  present <- if (!is.null(bp)) bp$tables$table_name[bp$tables$present_in_db] else character(0)

  missing_tbls <- character(0)
  missing_pkgs <- character(0)
  for (e in entries) {
    tabs <- e$dependencies$tables %||% character(0)
    miss_t <- setdiff(tabs, present)
    if (length(miss_t) > 0) missing_tbls <- c(missing_tbls, miss_t)
    for (pkg in (e$dependencies$packages %||% character(0))) {
      if (!requireNamespace(pkg, quietly = TRUE)) missing_pkgs <- c(missing_pkgs, pkg)
    }
  }
  missing_tbls <- unique(missing_tbls)
  missing_pkgs <- unique(missing_pkgs)
  if (length(missing_tbls) > 0 || length(missing_pkgs) > 0) {
    warning("analysis catalog: some entries depend on resources not present: ",
            if (length(missing_tbls) > 0) paste0("tables {",
              paste(missing_tbls, collapse = ", "), "} ") else "",
            if (length(missing_pkgs) > 0) paste0("packages {",
              paste(missing_pkgs, collapse = ", "), "}") else "",
            call. = FALSE)
  }
  invisible(NULL)
}

# --- Adapter 4: pluggable third-party analysis packs -------------------------

#' Scan installed packages for the analysis-pack DESCRIPTION fields (cached)
#'
#' The handle-INDEPENDENT half of pack discovery: a single
#' \code{utils::installed.packages(fields=)} pass reads both opt-in fields for
#' every installed package at once (far cheaper than one
#' \code{packageDescription} per package). The result is cached on
#' \code{.dsomop_env} because the installed package set does not change within an
#' R session — so the disk scan runs once per process, not once per handle.
#' Discovery is disabled by default. Controllers must set
#' \code{options(dsomop.analysis_pack_allowlist =
#' c(package = "exact.version"))}; only exact package/version matches are
#' executable. Pass \code{force=TRUE} to rescan (used by tests).
#'
#' @param force Logical; rescan even if cached.
#' @return Data frame with columns \code{pkg}, \code{version}, \code{prefix},
#'   and \code{spec} for each allowlisted package declaring
#'   \code{Config/dsOMOP/AnalysisCollection}.
#' @keywords internal
.omopAnalysisPackScan <- function(force = FALSE) {
  allowlist <- getOption("dsomop.analysis_pack_allowlist", character(0))
  if (is.null(allowlist)) allowlist <- character(0)
  if (!is.character(allowlist) || anyNA(allowlist) ||
      (length(allowlist) > 0L &&
       (is.null(names(allowlist)) || anyNA(names(allowlist)) ||
        any(!nzchar(names(allowlist))) || any(!nzchar(allowlist)) ||
        anyDuplicated(names(allowlist))))) {
    stop("dsomop.analysis_pack_allowlist must be a named character vector of ",
         "package = exact.version entries.", call. = FALSE)
  }
  cache_key <- paste(names(allowlist), allowlist, sep = "=", collapse = "|")
  if (!force && exists("analysis_pack_scan", envir = .dsomop_env,
                       inherits = FALSE)) {
    cached <- get("analysis_pack_scan", envir = .dsomop_env, inherits = FALSE)
    if (identical(attr(cached, "allowlist_key"), cache_key)) return(cached)
  }
  empty <- data.frame(pkg = character(0), version = character(0),
                      prefix = character(0),
                      spec = character(0), stringsAsFactors = FALSE)
  attr(empty, "allowlist_key") <- cache_key
  if (length(allowlist) == 0L) {
    assign("analysis_pack_scan", empty, envir = .dsomop_env)
    return(empty)
  }
  ip <- tryCatch(
    utils::installed.packages(fields = c("Config/dsOMOP/AnalysisCollection",
                                         "Config/dsOMOP/AnalysisPrefix")),
    error = function(e) NULL)
  if (is.null(ip) || nrow(ip) == 0 ||
      !"Config/dsOMOP/AnalysisCollection" %in% colnames(ip)) {
    assign("analysis_pack_scan", empty, envir = .dsomop_env)
    return(empty)
  }
  collection <- ip[, "Config/dsOMOP/AnalysisCollection"]
  prefix <- if ("Config/dsOMOP/AnalysisPrefix" %in% colnames(ip)) {
    ip[, "Config/dsOMOP/AnalysisPrefix"]
  } else rep(NA_character_, nrow(ip))
  package_names <- ip[, "Package"]
  package_versions <- ip[, "Version"]
  permitted <- package_names %in% names(allowlist) &
    package_versions == unname(allowlist[package_names])
  keep <- !is.na(collection) & nzchar(trimws(collection)) & permitted
  scan <- if (any(keep)) {
    pkgs <- ip[keep, "Package"]
    versions <- ip[keep, "Version"]
    pfx  <- trimws(prefix[keep])
    pfx[is.na(pfx) | !nzchar(pfx)] <- pkgs[is.na(pfx) | !nzchar(pfx)]
    data.frame(pkg = unname(pkgs), version = unname(versions),
               prefix = unname(pfx),
               spec = trimws(unname(collection[keep])),
               stringsAsFactors = FALSE)
  } else empty
  unavailable <- setdiff(names(allowlist), package_names[permitted])
  if (length(unavailable) > 0L) {
    warning("Allowlisted dsOMOP analysis pack(s) are absent or have a ",
            "different version: ", paste(unavailable, collapse = ", "), ".",
            call. = FALSE)
  }
  attr(scan, "allowlist_key") <- cache_key
  assign("analysis_pack_scan", scan, envir = .dsomop_env)
  scan
}

#' Validate and normalize an external pack output contract
#'
#' External analysis code is installed by a server administrator, but its
#' result still crosses the DataSHIELD release boundary. The contract is closed:
#' every output column has one semantic role and no runtime column may appear
#' outside this list.
#'
#' @param entry An analysis entry.
#' @param package Contributing package name.
#' @param final_id Namespaced analysis id.
#' @return Normalized output contract.
#' @keywords internal
.omopAnalysisNormalizeOutputContract <- function(entry, package, final_id) {
  label <- paste0("Analysis pack '", package, "' entry '", final_id,
                  "' output_contract")
  fail <- function(...) stop(label, ": ", ..., call. = FALSE)
  contract <- entry$meta$output_contract
  if (!is.list(contract) || is.null(names(contract)) ||
      any(!nzchar(names(contract))) || anyDuplicated(names(contract))) {
    fail("must be a uniquely named list.")
  }
  unknown <- setdiff(names(contract), c("version", "columns", "max_rows"))
  if (length(unknown) > 0L) {
    fail("unknown field(s): ", paste(unknown, collapse = ", "), ".")
  }
  version <- suppressWarnings(as.numeric(contract$version))
  if (length(version) != 1L || is.na(version) || !is.finite(version) ||
      version != 1) {
    fail("version must be exactly 1.")
  }
  max_rows <- suppressWarnings(as.numeric(contract$max_rows))
  if (length(max_rows) != 1L || is.na(max_rows) || !is.finite(max_rows) ||
      max_rows != floor(max_rows) || max_rows < 1L ||
      max_rows > .Machine$integer.max) {
    fail("max_rows must be one positive integer.")
  }

  columns <- contract$columns
  if (!is.list(columns) || length(columns) == 0L || is.null(names(columns)) ||
      any(!nzchar(names(columns))) || anyDuplicated(names(columns))) {
    fail("columns must be a non-empty uniquely named list.")
  }
  if (any(!grepl("^[A-Za-z][A-Za-z0-9_]*$", names(columns)))) {
    fail("column names must be bare identifiers.")
  }
  settings <- .omopDisclosureSettings()
  mode <- entry$mode %||% "aggregate"
  if (!is.character(mode) || length(mode) != 1L || is.na(mode) ||
      !mode %in% c("aggregate", "assign")) {
    fail("entry mode must be aggregate or assign.")
  }
  if (length(columns) > settings$max_output_columns) {
    fail("declares more columns than the server output-column cap.")
  }
  aggregate_semantics <- c(
    "count", "metric", "ratio", "concept_id", "category", "date_band",
    "logical", "relative_day", "duration"
  )
  assign_semantics <- c(
    "person_key", "count", "measure", "concept_id", "category",
    "date_band", "logical", "relative_day", "duration"
  )
  allowed_semantics <- if (identical(mode, "assign")) {
    assign_semantics
  } else {
    aggregate_semantics
  }
  normalized <- vector("list", length(columns))
  names(normalized) <- names(columns)

  for (column in names(columns)) {
    spec <- columns[[column]]
    if (!is.list(spec) || is.null(names(spec)) ||
        any(!nzchar(names(spec))) || anyDuplicated(names(spec))) {
      fail("column '", column, "' must have a uniquely named specification.")
    }
    semantic <- tolower(trimws(as.character(spec$semantic %||% "")))
    if (length(semantic) != 1L || is.na(semantic) ||
        !semantic %in% allowed_semantics) {
      fail("column '", column, "' has unsupported semantic '", semantic,
           "' for mode '", mode, "'.")
    }
    allowed_fields <- switch(semantic,
      category = c("semantic", "levels"),
      date_band = c("semantic", "levels"),
      metric = c("semantic", "basis", "min", "max"),
      measure = c("semantic", "min", "max"),
      relative_day = c("semantic", "basis", "min", "max"),
      duration = c("semantic", "basis", "min", "max"),
      ratio = c("semantic", "numerator", "denominator", "scale"),
      "semantic"
    )
    unknown_fields <- setdiff(names(spec), allowed_fields)
    if (length(unknown_fields) > 0L) {
      fail("column '", column, "' has unknown field(s): ",
           paste(unknown_fields, collapse = ", "), ".")
    }

    lower_name <- tolower(column)
    is_person_key <- lower_name %in% tolower(.PERSON_KEY_COLS())
    known_identifier <- lower_name %in% tolower(c(
      .identifierColumns(), .EPISODE_KEY_COLS()
    ))
    if (is_person_key &&
        !(identical(mode, "assign") && identical(semantic, "person_key") &&
          identical(lower_name, "person_id"))) {
      fail("person/subject identifiers are forbidden except person_id with ",
           "semantic person_key in assign mode.")
    }
    if (known_identifier && !is_person_key) {
      fail("column '", column, "' is a raw row/entity identifier.")
    }
    if (grepl("_id$", lower_name) && !known_identifier &&
        !identical(semantic, "concept_id") &&
        !identical(semantic, "category")) {
      fail("identifier-like column '", column,
           "' must be a concept_id or closed category.")
    }
    if (identical(semantic, "concept_id") &&
        !grepl("(^|_)concept_id$", lower_name)) {
      fail("column '", column,
           "' declares concept_id semantics but is not a concept-id field.")
    }
    if (.detectSensitiveColumns(column)) {
      fail("column '", column, "' is sensitive/free-text by policy.")
    }
    exact_date_name <- grepl(
      "(^|_)(date|datetime|timestamp)($|_)", lower_name, perl = TRUE
    )
    if (exact_date_name && !identical(semantic, "date_band")) {
      fail("column '", column,
           "' is an exact date/datetime field; use a contracted date_band or ",
           "relative_day instead.")
    }

    normalized_spec <- list(semantic = semantic)
    if (semantic %in% c("category", "date_band")) {
      levels <- as.character(spec$levels %||% character(0))
      if (length(levels) == 0L || anyNA(levels) || any(!nzchar(levels)) ||
          anyDuplicated(levels) ||
          length(levels) > settings$nfilter_levels_max ||
          any(nchar(levels) > settings$nfilter_stringShort)) {
        fail("column '", column, "' requires unique short levels within the ",
             "server level cap.")
      }
      if (any(grepl(
        paste0("^([0-9]{4}[-/][0-9]{1,2}[-/][0-9]{1,2}|",
               "[0-9]{1,2}[-/.][0-9]{1,2}[-/.][0-9]{4})([ T].*)?$"),
        levels, perl = TRUE
      ))) {
        fail("column '", column, "' levels contain exact date/datetime values.")
      }
      normalized_spec$levels <- levels
    }
    if (semantic %in% c("metric", "measure", "relative_day", "duration")) {
      lower <- suppressWarnings(as.numeric(spec$min))
      upper <- suppressWarnings(as.numeric(spec$max))
      if (length(lower) != 1L || length(upper) != 1L || is.na(lower) ||
          is.na(upper) || !is.finite(lower) || !is.finite(upper) ||
          lower > upper) {
        fail("column '", column,
             "' requires finite min and max bounds.")
      }
      normalized_spec$min <- lower
      normalized_spec$max <- upper
      if (!identical(mode, "assign")) {
        basis <- unique(as.character(spec$basis %||% character(0)))
        if (length(basis) == 0L || anyNA(basis) || any(!nzchar(basis))) {
          fail("aggregate column '", column,
               "' requires one or more count-basis columns.")
        }
        normalized_spec$basis <- basis
      }
    }
    if (identical(semantic, "ratio")) {
      numerator <- as.character(spec$numerator %||% "")
      denominator <- as.character(spec$denominator %||% "")
      scale <- suppressWarnings(as.numeric(spec$scale %||% 1))
      if (length(numerator) != 1L || !nzchar(numerator) ||
          length(denominator) != 1L || !nzchar(denominator) ||
          length(scale) != 1L || is.na(scale) || !is.finite(scale) ||
          scale <= 0) {
        fail("ratio column '", column,
             "' requires numerator, denominator and a positive finite scale.")
      }
      normalized_spec$numerator <- numerator
      normalized_spec$denominator <- denominator
      normalized_spec$scale <- scale
    }
    normalized[[column]] <- normalized_spec
  }

  semantics <- vapply(normalized, `[[`, character(1L), "semantic")
  if (identical(mode, "assign")) {
    person_columns <- names(semantics)[semantics == "person_key"]
    if (!identical(person_columns, "person_id")) {
      fail("assign mode requires exactly one person_id/person_key column.")
    }
  } else {
    disc <- entry$disclosure
    unit <- if (is.list(disc)) disc$unit %||% "" else ""
    if (!is.list(disc) || !is.character(unit) || length(unit) != 1L ||
        is.na(unit) || !unit %in% c("person", "record", "dist") ||
        !identical(disc$gate %||% "", "distinct_person")) {
      fail("aggregate disclosure must use unit person/record/dist and ",
           "gate distinct_person.")
    }
    count_columns <- names(semantics)[semantics == "count"]
    declared_counts <- disc$count_cols %||% character(0)
    if (!is.character(declared_counts) || anyNA(declared_counts) ||
        any(!nzchar(declared_counts)) || anyDuplicated(declared_counts) ||
        length(count_columns) == 0L ||
        !setequal(count_columns, declared_counts)) {
      fail("count semantic columns must exactly match disclosure$count_cols.")
    }
    if (identical(unit, "record")) {
      person_basis <- as.character(disc$person_id_col %||% character(0))
      if (length(person_basis) != 1L || !person_basis %in% count_columns) {
        fail("record outputs require one contracted person-count basis in ",
             "disclosure$person_id_col.")
      }
    }
    for (column in names(normalized)) {
      spec <- normalized[[column]]
      if (!is.null(spec$basis) && !all(spec$basis %in% count_columns)) {
        fail("column '", column, "' references a non-count basis.")
      }
      if (identical(spec$semantic, "ratio") &&
          (!spec$numerator %in% count_columns ||
           !spec$denominator %in% count_columns)) {
        fail("ratio column '", column,
             "' must reference contracted count columns.")
      }
    }
  }

  list(version = 1L, columns = normalized, max_rows = as.integer(max_rows))
}

#' Validate and mark one third-party analysis entry
#'
#' @param entry Candidate entry returned by a pack registrar.
#' @param package Contributing package name.
#' @param final_id Namespaced catalog id.
#' @param package_version Exact allowlisted package version, when discovered.
#' @return Validated entry marked as external.
#' @keywords internal
.omopAnalysisValidateExternalEntry <- function(entry, package, final_id,
                                               package_version = NULL) {
  if (!is.list(entry) || !inherits(entry, "omop_analysis_entry")) {
    stop("Analysis pack '", package, "' entry '", final_id,
         "' must be built with omopAnalysisEntry().", call. = FALSE)
  }
  if (!is.list(entry$meta) || !is.list(entry$compute) ||
      !is.list(entry$disclosure) || !is.list(entry$scope)) {
    stop("Analysis pack '", package, "' entry '", final_id,
         "' has a malformed entry contract.", call. = FALSE)
  }
  mode <- entry$mode %||% ""
  if (!is.character(mode) || length(mode) != 1L || is.na(mode) ||
      !mode %in% c("aggregate", "assign")) {
    stop("Analysis pack '", package, "' entry '", final_id,
         "' has an unsupported mode.", call. = FALSE)
  }
  kind <- entry$compute$kind %||% ""
  if (!is.character(kind) || length(kind) != 1L || is.na(kind) ||
      !kind %in% c("sql", "r")) {
    stop("Analysis pack '", package, "' entry '", final_id,
         "' must use exactly one compute kind: sql or r.", call. = FALSE)
  }
  if (identical(kind, "r") && !is.function(entry$compute$fn)) {
    stop("Analysis pack '", package, "' entry '", final_id,
         "' has no compute function.", call. = FALSE)
  }
  if (identical(kind, "sql") &&
      (!is.character(entry$compute$sql) || length(entry$compute$sql) != 1L ||
       is.na(entry$compute$sql) || !nzchar(entry$compute$sql))) {
    stop("Analysis pack '", package, "' entry '", final_id,
         "' has no SQL template.", call. = FALSE)
  }
  entry$name <- final_id
  entry$meta$output_contract <- .omopAnalysisNormalizeOutputContract(
    entry, package, final_id
  )
  entry$meta$adapter <- "external_pack"
  entry$meta$external_pack <- TRUE
  entry$meta$pack_package <- package
  entry$meta$pack_version <- package_version
  entry$meta$pack_contract_version <- 1L
  # No external entry may opt itself into privileged native gate branches.
  entry$meta$public_vocabulary_metadata <- NULL
  entry$meta$tool_id <- NULL
  entry$meta$table_name <- NULL
  entry$meta$analysis_id <- NULL
  if (identical(mode, "aggregate") &&
      identical(entry$disclosure$unit, "dist")) {
    semantics <- vapply(entry$meta$output_contract$columns, `[[`,
                        character(1L), "semantic")
    entry$disclosure$dist_count_col <- names(semantics)[semantics == "count"]
    entry$disclosure$summary_cols <- names(semantics)[
      semantics %in% c("metric", "relative_day", "duration")
    ]
  }
  entry$meta$pooling_contract <- if (identical(mode, "aggregate")) {
    .omopAnalysisValidatePoolingContract(
      .omopExternalPoolingContract(entry), final_id
    )
  } else NULL
  entry
}

#' Enforce the closed output contract of an external analysis pack
#'
#' @param df Candidate result.
#' @param entry Validated external entry.
#' @param assign Whether this is an assign-mode result.
#' @param phase Raw result or final post-gate/pseudonymization result.
#' @return Validated result, with contracted metrics masked and ratios rebuilt
#'   during the final aggregate phase.
#' @keywords internal
.omopAnalysisExternalOutputFirewall <- function(df, entry, assign = FALSE,
                                                phase = c("raw", "final")) {
  if (!isTRUE(entry$meta$external_pack)) return(df)
  phase <- match.arg(phase)
  package <- entry$meta$pack_package %||% "unknown"
  contract <- .omopAnalysisNormalizeOutputContract(entry, package, entry$name)
  fail <- function(...) {
    stop("Analysis pack '", package, "' entry '", entry$name,
         "' output rejected: ", ..., call. = FALSE)
  }
  if (!is.data.frame(df)) {
    fail("result must be a data.frame.")
  }
  if (is.null(names(df)) || any(!nzchar(names(df))) || anyDuplicated(names(df))) {
    fail("result columns must be uniquely named.")
  }

  settings <- .omopDisclosureSettings()
  server_row_cap <- suppressWarnings(as.numeric(getOption(
    if (assign) "dsomop.max_memory_rows" else "dsomop.max_analysis_rows",
    if (assign) 1000000L else 5000L
  )))
  if (length(server_row_cap) != 1L || is.na(server_row_cap) ||
      !is.finite(server_row_cap) || server_row_cap != floor(server_row_cap) ||
      server_row_cap < 1L) {
    fail("server row-limit option is invalid.")
  }
  row_cap <- min(contract$max_rows, server_row_cap)
  if (nrow(df) > row_cap) {
    fail("result exceeds the row limit of ", row_cap, ".")
  }
  if (ncol(df) > settings$max_output_columns) {
    fail("result exceeds the server column limit of ",
         settings$max_output_columns, ".")
  }

  declared <- names(contract$columns)
  for (column in names(df)) {
    lower <- tolower(column)
    spec <- contract$columns[[column]]
    semantic <- spec$semantic %||% ""
    is_person_key <- lower %in% tolower(.PERSON_KEY_COLS())
    if (is_person_key &&
        !(assign && identical(column, "person_id") &&
          identical(semantic, "person_key"))) {
      fail("person/subject identifier column '", column, "' is forbidden.")
    }
    if (lower %in% tolower(c(.identifierColumns(), .EPISODE_KEY_COLS())) &&
        !is_person_key) {
      fail("raw identifier column '", column, "' is forbidden.")
    }
    if (.detectSensitiveColumns(column)) {
      fail("sensitive/free-text column '", column, "' is forbidden.")
    }
    values <- df[[column]]
    exact_date_name <- grepl(
      "(^|_)(date|datetime|timestamp)($|_)", lower, perl = TRUE
    ) && !identical(semantic, "date_band")
    exact_date_class <- inherits(values, "Date") || inherits(values, "POSIXt")
    exact_date_value <- (is.character(values) || is.factor(values)) &&
      any(grepl(
        paste0("^([0-9]{4}[-/][0-9]{1,2}[-/][0-9]{1,2}|",
               "[0-9]{1,2}[-/.][0-9]{1,2}[-/.][0-9]{4})([ T].*)?$"),
        as.character(values), perl = TRUE
      ), na.rm = TRUE)
    if (exact_date_name || exact_date_class || exact_date_value) {
      fail("exact date/datetime column or value '", column, "' is forbidden.")
    }
  }
  extra <- setdiff(names(df), declared)
  missing <- setdiff(declared, names(df))
  if (length(extra) > 0L) {
    fail("undeclared column(s): ", paste(extra, collapse = ", "), ".")
  }
  if (length(missing) > 0L) {
    fail("declared column(s) missing: ", paste(missing, collapse = ", "), ".")
  }
  if (!identical(names(df), declared)) {
    fail("result column order does not match the declared contract.")
  }

  for (column in declared) {
    spec <- contract$columns[[column]]
    semantic <- spec$semantic
    values <- df[[column]]
    numeric_values <- suppressWarnings(as.numeric(values))
    if (semantic %in% c("count", "concept_id")) {
      valid <- is.numeric(values) || is.integer(values) ||
        inherits(values, "integer64")
      if (!valid || any(!is.na(numeric_values) &
          (!is.finite(numeric_values) | numeric_values < 0 |
           numeric_values != floor(numeric_values)))) {
        fail("column '", column, "' violates ", semantic, " semantics.")
      }
    } else if (semantic %in% c("metric", "measure", "ratio", "relative_day",
                               "duration")) {
      valid <- is.numeric(values) || is.integer(values) ||
        inherits(values, "integer64")
      if (!valid || any(!is.na(numeric_values) & !is.finite(numeric_values))) {
        fail("column '", column, "' must contain finite numeric values.")
      }
      if (!identical(semantic, "ratio") &&
          any(!is.na(numeric_values) &
              (numeric_values < spec$min | numeric_values > spec$max))) {
        fail("column '", column, "' is outside its contracted range.")
      }
    } else if (semantic %in% c("category", "date_band")) {
      if (!is.atomic(values) ||
          any(!is.na(values) & !as.character(values) %in% spec$levels)) {
        fail("column '", column, "' contains a value outside its closed levels.")
      }
    } else if (identical(semantic, "logical")) {
      if (!is.logical(values)) fail("column '", column, "' must be logical.")
    } else if (identical(semantic, "person_key")) {
      if (anyNA(values)) fail("person_id cannot contain missing values.")
      if (identical(phase, "final") &&
          (!is.character(values) || !inherits(df, "omop.table") ||
           !"person_id" %in% (attr(df, "dsomop_protected") %||% character(0)))) {
        fail("final person_id is not a protected pseudonymous key.")
      }
    }
  }

  if (identical(phase, "final") && !assign && nrow(df) > 0L) {
    for (column in declared) {
      spec <- contract$columns[[column]]
      if (!is.null(spec$basis)) {
        unsafe <- rep(FALSE, nrow(df))
        for (basis in spec$basis) {
          support <- suppressWarnings(as.numeric(df[[basis]]))
          unsafe <- unsafe | is.na(support) | support <= 0
        }
        if (any(unsafe)) df[[column]][unsafe] <- NA_real_
      }
      if (identical(spec$semantic, "ratio")) {
        numerator <- suppressWarnings(as.numeric(df[[spec$numerator]]))
        denominator <- suppressWarnings(as.numeric(df[[spec$denominator]]))
        value <- (numerator / denominator) * spec$scale
        value[is.na(numerator) | is.na(denominator) | numerator <= 0 |
                denominator <= 0 | !is.finite(value)] <- NA_real_
        df[[column]] <- value
      }
    }
  }
  rownames(df) <- NULL
  df
}

#' Discover and load analysis entries contributed by installed packages
#'
#' Lets a third-party package contribute catalog entries WITHOUT modifying
#' dsOMOP, while keeping the disclosure invariant non-negotiable: a pack entry's
#' \code{compute$fn} output is STILL funnelled through
#' \code{\link{.omopAnalysisGate}} by the run path (a pack cannot register its
#' own gate or bypass the one gate). A pack opts in via two DESCRIPTION fields:
#' \describe{
#'   \item{\code{Config/dsOMOP/AnalysisCollection}}{Required;
#'     \code{"pkg::registrar"} — the function dsOMOP calls as
#'     \code{registrar(handle)} to obtain a named list of entries (each built
#'     with the re-exported \code{\link{.omopAnalysisEntry}}).}
#'   \item{\code{Config/dsOMOP/AnalysisPrefix}}{Optional; the id namespace for
#'     this pack (defaults to the package name). The final id of every entry is
#'     \code{paste0(prefix, ":", id)}.}
#' }
#' Fail-closed rules (never silently overwrite a native or another pack's id):
#' the \code{"dsomop:"} prefix is RESERVED for native entries and a pack
#' claiming it is rejected; a pack producing an id that collides with an
#' already-registered final id is rejected. Entries must be constructed through
#' \code{omopAnalysisEntry()}, use compute kind \code{sql} or \code{r}, and
#' carry the closed semantic output contract documented there. The
#' (expensive) DESCRIPTION scan is delegated to \code{\link{.omopAnalysisPackScan}}
#' (cached per session); this function only invokes the discovered registrars and
#' enforces the namespacing + collision rules per handle.
#'
#' @param handle CDM handle (passed to each registrar).
#' @param existing Named list of already-registered entries (the three native
#'   adapters), used for cross-pack / native collision detection.
#' @return Named list of \code{omop_analysis_entry} objects keyed by final id.
#' @keywords internal
.omopAnalysisPackEntries <- function(handle, existing = list()) {
  scan <- .omopAnalysisPackScan()
  if (nrow(scan) == 0) return(list())

  taken <- names(existing)
  out <- list()
  for (i in seq_len(nrow(scan))) {
    pkg    <- scan$pkg[i]
    prefix <- scan$prefix[i]
    spec   <- scan$spec[i]

    # The "dsomop:" namespace is reserved for native entries.
    if (identical(tolower(prefix), "dsomop")) {
      stop("Analysis pack '", pkg, "' claims the reserved 'dsomop:' prefix; ",
           "choose a different Config/dsOMOP/AnalysisPrefix.", call. = FALSE)
    }

    # Resolve + call the declared registrar ("pkg::registrar" or "registrar").
    fn_name <- sub("^.*::", "", spec)
    registrar <- tryCatch(
      get(fn_name, envir = asNamespace(pkg), inherits = FALSE),
      error = function(e) NULL)
    if (!is.function(registrar)) {
      warning("Analysis pack '", pkg, "': registrar '", spec,
              "' not found or not a function; skipping.", call. = FALSE)
      next
    }
    pack_entries <- tryCatch(registrar(handle), error = function(e) {
      warning("Analysis pack '", pkg, "': registrar errored (", conditionMessage(e),
              "); skipping.", call. = FALSE)
      NULL
    })
    if (is.null(pack_entries) || length(pack_entries) == 0) next
    if (!is.list(pack_entries) || is.null(names(pack_entries)) ||
        any(!nzchar(names(pack_entries))) || anyDuplicated(names(pack_entries))) {
      stop("Analysis pack '", pkg,
           "' registrar must return a uniquely named list of entries.",
           call. = FALSE)
    }

    for (id in names(pack_entries)) {
      entry <- pack_entries[[id]]
      if (!grepl("^[A-Za-z][A-Za-z0-9._-]*$", prefix) ||
          !grepl("^[A-Za-z][A-Za-z0-9._-]*$", id)) {
        stop("Analysis pack '", pkg,
             "' prefix and entry ids must be closed identifiers.",
             call. = FALSE)
      }
      final_id <- paste0(prefix, ":", id)
      if (final_id %in% taken) {
        stop("Analysis pack '", pkg, "' registers id '", final_id,
             "' which already exists; duplicate analysis ids are not allowed.",
             call. = FALSE)
      }
      package_version <- if ("version" %in% names(scan)) {
        scan$version[[i]]
      } else NULL
      entry <- .omopAnalysisValidateExternalEntry(
        entry, pkg, final_id, package_version = package_version
      )
      out[[final_id]] <- entry
      taken <- c(taken, final_id)
    }
  }
  out
}

#' Build (once) and cache the unified analysis catalog
#'
#' Assembles the catalog from the three native adapters (QueryLibrary, Achilles,
#' OHDSI — all \code{"dsomop:"} namespaced) and then from any installed analysis
#' PACKS (\code{\link{.omopAnalysisPackEntries}}), keyed by final id. Built once
#' per handle and cached on \code{handle$analysis_catalog} — exactly the
#' build-once + cache pattern used by \code{handle$blueprint}
#' (\code{\link{.buildBlueprint}}); it caches public catalogue metadata only,
#' never a support count. Pass \code{force=TRUE} to rebuild. Pack discovery is fail-closed on duplicate ids
#' and on any pack claiming the reserved \code{"dsomop:"} prefix.
#'
#' @param handle CDM handle.
#' @param force Logical; rebuild even if cached.
#' @return Named list of \code{omop_analysis_entry} objects keyed by name.
#' @keywords internal
.omopAnalysisRegistry <- function(handle, force = FALSE) {
  tools_mode <- .dsomopToolsMode()
  if (!is.null(handle$analysis_catalog) && !force &&
      identical(handle$analysis_catalog_mode, tools_mode)) {
    return(handle$analysis_catalog)
  }

  native <- c(
    .omopAnalysisQueryEntries(handle),
    .omopAnalysisAchillesEntries(handle),
    .omopAnalysisOhdsiEntries(handle),
    .omopAnalysisDemoEntries(handle),
    .omopAnalysisDiagnosticEntries(handle),
    .derivedCatalogEntries(handle),
    .dqdCatalogEntries(handle)
  )
  native <- c(native, .omopQueryLibraryCompleteEntries(handle, native))
  native <- c(native, .omopHadesCatalogueEntries(handle, native))
  native <- c(native, .omopFeatureExtractionCatalogueEntries())

  # Append pack-contributed entries, rejecting any id that collides with a
  # native id or another pack's id (fail-closed; never silently overwrite).
  pack <- .omopAnalysisPackEntries(handle, existing = native)
  entries <- .omopAnalysisAttachDisclosureClasses(
    .omopAnalysisAttachPoolingContracts(c(native, pack)))

  .omopAnalysisWarnDeps(handle, entries)

  handle$analysis_catalog <- entries
  handle$analysis_catalog_mode <- tools_mode
  entries
}

#' Resolve a catalog entry by name (fail-closed, bare-name friendly)
#'
#' Accepts the full pack-prefixed id (\code{"dsomop:fe.prevalence"}) and the two
#' shorthands an analyst naturally reaches for, resolving in this order so the
#' exact id always wins and shorthand never silently picks a different entry:
#' \enumerate{
#'   \item exact id match;
#'   \item the native id \code{"dsomop:<name>"} (the common case — drop the pack
#'     prefix, e.g. \code{"fe.prevalence"});
#'   \item a UNIQUE id suffix match on the part after the colon
#'     (e.g. \code{"prevalence"} -> \code{"dsomop:fe.prevalence"}). An ambiguous
#'     suffix lists the candidates and asks the caller to disambiguate.
#' }
#'
#' @param handle CDM handle.
#' @param name Character; the entry id or a bare shorthand for it.
#' @return The matching \code{omop_analysis_entry}; stops if not found/ambiguous.
#' @keywords internal
.omopAnalysisResolve <- function(handle, name) {
  name <- trimws(as.character(name)[[1]])
  registry <- .omopAnalysisRegistry(handle)

  # 1. Exact id.
  entry <- registry[[name]]
  if (!is.null(entry)) return(entry)

  # 2. Native id (drop the implied "dsomop:" prefix) when the caller passed a
  #    bare, colon-less shorthand.
  if (!grepl(":", name, fixed = TRUE)) {
    entry <- registry[[paste0("dsomop:", name)]]
    if (!is.null(entry)) return(entry)

    # 3. Unique suffix match on the id's local part (after the colon), so
    #    "prevalence" resolves "dsomop:fe.prevalence". Fail-closed on ambiguity.
    ids <- names(registry)
    locals <- sub("^[^:]*:", "", ids)
    hits <- ids[locals == name | endsWith(locals, paste0(".", name))]
    if (length(hits) == 1L) return(registry[[hits]])
    if (length(hits) > 1L) {
      stop("Analysis '", name, "' is ambiguous; it matches: ",
           paste(hits, collapse = ", "),
           ". Pass the full id to disambiguate.", call. = FALSE)
    }
  }

  stop("Analysis '", name, "' not found in the analysis catalog.",
       call. = FALSE)
}

# --- Listing / metadata ------------------------------------------------------

#' Flatten a param spec list into a compact character description
#' @keywords internal
.omopAnalysisParamSummary <- function(params) {
  if (length(params) == 0) return("")
  paste(vapply(params, function(p) {
    paste0(p$name, ":", p$type %||% "?",
           if (isTRUE(p$required)) "*" else "")
  }, character(1)), collapse = ", ")
}

#' List catalog entries as a data frame (metadata only)
#'
#' @param handle CDM handle.
#' @param domain Character; optional domain filter.
#' @return Data frame of entry metadata (no SQL, no compute fn).
#' @keywords internal
.omopAnalysisList <- function(handle, domain = NULL) {
  registry <- .omopAnalysisRegistry(handle)

  empty <- data.frame(
    name = character(0), domain = character(0), adapter = character(0),
    mode = character(0), unit = character(0), description = character(0),
    params = character(0), cdm_version = character(0),
    disclosure_class = character(0), protection_route = character(0),
    disclosive = logical(0),
    availability = character(0),
    accepts_cohort = logical(0),
    accepts_tables = logical(0), requires_cohort = logical(0),
    has_plot = logical(0), stringsAsFactors = FALSE
  )
  if (length(registry) == 0) return(empty)

  rows <- list()
  for (e in registry) {
    if (!is.null(domain) && !identical(tolower(e$domain), tolower(domain))) next
    rows[[length(rows) + 1L]] <- data.frame(
      name           = e$name,
      domain         = e$domain,
      adapter        = e$meta$adapter %||% "unknown",
      mode           = e$mode,
      unit           = e$disclosure$unit,
      description    = substr(e$description, 1, 200),
      params         = .omopAnalysisParamSummary(e$params),
      cdm_version    = e$meta$cdm_version %||% NA_character_,
      disclosure_class = e$disclosure$class,
      protection_route = e$disclosure$protection,
      disclosive = e$disclosure$disclosive,
      availability = e$meta$availability %||% "supported",
      accepts_cohort = isTRUE(e$scope$accepts_cohort),
      accepts_tables = isTRUE(e$scope$accepts_tables),
      # Discovery aids: whether an un-scoped run errors (the cohort IS the
      # population) and whether the entry ships a client-side plot recipe.
      requires_cohort = isTRUE(e$scope$requires_cohort),
      has_plot        = !is.null(e$compute$plot),
      stringsAsFactors = FALSE
    )
  }
  if (length(rows) == 0) return(empty)
  result <- do.call(rbind, rows)
  rownames(result) <- NULL
  result
}

#' Return one entry's metadata (client-safe; no compute fn / raw SQL)
#'
#' @param handle CDM handle.
#' @param name Character; entry name.
#' @return Named list of entry metadata.
#' @keywords internal
.omopAnalysisGet <- function(handle, name) {
  e <- .omopAnalysisResolve(handle, name)
  out <- list(
    name        = e$name,
    description = e$description,
    domain      = e$domain,
    mode        = e$mode,
    params      = e$params,
    compute_kind = e$compute$kind,
    disclosure  = e$disclosure,
    upstream = e$meta$upstream,
    availability = e$meta$availability %||% "supported",
    definition = e$meta$definition %||% e$description,
    route_instructions = e$meta$route_instructions,
    scope       = e$scope,
    adapter     = e$meta$adapter %||% "unknown",
    cdm_version = e$meta$cdm_version,
    pack_package = e$meta$pack_package,
    pack_version = e$meta$pack_version,
    pack_contract_version = e$meta$pack_contract_version,
    output_contract = e$meta$output_contract,
    pooling_contract = e$meta$pooling_contract,
    # Protected releases (tools_release.R): how 2.10.3 clients pool their
    # signed components. NULL for every other entry and in standard mode.
    release_pooling = e$meta$release_pooling,
    # Inert client-side plot recipe (type + a deparsed function(df, params) string).
    # The server NEVER evaluates this; the client renders it locally on the
    # already-gated aggregate. NULL for analyses without a plot.
    plot        = e$compute$plot
  )
  # Reviewed community-tool questions (tools_auto.R) answer with the shape of
  # the server's protection mode; only they carry it, so the metadata of every
  # other entry is unchanged.
  if (identical(e$meta$adapter, "tools_auto")) {
    out$tools <- list(mode = e$meta$tools_mode, shape = e$meta$tools_shape,
                      estimand = e$meta$tools_spec$value_label)
  }
  out
}

# --- Parameter validation + sanitization -------------------------------------

#' Validate + sanitize the params supplied for an entry
#'
#' Reuses \code{\link{.sanitizeQueryParam}} (and the template inputs typing) so
#' the catalog run path enforces EXACTLY the same fail-closed numeric-type
#' policy as \code{\link{.query_exec}}: required params must be present, and
#' every supplied value is sanitized to a safe SQL literal. Returns a named list
#' of sanitized string literals keyed by param name.
#'
#' @param entry The catalog entry.
#' @param params Named list of user-supplied values.
#' @return Named list of sanitized literals.
#' @keywords internal
.omopAnalysisSanitizeParams <- function(entry, params) {
  params <- params %||% list()
  if (!is.list(params) || (length(params) > 0L &&
      (is.null(names(params)) || any(!nzchar(names(params))) ||
       anyDuplicated(names(params))))) {
    stop("Analysis parameters must be a uniquely named list.", call. = FALSE)
  }
  params <- .auditEffectiveSettings(entry$name, params, entry$meta$alias_target)
  specs <- entry$params %||% list()
  spec_names <- vapply(specs, function(p) p$name, character(1))
  unknown <- setdiff(names(params), spec_names)
  if (length(unknown) > 0L) {
    stop("Analysis '", entry$name, "': unknown parameter(s): ",
         paste(unknown, collapse = ", "), ".", call. = FALSE)
  }

  # Required-param presence (defaults satisfy requirement).
  for (p in specs) {
    if (isTRUE(p$required) && is.null(params[[p$name]]) && is.null(p$default)) {
      stop("Analysis '", entry$name, "': required parameter '", p$name,
           "' is missing.", call. = FALSE)
    }
    if (is.null(params[[p$name]]) && !is.null(p$default)) {
      params[[p$name]] <- p$default
    }
  }

  inputs_df <- entry$meta$inputs_df  # NULL for non-query adapters
  spec_by_name <- stats::setNames(specs, spec_names)
  sanitized <- list()
  for (pname in names(params)) {
    val <- params[[pname]]
    if (is.null(val)) next
    if (identical(entry$name, "dsomop:derived.dose") && identical(pname, "ddd_reference")) {
      sanitized[[pname]] <- .derivedDddReference(val)
      next
    }
    if (identical(entry$meta$alias_target %||% entry$name, "dsomop:cm.effect_estimate") && identical(pname, "outcome_definition")) {
      sanitized[[pname]] <- .omopControlOutcome(val)
      next
    }
    if (identical(entry$name, "dsomop:derived.attrition") && identical(pname, "attrition_spec")) {
      sanitized[[pname]] <- .derivedAttritionSpec(val)
      next
    }
    if (length(val) != 1L || is.na(val)) {
      stop("Analysis '", entry$name, "': parameter '", pname,
           "' must be one non-missing scalar.", call. = FALSE)
    }
    spec <- spec_by_name[[pname]]
    if (identical(spec$type, "reference_text") &&
        identical(entry$meta$adapter, "querylibrary_reference")) {
      reference <- .omopQueryLibraryReferenceSpec(entry$meta$querylibrary_id)
      declared <- Filter(function(p) identical(p$name, pname) &&
        identical(p$type, "reference_text"), reference$params)
      if (length(declared) != 1L || !is.character(val) ||
          nchar(val, type = "bytes") > 256L || grepl("[\r\n]", val))
        stop("Reference text must be one declared string of at most 256 bytes.", call. = FALSE)
      sanitized[[pname]] <- val
      next
    }
    .validateString(as.character(val))

    # Native r-in-session entries declare richer scalar types than the numeric-
    # only QueryLibrary path. An "enum"/"bool" param is validated by EXACT-MATCH
    # against its declared, fixed allowlist of choices — a value that is not one
    # of the known choices is rejected, so there is no SQL-injection surface (the
    # accepted value is always one of a closed set the entry author wrote, never
    # spliced from free user text). Every other type falls through to the
    # fail-closed numeric sanitizer .query_exec trusts.
    spec <- spec_by_name[[pname]]
    ptype <- if (!is.null(spec)) spec$type %||% "" else ""
    if (identical(ptype, "date")) {
      cand <- as.character(val)
      parsed <- tryCatch(as.Date(cand, format = "%Y-%m-%d"), error = function(e) as.Date(NA))
      if (!grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", cand) || is.na(parsed) || format(parsed, "%Y-%m-%d") != cand)
        stop("Analysis date parameters must be valid YYYY-MM-DD dates.", call. = FALSE)
      sanitized[[pname]] <- cand
      next
    }
    if (identical(ptype, "enum") || identical(ptype, "bool")) {
      choices <- if (identical(ptype, "bool")) {
        c("0", "1", "TRUE", "FALSE", "true", "false")
      } else {
        as.character(spec$choices %||% character(0))
      }
      cand <- trimws(as.character(val)[1])
      if (length(choices) == 0 || !(cand %in% choices)) {
        stop("Analysis '", entry$name, "': parameter '", pname,
             "' must be one of {", paste(choices, collapse = ", "),
             "} but received '", cand, "'.", call. = FALSE)
      }
      sanitized[[pname]] <- if (identical(ptype, "bool")) {
        if (cand %in% c("1", "TRUE", "true")) "1" else "0"
      } else cand
      next
    }
    if (identical(ptype, "string")) {
      # Free-form strings are never interpolated into SQL. The sole current
      # string contract is an age-break list consumed by local R code.
      cand <- trimws(as.character(val))
      if (!identical(pname, "age_breaks") ||
          !grepl("^[0-9]{1,3}(,[0-9]{1,3})*$", cand)) {
        stop("Analysis '", entry$name, "': parameter '", pname,
             "' is not an allowlisted string format.", call. = FALSE)
      }
      breaks <- as.integer(strsplit(cand, ",", fixed = TRUE)[[1]])
      if (any(breaks < 5L | breaks > 120L) || any(diff(breaks) <= 0L) ||
          length(breaks) + 1L > .omopDisclosureSettings()$nfilter_levels_max) {
        stop("Analysis '", entry$name,
             "': age_breaks must be strictly increasing values from 5 to 120 ",
             "within the server level cap.", call. = FALSE)
      }
      sanitized[[pname]] <- paste(breaks, collapse = ",")
      next
    }

    numeric <- suppressWarnings(as.numeric(val))
    if (length(numeric) != 1L || is.na(numeric) || !is.finite(numeric)) {
      stop("Analysis '", entry$name, "': parameter '", pname,
           "' must be a finite number.", call. = FALSE)
    }
    if (ptype %in% c("int", "concept_id") && numeric != floor(numeric)) {
      stop("Analysis '", entry$name, "': parameter '", pname,
           "' must be an integer.", call. = FALSE)
    }
    if (identical(ptype, "concept_id") && numeric < 0) {
      stop("Analysis '", entry$name, "': parameter '", pname,
           "' must be a non-negative concept id.", call. = FALSE)
    }
    lower <- suppressWarnings(as.numeric(spec$min %||% -Inf))
    upper <- suppressWarnings(as.numeric(spec$max %||% Inf))
    if (grepl("(^|_)top_n($|_)", pname)) {
      upper <- min(upper, as.numeric(getOption("dsomop.max_top_n", 500L)))
      lower <- max(lower, 1)
    }
    if (grepl("(^|_)n_bins($|_)", pname)) {
      upper <- min(upper, 200)
      lower <- max(lower, 2)
    }
    if (numeric < lower || numeric > upper) {
      stop("Analysis '", entry$name, "': parameter '", pname,
           "' is outside its allowed range [", lower, ", ", upper, "].",
           call. = FALSE)
    }
    sanitized[[pname]] <- if (ptype %in% c("int", "concept_id")) {
      as.character(as.integer(numeric))
    } else {
      format(numeric, scientific = FALSE, trim = TRUE)
    }
  }
  sanitized
}

# --- Scoping -----------------------------------------------------------------

#' Count and bound all sources in an analysis scope
#'
#' Walks a possibly nested scope with an early-exit budget. This bounds cohort
#' references as well as workspace tables, so a serialized list of thousands of
#' cohort references cannot turn a small endpoint call into unbounded resolver
#' work. The total-source budget is one greater than the controller's workspace-
#' table ceiling; any mix of cohort references and tables must fit that budget,
#' while tables also retain their separate tighter ceiling. Nesting is bounded
#' by the same controller-owned depth limit used for filter trees.
#'
#' @param scope Analysis scope in any supported form.
#' @param max_sources Maximum total leaf sources.
#' @return Non-negative integer source count.
#' @keywords internal
.omopAnalysisScopeSourceCount <- function(
    scope,
    max_sources = .omopDisclosureSettings()$max_analysis_scope_tables + 1L) {
  max_sources <- as.integer(max_sources)
  max_depth <- as.integer(.omopDisclosureSettings()$max_filter_depth)
  total <- 0L
  walk <- function(node, depth) {
    if (depth > max_depth) {
      stop("Analysis scope nesting exceeds the server max_filter_depth cap of ",
           max_depth, ".", call. = FALSE)
    }
    if (is.null(node)) return(invisible(NULL))
    if (.is_omop.table(node) || is.data.frame(node) || !is.list(node)) {
      total <<- total + 1L
      if (total > max_sources) {
        stop("Analysis scope exceeds the server total source cap of ",
             max_sources, ".", call. = FALSE)
      }
      return(invisible(NULL))
    }

    # Reject an over-wide container before traversing it. Counting even NULL
    # slots conservatively here prevents a huge serialized list from evading
    # the work budget merely because its elements normalize away later.
    if (length(node) > max_sources - total) {
      stop("Analysis scope exceeds the server total source cap of ",
           max_sources, ".", call. = FALSE)
    }
    for (source in node) walk(source, depth + 1L)
    invisible(NULL)
  }
  walk(scope, 0L)
  as.integer(total)
}

#' Count workspace tables in an analysis scope
#'
#' Counts only resolved \code{omop.table} frames, including frames nested in a
#' plain list used for multi-source or two-population scoping. Cohort references
#' are deliberately not counted because \code{scope$max_tables} is the catalog
#' contract for workspace tables, not for server-side cohort references.
#'
#' @param scope Analysis scope in any supported form.
#' @return Non-negative integer count of \code{omop.table} frames.
#' @keywords internal
.omopAnalysisScopeTableCount <- function(scope) {
  if (is.null(scope)) return(0L)
  if (.is_omop.table(scope)) return(1L)
  if (is.list(scope) && !is.data.frame(scope)) {
    return(sum(vapply(scope, .omopAnalysisScopeTableCount, integer(1))))
  }
  0L
}

#' Resolve the scope= argument to a single server-side cohort temp table
#'
#' \code{scope} may be:
#' \itemize{
#'   \item NULL -> no scoping (returns NULL).
#'   \item a cohort ref (temp-table name or cohort_definition_id) -> resolved and
#'     re-gated via \code{\link{.resolveCohortArg}} (fail-closed on subjects).
#'   \item one or more workspace \code{omop.table} SYMBOLS already resolved to
#'     frames -> each validated as an \code{omop.table} and turned into a cohort
#'     via \code{\link{.cohortFromTokenFrame}}.
#'   \item a mix -> all resolved to cohort temp tables, then folded together with
#'     \code{\link{.cohortCombine}} using \code{combine} (union/intersect on
#'     subject_id) into one scoped temp cohort.
#' }
#' The final scoped cohort is re-gated with \code{\link{.assertMinPersons}}
#' BEFORE it is returned, so a too-small scope can never reach the run path.
#'
#' @param handle CDM handle.
#' @param scope The scope argument (NULL, a cohort ref, an omop.table, or a list
#'   mixing cohort refs and omop.tables).
#' @param combine Character; "union" (default) or "intersect" when folding
#'   multiple scope sources.
#' @return Character cohort temp table name, or NULL.
#' @keywords internal
.omopAnalysisResolveScope <- function(handle, scope = NULL, combine = "union",
                                      ctx = NULL) {
  .cohortPrivateContext(ctx)
  if (is.null(scope)) return(NULL)

  # Normalise to a list of scope sources. A single omop.table frame is itself a
  # list (a data.frame), so only un-list a plain (non-data.frame) list.
  sources <- if (is.list(scope) && !is.data.frame(scope) &&
                 !.is_omop.table(scope)) {
    scope
  } else {
    list(scope)
  }
  sources <- Filter(Negate(is.null), sources)
  if (length(sources) == 0) stop("Analysis scope contains no population.", call. = FALSE)

  cohorts <- character(0)
  for (src in sources) {
    if (.is_omop.table(src)) {
      cohorts <- c(cohorts, .cohortFromTokenFrame(handle, src, ctx = ctx))
    } else {
      ct <- .resolveCohortArg(handle, cohort = src, ctx = ctx)
      if (!is.null(ct)) cohorts <- c(cohorts, ct)
    }
  }
  cohorts <- cohorts[!is.na(cohorts) & nzchar(cohorts)]
  if (length(cohorts) == 0) stop("Analysis scope contains no population.", call. = FALSE)

  # Fold multiple cohort sources into one scoped temp cohort on subject_id.
  combine <- match.arg(tolower(combine), c("union", "intersect"))
  scoped <- cohorts[[1]]
  if (length(cohorts) > 1) {
    for (k in 2:length(cohorts)) {
      scope_name <- .reserveTempTableName(
        handle,
        paste0("dsomop_analysis_scope_", sample(100000:999999, 1))
      )
      scoped <- .cohortCombine(handle, combine, scoped, cohorts[[k]],
                               new_name = scope_name, ctx = ctx)
    }
  }

  # Re-gate the final scope BEFORE running (fail-closed).
  count_sql <- paste0("SELECT COUNT(DISTINCT subject_id) AS n FROM ", scoped)
  .assertMinPersons(handle = handle, sql = count_sql)
  scoped
}

#' Resolve a two-population \code{scope=} into TWO re-gated cohort temp tables
#'
#' Two-population analyses (entries declaring \code{max_tables == 2}: cohort
#' overlap, standardised mean differences, covariate balance) compare two
#' INDEPENDENT arms, so the single-source fold of
#' \code{\link{.omopAnalysisResolveScope}} (which unions/intersects everything
#' into ONE cohort) is wrong for them. This resolver instead splits \code{scope}
#' into exactly two elements and resolves EACH through
#' \code{\link{.omopAnalysisResolveScope}} — so each arm is folded (if it is
#' itself a list) and, critically, independently re-gated with
#' \code{\link{.assertMinPersons}} before it is returned. Neither arm can leak
#' into the other and a too-small arm fails closed here, before the fn runs.
#'
#' \code{scope} must be a length-2 list \code{list(a, b)} where each element is
#' any single-source scope (a cohort ref, an \code{omop.table}, or a sub-list of
#' those to be folded for that arm).
#'
#' @param handle CDM handle.
#' @param scope A length-2 list of scope sources (one per population arm).
#' @param combine Character; fold operator applied WITHIN an arm that is itself
#'   a list of sources ("union" default or "intersect"). The two arms are never
#'   combined with each other.
#' @return Character vector of two cohort temp-table names.
#' @keywords internal
.omopAnalysisResolveScopePair <- function(handle, scope, combine = "union") {
  arms <- if (is.list(scope) && !is.data.frame(scope) &&
              !.is_omop.table(scope)) {
    Filter(Negate(is.null), scope)
  } else {
    list(scope)
  }
  if (length(arms) != 2) {
    stop("Two-population analysis requires exactly two scope elements ",
         "(scope = list(a, b)); received ", length(arms), ".", call. = FALSE)
  }

  # Resolve EACH arm through the single-source resolver: each is folded (if a
  # sub-list) and independently re-gated. A NULL arm (empty source) is rejected
  # — a two-population analysis needs both populations present.
  pair <- vapply(arms, function(arm) {
    ct <- .omopAnalysisResolveScope(handle, arm, combine)
    if (is.null(ct)) {
      stop("Two-population analysis: a population arm resolved to no cohort.",
           call. = FALSE)
    }
    ct
  }, character(1))
  unname(pair)
}

#' Substitute the person-level \code{@cohort} hook in a SQL-entry template
#'
#' SQL entries are scoped HONESTLY: the template author places a \code{@cohort}
#' placeholder in the right person-level \code{WHERE} clause (so it sits BEFORE
#' any \code{GROUP BY}, never around aggregated output) and declares the person
#' column it filters on (\code{scope_column}, e.g. \code{"co.person_id"}). This
#' function realises that hook:
#' \itemize{
#'   \item \code{scoped} given -> \code{@cohort} becomes
#'     \code{ AND <scope_column> IN (SELECT subject_id FROM <scoped>) }, so only
#'     persons in the scoped cohort contribute to the template's own aggregation.
#'   \item \code{scoped} NULL -> \code{@cohort} becomes \code{""} (no predicate),
#'     so an un-scoped run is the bare template.
#' }
#' We NEVER wrap-and-filter the template's output (the old design broke on
#' aggregate templates whose rows have no \code{person_id}). The cohort name is
#' identifier-validated by the caller
#' (\code{\link{.omopAnalysisResolveScope}} -> \code{.resolveCohortArg} /
#' \code{.cohortFromTokenFrame}); we re-validate the column expression and the
#' table name here as a defence-in-depth before the literal splice.
#'
#' @param sql Character; the rendered SQL (schema + params already substituted,
#'   \code{@cohort} still intact).
#' @param scoped Character; the scoped cohort temp table name, or NULL.
#' @param scope_column Character; the person-level column expression the hook
#'   filters on (e.g. \code{"co.person_id"}). Required when \code{scoped} is set.
#' @return The SQL with \code{@cohort} substituted.
#' @keywords internal
.omopAnalysisInjectCohort <- function(sql, scoped, scope_column) {
  has_hook <- grepl("@cohort\\b", sql)

  if (is.null(scoped)) {
    # No scope: the hook is a no-op. (Templates without a hook are unaffected.)
    return(gsub("@cohort\\b", "", sql))
  }

  # Scope requested. The entry must carry a person-level hook + column; the run
  # path already rejected non-scopable entries, so reaching here without one is
  # an internal inconsistency we fail closed on rather than emit broken SQL.
  if (!has_hook || is.null(scope_column) || !nzchar(scope_column)) {
    stop("Analysis scope requested but this SQL has no person-level @cohort ",
         "hook to scope on.", call. = FALSE)
  }
  scoped <- .validateIdentifier(scoped, "cohort")
  # The scope column is an author-declared "alias.person_id" expression, not
  # user input. Validate its shape (optional alias + bare identifier) so a
  # malformed template cannot splice arbitrary SQL into the predicate.
  if (!grepl("^([A-Za-z_][A-Za-z0-9_]*\\.)?[A-Za-z_][A-Za-z0-9_]*$",
             scope_column)) {
    stop("Analysis scope column '", scope_column, "' is not a valid ",
         "column reference.", call. = FALSE)
  }
  predicate <- paste0(" AND ", scope_column, " IN (SELECT subject_id FROM ",
                      scoped, ") ")
  gsub("@cohort\\b", predicate, sql)
}

# --- The single fail-closed disclosure gate ----------------------------------

#' THE unified per-patient disclosure gate for every analysis result
#'
#' This is the single funnel that replaces the three divergent post-run passes
#' (\code{.query_exec}'s person heuristic, \code{.achillesPersonGate},
#' \code{.ohdsiPersonGate}). It generalises them by the entry's declared
#' disclosure \code{unit}:
#' \describe{
#'   \item{\code{"person"}}{The count columns ARE person counts. Small-cell
#'     suppress them (\code{\link{.suppressSmallCounts}}): rows with any person
#'     count below \code{nfilter.tab} are dropped.}
#'   \item{\code{"record"}}{The count columns count records/events, so a large
#'     count can still rest on too few persons. Require a COMPANION
#'     \code{COUNT(DISTINCT person_id)} over the SAME strata and drop rows whose
#'     person basis is below \code{nfilter.subset}. The companion is provided by
#'     the originating gate: Achilles -> \code{\link{.achillesPersonGate}};
#'     OHDSI -> \code{\link{.ohdsiPersonGate}}; SQL -> the declared
#'     \code{person_id_col} (a sibling person-count column). With NO provable
#'     person basis, REJECT in strict mode (reusing the \code{query_strict}
#'     policy) and pass through (cell-suppressed only) otherwise.}
#'   \item{\code{"dist"}}{Distribution rows: mask summary statistics below
#'     \code{nfilter_dist} and never release min/max (clamp). For Achilles this
#'     is already done by \code{\link{.achillesGetDistributions}}; the gate
#'     re-asserts the \code{nfilter_dist} mask and strips any min/max columns
#'     that slipped through.}
#' }
#' Finally — for EVERY unit — every count column is small-cell suppressed and
#' then \code{\link{.bandCount}}-banded (the universal differencing defence), so
#' a count that survives is never released at 1-person resolution. Columns named
#' like \code{*_source_value} / \code{*_source_concept_id} are dropped up front:
#' they are treated as nonexistent regardless of how an adapter produced them.
#'
#' @param handle CDM handle (needed for the record-unit companion gates).
#' @param df Data frame produced by the entry's compute step.
#' @param entry The catalog entry (supplies disclosure spec + adapter meta).
#' @return \code{df} with the per-patient invariant enforced.
#' @keywords internal
.omopAnalysisGate <- function(handle, df, entry) {
  if (identical(entry$name, "dsomop:dqd.checks") && identical(entry$meta$adapter, "dqd"))
    return(.dqdGate(df))
  if (identical(entry$meta$adapter, "querylibrary_reference"))
    return(.omopQueryLibraryReferenceGate(df, entry))
  if (identical(entry$meta$adapter, "achilles_complete")) {
    dist <- identical(entry$disclosure$unit, "dist")
    expected <- .omopAchillesCompleteColumns(dist)
    if (!is.data.frame(df) || !identical(names(df), expected) || !is.numeric(df$n_persons))
      stop("Achilles output violates its reviewed release schema.", call. = FALSE)
    s <- .omopDisclosureSettings()
    df <- df[is.finite(df$n_persons) & df$n_persons >= max(s$nfilter_subset, s$nfilter_tab), , drop = FALSE]
    # Database drivers infer count/identifier types differently for absent and
    # suppressed groups. Empty answer types must not reveal that distinction.
    if (!nrow(df)) return(.omopAchillesCompleteEmpty(dist))
  }
  if (!is.data.frame(df) || nrow(df) == 0) return(df)
  if (identical(entry$name, "dsomop:derived.attrition")) {
    return(.derivedAttritionGate(handle, df, entry))
  }
  if (!is.null(entry$meta$querylibrary_id)) {
    disc <- entry$disclosure
    bases <- if (identical(disc$unit, "person")) disc$count_cols else
      unique(c(disc$person_id_col, disc$dist_count_col))
    bases <- intersect(bases, names(df))
    s <- .omopDisclosureSettings()
    for (basis in bases) {
      if (!is.numeric(df[[basis]])) stop("QueryLibrary person support must be numeric.", call. = FALSE)
      df <- df[is.finite(df[[basis]]) & df[[basis]] >= max(s$nfilter_subset, s$nfilter_tab), , drop = FALSE]
    }
  }
  if (identical(entry$meta$adapter, "querylibrary_catalogue") &&
      identical(entry$meta$availability, "supported")) {
    if (!identical(names(df), entry$meta$output_fields) ||
        !"n_persons" %in% names(df) ||
        !all(vapply(df[entry$disclosure$count_cols], is.numeric, logical(1))))
      stop("QueryLibrary output violates its reviewed release schema.", call. = FALSE)
    s <- .omopDisclosureSettings()
    df <- df[is.finite(df$n_persons) & df$n_persons >= max(s$nfilter_subset, s$nfilter_tab), , drop = FALSE]
  }
  disc <- entry$disclosure
  settings <- .omopDisclosureSettings()
  strict <- isTRUE(settings$query_strict)

  # source_value / source_concept_id columns are treated as nonexistent.
  drop_cols <- names(df)[grepl("_source_value$", names(df), ignore.case = TRUE) |
                          .sourceConceptColumn(names(df))]
  if (length(drop_cols) > 0) {
    df <- df[, setdiff(names(df), drop_cols), drop = FALSE]
  }
  if (nrow(df) == 0 || ncol(df) == 0) return(df)

  count_cols <- intersect(disc$count_cols %||% character(0), names(df))
  unit <- disc$unit %||% "person"

  if (identical(unit, "person")) {
    # Count columns ARE person counts: small-cell suppression fully gates them.
    if (length(count_cols) > 0) {
      df <- .suppressSmallCounts(df, count_cols)
    } else if (strict) {
      stop("Disclosive: analysis '", entry$name, "' returns no identifiable ",
           "person-count column to gate on (strict mode).", call. = FALSE)
    }

  } else if (identical(unit, "record")) {
    # Record counts need a distinct-person companion over the same strata.
    adapter <- entry$meta$adapter %||% ""
    if (identical(adapter, "achilles")) {
      # Reuse the Achilles record gate verbatim (sibling/companion person counts).
      if (any(df$analysis_id %in% .achillesRecordGatedIds())) {
        df <- .achillesPersonGate(handle, df)
      }
      # Cell-suppress the record count itself too (orthogonal small-cell control).
      df <- .suppressSmallCounts(df, count_cols)
    } else if (identical(adapter, "ohdsi")) {
      # A live vocabulary expansion is the one reviewed count-less OHDSI
      # metadata contract. Keep the exception explicit and closed: no generic
      # result-table metadata inherits it, the schema must match exactly, and
      # the enumeration cap is re-asserted at the release gate.
      if (isTRUE(entry$meta$public_vocabulary_metadata)) {
        allowed <- c("concept_id", "concept_name", "domain_id",
                     "vocabulary_id", "standard_concept", "is_excluded")
        if (!setequal(names(df), allowed)) {
          stop("Disclosive: reviewed vocabulary metadata schema mismatch.",
               call. = FALSE)
        }
        if (nrow(df) > settings$nfilter_levels_max) {
          stop("Disclosive: reviewed vocabulary metadata exceeds ",
               "nfilter.levels.max.", call. = FALSE)
        }
      } else {
        # Reuse the OHDSI person gate verbatim (registry person columns; strict
        # mode rejects a person-less count basis).
        df <- .suppressSmallCounts(df, count_cols)
        df <- .ohdsiPersonGate(df, entry$meta$tool_id, count_cols,
                               table_name = entry$meta$table_name)
      }
    } else {
      # SQL record entry: gate on the declared sibling person-count column.
      person_col <- intersect(disc$person_id_col %||% character(0), names(df))
      if (length(person_col) > 0) {
        df <- .suppressSmallCounts(df, person_col)
        df <- .suppressSmallCounts(df, count_cols)
      } else if (strict) {
        # No provable person basis -> reject (reuse query_strict policy).
        stop("Disclosive: analysis '", entry$name, "' has no provable ",
             "distinct-person basis for its record counts (strict mode).",
             call. = FALSE)
      } else {
        df <- .suppressSmallCounts(df, count_cols)
      }
    }

  } else if (identical(unit, "dist")) {
    # Distribution rows: drop small-count rows, mask summary stats below
    # nfilter_dist, and never release min/max. In addition to the explicit
    # adapter contract, recognize conventional snake_case and camelCase names
    # so external packs fail closed rather than leaking an undeclared statistic.
    if (length(count_cols) > 0) {
      df <- .suppressSmallCounts(df, count_cols)
    }
    if (nrow(df) > 0L) {
      nms <- names(df)
      conventional_extremes <- nms[
        grepl("(^|_)(min|max)(_|$)", nms, ignore.case = TRUE, perl = TRUE) |
          grepl("^(min|max)[A-Z]|[a-z0-9](Min|Max)$", nms, perl = TRUE)
      ]
      extreme_cols <- union(
        intersect(disc$extreme_cols %||% character(0), nms),
        conventional_extremes
      )
      if (length(extreme_cols) > 0L) {
        df <- df[, setdiff(names(df), extreme_cols), drop = FALSE]
      }

      nms <- names(df)
      conventional_stats <- nms[
        grepl(paste0("(^|_)(avg|average|mean|sd|std|stdev|stddev|standard|",
                     "standarddeviation|median|",
                     "p[0-9]{1,3})(_|$)"), nms,
              ignore.case = TRUE, perl = TRUE) |
          grepl(paste0("^(avg|average|mean|sd|std|stdev|stddev|standard|",
                       "standardDeviation|median|",
                       "p[0-9]{1,3})[A-Z]"), nms, perl = TRUE)
      ]
      mask_cols <- union(
        intersect(disc$summary_cols %||% character(0), nms),
        conventional_stats
      )
      mask_cols <- setdiff(mask_cols, count_cols)

      # Match every explicitly declared distribution basis. QueryLibrary
      # statistics generally declare a record/value count AND n_persons: both
      # must clear nfilter_dist because repeated longitudinal rows from a few
      # people are not independent disclosure units. Third-party entries that
      # do not declare a basis retain the conventional single-column fallback.
      declared_basis <- disc$dist_count_col %||% character(0)
      if (length(declared_basis) > 0L) {
        basis_idx <- match(tolower(declared_basis), tolower(nms), nomatch = 0L)
        basis_cols <- nms[basis_idx[basis_idx > 0L]]
        basis_complete <- length(basis_cols) == length(unique(declared_basis))
      } else {
        fallback <- c("count_value", "countValue", "n_values", "n_records",
                      "n_persons", count_cols)
        basis_idx <- match(tolower(fallback), tolower(nms), nomatch = 0L)
        basis_idx <- basis_idx[basis_idx > 0L]
        basis_cols <- if (length(basis_idx) > 0L) nms[basis_idx[1]] else NULL
        basis_complete <- length(basis_cols) > 0L
      }

      if (length(mask_cols) > 0L) {
        if (!basis_complete || length(basis_cols) == 0L) {
          df[, mask_cols] <- NA_real_
        } else {
          threshold <- settings$nfilter_dist %||% 10L
          small <- rep(FALSE, nrow(df))
          for (basis_col in basis_cols) {
            basis <- suppressWarnings(as.numeric(df[[basis_col]]))
            small <- small | is.na(basis) | basis < threshold
          }
          if (any(small)) df[small, mask_cols] <- NA_real_
        }
      }
    }
  }

  if (nrow(df) == 0) return(df)

  # UNIVERSAL final pass for every unit: small-cell suppress then band every
  # count column (differencing defence). Banding is idempotent, so an
  # already-suppressed/banded column is unharmed.
  band_cols <- count_cols
  if (identical(unit, "dist") && "count_value" %in% names(df)) {
    band_cols <- union(band_cols, "count_value")
  }
  if (identical(unit, "dist") && "countValue" %in% names(df)) {
    band_cols <- union(band_cols, "countValue")
  }
  band_cols <- intersect(band_cols, names(df))
  if (length(band_cols) > 0) {
    df <- .suppressSmallCounts(df, band_cols)
    for (col in band_cols) {
      df[[col]] <- vapply(df[[col]], .bandCount, numeric(1),
                          band_width = settings$nfilter_band)
    }
  }

  # BINARY-PREVALENCE COUPLING (person unit): a covariate-prevalence row pairs a
  # person numerator (sumValue/sum_value) with its derived proportion
  # (averageValue/average/proportion). If the numerator was suppressed (dropped,
  # or banded) the surviving proportion would still betray the sub-threshold
  # count (numerator = proportion * denominator). Run AFTER the band pass and NA
  # every paired proportion wherever the person count is NA, so a surviving
  # prevalence can never reveal a suppressed numerator. NB .bandCount FLOORS a
  # sub-band count (a raw numerator in [nfilter_tab, nfilter_band)) to 0, not to
  # NA, so a numerator of exactly 0 with a non-zero proportion is the
  # banded-away small count — its proportion must be coupled away too (a true
  # zero numerator has proportion 0, so NA-ing it loses nothing).
  if (identical(unit, "person") && nrow(df) > 0) {
    num_col   <- intersect(c("sumValue", "sum_value"), names(df))
    prop_cols <- intersect(c("averageValue", "average", "proportion"),
                           names(df))
    if (length(num_col) > 0 && length(prop_cols) > 0) {
      num <- df[[num_col[1]]]
      coupled <- is.na(num) | num == 0
      if (any(coupled)) df[coupled, prop_cols] <- NA_real_
    }
  }
  rownames(df) <- NULL
  df
}

#' Reconcile a derived rate/percentage against its BANDED numerator+denominator
#'
#' A record-unit aggregate that returns a derived ratio (a rate, percentage, or
#' proportion = numerator / denominator) must NEVER release the raw ratio: a
#' high-precision ratio over banded counts re-derives the un-banded numerator
#' (raw_num = ratio * denominator), defeating the banding defence. This helper
#' is the single place a record-unit \code{compute$fn} routes such a column
#' through BEFORE returning its frame to \code{\link{.omopAnalysisGate}}:
#' \itemize{
#'   \item it bands BOTH the numerator and denominator with
#'     \code{\link{.bandCount}} (the same \code{nfilter_band} the gate uses);
#'   \item it RECOMPUTES the ratio from those banded counts (optionally scaled,
#'     e.g. \code{scale = 100} for a percentage);
#'   \item it NAs the ratio (and leaves the banded counts) whenever EITHER count
#'     is suppressed (below \code{nfilter_tab}, or NA, or a zero denominator),
#'     so a surviving ratio always rests on two released, banded counts.
#' }
#' The numerator/denominator columns are overwritten with their banded values so
#' the frame the gate then sees is already internally consistent (the gate's
#' own band pass is idempotent over them).
#'
#' @param df Data frame from a record-unit \code{compute$fn}.
#' @param numerator_col Character; the numerator count column name.
#' @param denominator_col Character; the denominator count column name.
#' @param ratio_col Character; the derived rate/percentage column to recompute.
#' @param scale Numeric; multiplier for the recomputed ratio (1 for a
#'   proportion, 100 for a percentage). Default 1.
#' @return \code{df} with banded counts and a reconciled (or NA) ratio column.
#' @keywords internal
.omopAnalysisReconcileRatio <- function(df, numerator_col, denominator_col,
                                        ratio_col, scale = 1) {
  if (!is.data.frame(df) || nrow(df) == 0) return(df)
  needed <- c(numerator_col, denominator_col, ratio_col)
  if (!all(needed %in% names(df))) return(df)

  settings <- .omopDisclosureSettings()
  band <- settings$nfilter_band
  thr  <- settings$nfilter_tab

  raw_num <- as.numeric(df[[numerator_col]])
  raw_den <- as.numeric(df[[denominator_col]])
  num <- vapply(raw_num, .bandCount, numeric(1), band_width = band)
  den <- vapply(raw_den, .bandCount, numeric(1), band_width = band)

  # Either count below threshold (or NA / zero denominator) => suppress both the
  # count and the ratio it would otherwise reveal.
  num[is.na(raw_num) | raw_num < thr] <- NA_real_
  den[is.na(raw_den) | raw_den < thr] <- NA_real_

  ratio <- (num / den) * scale
  ratio[is.na(num) | is.na(den) | den == 0] <- NA_real_

  df[[numerator_col]]   <- num
  df[[denominator_col]] <- den
  df[[ratio_col]]       <- ratio
  df
}

# --- The single fail-closed run path -----------------------------------------

#' Render QueryLibrary schema placeholders
#'
#' Replaces the standard \code{@cdm.}, \code{@vocab.}, and \code{@results.}
#' prefixes with the configured schemas, or with bare table names for SQLite
#' and schemaless connections.
#'
#' @param handle CDM handle.
#' @param sql Character; SQL template containing schema placeholders.
#' @return Character; SQL with schema placeholders rendered.
#' @keywords internal
# Render @cdm./@vocab./@results. schema placeholders to qualified or (on SQLite /
# no configured schema) BARE table names, mirroring .qualifyTable. Avoids the old
# hardcoded "public." default that breaks schemaless backends.
.qlRenderSchema <- function(handle, sql) {
  bare <- identical(handle$target_dialect, "sqlite")
  schema_params <- list(
    cdm     = handle$cdm_schema,
    vocab   = handle$vocab_schema %||% handle$cdm_schema,
    results = .effectiveResultsSchema(handle)
  )
  for (schema_name in names(schema_params)) {
    schema_val <- schema_params[[schema_name]]
    protected <- .protectSqlTranslationSegments(sql)
    pattern <- paste0(
      "@", schema_name, "\\.([A-Za-z_][A-Za-z0-9_]*)"
    )
    locations <- gregexpr(pattern, protected$sql, perl = TRUE)[[1L]]
    if (!identical(locations[[1L]], -1L)) {
      hits <- regmatches(protected$sql, list(locations))[[1L]]
      tables <- sub(pattern, "\\1", hits, perl = TRUE)
      replacements <- vapply(tables, function(table) {
        if (bare || is.null(schema_val) || !nzchar(schema_val)) {
          .validateIdentifier(table, "QueryLibrary table")
        } else {
          .qualifyTable(handle, table, schema_val)
        }
      }, character(1L))
      regmatches(protected$sql, list(locations)) <- list(replacements)
    }
    sql <- .restoreSqlTranslationSegments(protected$sql, protected)
  }
  sql
}

.omopAnalysisRunSql <- function(handle, entry, sanitized, scoped = NULL) {
  sql <- .qlRenderSchema(handle, entry$compute$sql)

  # Apply template defaults for params the caller omitted (same as .query_exec).
  effective <- sanitized
  for (p in (entry$params %||% list())) {
    if (!is.null(p$default) && is.null(effective[[p$name]])) {
      effective[[p$name]] <- .sanitizeQueryParam(p$default, p$name,
                                                 entry$meta$inputs_df)
    }
  }
  param_names <- names(effective)
  param_names <- param_names[order(nchar(param_names), decreasing = TRUE)]
  for (param_name in param_names) {
    sql <- gsub(paste0("@", param_name), effective[[param_name]], sql,
                fixed = TRUE)
  }

  # Realise the person-level @cohort hook (predicate when scoped, no-op when
  # not). Always called so a template's @cohort placeholder never leaks into the
  # executed SQL.
  sql <- .omopAnalysisInjectCohort(sql, scoped, entry$meta$scope_column)

  sql <- .sql_translate(sql, handle$target_dialect)
  .executeQuery(handle, sql)
}

#' Finalize one analysis-catalog assign result
#'
#' Applies the existing minimum-person, sensitive-column, date-handling and
#' pseudonymization controls to both SQL and R compute kinds. External packs are
#' additionally checked against their closed output contract before and after
#' sanitization.
#'
#' @param handle CDM handle.
#' @param assigned Candidate assigned data frame.
#' @param entry Catalog entry.
#' @param assign_date_handling Date-handling policy.
#' @param scope_present Logical; whether any cohort or workspace scope affected
#'   the loader. QueryLibrary output is DP-sealed only when this is false.
#' @param effective_params Named list of the validated, rendered parameter
#'   values actually used by the loader.
#' @return Sanitized server-side assignment result.
#' @keywords internal
.omopAnalysisFinalizeAssign <- function(handle, assigned, entry,
                                        assign_date_handling = NULL,
                                        scope_present = FALSE,
                                        effective_params = list()) {
  assigned <- .omopAnalysisExternalOutputFirewall(
    assigned, entry, assign = TRUE, phase = "raw"
  )
  if (!is.data.frame(assigned) || !"person_id" %in% names(assigned)) {
    stop("Assign loaders must return a data.frame with person_id for ",
         "disclosure control.", call. = FALSE)
  }
  # Generic loaders strip class-1 fields; requested birth components are
  # permitted quasi-identifiers under the ordinary date policy.
  blocked <- vapply(names(assigned), .assignmentBlockedColumn, logical(1L))
  assigned[names(assigned)[blocked]] <- NULL

  dh <- .normalizeDateHandling(assign_date_handling)
  if (is.null(dh)) {
    dh <- .normalizeDateHandling(
      getOption("dsomop.default_date_handling", "remove")
    )
  }
  if (identical(dh$mode, "relative")) {
    date_cols <- grep("_date$|_datetime$", names(assigned), value = TRUE)
    if (length(date_cols) > 0L) {
      parsed <- lapply(date_cols, function(col) as.Date(assigned[[col]]))
      numeric_dates <- do.call(cbind, lapply(parsed, as.numeric))
      row_first <- apply(numeric_dates, 1L, function(x) {
        if (all(is.na(x))) NA_real_ else min(x, na.rm = TRUE)
      })
      person_first <- stats::ave(row_first, assigned$person_id, FUN = function(x) {
        if (all(is.na(x))) rep(NA_real_, length(x)) else
          rep(min(x, na.rm = TRUE), length(x))
      })
      assigned$dsomop_reference_date <- as.Date(person_first,
                                                 origin = "1970-01-01")
      assigned <- .applyDateHandling(
        assigned, dh, index_date_col = "dsomop_reference_date"
      )
      assigned$dsomop_reference_date <- NULL
    }
  } else {
    assigned <- .applyDateHandling(assigned, dh)
  }
  assigned <- .pseudonymizeIdentifiers(
    assigned,
    .personKey(handle),
    pseudonymization = .personKeyPublicContract(handle)
  )
  assigned <- .omopAnalysisExternalOutputFirewall(
    assigned, entry, assign = TRUE, phase = "final"
  )
  # Catalog loaders bring whole clinical tables into the session as private
  # inputs for protected analyses. Their concept columns hold hundreds of
  # concepts on any real CDM: sharing those as factor levels would release
  # them past DataSHIELD's level rule, and refusing would lose the loader. So a
  # loader keeps concept IDs as text codes: categories, never numbers, the same
  # at every site and released only through the analyses that read them.
  # ds.asFactor (dsBase) shares the levels of a narrowed column under the rule.
  # External output contracts declare semantics explicitly; built-in loaders
  # retain the reviewed OMOP concept-column names.
  specifications <- entry$meta$output_contract$columns
  registry <- .buildBlueprint(handle)$columns
  columns <- setNames(lapply(names(assigned), function(name) {
    concept <- identical(specifications[[name]]$semantic, "concept_id") ||
      (is.null(specifications[[name]]) && (grepl("(^|_)concept_id$", name) || any(vapply(registry, function(table) {
        .conceptDeclaredColumn(name, table)
      }, logical(1)))))
    if (concept) assigned[[name]] <<- .conceptIdText(assigned[[name]])
    column <- .fragmentColumn(if (concept || is.character(assigned[[name]]) || is.factor(assigned[[name]])) "text" else "numeric")
    attr(column, "concept_code") <- concept
    column
  }), names(assigned))
  # Marked so that no later factor reconciliation rediscovers them by name.
  codes <- names(columns)[vapply(columns, function(c) isTRUE(attr(c, "concept_code")), logical(1))]
  for (name in codes) attr(columns[[name]], "concept_code") <- NULL
  attr(assigned, "omop_concept_codes") <- if (length(codes)) codes else NULL
  attr(assigned, "omop_column_contract") <- columns
  bare_schemas <- identical(handle$target_dialect, "sqlite")
  effective_schema <- function(value) {
    if (bare_schemas || is.null(value) || !nzchar(value)) "" else value
  }
  # Presentation may change column attributes as well as values. Seal the
  # final published frame inside this same loader snapshot, never its input.
  assigned <- .publishStandalone(assigned, handle = handle,
                                 caller = "omopAnalysisRunAssignDS",
                                 already_tokenized = TRUE)
  assigned <- .dsomopDpBestEffort(
    assigned,
    .dsomopDpSealToolOutput(handle, .dsomopDpSealAnalysisAssign(
      assigned, entry, scope_present = scope_present,
      effective_params = effective_params,
      dataset_identity = .dsomopDpDatasetIdentity(handle),
      person_key = .personKey(handle),
      # Read only for a fixed-capable pinned loader, in this snapshot.
      generation = function() {
        .dsomopDpDataGeneration(handle, .dsomopDpPolicy())$id
      },
      read_snapshot = .dsomopReadSnapshotLabel(handle),
      public_config = list(
        target_dialect = handle$target_dialect,
        schemas = list(
          cdm = effective_schema(handle$cdm_schema),
          vocabulary = effective_schema(
            handle$vocab_schema %||% handle$cdm_schema
          ),
          results = effective_schema(.effectiveResultsSchema(handle))
        ),
        date_handling = dh,
        output_contract = entry$meta$output_contract
      )
    )),
    "analysis output"
  )
  assigned
}

#' THE single fail-closed run path for catalog analyses
#'
#' Resolves the entry, validates + sanitizes params, applies scope, runs the
#' compute step (SQL or R wrapper), and funnels the result through the ONE
#' unified gate (\code{\link{.omopAnalysisGate}}). This is the only place an
#' analysis result is produced for the client; the per-patient invariant is
#' enforced here, once, for every adapter.
#'
#' Scoping rules: \code{scope=} is resolved to a single re-gated cohort temp
#' table. SQL entries get a \code{person_id IN (SELECT subject_id FROM <scope>)}
#' predicate injected. Pre-computed Achilles/OHDSI entries hold no per-row person
#' key, so a non-NULL \code{scope} is REJECTED with a clear error.
#'
#' @param handle CDM handle.
#' @param name Character; entry name.
#' @param params Named list of parameter values.
#' @param scope Scope argument (see \code{\link{.omopAnalysisResolveScope}}).
#' @param combine Character; fold operator when scope has multiple sources.
#' @param assign Logical; TRUE for the assign run path (QueryLibrary mode=="assign"
#'   loaders), FALSE (default) for the gated aggregate path.
#' @param assign_date_handling Date-handling policy for assign loaders. Defaults
#'   to the server's safe policy (normally \code{"remove"}).
#' @return For aggregate: a disclosure-controlled data frame. For assign: the
#'   server-side assignment result.
#' @keywords internal
.omopAnalysisRun <- function(handle, name, params = list(), scope = NULL,
                             combine = "union", assign = FALSE,
                             assign_date_handling = NULL) {
  params <- .auditEffectiveSettings(name, params)
  # Reject unsupported public settings before opening a snapshot or preparing a
  # protected request. Canonical resolution also covers unique catalogue suffixes.
  entry <- .omopAnalysisResolve(handle, name)
  sanitized <- .omopAnalysisSanitizeParams(entry, params)
  # One read snapshot for the whole run (dsOMOP 2.10.3, review R03): support,
  # owners, overlays and the fixed-synopsis generation read one data state.
  if (!.dsomopReadSnapshotActive(handle)) {
    out <- tryCatch(.dsomopWithReadSnapshot(handle, .omopAnalysisRun(
      handle, name, params = params, scope = scope, combine = combine,
      assign = assign, assign_date_handling = assign_date_handling)),
      error = .omopAnalysisSchemaError)
    return(out)
  }
  temp_tables_before <- unique(handle$temp_tables %||% character(0))
  on.exit(
    .dropTempTablesCreatedSince(handle, temp_tables_before),
    add = TRUE
  )
  # Mode admission: the aggregate path refuses assign-only entries and vice versa.
  if (assign && !identical(entry$mode, "assign")) {
    stop("Analysis '", name, "' is not an assign-mode loader.", call. = FALSE)
  }
  if (!assign && identical(entry$mode, "assign")) {
    stop("Analysis '", name, "' is assign-only; use the assign run path.",
         call. = FALSE)
  }

  # Public quantization of free numeric parameters (tools_release.R): every
  # aggregate request evaluates, and reports, the effective estimand on the
  # public grids. Assign loaders keep their exact operational parameters.
  snap <- list(effective = sanitized, changes = list())
  release_contract <- NULL
  if (!assign) {
    snap <- .omopToolsSnapReleaseParams(entry, sanitized)
    sanitized <- snap$effective
    release_contract <- .omopToolsReleaseContract(entry)
  }

  # Protection route of the community tools. Entries with a reviewed release
  # contract (tools_release_contracts.R) choose the fixed-synopsis or
  # realised-contribution protected route, or the standard route with the
  # demonstrated-disclosive fields unavailable; reviewed QueryLibrary
  # summaries keep their standard route; every other aggregate output is a
  # standard statistic, refused only in DP-only mode.
  tools_route <- NULL
  release_route <- NULL
  if (identical(entry$meta$adapter, "tools_auto")) {
    tools_route <- .dsomopToolsRoute(handle, entry)
    if (!is.null(release_contract)) {
      release_route <- .omopToolsReleaseRoute(handle, release_contract,
                                              scoped = FALSE)
      tools_route$protection <- release_route$protection
    }
  } else if (!is.null(release_contract)) {
    release_route <- .omopToolsReleaseRoute(handle, release_contract,
                                            scoped = !is.null(scope))
  } else if (!assign && !(identical(entry$meta$adapter, "querylibrary_reference") &&
                          !identical(entry$meta$querylibrary_id, "CS01"))) {
    .dsomopRequireStandardStatistics()
  }
  # An always-protected view (a threshold view of one protected histogram)
  # without its mechanism returns a stable unavailable status after only the
  # parent admission: its raw tail support is never re-tested (B09).
  release_protected <- !is.null(release_route) &&
    release_route$protection %in% .DSOMOP_RELEASE_PROTECTED &&
    !isTRUE(release_contract$mixed)
  release_overlay <- !is.null(release_route) &&
    release_route$protection %in% .DSOMOP_RELEASE_PROTECTED &&
    isTRUE(release_contract$mixed)

  kind <- entry$compute$kind %||% "sql"

  # Workspace frames are an explicit, bounded catalog capability. Enforce the
  # controller-wide ceiling as well as the entry's tighter max_tables contract
  # before materialising any temporary cohort. This is also a defence-in-depth
  # check for direct/internal calls that bypass the DataSHIELD wrapper.
  global_scope_table_max <- as.integer(
    .omopDisclosureSettings()$max_analysis_scope_tables
  )
  .omopAnalysisScopeSourceCount(
    scope, max_sources = global_scope_table_max + 1L
  )
  scope_table_count <- .omopAnalysisScopeTableCount(scope)
  if (scope_table_count > global_scope_table_max) {
    stop("Analysis scope exceeds the server max_analysis_scope_tables cap of ",
         global_scope_table_max, ".", call. = FALSE)
  }
  if (scope_table_count > 0L && !isTRUE(entry$scope$accepts_tables)) {
    stop("Analysis '", name,
         "' does not accept workspace table scope(s).", call. = FALSE)
  }
  entry_scope_table_max <- as.integer(entry$scope$max_tables %||% 0L)
  if (scope_table_count > entry_scope_table_max) {
    stop("Analysis '", name, "' permits at most ", entry_scope_table_max,
         " workspace table scope(s).", call. = FALSE)
  }

  # Scope resolution + applicability. Reject BEFORE resolving/running anything
  # so a non-scopable entry never emits broken SQL — the failure is a clear,
  # specific message, not a downstream SQL error.
  #
  # Single-source entries (the common case) fold every scope source into ONE
  # re-gated temp cohort (scoped). A TWO-POPULATION entry (overlap / SMD /
  # covariate-balance) instead resolves scope PER ELEMENT into TWO independently
  # re-gated temp cohorts (scoped_pair) so the two arms never bleed into one
  # another. Two-population is a kind="r" capability: such an entry declares
  # max_tables == 2 to mean "two distinct populations". SQL templates also carry
  # max_tables == 2, but for them it means "fold up to two sources into one
  # @cohort predicate" (a single population), so they always take the fold path.
  two_population <- !identical(kind, "sql") && !identical(kind, "sql+r") &&
    identical(as.integer(entry$scope$max_tables %||% 0L), 2L)
  scoped <- NULL
  scoped_pair <- NULL
  # Entries that require a cohort (the cohort IS the analysis population) fail
  # closed with a clear, specific error when run un-scoped, rather than letting
  # their compute$fn return a silently empty (gate-safe) frame a caller could
  # mistake for "no results in this population".
  if (is.null(scope) && isTRUE(entry$scope$requires_cohort)) {
    stop("Analysis '", name, "' requires a cohort/population scope (the cohort ",
         "is the analysis population); pass cohort= or tables= so it has a ",
         "population to compute over.", call. = FALSE)
  }
  if (!is.null(scope)) {
    if (!isTRUE(entry$scope$accepts_cohort) &&
        !isTRUE(entry$scope$accepts_tables)) {
      adapter <- entry$meta$adapter %||% ""
      reason <- if (identical(adapter, "achilles") ||
                    identical(adapter, "ohdsi")) {
        "it is a pre-computed result with no per-row person key"
      } else {
        "its SQL has no person-level @cohort hook"
      }
      stop("Analysis '", name, "' does not support cohort/population scoping (",
           reason, ").", call. = FALSE)
    }
    if (two_population) {
      scoped_pair <- .omopAnalysisResolveScopePair(handle, scope, combine)
    } else {
      scoped <- .omopAnalysisResolveScope(handle, scope, combine)
    }
  }

  .omopAnalysisCheckDependencies(handle, entry)
  if (!is.null(release_route) && identical(release_route$protection, "unavailable")) {
    return(.omopToolsReleaseUnavailable(handle, sanitized, release_contract,
                                        release_route, snap))
  }

  # Protected route: the contract computes person-level bounded contributions
  # and releases protected components; the exact summary is never built.
  if (release_protected) {
    ctx <- list(
      analysis_id = entry$meta$analysis_id,
      table_name = entry$meta$table_name,
      tool_id = entry$meta$tool_id,
      scoped_cohort = scoped,
      person_set_sql = if (!is.null(scoped)) {
        paste0("(SELECT subject_id FROM ", scoped, ")")
      } else NULL,
      scoped_cohorts = scoped_pair,
      entry = entry,
      release_route = release_route
    )
    return(.omopToolsReleaseRun(handle, ctx, sanitized, release_contract,
                                release_route, snap, entry))
  }

  if (identical(kind, "sql") || identical(kind, "sql+r")) {
    if (assign) {
      # Assign loader: render + execute server-side, no gate (data stays put).
      sql <- .qlRenderSchema(handle, entry$compute$sql)
      effective <- sanitized
      for (p in (entry$params %||% list())) {
        if (!is.null(p$default) && is.null(effective[[p$name]])) {
          effective[[p$name]] <- .sanitizeQueryParam(p$default, p$name,
                                                     entry$meta$inputs_df)
        }
      }
      param_names <- names(effective)
      param_names <- param_names[order(nchar(param_names), decreasing = TRUE)]
      for (param_name in param_names) {
        sql <- gsub(paste0("@", param_name), effective[[param_name]], sql,
                    fixed = TRUE)
      }
      sql <- .omopAnalysisInjectCohort(sql, scoped, entry$meta$scope_column)
      sql <- .sql_translate(sql, handle$target_dialect)
      assigned <- .executeQuery(handle, sql)
      return(.omopAnalysisFinalizeAssign(
        handle, assigned, entry, assign_date_handling,
        scope_present = !is.null(scope), effective_params = effective
      ))
    }
    df <- .omopAnalysisRunSql(handle, entry, sanitized, scoped)
  } else {
    # kind == "r": call the entry's compute$fn. ctx carries the adapter-private
    # identifiers the pre-computed wrappers need AND — the load-bearing addition
    # for natively re-implemented aggregate analyses — the resolved scope.
    #
    # Aggregate compute$fn contract: function(handle, ctx, params) -> an
    # aggregate-only data.frame (counts/rates/summary stats), never a person
    # key. External assign-mode R functions are permitted only under their
    # closed row-level output contract and common assign finalizer. The fn MUST
    # honour the scope it is handed:
    #   * ctx$scoped_cohort  : a single re-gated cohort temp-table name, or NULL
    #     for a cohort-wide run. When non-NULL, restrict the population by an
    #     INNER JOIN on subject_id, e.g.
    #       INNER JOIN <ctx$scoped_cohort> coh ON t.person_id = coh.subject_id
    #     (the cohort keys its person on subject_id).
    #   * ctx$person_set_sql : the same scope as a ready-to-splice membership
    #     sub-select "(SELECT subject_id FROM <scoped>)", or NULL — for fns that
    #     prefer "... WHERE t.person_id IN <ctx$person_set_sql>".
    #   * ctx$scoped_cohorts : for two-population entries (max_tables == 2) a
    #     length-2 character vector of two INDEPENDENTLY re-gated cohort temp
    #     tables, or NULL. Each arm joins on subject_id exactly as above.
    # If the fn must pull rows into R it MUST call .assertMinPersons on the
    # scoped + filtered population BEFORE materialising. The returned frame is
    # STILL funnelled through .omopAnalysisGate below — the fn never gates.
    ctx <- list(
      analysis_id   = entry$meta$analysis_id,
      table_name    = entry$meta$table_name,
      tool_id       = entry$meta$tool_id,
      scoped_cohort = scoped,
      person_set_sql = if (!is.null(scoped)) {
        paste0("(SELECT subject_id FROM ", scoped, ")")
      } else NULL,
      scoped_cohorts = scoped_pair,
      entry = if (!is.null(tools_route)) entry else NULL,
      tools_route = tools_route
    )
    df <- entry$compute$fn(handle, ctx, sanitized)
  }

  if (assign) {
    return(.omopAnalysisFinalizeAssign(
      handle, df, entry, assign_date_handling,
      scope_present = !is.null(scope), effective_params = sanitized
    ))
  }
  if (!is.null(tools_route)) {
    out <- .dsomopToolsFinalize(handle, df, entry, sanitized)
    return(.omopToolsReleaseStandardLabel(out, release_contract,
                                          release_route, FALSE, snap))
  }
  release_meta <- .omopAnalysisRunMetadata(df, entry)
  raw_order <- .omopAnalysisRawOrder(df, entry)
  df <- .omopAnalysisExternalOutputFirewall(
    df, entry, assign = FALSE, phase = "raw"
  )
  df <- .omopAnalysisGate(handle, df, entry)
  df <- .omopAnalysisReleasedOrder(df, entry, raw_order)
  df <- .omopAnalysisPostGateTopN(df, entry, sanitized)
  df <- .omopAnalysisExternalOutputFirewall(
    df, entry, assign = FALSE, phase = "final"
  )
  df <- .omopAnalysisNormalizePoolingOutput(df, entry)
  if (release_overlay) {
    out <- .omopToolsReleaseOverlay(handle, ctx, sanitized, df,
                                    release_contract, release_route, snap)
    for (name in names(release_meta)) attr(out, name) <- release_meta[[name]]
    return(out)
  }
  out <- .dsomopToolsLabel(df, entry,
                           release_route$protection %||% "standard")
  for (name in names(release_meta)) attr(out, name) <- release_meta[[name]]
  out <- .omopToolsReleaseStandardLabel(out, release_contract, release_route,
                                        !is.null(scope), snap)
  # Standard mode with the DP service: the masked person-time block of the
  # C6/C9 entries comes from their protected components (a labelled mixed
  # frame; tools_release_survival.R).
  if (isTRUE(release_contract$compat) &&
      identical(release_route$protection, "standard") &&
      identical(release_route$mode, "standard")) {
    ready <- .dsomopToolsDpReady(handle)
    if (isTRUE(ready$ready)) {
      compat_ctx <- list(
        analysis_id = entry$meta$analysis_id,
        table_name = entry$meta$table_name,
        tool_id = entry$meta$tool_id,
        scoped_cohort = scoped,
        person_set_sql = if (!is.null(scoped)) {
          paste0("(SELECT subject_id FROM ", scoped, ")")
        } else NULL,
        scoped_cohorts = scoped_pair,
        entry = entry)
      out <- .omopToolsReleaseCompat(handle, compat_ctx, sanitized, out,
                                     release_contract, ready$policy, snap)
    }
  }
  out
}

# Public run metadata a built-in entry attaches to its raw frame: the effective
# (public-grid) parameters it was computed with and its release notes (for
# example a withheld subgroup family). The gate rebuilds the frame, so the run
# path carries these attributes to the released frame. External packs cannot
# set them, and nothing else is carried.
.omopAnalysisRunMetadata <- function(df, entry) {
  if (isTRUE(entry$meta$external_pack) || !is.data.frame(df)) return(list())
  meta <- list()
  for (name in c("dsomop_effective_params", "dsomop_release_notes")) {
    value <- attr(df, name, exact = TRUE)
    if (is.list(value)) meta[[name]] <- value
  }
  meta
}
