

# --- Shared treatment-event helpers ------------------------------------------

#' Resolve the optional treatment-universe concept-set predicate
#'
#' The treatment universe is optionally narrowed to a concept set
#' (\code{filter_treatments} = concept ids, descendants expanded server-side via
#' \code{\link{.resolveConceptSet}} so an ingredient/ATC node pulls its whole
#' sub-tree). Returns the SQL IN-list predicate fragment (no leading \code{AND})
#' on the given concept column, or \code{""} when no filter was supplied (the
#' whole domain). A supplied set with no vocabulary IDs matches no events.
#'
#' @param handle CDM handle.
#' @param concept_col_expr Character; qualified concept column (e.g. "e.x").
#' @param filter_treatments Character/int scalar or NULL (sanitized literal).
#' @return Character; a SQL predicate fragment or "".
#' @keywords internal
.omopTxPathFilterPredicate <- function(handle, concept_col_expr,
                                       filter_treatments) {
  if (is.null(filter_treatments) ||
      !nzchar(as.character(filter_treatments))) {
    return("")
  }
  ids <- .omopCanonicalOutcomeIds(handle, as.integer(filter_treatments))
  if (length(ids) == 0) return("1 = 0")
  paste0(concept_col_expr, " IN (", paste(ids, collapse = ", "), ")")
}

#' Pull the per-person ordered treatment sequence into R (dialect-safe)
#'
#' Returns one row per (person, treatment event) for cohort members, ordered by
#' event start date then concept id, with the per-person sequence position
#' (\code{ROW_NUMBER() OVER (PARTITION BY person_id ...)}) and the treatment
#' concept id + translated name. We build the ordered SEQUENCE in R (not via a
#' dialect-divergent \code{STRING_AGG}/\code{GROUP_CONCAT}), so this stays
#' identical on every backend; the caller summarises the rows into aggregate-only
#' node/edge or layer frames. The scoped population is self-gated by the caller
#' BEFORE this pull. Only the standard concept id + name are selected — never a
#' \code{*_source_value} / free-text column.
#'
#' @param handle CDM handle.
#' @param cohort Character; the validated scoped cohort temp-table name.
#' @param src Covariate source list (\code{\link{.omopCovariateSource}}).
#' @param filter_pred Character; the optional treatment-universe predicate or "".
#' @return Data frame (person_id, seq_pos, concept_id, concept_name) or empty.
#' @keywords internal
.omopTxPathSequenceRows <- function(handle, cohort, src, filter_pred) {
  concept <- .qualifyTable(handle, "concept",
                           handle$vocab_schema %||% handle$cdm_schema)
  where <- paste0("e.", src$concept_col, " IS NOT NULL",
                  if (nzchar(filter_pred)) paste0(" AND ", filter_pred) else "")
  rn <- paste0("ROW_NUMBER() OVER (PARTITION BY e.", src$person_col,
               " ORDER BY e.", src$date_col, ", e.", src$concept_col, ")")
  inner <- paste0(
    "SELECT e.", src$person_col, " AS person_id, ", rn, " AS seq_pos, ",
    "e.", src$concept_col, " AS concept_id ",
    "FROM ", src$table, " e ",
    "INNER JOIN (SELECT DISTINCT subject_id FROM ", cohort,
    ") c ON c.subject_id = e.", src$person_col,
    " WHERE ", where)
  sql <- .sql_translate(paste0(
    "SELECT s.person_id, s.seq_pos, s.concept_id, cc.concept_name ",
    "FROM (", inner, ") s",
    " LEFT JOIN ", concept, " cc ON cc.concept_id = s.concept_id",
    " ORDER BY s.person_id, s.seq_pos"),
    handle$target_dialect)
  df <- .executeQuery(handle, sql)
  if (!is.data.frame(df) || nrow(df) == 0) return(data.frame())
  df
}

#' Collapse ordered treatment rows by stable OMOP concept identifier
#'
#' @keywords internal
.omopTxPathCollapseConcepts <- function(rows, max_len) {
  ids <- suppressWarnings(as.integer(rows$concept_id))
  labels <- as.character(rows$concept_name)
  labels[is.na(labels) | !nzchar(labels)] <- "Unmapped"
  keep <- !is.na(ids)
  ids <- ids[keep]
  labels <- labels[keep]
  if (length(ids) > 1L) {
    keep <- c(TRUE, ids[-1L] != ids[-length(ids)])
    ids <- ids[keep]
    labels <- labels[keep]
  }
  if (length(ids) > max_len) {
    ids <- ids[seq_len(max_len)]
    labels <- labels[seq_len(max_len)]
  }
  data.frame(concept_id = ids, concept_name = labels,
             stringsAsFactors = FALSE)
}

# --- pathways: bespoke hierarchical node/edge gate ----------------------------

#' Release counts under the DataSHIELD small-cell rule
#' @param paths List of data frames with stable concept ids and display names;
#'   one collapsed path per person.
#' @param max_len Integer; the path-length cap (\code{<= 5}).
#' @return Data frame (row_type, depth, stable path identifiers, display labels,
#'   treatment concept id, person_count) — aggregate-only and hierarchically
#'   consistent.
#' @keywords internal
.omopTxPathHierarchicalGate <- function(paths, max_len) {
  settings <- .omopDisclosureSettings()
  thr  <- settings$nfilter_tab

  sep  <- " > "

  # Persons keyed by their full collapsed path; a fast membership test per node.
  n_persons <- length(paths)
  if (n_persons == 0) return(data.frame())

  rows <- list()
  add_row <- function(row_type, depth, parent_path_id, path_id,
                      treatment_concept_id, parent_path, path, treatment, cnt) {
    rows[[length(rows) + 1L]] <<- data.frame(
      row_type            = row_type,
      depth               = as.integer(depth),
      parent_path_id      = parent_path_id,
      path_id             = path_id,
      treatment_concept_id = as.integer(treatment_concept_id),
      parent_path         = parent_path,
      path                = path,
      treatment           = treatment,
      person_count        = as.numeric(cnt),
      stringsAsFactors = FALSE)
  }

  # Descend through each supported prefix. Ending a path is a complementary
  # cell, so it must pass the same check as every next-treatment cell.
  survivors <- list(`__root__` = seq_len(n_persons))
  parent_label <- c(`__root__` = "")

  for (depth in seq_len(max_len)) {
    next_survivors <- list()
    next_parent_label <- character(0)
    for (pkey in names(survivors)) {
      idx <- survivors[[pkey]]
      if (length(idx) == 0) next
      plabel <- parent_label[[pkey]]
      parent_id <- if (identical(pkey, "__root__")) "" else pkey
      # Next treatment for each person at this depth ("" when the path ended).
      nxt <- vapply(idx, function(i) {
        p <- paths[[i]]
        if (nrow(p) >= depth) as.character(p$concept_id[[depth]]) else ""
      }, character(1))
      ended <- nxt == ""
      groups <- split(idx[!ended], nxt[!ended])
      counts <- c(sum(ended), lengths(groups))
      if (any(counts > 0 & counts < thr)) return(data.frame())
      if (length(groups) == 0) next
      kept <- groups

      # Emit each kept child as a NODE (the prefix) and an EDGE (parent->child),
      # release both counts, and queue it as a surviving parent for the next depth.
      for (treat_id in names(kept)) {
        members <- kept[[treat_id]]
        treat <- paths[[members[[1L]]]]$concept_name[[depth]]
        node_path <- if (nzchar(plabel)) paste0(plabel, sep, treat) else treat
        node_id <- if (nzchar(parent_id)) {
          paste0(parent_id, ">", treat_id)
        } else treat_id
        cnt <- as.numeric(length(members))
        add_row("node", depth, parent_id, node_id, as.integer(treat_id),
                plabel, node_path, treat, cnt)
        add_row("edge", depth, parent_id, node_id, as.integer(treat_id),
                plabel, node_path, treat, cnt)
        ckey <- node_id
        next_survivors[[ckey]] <- members
        next_parent_label[[ckey]] <- node_path
      }

    }
    if (length(next_survivors) == 0) break
    survivors <- next_survivors
    parent_label <- unlist(next_parent_label)
  }

  if (length(rows) == 0) return(data.frame())
  out <- do.call(rbind, rows)
  out <- out[order(out$row_type, out$depth, -out$person_count), , drop = FALSE]
  rownames(out) <- NULL
  out
}

#' Live compute fn for the treatment-pathways node/edge frame
#'
#' Pulls each cohort member's ordered treatment events, collapses them into a
#' treatment path in R, and routes the per-person paths through the bespoke
#' hierarchical node/edge gate (\code{\link{.omopTxPathHierarchicalGate}}).
#' Returns the already-hierarchically-consistent node/edge frame (aggregate-only;
#' \code{person_count} retains its exact value after the shared support gate).
#'
#' @param handle CDM handle.
#' @param ctx Run-path ctx (carries \code{scoped_cohort}).
#' @param params Sanitized params (see the entry's param specs).
#' @return Node/edge data frame or empty.
#' @keywords internal
.omopTxPathPathwaysFn <- function(handle, ctx, params) {
  if (is.null(ctx$scoped_cohort)) return(data.frame())
  cohort  <- .validateIdentifier(ctx$scoped_cohort, "cohort")
  src     <- .omopCovariateSource(handle, params$domain_code %||% "1")
  max_len <- min(max(as.integer(params$max_path_length %||% "5"), 1L), 5L)
  filter_pred <- .omopTxPathFilterPredicate(
    handle, paste0("e.", src$concept_col), params$filter_treatments)

  # Self-gate the (optionally filtered) treatment population BEFORE materialising.
  .omopDiagAssertPersons(handle, ctx, src$table, "e", src$person_col,
                         where_sql = if (nzchar(filter_pred)) filter_pred else NULL)

  rows <- .omopTxPathSequenceRows(handle, cohort, src, filter_pred)
  if (!is.data.frame(rows) || nrow(rows) == 0) return(data.frame())

  rows <- rows[order(rows$person_id, suppressWarnings(as.integer(rows$seq_pos))),
               , drop = FALSE]
  per_person <- split(rows, rows$person_id)
  paths <- lapply(per_person, .omopTxPathCollapseConcepts, max_len = max_len)

  .omopTxPathHierarchicalGate(paths, max_len)
}

# --- percentage_treated -------------------------------------------------------

#' Live compute fn for the per-(layer, drug) percentage treated
#'
#' For each treatment LAYER (1..max_path_length) and each drug appearing at that
#' layer, computes \code{n_treated} = distinct cohort persons whose collapsed
#' treatment path has that drug at that layer, with \code{cohort_size} = distinct
#' persons in the scoped cohort as the denominator and a derived
#' \code{pct_treated}. The path is collapsed in R (consecutive-duplicate eras
#' removed, capped at \code{max_path_length}). \code{unit="person"}: the gate
#' small-cell-applies small-cell suppression to \code{n_treated} and \code{cohort_size}; the
#' percentage is the ONE sanctioned ratio exception, reconciled here against the
#' released counts via \code{\link{.omopAnalysisReconcileRatio}} (scale 100) so a
#' surviving percentage never re-derives a sub-threshold count.
#'
#' @param handle CDM handle.
#' @param ctx Run-path ctx (carries \code{scoped_cohort}).
#' @param params Sanitized params (see the entry's param specs).
#' @return Data frame (treatment_layer, treatment_concept_id, treatment,
#'   n_treated, cohort_size, pct_treated) or empty.
#' @keywords internal
.omopTxPathPercentageTreatedFn <- function(handle, ctx, params) {
  if (is.null(ctx$scoped_cohort)) return(data.frame())
  cohort  <- .validateIdentifier(ctx$scoped_cohort, "cohort")
  src     <- .omopCovariateSource(handle, params$domain_code %||% "1")
  max_len <- min(max(as.integer(params$max_path_length %||% "5"), 1L), 5L)
  top_n   <- max(as.integer(params$top_n %||% "50"), 1L)
  filter_pred <- .omopTxPathFilterPredicate(
    handle, paste0("e.", src$concept_col), params$filter_treatments)

  .omopDiagAssertPersons(handle, ctx, src$table, "e", src$person_col,
                         where_sql = if (nzchar(filter_pred)) filter_pred else NULL)

  # Cohort denominator (distinct persons), one scalar reused for every row.
  cohort_size <- as.numeric(.executeQuery(handle, .sql_translate(paste0(
    "SELECT COUNT(DISTINCT subject_id) AS n FROM ", cohort),
    handle$target_dialect))$n[1])

  rows <- .omopTxPathSequenceRows(handle, cohort, src, filter_pred)
  if (!is.data.frame(rows) || nrow(rows) == 0) return(data.frame())

  rows <- rows[order(rows$person_id, suppressWarnings(as.integer(rows$seq_pos))),
               , drop = FALSE]
  per_person <- split(rows, rows$person_id)
  paths <- lapply(per_person, .omopTxPathCollapseConcepts, max_len = max_len)

  # One (layer, drug) key per person per layer: a person is counted ONCE per
  # layer for the drug they take at that layer, so n_treated is a distinct-person
  # count by construction.
  layer_drug <- list()
  for (p in paths) {
    for (k in seq_len(nrow(p))) {
      key <- paste0(k, "\t", p$concept_id[[k]])
      if (is.null(layer_drug[[key]])) {
        layer_drug[[key]] <- list(
          treatment_layer = k,
          treatment_concept_id = p$concept_id[[k]],
          treatment = p$concept_name[[k]],
          n_treated = 1L
        )
      } else {
        layer_drug[[key]]$n_treated <- layer_drug[[key]]$n_treated + 1L
      }
    }
  }
  if (length(layer_drug) == 0) return(data.frame())

  out <- do.call(rbind, lapply(layer_drug, function(x) {
    data.frame(
      treatment_layer = as.integer(x$treatment_layer),
      treatment_concept_id = as.integer(x$treatment_concept_id),
      treatment = as.character(x$treatment),
      n_treated = as.numeric(x$n_treated),
      cohort_size = cohort_size,
      pct_treated = NA_real_,
      stringsAsFactors = FALSE
    )
  }))
  rownames(out) <- NULL

  # The ONE sanctioned ratio exception: recompute the percentage from the released
  # numerator + denominator (NA when either side is suppressed) BEFORE returning.
  .omopAnalysisReconcileRatio(out, numerator_col = "n_treated",
                              denominator_col = "cohort_size",
                              ratio_col = "pct_treated", scale = 100)
}

# --- duration_eras ------------------------------------------------------------

#' Live compute fn for the per-drug treatment-era duration distribution
#'
#' One dist row per drug: the distribution (in days) of the per-person mean
#' treatment-era duration among cohort members. Each person contributes ONE value
#' per drug (their mean era length), so \code{count_value} is a distinct-PERSON
#' companion (NOT an era count) and the gate masks the summary statistics below
#' \code{nfilter_tab} on it. Era duration = end - start, with the end date
#' COALESCEd to the start date (a single-day fallback when no end is recorded).
#' Quantiles are emitted as p10/p25/median/p75/p90 only; \code{min_value} /
#' \code{max_value} are carried but stripped by the gate. Concepts translated to
#' names; no \code{*_source_value} ever selected.
#'
#' @param handle CDM handle.
#' @param ctx Run-path ctx (carries \code{scoped_cohort}).
#' @param params Sanitized params (see the entry's param specs).
#' @return Data frame of dist rows (one per drug) or empty.
#' @keywords internal
.omopTxPathDurationErasFn <- function(handle, ctx, params) {
  if (is.null(ctx$scoped_cohort)) return(data.frame())
  cohort  <- .validateIdentifier(ctx$scoped_cohort, "cohort")
  concept <- .qualifyTable(handle, "concept",
                           handle$vocab_schema %||% handle$cdm_schema)
  src     <- .omopCovariateSource(handle, params$domain_code %||% "1")
  top_n   <- max(as.integer(params$top_n %||% "50"), 1L)
  filter_pred <- .omopTxPathFilterPredicate(
    handle, paste0("e.", src$concept_col), params$filter_treatments)

  .omopDiagAssertPersons(handle, ctx, src$table, "e", src$person_col,
                         where_sql = if (nzchar(filter_pred)) filter_pred else NULL)

  # End-date column for the chosen domain: drug_exposure carries an explicit end
  # date; the other domains have only a single event date, so COALESCE to the
  # start (a single-day era). The start column is the covariate source date_col.
  end_col <- switch(as.character(params$domain_code %||% "1"),
    "1" = "drug_exposure_end_date",
    src$date_col)
  dur <- .omopDateDiffDays(
    handle, paste0("COALESCE(e.", end_col, ", e.", src$date_col, ")"),
    paste0("e.", src$date_col))

  where <- paste0("e.", src$concept_col, " IS NOT NULL",
                  if (nzchar(filter_pred)) paste0(" AND ", filter_pred) else "")
  # One numeric value per (drug, person): the person's MEAN era duration, so each
  # person contributes one value to the per-drug distribution (a distinct-person
  # basis for count_value).
  per_person <- paste0(
    "SELECT e.", src$concept_col, " AS covariate_id, e.", src$person_col,
    " AS person_id, AVG(CAST(", dur, " AS FLOAT)) AS v ",
    "FROM ", src$table, " e ",
    "INNER JOIN (SELECT DISTINCT subject_id FROM ", cohort,
    ") c ON c.subject_id = e.", src$person_col,
    " WHERE ", where,
    " GROUP BY e.", src$concept_col, ", e.", src$person_col)
  vsql <- .sql_translate(paste0(
    "SELECT pp.covariate_id, cc.concept_name AS covariate_name, pp.v ",
    "FROM (", per_person, ") pp",
    " LEFT JOIN ", concept, " cc ON cc.concept_id = pp.covariate_id"),
    handle$target_dialect)
  raw <- .executeQuery(handle, vsql)
  if (!is.data.frame(raw) || nrow(raw) == 0) return(data.frame())

  raw$v <- suppressWarnings(as.numeric(raw$v))
  raw <- raw[!is.na(raw$v), , drop = FALSE]
  if (nrow(raw) == 0) return(data.frame())

  parts <- split(raw, raw$covariate_id)
  rows <- lapply(parts, function(p) {
    v  <- p$v
    qs <- .omopDsBaseQuantiles(v, c(.10, .25, .5, .75, .90))
    data.frame(
      covariate_id   = p$covariate_id[1],
      covariate_name = p$covariate_name[1],
      count_value    = length(v),
      min_value      = min(v),   # stripped by the gate
      max_value      = max(v),   # stripped by the gate
      avg_value      = mean(v),
      stdev_value    = stats::sd(v),
      p10_value      = qs[1], p25_value = qs[2], median_value = qs[3],
      p75_value      = qs[4], p90_value = qs[5],
      stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  .omopCountTopN(
    out, support_cols = "count_value", top_n = top_n,
    key_cols = "covariate_id")
}

# --- Shared param specs -------------------------------------------------------

#' Parameter specs shared by the treatment-pattern entries
#'
#' The treatment universe is the scoped cohort's events in \code{domain_code}
#' (default drug), optionally narrowed to \code{filter_treatments} (a concept set,
#' descendants expanded). \code{max_path_length} caps the treatment sequence at
#' \code{<= 5} (the disclosure cap; values above 5 are clamped). \code{top_n}
#' bounds the breadth of the per-drug / per-layer outputs.
#'
#' @param include_path_length Logical; include \code{max_path_length}.
#' @param include_top_n Logical; include \code{top_n}.
#' @return List of parameter specs.
#' @keywords internal
.omopTxPathParams <- function(include_path_length = TRUE, include_top_n = TRUE) {
  specs <- list(
    list(name = "domain_code", type = "enum", required = FALSE, default = "1",
         choices = c("0", "1", "2", "3", "4"),
         description = paste0("Treatment domain (0 condition,1 drug,2 procedure,",
                              "3 measurement,4 observation).")),
    list(name = "filter_treatments", type = "concept_id", required = FALSE,
         default = NULL,
         description = paste0("Restrict the treatment universe to this concept id ",
                              "and its descendants (all concepts when omitted)."))
  )
  if (include_path_length) {
    specs <- c(specs, list(
      list(name = "max_path_length", type = "int", required = FALSE,
           default = "5", min = 1L, max = 5L,
           description = "Maximum treatment-sequence length (capped at 5).")
    ))
  }
  if (include_top_n) {
    specs <- c(specs, list(
      list(name = "top_n", type = "int", required = FALSE, default = "50")
    ))
  }
  specs
}

# --- Entry builders -----------------------------------------------------------

#' Build the treatment-pathways entry (\code{dsomop:txpath.pathways})
#' @keywords internal
.omopTxPathPathwaysEntry <- function() {
  plot_code <- paste(
    "function(df, params) {",
    "  edges <- df[df$row_type == 'edge', ]",
    "  ggplot2::ggplot(edges, ggplot2::aes(x = depth, y = person_count,",
    "                                      fill = treatment)) +",
    "    ggplot2::geom_col() +",
    "    ggplot2::labs(x = 'Treatment layer', y = 'Persons', fill = 'Treatment')",
    "}", sep = "\n")

  .omopAnalysisEntry(
    name        = "dsomop:txpath.pathways",
    description = paste0("Treatment-sequence pathways over the scoped cohort: ",
                         "distinct-person frequency of each ordered treatment ",
                         "prefix (node) and transition (edge), hierarchically ",
                         "suppressed + released for a disclosure-safe sunburst/",
                         "sankey. Path length capped at 5."),
    domain      = "drug",
    params      = .omopTxPathParams(include_path_length = TRUE,
                                    include_top_n = FALSE),
    compute     = list(kind = "r", sql = NULL, fn = .omopTxPathPathwaysFn,
                       plot = list(type = "sankey", code = plot_code)),
    dependencies = list(tables = c("drug_exposure", "concept"),
                        packages = character(0)),
    disclosure  = .omopAnalysisDisclosure(
      unit = "person", count_cols = "person_count"),
    scope = .omopAnalysisScope(accepts_cohort = TRUE, accepts_tables = TRUE,
                               max_tables = 1L, requires_cohort = FALSE),
    mode  = "aggregate",
    meta  = list(adapter = "diagnostic", accepts_cohort = TRUE)
  )
}

#' Build the percentage-treated entry (\code{dsomop:txpath.percentage_treated})
#' @keywords internal
.omopTxPathPercentageTreatedEntry <- function() {
  plot_code <- paste(
    "function(df, params) {",
    "  ggplot2::ggplot(df, ggplot2::aes(x = factor(treatment_layer),",
    "                                   y = pct_treated, fill = treatment)) +",
    "    ggplot2::geom_col(position = 'dodge') +",
    "    ggplot2::labs(x = 'Treatment layer', y = '% treated', fill = 'Drug')",
    "}", sep = "\n")

  .omopAnalysisEntry(
    name        = "dsomop:txpath.percentage_treated",
    description = paste0("Percentage of the scoped cohort treated with each drug ",
                         "at each treatment layer, with the distinct-person ",
                         "numerator + cohort denominator gated and the percentage ",
                         "reconciled from the released counts."),
    domain      = "drug",
    params      = .omopTxPathParams(include_path_length = TRUE,
                                    include_top_n = TRUE),
    compute     = list(kind = "r", sql = NULL,
                       fn = .omopTxPathPercentageTreatedFn,
                       plot = list(type = "bar", code = plot_code)),
    dependencies = list(tables = c("drug_exposure", "concept"),
                        packages = character(0)),
    disclosure  = .omopAnalysisDisclosure(
      unit = "person", count_cols = c("n_treated", "cohort_size"),
      partitions = list(c("cohort_size", "n_treated")), sequences = list(list(order_by = "treatment_layer", cols = "n_treated", aggregate = TRUE, total = "cohort_size")), ratio_cols = "pct_treated"),
    scope = .omopAnalysisScope(accepts_cohort = TRUE, accepts_tables = TRUE,
                               max_tables = 1L, requires_cohort = FALSE),
    mode  = "aggregate",
    meta  = list(post_gate_top_n = TRUE, adapter = "diagnostic", accepts_cohort = TRUE)
  )
}

#' Build the duration-eras entry (\code{dsomop:txpath.duration_eras})
#' @keywords internal
.omopTxPathDurationErasEntry <- function() {
  plot_code <- paste(
    "function(df, params) {",
    "  ggplot2::ggplot(df, ggplot2::aes(x = stats::reorder(covariate_name,",
    "                                                      median_value),",
    "                                   y = median_value)) +",
    "    ggplot2::geom_col() + ggplot2::coord_flip() +",
    "    ggplot2::labs(x = 'Drug', y = 'Median era duration (days)')",
    "}", sep = "\n")

  .omopAnalysisEntry(
    name        = "dsomop:txpath.duration_eras",
    description = paste0("Per-drug distribution (days) of the per-person mean ",
                         "treatment-era duration over the scoped cohort. ",
                         "Min/max are never emitted; summary stats are masked on ",
                         "the distinct-person companion."),
    domain      = "drug",
    params      = .omopTxPathParams(include_path_length = FALSE,
                                    include_top_n = TRUE),
    compute     = list(kind = "r", sql = NULL, fn = .omopTxPathDurationErasFn,
                       plot = list(type = "bar", code = plot_code)),
    dependencies = list(tables = c("drug_exposure", "concept"),
                        packages = character(0)),
    disclosure  = .omopAnalysisDisclosure(
      unit = "dist", count_cols = "count_value", min_max = TRUE),
    scope = .omopAnalysisScope(accepts_cohort = TRUE, accepts_tables = TRUE,
                               max_tables = 1L, requires_cohort = FALSE),
    mode  = "aggregate",
    meta  = list(adapter = "diagnostic", accepts_cohort = TRUE)
  )
}

# --- Group registrar ----------------------------------------------------------

#' Emit the OHDSI TreatmentPatterns catalog entries (native live compute)
#'
#' The group registrar for \code{ohdsi_pack_treatmentpatterns.R}: the three NEW
#' canonical treatment-pattern analyses, each COMPUTING its metric LIVE from the
#' CDM over the scoped cohort (no precomputed results-table read; TreatmentPatterns
#' has no registry result table the precomputed adapter ever consumed). Returns a
#' named list keyed by stable entry id, exactly as
#' \code{\link{.omopAnalysisOhdsiEntries}} expects to concatenate (these ids are
#' disjoint from the precomputed registry ids, so the overlay simply ADDS them).
#' All ids are globally unique by construction. \code{handle} is taken for
#' signature parity ONLY and is never queried at build time (catalog build is
#' cached on \code{handle$analysis_catalog}; all DB I/O happens later inside each
#' \code{compute$fn}).
#'
#' @param handle CDM handle (signature parity; not queried at build time).
#' @return Named list of \code{omop_analysis_entry} objects keyed by entry id.
#' @keywords internal
.ohdsiPackTreatmentPatternsEntries <- function(handle) {
  entries <- list(
    .omopTxPathPathwaysEntry(),
    .omopTxPathPercentageTreatedEntry(),
    .omopTxPathDurationErasEntry()
  )
  stats::setNames(entries, vapply(entries, function(e) e$name, character(1)))
}
