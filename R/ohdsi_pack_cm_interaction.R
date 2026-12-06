

#' Resolve the complete public subgroup family of the interaction estimate
#'
#' Effect modification is the treatment effect computed SEPARATELY within each
#' level of a pre-specified subgroup. This builds those levels as a list of
#' \code{list(label, predicate)} where \code{predicate} is a SQL boolean over the
#' arm-cohort alias \code{coh} (a correlated EXISTS / person predicate that
#' restricts EITHER arm's cohort to the subjects in that level), exactly the
#' \code{coh.subject_id} idiom \code{\link{.omopCmAttritionSteps}} uses. The
#' levels always form the COMPLETE public partition of an arm, so a released
#' family can never be differenced against the whole arm to solve a withheld
#' level:
#' \itemize{
#'   \item \code{"concept"}: a (descendant-expanded) \code{subgroup_concept_id} in
#'     \code{subgroup_domain_code}. Two levels: present (EXISTS) and absent
#'     (its exact complement). A missing or unusable concept id is an error,
#'     never a silent replacement by the whole arm.
#'   \item \code{"sex"}: male (8507), female (8532) and an explicit
#'     \code{"sex: other or unknown"} level defined as
#'     \code{NOT(male_exists OR female_exists)}, which keeps persons with a NULL,
#'     other or missing gender (SQL \code{NOT IN} would lose NULLs).
#'   \item \code{"age"}: contiguous age-at-index bands from \code{age_breaks} (a
#'     comma list of cut points, e.g. \code{"50,65,80"} -> \code{<50}, \code{50-64},
#'     \code{65-79}, \code{>=80}), each a correlated EXISTS over \code{person} with
#'     the year-of-birth age expression spliced post-translate, plus an explicit
#'     \code{"age: unknown"} residual level (the complement of every band) for
#'     persons whose age is missing or unusable.
#'   \item \code{"overall"}: one unrestricted level (the whole arm), requested
#'     explicitly.
#' }
#' A family with more levels than \code{nfilter.levels.max} is refused before
#' any data is read (the level count is public); it is never truncated.
#'
#' @param handle CDM handle.
#' @param params Sanitized param literals.
#' @return Ordered list of \code{list(label, predicate)} subgroup levels
#'   (\code{predicate} NULL for the \code{"overall"} level).
#' @keywords internal
.omopCmInteractionSubgroups <- function(handle, params) {
  cap <- .omopDisclosureSettings()$nfilter_levels_max
  kind <- tolower(params$subgroup_kind %||% "concept")
  person <- .qualifyTable(handle, "person")
  any_of <- function(predicates) {
    paste0("(", paste(predicates, collapse = " OR "), ")")
  }

  levels <- list()
  if (identical(kind, "overall")) {
    levels <- list(list(label = "overall", predicate = NULL))

  } else if (identical(kind, "concept")) {
    if (is.null(params$subgroup_concept_id)) {
      stop("subgroup_kind = 'concept' requires subgroup_concept_id; use ",
           "subgroup_kind = 'overall' for the whole-arm estimate.",
           call. = FALSE)
    }
    dom <- params$subgroup_domain_code %||% "0"
    src <- .omopCovariateSource(handle, dom)
    ids <- .resolveConceptSet(handle, list(
      concepts = as.integer(params$subgroup_concept_id),
      include_descendants = TRUE))
    if (length(ids) == 0) {
      ids <- suppressWarnings(as.integer(params$subgroup_concept_id))
      ids <- ids[!is.na(ids)]
    }
    if (length(ids) == 0) {
      stop("subgroup_concept_id does not resolve to a concept.", call. = FALSE)
    }
    label <- .omopCmInteractionConceptLabel(handle, params$subgroup_concept_id)
    p_yes <- paste0("EXISTS (SELECT 1 FROM ", src$table, " e WHERE e.",
                    src$person_col, " = coh.subject_id AND e.",
                    src$concept_col, " IN (", paste(ids, collapse = ", "),
                    "))")
    levels <- list(
      list(label = paste0(label, ": yes"), predicate = p_yes),
      list(label = paste0(label, ": no"), predicate = paste0("NOT ", p_yes)))

  } else if (identical(kind, "sex")) {
    sex_exists <- function(gender_id) paste0(
      "EXISTS (SELECT 1 FROM ", person, " p WHERE p.person_id = coh.subject_id ",
      "AND p.gender_concept_id = ", gender_id, ")")
    male <- sex_exists(8507L)
    female <- sex_exists(8532L)
    levels <- list(
      list(label = "sex: male",   predicate = male),
      list(label = "sex: female", predicate = female),
      list(label = "sex: other or unknown",
           predicate = paste0("NOT ", any_of(c(male, female)))))

  } else if (identical(kind, "age")) {
    breaks <- suppressWarnings(as.integer(strsplit(
      as.character(params$age_breaks %||% ""), ",", fixed = TRUE)[[1]]))
    breaks <- sort(unique(breaks[!is.na(breaks)]))
    if (length(breaks) == 0) {
      stop("subgroup_kind = 'age' requires age_breaks.", call. = FALSE)
    }
    # age at the cohort index date, year_of_birth-based (p.birth_dt spliced later).
    age_at  <- .omopDateDiffDays(handle, "coh.cohort_start_date", "p.birth_dt")
    age_yrs <- .omopFloorDivideSql(age_at, 365L)
    band_exists <- function(bounds) paste0(
      "EXISTS (SELECT 1 FROM ", person, " p WHERE p.person_id = coh.subject_id ",
      "AND ", paste(bounds, collapse = " AND "), ")")
    lo <- breaks[1]
    levels[[1L]] <- list(label = paste0("age: <", lo),
                         predicate = band_exists(paste0(age_yrs, " < ", lo)))
    if (length(breaks) >= 2) {
      for (i in seq_len(length(breaks) - 1L)) {
        a <- breaks[i]; b <- breaks[i + 1L]
        levels[[length(levels) + 1L]] <- list(
          label = paste0("age: ", a, "-", b - 1L),
          predicate = band_exists(c(paste0(age_yrs, " >= ", a),
                                    paste0(age_yrs, " < ", b))))
      }
    }
    hi <- breaks[length(breaks)]
    levels[[length(levels) + 1L]] <- list(
      label = paste0("age: >=", hi),
      predicate = band_exists(paste0(age_yrs, " >= ", hi)))
    bands <- vapply(levels, function(l) l$predicate, character(1))
    levels[[length(levels) + 1L]] <- list(
      label = "age: unknown", predicate = paste0("NOT ", any_of(bands)))

  } else {
    stop("Unsupported subgroup_kind.", call. = FALSE)
  }

  # The level count is public (it depends only on the request): a family larger
  # than the dsBase level cap is refused, never truncated (a truncated family is
  # not a partition, so the missing levels would follow by subtraction).
  if (length(levels) > cap) {
    stop("The subgroup family has more levels than the server ",
         "nfilter.levels.max cap.", call. = FALSE)
  }
  levels
}

#' Whether a complete subgroup family may be released (one decision)
#'
#' Pure support logic, separate from the model fit. For every level and each
#' arm, the level's persons, outcome persons and non-outcome persons (the cells
#' of the arm-by-outcome model) and the same three counts of its complement
#' within the arm must each be zero or at least the threshold (persons:
#' \code{max(nfilter.tab, nfilter.subset)}; outcome cells: \code{nfilter.tab}),
#' the dsBase small-cell convention (a count strictly between 0 and the
#' threshold is disclosive). The levels must also add up to the arm (each person
#' in exactly one level); otherwise the family is not a partition and is
#' withheld.
#'
#' @param level_counts List, one element per level, of
#'   \code{list(target = list(persons, outcome_persons), comparator = ...)}.
#' @param arm_counts \code{list(target = ..., comparator = ...)} for the whole
#'   arms, same fields.
#' @return list(releasable, reason).
#' @keywords internal
.omopCmInteractionFamilyCheck <- function(level_counts, arm_counts) {
  settings <- .omopDisclosureSettings()
  person_thr <- max(settings$nfilter_tab, settings$nfilter_subset)
  cell_thr <- settings$nfilter_tab
  small <- function(x, thr) {
    x <- suppressWarnings(as.numeric(x))
    length(x) != 1L || is.na(x) || (x > 0 && x < thr)
  }
  cells_small <- function(persons, outcome_persons) {
    small(persons, person_thr) || small(outcome_persons, cell_thr) ||
      small(persons - outcome_persons, cell_thr)
  }
  withheld <- list(releasable = FALSE,
                   reason = "subgroup_family_not_releasable")
  multi <- length(level_counts) > 1L
  for (arm in c("target", "comparator")) {
    total <- arm_counts[[arm]]
    persons <- vapply(level_counts, function(l) as.numeric(l[[arm]]$persons),
                      numeric(1))
    outcome_persons <- vapply(level_counts, function(l) {
      as.numeric(l[[arm]]$outcome_persons)
    }, numeric(1))
    if (anyNA(persons) || anyNA(outcome_persons) ||
        sum(persons) != as.numeric(total$persons) ||
        sum(outcome_persons) != as.numeric(total$outcome_persons)) {
      return(withheld)
    }
    for (i in seq_along(level_counts)) {
      if (cells_small(persons[[i]], outcome_persons[[i]])) return(withheld)
      if (multi && cells_small(total$persons - persons[[i]],
                               total$outcome_persons - outcome_persons[[i]])) {
        return(withheld)
      }
    }
  }
  list(releasable = TRUE, reason = NULL)
}

#' Translate a single subgroup concept id to its name (for the level label)
#'
#' The subgroup level label must carry the concept NAME (translation default ON),
#' never the raw id or any source value. Falls back to \code{"concept_<id>"} when
#' the vocabulary lookup is unavailable, mirroring
#' \code{\link{.vocabTranslateColumns}}. Named with an interaction-specific suffix
#' so it never collides with a sibling helper in the cohort_method pack.
#' @keywords internal
.omopCmInteractionConceptLabel <- function(handle, concept_id) {
  id <- suppressWarnings(as.integer(concept_id))[1]
  if (is.na(id)) return("subgroup")
  nm <- tryCatch({
    cs <- .vocabLookupConcepts(handle, id)
    if (is.data.frame(cs) && nrow(cs) > 0) as.character(cs$concept_name[1]) else NA
  }, error = function(e) NA)
  if (is.na(nm) || !nzchar(nm)) paste0("concept_", id) else nm
}

#' Fetch one arm's per-subject Surv/Poisson frame WITHIN a subgroup (in-session)
#'
#' The R-in-session core: for the given arm cohort restricted to a subgroup level,
#' return ONE row per subject with the time-at-risk (person-days over the TAR
#' window) and the number of outcome occurrences in that window. This frame is the
#' input the in-session model is FIT on; it stays in R and is reduced to gated
#' aggregates before anything leaves the session. The outcome is the descendant-
#' expanded \code{out_src} set; an arm with no outcome source yields zero events
#' for every subject (the fitter then returns NA rather than a spurious effect).
#' The subgroup predicate is a boolean over the cohort alias \code{coh}
#' (\code{\link{.omopCmInteractionSubgroups}}); the birth-date splice
#' (\code{\link{.omopCmSpliceBirthDate}}, defined in the cohort_method pack) is
#' applied so an age-band predicate resolves per dialect.
#'
#' @param handle CDM handle.
#' @param cohort Validated arm cohort temp table.
#' @param out_src Outcome source list (\code{\link{.omopOutcomeSource}}) or NULL.
#' @param tar A list with the TAR offsets/anchors (start/end/anchor_start/anchor_end).
#' @param predicate SQL boolean over \code{coh} restricting to the subgroup (or
#'   NULL for the unrestricted "overall" level).
#' @return Data frame (person_days, events) — one row per subject in the subgroup.
#' @keywords internal
.omopCmSubgroupSubjectFrame <- function(handle, cohort, out_src, tar, predicate) {
  # The shared observed window (.omopObservedTarSql), half-open [lo, hi), of
  # the canonical first episode (alias coh; it carries that episode's dates,
  # so the subgroup predicate is evaluated on it). The cohort table is read
  # once: MySQL/MariaDB cannot reopen a temporary table within one query.
  observed <- .omopObservedTarSql(handle, cohort, tar)
  pdays  <- .omopDateDiffDays(handle, "coh.tar_hi", "coh.tar_lo")

  outcome_join <- ""
  out_event_expr <- "0"
  if (!is.null(out_src)) {
    outcome_join <- paste0(
      " LEFT JOIN ", out_src$table, " o ON o.", out_src$person_col,
      " = coh.subject_id AND o.", out_src$concept_col, " IN (",
      out_src$id_list, ") AND o.", out_src$date_col, " >= coh.tar_lo",
      " AND o.", out_src$date_col, " < coh.tar_hi")
    out_event_expr <- paste0("COUNT(o.", out_src$concept_col, ")")
  }
  conditions <- c(predicate)
  conditions <- conditions[!vapply(conditions, is.null, logical(1))]
  where <- if (length(conditions)) {
    paste0(" WHERE ", paste(conditions, collapse = " AND "))
  } else ""
  sql <- .omopCmSpliceBirthDate(handle, .sql_translate(paste0(
    "SELECT coh.subject_id AS subject_id, ",
    "MAX(", pdays, ") AS person_days, ",
    out_event_expr, " AS events ",
    "FROM ", observed, " coh", outcome_join, where,
    " GROUP BY coh.subject_id"),
    handle$target_dialect))
  res <- .executeQuery(handle, sql)
  if (is.null(res) || nrow(res) == 0) {
    return(data.frame(person_days = numeric(0), events = numeric(0),
                      person_id = character(0), stringsAsFactors = FALSE))
  }
  names(res) <- tolower(names(res))
  data.frame(person_days = as.numeric(res$person_days),
             events      = as.numeric(res$events),
             person_id   = .omopPersonIdText(res$subject_id),
             stringsAsFactors = FALSE)
}

#' Fit the per-subgroup treatment effect (log-estimate + SE) in-session
#'
#' Given the two arms' per-subject frames for ONE subgroup level, fit the SAME
#' model the OHDSI CohortMethod interaction result reports and return the
#' log-scale effect + its standard error (the caller exponentiates + bands). Two
#' families:
#' \itemize{
#'   \item \code{"poisson"} (always available; \pkg{stats} is a hard dep): a
#'     Poisson rate-ratio GLM \code{glm(events ~ arm + offset(log(person_days)),
#'     family = poisson)}. The \code{arm} coefficient IS the log rate-ratio; its
#'     SE comes straight from the fit.
#'   \item \code{"cox"}: a Cox proportional-hazards model
#'     \code{survival::coxph(Surv(person_days, events > 0) ~ arm)} when the
#'     \pkg{survival} package is installed; the \code{arm} coefficient is the log
#'     hazard-ratio. If \pkg{survival} is NOT installed it FALLS BACK to the
#'     Poisson fit (same log-RR interpretation) rather than failing, so the entry
#'     runs in a minimal install.
#' }
#' The fit is wrapped in \code{tryCatch}: a separable / non-converging subgroup
#' (e.g. zero events in an arm) returns \code{NA} log-estimate + SE, which the
#' caller surfaces as an NA estimate/CI — never a spurious number.
#'
#' @param target_frame,comparator_frame Per-subject frames
#'   (\code{\link{.omopCmSubgroupSubjectFrame}}) for the two arms.
#' @param model_type Character; "poisson" (default) or "cox".
#' @return list(log_estimate, se_log_estimate) — \code{NA_real_} when unfittable.
#' @keywords internal
.omopCmFitSubgroupEffect <- function(target_frame, comparator_frame,
                                     model_type = "poisson") {
  requested_model <- tolower(model_type %||% "poisson")
  use_cox <- identical(requested_model, "cox") &&
    requireNamespace("survival", quietly = TRUE)
  actual_model <- if (use_cox) "cox" else "poisson"
  na_fit <- list(log_estimate = NA_real_, se_log_estimate = NA_real_,
                 model_type = actual_model)
  nt <- nrow(target_frame); nc <- nrow(comparator_frame)
  if (nt == 0 || nc == 0) return(na_fit)

  df <- data.frame(
    arm = c(rep(1L, nt), rep(0L, nc)),  # 1 = target, 0 = comparator (reference)
    events = c(target_frame$events, comparator_frame$events),
    person_days = c(target_frame$person_days, comparator_frame$person_days),
    stringsAsFactors = FALSE)
  # Person-days must be positive for the offset / time-to-event; clamp a
  # zero/negative TAR to one day (a single at-risk day) so the fit is defined.
  df$person_days[is.na(df$person_days) | df$person_days < 1] <- 1
  df$events[is.na(df$events)] <- 0
  # The effect is unidentified without at least one event; bail to NA.
  if (sum(df$events) <= 0) return(na_fit)
  # dsBase saturation rule on the final design (intercept + arm for Poisson; the
  # arm coefficient for Cox, whose baseline is conditioned out).
  if (!.omopModelWithinGlmLimit(if (use_cox) 1L else 2L, nrow(df))) return(na_fit)
  if (!.omopModelBinaryClasses(if (use_cox) as.integer(df$events > 0) else df$events, data.frame(arm = df$arm, offset = if (use_cox) 0 else log(df$person_days)))) return(na_fit)

  fit_res <- tryCatch({
    if (use_cox) {
      surv <- survival::Surv(time = df$person_days,
                             event = as.integer(df$events > 0))
      fit  <- survival::coxph(surv ~ arm, data = df)
      sm   <- summary(fit)$coefficients
      list(log_estimate = as.numeric(sm["arm", "coef"]),
           se_log_estimate = as.numeric(sm["arm", "se(coef)"]),
           model_type = actual_model)
    } else {
      fit <- stats::glm(events ~ arm + offset(log(person_days)),
                        family = stats::poisson(), data = df)
      sm  <- summary(fit)$coefficients
      list(log_estimate = as.numeric(sm["arm", "Estimate"]),
           se_log_estimate = as.numeric(sm["arm", "Std. Error"]),
           model_type = actual_model)
    }
  }, error = function(e) na_fit)

  if (is.null(fit_res) || !is.finite(fit_res$log_estimate %||% NA) ||
      !is.finite(fit_res$se_log_estimate %||% NA)) {
    return(na_fit)
  }
  fit_res
}

#' Release counts under the DataSHIELD small-cell rule
#' @return A \code{function(handle, ctx, params)} returning an aggregate frame.
#' @keywords internal
.omopCmInteractionFn <- function() {
  function(handle, ctx, params) {
    cohorts <- .omopTwoPopCohorts(handle, ctx)
    # The interaction estimate compares two arms within subgroups; without a
    # two-population scope there is nothing to compare. Gate-safe empty frame.
    if (is.null(cohorts)) return(data.frame())

    outcome_id  <- params$outcome_concept_id
    domain_code <- params$outcome_domain_code %||% "0"
    model_type  <- tolower(params$model_type %||% "poisson")
    alpha     <- suppressWarnings(as.numeric(params$alpha %||% "0.05"))
    if (is.na(alpha) || alpha <= 0 || alpha >= 1) alpha <- 0.05
    tar <- list(
      start = as.integer(params$tar_start_offset %||% "1"),
      end   = as.integer(params$tar_end_offset %||% "0"),
      anchor_start = params$tar_anchor_start %||% "start",
      anchor_end   = params$tar_anchor_end %||% "end")

    out_src    <- .omopOutcomeSource(handle, outcome_id, domain_code)
    subgroups  <- .omopCmInteractionSubgroups(handle, params)
    settings   <- .omopDisclosureSettings()
    z          <- stats::qnorm(1 - alpha / 2)

    # Per-arm in-session frame + aggregate counts. The counts are declared (the
    # shared gate checks their support); the frames feed the fit.
    counts <- function(cohort, predicate) {
      fr <- .omopCmSubgroupSubjectFrame(handle, cohort, out_src, tar, predicate)
      list(frame       = fr,
           persons     = nrow(fr),
           outcomes    = sum(fr$events, na.rm = TRUE),
           outcome_persons = sum(fr$events > 0, na.rm = TRUE),
           person_days = sum(fr$person_days, na.rm = TRUE))
    }
    # The whole arms and EVERY level of the complete family are counted before
    # anything is fitted or released: the family is released or withheld as one
    # decision (overall/level differencing would otherwise solve a withheld
    # level).
    arms <- list(target = counts(cohorts$a, NULL),
                 comparator = counts(cohorts$b, NULL))
    level_counts <- lapply(subgroups, function(sg) {
      if (is.null(sg$predicate)) return(arms)
      list(target = counts(cohorts$a, sg$predicate),
           comparator = counts(cohorts$b, sg$predicate))
    })
    family <- .omopCmInteractionFamilyCheck(level_counts, arms)
    if (!isTRUE(family$releasable)) {
      out <- data.frame()
      attr(out, "dsomop_release_notes") <- list(
        subgroup_family = "withheld", reason = family$reason)
      return(out)
    }

    rows <- list()
    for (i in seq_along(subgroups)) {
      sg <- subgroups[[i]]
      ta <- level_counts[[i]]$target
      co <- level_counts[[i]]$comparator
      # Outcome events can recur: each arm's outcome count needs nfilter.tab
      # distinct persons with an outcome. An unsupported count is suppressed
      # (the gate then drops the subgroup row) together with the estimate.
      ta_supported <- ta$outcome_persons >= settings$nfilter_tab
      co_supported <- co$outcome_persons >= settings$nfilter_tab
      if (!ta_supported) ta$outcomes <- NA_real_
      if (!co_supported) co$outcomes <- NA_real_

      # Fit the per-subgroup effect IN-SESSION on the per-subject frames.
      fit <- .omopCmFitSubgroupEffect(ta$frame, co$frame, model_type = model_type)


      count_or_na <- function(x) {
        x <- as.numeric(x)
        v <- as.numeric(x)
        if (is.na(x) || x < settings$nfilter_tab) NA_real_ else v
      }
      releasable_count <- function(x) is.finite(x) && x >= settings$nfilter_tab
      ta_band  <- as.numeric(ta$persons)
      co_band  <- as.numeric(co$persons)
      ta_out_b <- count_or_na(ta$outcomes)
      co_out_b <- count_or_na(co$outcomes)
      arms_ok <- !is.na(ta_band) && !is.na(co_band) &&
        ta_band >= settings$nfilter_subset && co_band >= settings$nfilter_subset &&
        ta_supported && co_supported &&
        releasable_count(ta_out_b) && releasable_count(co_out_b)

      log_est <- fit$log_estimate
      se_log  <- fit$se_log_estimate
      if (!arms_ok || is.na(log_est) || is.na(se_log)) {
        estimate <- NA_real_; ci_lo <- NA_real_; ci_hi <- NA_real_
        log_est  <- NA_real_; se_log <- NA_real_
      } else {
        estimate <- exp(log_est)
        ci_lo    <- exp(log_est - z * se_log)
        ci_hi    <- exp(log_est + z * se_log)
      }

      rows[[length(rows) + 1L]] <- data.frame(
        subgroup_label         = sg$label,
        model_type             = fit$model_type,
        .target_outcome_persons = as.numeric(ta$outcome_persons),
        .comparator_outcome_persons = as.numeric(co$outcome_persons),
        target_persons         = as.numeric(ta$persons),
        comparator_persons     = as.numeric(co$persons),
        target_outcomes        = as.numeric(ta$outcomes),
        comparator_outcomes    = as.numeric(co$outcomes),
        target_person_days     = as.numeric(ta$person_days),
        comparator_person_days = as.numeric(co$person_days),
        estimate               = as.numeric(estimate),
        ci_lo                  = as.numeric(ci_lo),
        ci_hi                  = as.numeric(ci_hi),
        log_estimate           = as.numeric(log_est),
        se_log_estimate        = as.numeric(se_log),
        stringsAsFactors = FALSE)
    }
    if (length(rows) == 0) return(data.frame())
    out <- do.call(rbind, rows)
    rownames(out) <- NULL
    attr(out, "dsomop_release_notes") <- list(subgroup_family = "released")
    out
  }
}

#' \code{dsomop:ohdsi.cohort_method.cm_interaction_result} entry (effect modification)
#' @keywords internal
.omopCmInteractionEntry <- function() {
  name <- "dsomop:ohdsi.cohort_method.cm_interaction_result"
  plot_code <- paste(
    "function(df, params) {",
    "  d <- df[!is.na(df$estimate), , drop = FALSE]",
    "  ggplot2::ggplot(d, ggplot2::aes(x = subgroup_label, y = estimate)) +",
    "    ggplot2::geom_point() +",
    "    ggplot2::geom_errorbar(ggplot2::aes(ymin = ci_lo, ymax = ci_hi),",
    "                           width = 0.2) +",
    "    ggplot2::geom_hline(yintercept = 1, linetype = 'dashed') +",
    "    ggplot2::coord_flip() +",
    "    ggplot2::labs(x = 'Subgroup', y = 'Effect estimate (HR/RR)')",
    "}", sep = "\n")

  .omopAnalysisEntry(
    name        = name,
    description = paste0("CohortMethod interaction estimate (live, R-in-session): ",
                         "the treatment effect WITHIN each level of a pre-specified ",
                         "subgroup (effect modification). For each subgroup level ",
                         "both arms of the scoped target+comparator pair are ",
                         "restricted to the level, the per-subject Surv/Poisson ",
                         "frame is loaded into R, and a Cox/Poisson model is fit for ",
                         "that level's HR/RR + CI. One row per level: per-arm ",
                         "persons/outcomes/person-days, estimate, ci_lo, ci_hi, ",
                         "log_estimate, se_log_estimate. unit=record; a row is ",
                         "dropped and its estimate NA'd unless BOTH arms clear the ",
                         "per-arm person threshold (strictest subgroup case)."),
    domain      = "general",
    params      = list(
      list(name = "outcome_concept_id", type = "concept_id", required = FALSE,
           default = NULL,
           description = "Outcome concept id (descendants expanded)."),
      list(name = "outcome_domain_code", type = "enum", required = FALSE,
           default = "0", choices = c("0", "1", "2", "3", "4"),
           description = "Outcome domain (0 condition,1 drug,2 procedure,3 measurement,4 observation)."),
      list(name = "subgroup_kind", type = "enum", required = FALSE,
           default = "concept", choices = c("concept", "sex", "age", "overall"),
           description = "Subgroup definition kind: a concept presence/absence, sex (male, female, other or unknown), age bands (plus an unknown-age level), or overall (the whole arms). The complete family is released only when every level and its complement have enough persons and outcomes in both arms."),
      list(name = "subgroup_concept_id", type = "concept_id", required = FALSE,
           default = NULL,
           description = "Modifier concept id (subgroup_kind=concept; descendants expanded). Levels: present / absent."),
      list(name = "subgroup_domain_code", type = "enum", required = FALSE,
           default = "0", choices = c("0", "1", "2", "3", "4"),
           description = "Domain of subgroup_concept_id."),
      list(name = "age_breaks", type = "string", required = FALSE, default = NULL,
           description = "Comma-separated age cut points (subgroup_kind=age), e.g. '50,65,80'."),
      list(name = "tar_start_offset", type = "int", required = FALSE,
           default = "1"),
      list(name = "tar_end_offset", type = "int", required = FALSE,
           default = "0"),
      list(name = "tar_anchor_start", type = "enum", required = FALSE,
           default = "start", choices = c("start", "end")),
      list(name = "tar_anchor_end", type = "enum", required = FALSE,
           default = "end", choices = c("start", "end")),
      list(name = "model_type", type = "enum", required = FALSE,
           default = "poisson", choices = c("poisson", "cox"),
           description = "In-session model family: Poisson rate-ratio GLM (default) or Cox PH (needs the survival package; falls back to Poisson)."),
      list(name = "alpha", type = "number", required = FALSE, default = "0.05",
           description = "Two-sided alpha for the per-subgroup confidence interval.")
    ),
    compute = list(
      kind = "r", sql = NULL, fn = .omopCmInteractionFn(),
      plot = list(type = "point", code = plot_code)
    ),
    dependencies = list(
      tables = c("person", "condition_occurrence", "concept"),
      packages = character(0)),
    disclosure = .omopAnalysisDisclosure(
      unit          = "record",
      count_cols    = c("target_persons", "comparator_persons",
                        "target_outcomes", "comparator_outcomes",
                        "target_person_days", "comparator_person_days"),
      person_id_col = "target_persons",
      partitions = list(c("target_persons", ".target_outcome_persons"), c("comparator_persons", ".comparator_outcome_persons")), private_cols = c(".target_outcome_persons", ".comparator_outcome_persons")),
    scope = .omopAnalysisScope(accepts_cohort = TRUE, accepts_tables = TRUE,
                               max_tables = 2L, requires_cohort = FALSE),
    mode  = "aggregate",
    meta  = list(adapter = "ohdsi_live", tool_id = "cohort_method",
                 table_name = "cm_interaction_result")
  )
}

#' \code{dsomop:cm.interaction_estimate} canonical alias of the live
#' cm_interaction_result effect-modification entry
#'
#' The new canonical short id in the dsomop:cm.* namespace pointing at the SAME
#' live compute as the stable OHDSI id above (same compute$fn / disclosure /
#' scope; only the name + adapter label differ). Registered by
#' \code{.omopAnalysisDiagnosticEntries} (the single place that owns the
#' dsomop:cm.* family), appended after the requires_cohort forcing pass so it
#' keeps its twin's scope (un-scoped -> gate-safe empty frame, like cm.mdrr).
#' @keywords internal
.omopCmInteractionCanonicalEntry <- function() {
  e <- .omopCmInteractionEntry()
  e$name <- "dsomop:cm.interaction_estimate"
  e$meta$adapter <- "ohdsi_live"
  e
}
