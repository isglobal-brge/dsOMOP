# FeatureExtraction variables are evaluated only within a private recipe.
# Column/table names come exclusively from the pinned prespec catalogue.
.fe_vocabulary_table <- function(handle, table) {
  .qualifyTable(handle, table, .resolveTableSchema(handle, table, "Vocabulary"))
}

# FE reads concept_ancestor directly: it neither invents missing self-edges nor
# filters descendants through concept validity or standard-concept status.
.fe_descendants <- function(handle, ids) {
  if (!length(ids)) return(numeric())
  unique(.executeQuery(handle, paste0("SELECT descendant_concept_id AS id FROM ",
    .fe_vocabulary_table(handle, "concept_ancestor"),
    " WHERE ancestor_concept_id IN (", .sqlIdList(ids), ")"))$id)
}

.fe_rows <- function(ctx, cons, table, columns, variable, kind = "s") {
  spec <- cons$spec
  source <- .reduceTable(ctx, table)
  # Use the allocator's declared per-variable s/a/b identities. Each FE
  # variable has one main source, and at most two auxiliary CareSite sources.
  name <- .reduceName(ctx, cons, kind, variable)
  body <- paste0("SELECT r.", spec$key, " AS row_key, ",
    paste(paste0("s.", names(columns)), collapse = ", "), " FROM ", spec$name,
    " r INNER JOIN ", source, " s ON s.person_id = r.", spec$person)
  cols <- c(list(row_key = .fragmentColumn(spec$key_type, FALSE, "private")),
    lapply(columns, function(type) .fragmentColumn(type, TRUE, "measure")))
  f <- .fragment(name, "stream", "row", body, cols, dependencies = spec$name,
    person_lineage = list(person_col = NULL, via_roster = cons$roster$name),
    roster_namespace = spec$namespace, private_columns = "row_key")
  .fragmentRegister(ctx, f)
  .reduceFetch(ctx, f, order = "row_key", field = "/variables/feature_extraction")
}

.fe_allowed_concepts <- function(handle, filter, ids) {
  expand <- function(v, flag) {
    if (!length(v)) return(integer())
    if (flag) .fe_descendants(handle, v) else v
  }
  included <- expand(filter$included, filter$include_descendants)
  excluded <- expand(filter$excluded, filter$exclude_descendants)
  (!length(filter$included) | ids %in% included) & !ids %in% excluded
}

.fe_sequence_id <- function(date, index, spec) {
  delta <- switch(spec$timePart, day = as.numeric(index - date),
    month = (as.numeric(format(index, "%Y")) - as.numeric(format(date, "%Y"))) * 12 +
      as.numeric(format(index, "%m")) - as.numeric(format(date, "%m")),
    year = as.numeric(format(index, "%Y")) - as.numeric(format(date, "%Y")))
  floor(delta / spec$timeInterval)
}

.fe_group_ids <- function(handle, d, id) {
  # Full public vocabulary fields are needed for upstream's group eligibility.
  c <- .executeQuery(handle, paste0("SELECT concept_id, concept_name, concept_code, vocabulary_id, ",
    "standard_concept, concept_class_id, domain_id FROM ", .qualifyTable(handle, "concept",
      .resolveTableSchema(handle, "concept", "Vocabulary")), " WHERE concept_id = ", .sqlIdList(id)))
  if (!nrow(c)) return(integer())
  if (d$domainTable %in% c("drug_era", "drug_exposure")) {
    ok <- (c$vocabulary_id == "ATC" & nchar(c$concept_code) %in% c(1L, 3L, 4L, 5L)) |
      (c$standard_concept == "S" & c$domain_id == "Drug" &
        (d$domainTable != "drug_era" | c$concept_class_id == "Ingredient"))
  } else {
    ca <- .executeQuery(handle, paste0("SELECT min_levels_of_separation FROM ",
      .qualifyTable(handle, "concept_ancestor", .resolveTableSchema(handle, "concept_ancestor", "Vocabulary")),
      " WHERE ancestor_concept_id = 441840 AND descendant_concept_id = ", .sqlIdList(id)))
    special <- c(433736,433595,441408,72404,192671,137977,434621,437312,439847,4171917,
      438555,4299449,375258,76784,40483532,4145627,434157,433778,258449,313878)
    generic <- grepl("finding$|^Disorder of|^Finding of|^Disease of|^Injury of|by site$|by body site$|by mechanism$|of body region$|of anatomical site$|of specific body structure", c$concept_name)
    ok <- nrow(ca) > 0L && (any(ca$min_levels_of_separation > 2L) || id %in% special) &&
      c$domain_id == "Condition" && !generic
  }
  if (!any(ok, na.rm = TRUE) || id == 0) return(integer())
  .fe_descendants(handle, id)
}

# Score selections below follow FeatureExtraction 3.14.0 SQL (OHDSI,
# Copyright 2026, Apache-2.0; see inst/APACHE-2.0.txt). The existing native
# dsOMOP score adapters deliberately have different vocabulary policies.
.fe_score_definition <- function(handle, type) {
  if (type %in% c("charlson", "chads2")) {
    cats <- .comorbidityCategories(type)
    return(list(mode = "simple_weighted", entries = lapply(names(cats), function(n) {
      list(category = n, concepts = .fe_descendants(handle, cats[[n]]$concepts),
        weight = cats[[n]]$weight)
    })))
  }
  if (type == "chadsvasc") {
    direct <- function(ids) .executeQuery(handle, paste0("SELECT concept_id FROM ",
      .fe_vocabulary_table(handle, "concept"), " WHERE invalid_reason IS NULL AND concept_id IN (",
      .sqlIdList(ids), ")"))$concept_id
    descend <- function(ids) .fe_descendants(handle, ids)
    vascular <- c(312327,43020432,314962,312939,315288,317309,134380,196438,
      200138,194393,319047,40486130,317003,4313767,321596)
    entries <- list(
      list(category = "chf", weight = 1,
        concepts = union(direct(c(316139,314378,318773,321319)), descend(c(316139,314378)))),
      list(category = "hypertension", weight = 1,
        concepts = setdiff(descend(c(320128,442604,201313)), descend(197930))),
      list(category = "diabetes", weight = 1,
        concepts = setdiff(descend(c(201820,442793)), descend(c(195771,376112,4174977,4058243,193323,376979)))),
      list(category = "stroke", weight = 2,
        concepts = descend(c(4043731,4110192,375557,4108356,373503,434656,433505,376714,312337))),
      list(category = "vascular", weight = 1,
        concepts = union(direct(c(vascular,317305,321886,314659,321887,437312,134057)), descend(vascular))))
    return(list(mode = "simple_weighted", entries = entries))
  }
  defs <- .getScoreDefinitions(type)
  if (type == "dcsi") {
    # Exact upstream IN predicates differ from the native adapter's prefixes.
    defs$categories[[1L]]$patterns[defs$categories[[1L]]$patterns == "362.1%"] <- "362.1"
    defs$categories[[3L]]$patterns[defs$categories[[3L]]$patterns == "250.4%"] <- "250.4"
    defs$categories[[5L]]$patterns <- setdiff(defs$categories[[5L]]$patterns, c("354%", "355%"))
  }
  map <- .executeQuery(handle, paste0("SELECT source.concept_code AS source_code, ",
    "target.concept_id AS target_concept_id FROM ", .fe_vocabulary_table(handle, "concept_relationship"),
    " cr INNER JOIN ", .fe_vocabulary_table(handle, "concept"),
    " source ON source.concept_id = cr.concept_id_1 INNER JOIN ", .fe_vocabulary_table(handle, "concept"),
    " target ON target.concept_id = cr.concept_id_2 WHERE source.vocabulary_id = '",
    if (type == "dcsi") "ICD9CM" else "ICD10", "' AND target.vocabulary_id = 'SNOMED' ",
    "AND cr.relationship_id = 'Maps to'"))
  entries <- lapply(defs$categories, function(entry) {
    hit <- rep(FALSE, nrow(map))
    for (p in entry$patterns) {
      # All pinned patterns contain only digits/letters/dot and a terminal %.
      pattern <- paste0("^", gsub("%", ".*", gsub(".", "\\.", p, fixed = TRUE)), "$")
      hit <- hit | grepl(pattern, map$source_code)
    }
    if (type == "dcsi" && entry$category == "neuropathy")
      hit <- hit | (!is.na(map$source_code) & map$source_code >= "354.0" & map$source_code <= "355.99")
    entry$concepts <- unique(map$target_concept_id[which(hit)])
    entry$patterns <- NULL
    entry
  })
  list(mode = if (type == "dcsi") "tiered" else "weighted_binary", entries = entries)
}

.fe_range_group <- function(value, low, high) {
  # SQL CASE sends NULL values to ELSE 2; only missing bounds are excluded.
  group <- rep(2L, length(value))
  group[which(!is.na(value) & value < low)] <- 1L
  group[which(group == 2L & !is.na(value) & value > high)] <- 3L
  group[is.na(low) | is.na(high)] <- NA_integer_
  group
}

.fe_care_site <- function(person, visits, details) {
  # Reproduce the left-join Cartesian order, then the all-NULL exclusion,
  # before ROW_NUMBER. Filtering visit/detail independently changes the result.
  v <- if (nrow(visits)) visits$care_site_id[order(visits$visit_end_date, na.last = FALSE)] else NA_real_
  z <- if (nrow(details)) details$care_site_id[order(details$visit_detail_end_date, na.last = FALSE)] else NA_real_
  for (zz in z) for (vv in v) {
    value <- if (!is.na(zz)) zz else if (!is.na(vv)) vv else person
    if (!is.na(value)) return(value)
  }
  NA_real_
}

.fe_record <- function(ctx, node, name, cons) {
  x <- node$derived
  s <- .fe_settings(x$settings)
  id <- .fe_integer(x$analysis_id, "analysis_id", 0, 999)
  defs <- Filter(function(d) d$analysisId == id, s$analyses)
  if (length(defs) != 1L) stop("FeatureExtraction analysis is not enabled.", call. = FALSE)
  d <- defs[[1L]]; kind <- .fe_kind(d); template <- d$sqlFileName
  cid <- .fe_integer(x$concept_id, "concept_id", 0)
  cov_id <- .fe_id(id, cid, kind, x$unit_concept_id, x$range_group, x$value_as_concept_id, x$value_id)
  if (length(d$filters$covariates) && !cov_id %in% d$filters$covariates)
    stop("FeatureExtraction covariate is excluded by settings.", call. = FALSE)
  if (kind %in% c("category", "constant") && cid != 0)
    stop("Non-concept FE variables require concept_id 0.", call. = FALSE)
  timed <- nzchar(d$domainTable %||% "")
  if (timed && (s$temporal || s$temporalSequence)) {
    .fe_integer(x$time_id, "time_id")
    if (s$temporal && !x$time_id %in% s$timeRef$timeId) stop("Unknown FeatureExtraction time_id.", call. = FALSE)
  } else if (!is.null(x$time_id)) stop("This FE analysis has no time_id.", call. = FALSE)
  if (s$temporalAnnual && timed) .fe_integer(x$event_year, "event_year", 1, 9999)
  else if (!is.null(x$event_year)) stop("event_year needs temporalAnnual.", call. = FALSE)
  binary <- kind %in% c("concept", "category", "range", "value_concept") && template != "ConceptCounts.sql"
  cols <- stats::setNames(list(.fragmentColumn(if (binary) "integer" else "numeric", TRUE, "measure")), name)
  evaluate <- function() {
    roster <- .reduceRosterFrame(ctx, cons$roster)
    if (!"cohort_start_date" %in% names(roster)) stop("FeatureExtraction requires an indexed population.", call. = FALSE)
    keys <- as.character(roster$cohort_row_id)
    idx <- as.Date(roster$cohort_start_date)
    result <- if (binary) rep(0L, length(keys)) else rep(NA_real_, length(keys))
    h <- ctx$handle
    fetch <- function(table, columns, kind = "s") .fe_rows(ctx, cons, table, columns, name, kind)
    set_hits <- function(rows) as.integer(keys %in% as.character(rows))
    person <- function(col) {
      p <- .reducePersonFrame(ctx, cons)
      p[[col]][match(keys, as.character(p$row_key))]
    }
    if (startsWith(template, "Demographics")) {
      age <- as.numeric(format(idx, "%Y")) - person("year_of_birth")
      if (template == "DemographicsAge.sql") result <- age
      else if (template == "DemographicsTime.sql") {
        if (d$subType == "inCohort") result <- as.numeric(as.Date(roster$cohort_end_date) - idx)
        else {
          periods <- .reducePeriodFrame(ctx, cons)
          j <- match(as.character(periods$row_key), keys)
          p <- periods[!is.na(j) & periods$start_date <= idx[j] & periods$end_date >= idx[j], , drop = FALSE]
          # Overlapping containing periods have no unique scalar upstream
          # value. Keep that ambiguity private as missing, rather than expose
          # its presence through an error before the publication gate.
          ambiguous <- p$row_key[duplicated(p$row_key) | duplicated(p$row_key, fromLast = TRUE)]
          p <- p[!p$row_key %in% ambiguous, , drop = FALSE]
          j <- match(keys, as.character(p$row_key))
          result <- if (d$subType == "priorObservation") as.numeric(idx - p$start_date[j]) else as.numeric(p$end_date[j] - idx)
        }
      } else if (kind == "category") {
        category <- switch(template, DemographicsAgeGroup.sql = floor(age / 5),
          DemographicsYear.sql = as.numeric(format(idx, "%Y")),
          DemographicsMonth.sql = as.numeric(format(idx, "%m")),
          DemographicsYearMonth.sql = as.numeric(format(idx, "%Y")) * 100 + as.numeric(format(idx, "%m")))
        result <- as.integer(!is.na(category) & category == x$value_id)
      } else {
        field <- switch(template, DemographicsGender.sql = "gender_concept_id",
          DemographicsRace.sql = "race_concept_id", DemographicsEthnicity.sql = "ethnicity_concept_id")
        concept <- person(field)
        public <- .vocabLookupConcepts(h, cid)
        # Race/ethnicity require their class; gender only excludes concept 0.
        expected <- switch(template, DemographicsGender.sql = "gender", DemographicsRace.sql = "race", DemographicsEthnicity.sql = "ethnicity")
        valid <- if (template == "DemographicsGender.sql") cid != 0 else
          nrow(public) > 0 && "concept_class_id" %in% names(public) &&
            any(tolower(public$concept_class_id) == expected)
        result <- as.integer(valid & !is.na(concept) & concept == cid & .fe_allowed_concepts(h, d$filters, concept))
      }
    } else if (template == "CareSite.sql") {
      # Match upstream's visit-detail / visit / person priority at entry.
      p <- fetch("person", c(care_site_id = "integer"))
      visit <- fetch("visit_occurrence", c(care_site_id = "integer", visit_start_date = "date", visit_end_date = "date"), "a")
      detail <- fetch("visit_detail", c(care_site_id = "integer", visit_detail_start_date = "date", visit_detail_end_date = "date"), "b")
      result <- vapply(seq_along(keys), function(i) {
        v <- visit[as.character(visit$row_key) == keys[i] & !is.na(visit$visit_start_date) & !is.na(visit$visit_end_date) & visit$visit_start_date <= idx[i] & visit$visit_end_date >= idx[i], ]
        z <- detail[as.character(detail$row_key) == keys[i] & !is.na(detail$visit_detail_start_date) & !is.na(detail$visit_detail_end_date) & detail$visit_detail_start_date <= idx[i] & detail$visit_detail_end_date >= idx[i], ]
        pp <- p$care_site_id[match(keys[i], as.character(p$row_key))]
        value <- .fe_care_site(pp, v, z)
        as.integer(!is.na(value) && value == x$value_id)
      }, integer(1))
    } else {
      scores <- c(CharlsonIndex.sql = "charlson", Dcsi.sql = "dcsi", Chads2.sql = "chads2", Chads2Vasc.sql = "chadsvasc", Hfrs.sql = "hfrs")
      score <- template %in% names(scores)
      table <- if (score) "condition_era" else d$domainTable
      concept <- if (score) "condition_concept_id" else d$domainConceptId
      start <- if (score) "condition_era_start_date" else d$domainStartDate
      end <- if (score) start else d$domainEndDate
      fields <- stats::setNames(c("integer", "date", "date"), c(concept, start, end))
      fields <- fields[!duplicated(names(fields))]
      if (kind %in% c("numeric", "range")) fields <- c(fields, value_as_number = "numeric")
      if (kind == "numeric") fields <- c(fields, unit_concept_id = "integer")
      if (kind == "range") fields <- c(fields, range_low = "numeric", range_high = "numeric")
      if (kind == "value_concept") fields <- c(fields, value_as_concept_id = "integer")
      rows <- fetch(table, fields)
      j <- match(as.character(rows$row_key), keys)
      lower <- d$startDay; upper <- d$endDay %||% 0
      if (score && s$temporal) upper <- 0
      if (s$temporal && timed) {
        t <- s$timeRef[s$timeRef$timeId == x$time_id, ]
        lower <- t$startDay; upper <- t$endDay
      }
      if (s$temporalSequence && timed) {
        lower <- if (isTRUE(d$anyTimePrior)) NULL else s$sequence$sequenceStartDay
        upper <- s$sequence$sequenceEndDay
        end <- start
      }
      keep <- !is.na(j) & !is.na(rows[[start]]) & rows[[start]] <= idx[j] + upper & !is.na(rows[[concept]]) & rows[[concept]] != 0
      if (!is.null(lower) && !score) keep <- keep & !is.na(rows[[end]]) & rows[[end]] >= idx[j] + lower
      if (s$temporalSequence && timed) keep <- keep & .fe_sequence_id(rows[[start]], idx[j], s$sequence) == x$time_id
      if (s$temporalAnnual && timed) keep <- keep & as.integer(format(rows[[start]], "%Y")) == x$event_year
      if (!score) keep <- keep & .fe_allowed_concepts(h, d$filters, rows[[concept]])
      if (kind == "value_concept") {
        # Select the publicly declared pair, never a population-dependent hash
        # winner: adding one person must not alter other people's contributions.
        keep <- keep & rows[[concept]] == cid &
          rows$value_as_concept_id == x$value_as_concept_id
      }
      if (template == "DomainConceptGroup.sql") {
        members <- .fe_group_ids(h, d, cid)
        keep <- keep & rows[[concept]] %in% members & .fe_allowed_concepts(h, d$filters, cid)
      } else if (!score && !(template == "ConceptCounts.sql" && d$subType != "stratified")) keep <- keep & rows[[concept]] == cid
      if (identical(d$subType, "inpatient")) {
        visits <- fetch("visit_occurrence", c(visit_concept_id = "integer", visit_start_date = "date", visit_end_date = "date"), "a")
        ip <- .fe_descendants(h, c(9201,38004311,8920,262))
        visits <- visits[visits$visit_concept_id %in% ip, ]
        keep <- keep & vapply(seq_len(nrow(rows)), function(i) any(as.character(visits$row_key) == as.character(rows$row_key[i]) & visits$visit_start_date <= rows[[start]][i] & visits$visit_end_date >= rows[[start]][i], na.rm = TRUE), logical(1))
      }
      rows <- rows[which(keep), , drop = FALSE]
      if (score) {
        result <- .comorbidityScoreRows(.fe_score_definition(h, scores[[template]]), rows$row_key, rows[[concept]], keys)
        age <- as.numeric(format(idx, "%Y")) - person("year_of_birth")
        result <- result + .comorbidityAgePoints(scores[[template]], age, person("gender_concept_id"))
      } else if (template == "ConceptCounts.sql") {
        result <- vapply(keys, function(key) {
          z <- rows[as.character(rows$row_key) == key, , drop = FALSE]
          if (d$subType == "distinct") length(unique(z[[concept]])) else nrow(z)
        }, numeric(1))
      } else if (kind == "numeric") {
        # Full unit selection is a public declaration. Upstream's modulo ID
        # may collide with another unit; its occurrence must not become an
        # error oracle. Client reference construction checks declared clashes.
        rows <- rows[which(!is.na(rows$value_as_number) & is.finite(rows$value_as_number) & rows$unit_concept_id == x$unit_concept_id), , drop = FALSE]
        rows <- rows[order(-as.numeric(rows[[start]]), rows$value_as_number), ]
        result <- rows$value_as_number[match(keys, as.character(rows$row_key))]
      } else {
        if (kind == "range") {
          group <- .fe_range_group(rows$value_as_number, rows$range_low, rows$range_high)
          rows <- rows[which(group == x$range_group), , drop = FALSE]
        }
        if (kind == "value_concept") rows <- rows[which(rows$value_as_concept_id == x$value_as_concept_id & rows$value_as_concept_id != 0), ]
        result <- set_hits(rows$row_key)
      }
    }
    out <- data.frame(row_key = roster$cohort_row_id, stringsAsFactors = FALSE)
    out[[name]] <- result
    out
  }
  list(stream = NULL, reducer = NULL, declared_empty_value = if (binary) 0L else NA_real_,
    columns = cols, available = TRUE, evaluate = evaluate)
}
