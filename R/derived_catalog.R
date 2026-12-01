# Closed catalogue routes reuse the existing assignment and release boundaries.
# No row-level treatment sequence is an assign-mode result.

.derivedReadTable <- function(handle, table, columns, ctx = list(), vocabulary = FALSE) {
  bp <- .buildBlueprint(handle)
  present <- bp$tables$table_name[bp$tables$present_in_db]
  if (!table %in% present) stop("Required derivation table is unavailable.", call. = FALSE)
  available <- bp$columns[[table]]$column_name
  if (!all(columns %in% available)) stop("Required derivation columns are unavailable.", call. = FALSE)
  qualified <- .qualifyTable(handle, table, if (vocabulary)
    .resolveTableSchema(handle, table, "Vocabulary") else handle$cdm_schema)
  where <- if (!vocabulary && !is.null(ctx$person_set_sql))
    paste0(" WHERE person_id IN ", ctx$person_set_sql) else ""
  .executeQuery(handle, paste0("SELECT ", paste(columns, collapse = ", "), " FROM ", qualified, where))
}

.derivedDrugRead <- function(handle, ctx) {
  .derivedReadTable(handle, "drug_exposure", c("person_id", "drug_concept_id",
    "drug_exposure_start_date", "drug_exposure_end_date", "quantity", "days_supply", "route_concept_id"), ctx)
}

.derivedDrugMap <- function(handle, x, grouping = "ingredient", atc_level = 4L) {
  ctx <- new.env(parent = emptyenv()); ctx$handle <- handle
  if (identical(grouping, "ingredient")) {
    map <- .resolveIngredientMap(ctx, x$drug_concept_id)
    names(map)[2L] <- "group_id"
    return(map)
  }
  ca <- .qualifyTable(handle, "concept_ancestor", .resolveTableSchema(handle, "concept_ancestor", "Vocabulary"))
  cc <- .qualifyTable(handle, "concept", .resolveTableSchema(handle, "concept", "Vocabulary"))
  # ATC levels have fixed code lengths. Mapping uses the CDM vocabulary only;
  # no ATC or DDD index is bundled with the package.
  n <- c(1L, 3L, 4L, 5L, 7L)[as.integer(atc_level)]
  map <- .executeQuery(handle, paste0("SELECT DISTINCT a.descendant_concept_id, c.concept_id AS group_id, ",
    "c.concept_code FROM ", ca, " a INNER JOIN ", cc, " c ON c.concept_id = a.ancestor_concept_id ",
    "WHERE c.vocabulary_id = 'ATC' AND ", .sqlIdInPredicate("a.descendant_concept_id", unique(x$drug_concept_id))))
  map <- map[!is.na(map$concept_code) & nchar(map$concept_code) == n, c("descendant_concept_id", "group_id"), drop = FALSE]
  unique(map)
}

.derivedCheckWindow <- function(params) {
  if (!is.null(params$start_date) && !is.null(params$end_date) && params$start_date > params$end_date)
    stop("start_date must be on or before end_date.", call. = FALSE)
  invisible(NULL)
}

.derivedDoseRead <- function(handle, ctx, params) {
  .derivedCheckWindow(params)
  x <- .derivedDrugRead(handle, ctx)
  s <- .derivedReadTable(handle, "drug_strength", c("drug_concept_id", "ingredient_concept_id",
    "amount_value", "amount_unit_concept_id", "numerator_value", "numerator_unit_concept_id",
    "denominator_value", "denominator_unit_concept_id", "invalid_reason"), vocabulary = TRUE)
  s <- s[is.na(s$invalid_reason) | !nzchar(s$invalid_reason), , drop = FALSE]
  s$invalid_reason <- NULL
  u <- .derivedReadTable(handle, "concept", c("concept_id", "concept_code"), vocabulary = TRUE)
  .derivedDose(x, s, u, params$start_date, params$end_date, params$ddd_reference,
                params$quantity_unit %||% "omop")
}

.derivedPolypharmacyRead <- function(handle, ctx, params) {
  .derivedCheckWindow(params)
  x <- .derivedDrugRead(handle, ctx)
  map <- .derivedDrugMap(handle, x, params$grouping, params$atc_level)
  persons <- .derivedReadTable(handle, "person", "person_id", ctx)$person_id
  .derivedPolypharmacy(x, map, unique(persons), params$start_date, params$end_date)
}

.derivedPathwaysRead <- function(handle, ctx, params) {
  .derivedCheckWindow(params)
  x <- .derivedDrugRead(handle, ctx)
  map <- .derivedDrugMap(handle, x, params$grouping, params$atc_level)
  paths <- .derivedPathSequences(x, map, params$start_date, params$end_date, as.integer(params$gap_days))
  .derivedPathCounts(paths)
}

.derivedAttritionSpec <- function(x) {
  if (!is.list(x) || is.null(names(x)) || anyDuplicated(names(x)) ||
      !is.character(x$kind) || length(x$kind) != 1L || is.na(x$kind) ||
      !x$kind %in% c("cohort", "recipe")) stop("Invalid attrition specification.", call. = FALSE)
  allowed <- if (x$kind == "cohort") c("kind", "cohort") else c("kind", "plan", "population")
  if (!setequal(names(x), allowed)) stop("Invalid attrition specification fields.", call. = FALSE)
  if (x$kind == "cohort" && !is.list(x$cohort)) stop("A cohort specification is required.", call. = FALSE)
  if (x$kind == "recipe") {
    if (!is.list(x$plan) || !.isScalarString(x$population) || !grepl(.NAME_PATTERN, x$population))
      stop("A recipe plan and population name are required.", call. = FALSE)
    # Full plan validation occurs again against the actual CDM before reading.
    .irPrepare(x$plan)
  }
  x
}

.derivedAttritionRead <- function(handle, ctx, params) {
  spec <- params$attrition_spec
  before <- unique(handle$temp_tables %||% character())
  on.exit(.dropTempTablesCreatedSince(handle, before), add = TRUE)
  private <- .planContext(handle, NULL)
  on.exit(.planContextClose(private), add = TRUE)
  count <- function(table) as.numeric(.executeQuery(handle, paste0(
    "SELECT COUNT(DISTINCT subject_id) AS n FROM ", table))$n[1L])
  if (identical(spec$kind, "cohort")) {
    s <- spec$cohort; criteria <- s$inclusion_criteria; s$inclusion_criteria <- NULL
    # Reserve a fresh id; never overwrite another operation's temporary cohort.
    id <- sample.int(.Machine$integer.max, 1L)
    while (paste0("dsomop_cohort_", id) %in% handle$temp_tables) id <- sample.int(.Machine$integer.max, 1L)
    table <- .cohortCreate(handle, s, cohort_id = id, ctx = private)
    counts <- count(table)
    for (criterion in criteria) {
      table <- .applyInclusionCriteria(handle, table, list(criterion), ctx = private)
      counts <- c(counts, count(table))
    }
  } else {
    ir <- .irPrepare(spec$plan, handle)
    pop <- spec$population
    if (!pop %in% names(ir$populations)) stop("Unknown attrition population.", call. = FALSE)
    if (!ir$populations[[pop]]$kind %in% c("criteria", "index"))
      stop("Attrition requires a criteria or index population.", call. = FALSE)
    where <- ir$populations[[pop]]$where
    criteria <- if (is.null(where)) list() else if (identical(names(where), "and")) where$and else list(where)
    counts <- vapply(0:length(criteria), function(i) {
      variant <- .irDocument(ir)
      variant$populations[[pop]]$where <- if (i == 0L) NULL else
        if (i == 1L) criteria[[1L]] else list(and = criteria[seq_len(i)])
      # Each prefix selects its eligible episodes under the original index,
      # coverage, parent and episode policies. Outputs are never materialised.
      pctx <- .planContext(handle, variant)
      on.exit(.planContextClose(pctx), add = TRUE)
      cctx <- .compileContext(pctx, variant)
      if (.populationScopeDeclared(variant)) {
        if (length(variant$scope$tables %||% list())) stop(
          "Recipe attrition requires a cohort scope; convert workspace tables with ds.omop.cohort.from_table().",
          call. = FALSE)
        scoped <- .planResolveScopeCohort(handle, variant, ctx = pctx)
        if (is.null(scoped)) stop("Recipe attrition scope could not be resolved.", call. = FALSE)
        f <- .fragment("derived_attrition_scope", "candidates", "person",
          paste0("SELECT DISTINCT subject_id AS person_id FROM ", scoped),
          columns = list(person_id = .fragmentColumn("bigint", FALSE, "person_key")),
          unique_key = "person_id", person_lineage = list(person_col = "person_id", via_roster = NULL),
          source_identity_columns = "person_id")
        .fragmentRegister(cctx, f); cctx$scope_persons <- f
      }
      roster <- .compilePopulationByName(cctx, pop)$roster
      sql <- .buildStatement(cctx, roster, select = paste0(
        "SELECT COUNT(DISTINCT subject_id) AS n FROM ", roster$name))
      as.numeric(.executeQuery(handle, sql)$n[1L])
    }, numeric(1L))
  }
  data.frame(step = seq_along(counts) - 1L,
    inclusion = c("initial", if (length(counts) > 1L) paste0("inclusion_", seq_len(length(counts) - 1L))),
    person_count = counts)
}

.derivedAttritionGate <- function(handle, df, entry) {
  # Step identities come solely from the public input definition, including
  # empty steps. Reinsert those identities, never data-derived groups.
  skeleton <- df[c("step", "inclusion")]
  entry$name <- "internal:attrition-counts"
  safe <- .omopAnalysisGate(handle, df, entry)
  skeleton$person_count <- safe$person_count[match(skeleton$step, safe$step)]
  skeleton$status <- ifelse(is.na(skeleton$person_count), "suppressed", "released")
  skeleton
}

.derivedCatalogEntries <- function(handle) {
  p <- function(name, type, default = NULL, ...) list(name = name, type = type,
    required = FALSE, default = default, ...)
  window <- list(p("start_date", "date"), p("end_date", "date"))
  grouping <- c(window, list(p("grouping", "enum", "ingredient", choices = c("ingredient", "atc")),
    p("atc_level", "int", 4L, min = 1L, max = 5L)))
  make <- function(id, description, fn, params, mode = "assign", tables = "drug_exposure", scope = TRUE) {
    .omopAnalysisEntry(paste0("dsomop:derived.", id), description, "general", params,
      compute = list(kind = "r", fn = fn), dependencies = list(tables = tables, packages = character()),
      disclosure = .omopAnalysisDisclosure("person", count_cols = "person_count"),
      scope = .omopAnalysisScope(scope, scope, max_tables = 1L), mode = mode,
      meta = list(adapter = "derived", accepts_cohort = scope))
  }
  entries <- list(
    make("dose", "Per-person ingredient cumulative and average daily doses; optional supplied DDD reference.",
      .derivedDoseRead, c(window, list(p("quantity_unit", "enum", "omop",
        choices = c("omop", "mg", "g", "mL", "L")), p("ddd_reference", "ddd_reference"))),
      tables = c("drug_exposure", "drug_strength", "concept")),
    make("polypharmacy", "Distinct ingredients or ATC classes exposed in a window, including zero and 5/10 thresholds.",
      .derivedPolypharmacyRead, grouping, tables = c("drug_exposure", "concept", "concept_ancestor")),
    make("pathways", "Protected complete era pathway counts with combinations, gaps and rare paths pooled into other.",
      .derivedPathwaysRead, c(grouping, list(p("gap_days", "int", 0L, min = 0L, max = .Machine$integer.max))), "aggregate",
      tables = c("drug_exposure", "concept", "concept_ancestor")),
    make("pregnancy", "Outcome-anchored HIP pregnancy episodes, kept on the server.",
      .derivedPregnancyRead, c(window, list(p("min_age", "int", 15L, min = 0L, max = 120L),
        p("max_age", "int", 55L, min = 0L, max = 120L),
        p("outcome", "enum", "all", choices = c("all", "LB", "SB", "SA", "AB", "ECT", "DELIV", "PREG")))),
      tables = c("person", "condition_occurrence", "procedure_occurrence", "observation", "measurement")),
    make("attrition", "Protected persons remaining after each public cohort or recipe inclusion step.",
      .derivedAttritionRead, list(list(name = "attrition_spec", type = "attrition_spec", required = TRUE)),
      "aggregate", tables = "person", scope = FALSE))
  stats::setNames(entries, vapply(entries, `[[`, "", "name"))
}
