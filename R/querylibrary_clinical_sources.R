# Closed clinical selections for the remaining pinned QueryLibrary examples.
# SQL relations stay private in the database; querylibrary_patient_ports reduces
# them to fixed-domain cells with valid-person support before any release.

.omopQueryLibraryClinicalParameters <- function(id) {
  concept <- function(name, default = 0L) list(name = name, type = "concept_id", required = FALSE, default = default, min = 0L, max = .Machine$integer.max)
  days <- function(name, default) list(name = name, type = "int", required = FALSE, default = default, min = 0L, max = 10957L)
  year <- function(default) list(name = "calendar_year", type = "int", required = FALSE, default = default, min = 1900L, max = 2100L)
  switch(id,
    CE07 = list(concept("index_ancestor_id")),
    CE08 = list(concept("index_ancestor_id"), year(2008L), list(name = "calendar_month", type = "int", required = FALSE, default = 1L, min = 1L, max = 12L)),
    CO07 =, CO08 = list(concept("condition_concept_id", 31967L), concept("inpatient_concept_id", 8717L)),
    DER05 = list(concept("indication_concept_id", 21001738L)),
    DER06 = list(concept("ancestor_concept_id", 4324992L)),
    DEX10 = list(concept("index_drug_id_1", 1336825L), concept("index_drug_id_2", 19047763L), year(2008L)),
    DEX11 = list(concept("generic_concept_id", 35606533L)),
    DEX14 = list(concept("first_ancestor_id", 1539403L), concept("second_ancestor_id", 974166L)),
    DEX15 = list(concept("ancestor_concept_id", 1539403L), days("prior_days", 180L), days("followup_days", 365L)),
    DEX16 = list(concept("ingredient_concept_id", 996416L), days("minimum_era_days", 100L)),
    DEX19 = list(concept("indication_ancestor_id")),
    DEX20 = list(concept("indication_ancestor_id"), concept("condition_ancestor_id")),
    DEX21 = list(),
    COC01 = list(concept("condition_ancestor_id", 432791L), concept("indication_ancestor_id", 21003378L), days("prior_days", 180L), days("followup_days", 180L), days("treatment_days", 30L)),
    COC02 = list(days("prior_days", 180L), days("followup_days", 180L), days("treatment_days", 30L)),
    COC05 = list(concept("phenotype_ancestor_id"), days("prior_days", 180L), days("followup_days", 360L), days("outcome_days", 360L)),
    COC06 = list(concept("phenotype_ancestor_id"), days("prior_days", 180L)),
    COC07 = list(concept("phenotype_ancestor_id"), days("procedure_prior_days", 60L)),
    COC08 = list(concept("phenotype_ancestor_id"), days("measurement_window_days", 7L), list(name = "measurement_upper", type = "number", required = FALSE, default = 3.5, min = 0, max = 1000)),
    COC09 = list(),
    COC10 =, COC11 = list(days("treatment_days", 60L), year(2011L)),
    stop("Unknown clinical QueryLibrary port.", call. = FALSE))
}

.omopQueryLibraryClinicalSpecs <- function() {
  out <- list()
  add <- function(ids, table, tables, metric = "records", by_concept = FALSE, group = NULL, note, edges = NULL) {
    for (id in ids) out[[id]] <<- list(table = table, metric = metric,
      concept = if (by_concept) "concept_id" else NULL,
      column = if (metric == "value") "value" else NULL, date = NULL, end = NULL,
      gender = FALSE, by_concept = by_concept, by_year = FALSE, group = group,
      predicate = NULL, note = note, clinical_id = id, clinical_tables = tables,
      clinical_params = .omopQueryLibraryClinicalParameters(id), histogram_edges = edges)
  }
  day_edges <- c(0, 1, 7, 30, 90, 180, 365, 730, 1825, 3650, 10957)
  vocab <- c("concept", "concept_ancestor", "concept_relationship")
  add("CE07", "condition_era", c("condition_era", vocab), by_concept = TRUE,
      note = "Index descendants use index_ancestor_id, or the pinned SNOMED code73211009 when zero. Use first-ever observed index onset per person; count distinct persons with non-index comorbidity concepts strictly after that onset. No raw top-ten ranking is applied; all supported concepts are served.")
  add("CE08", "condition_era", c("condition_era", vocab), metric = "value",
      note = "Use the first index onset within calendar_year/calendar_month (defaults2008/1), not first-ever onset. Both index and non-index eras must start in that month. Count distinct non-index concepts strictly after onset per person; people without a qualifying comorbidity are excluded as in the source. Index ancestor zero resolves pinned SNOMED code73211009.")
  add("CO07", "condition_era", c("condition_era", "condition_occurrence", "visit_occurrence", "care_site"), metric = "value",
      note = "Count distinct selected-condition eras overlapping condition occurrences linked to a same-person inpatient visit. This preserves the source's era count, despite its hospitalization-count title. Overlap requires era start <= occurrence end and an absent era end or era end >= occurrence start; visit place defaults8717 and condition defaults31967.")
  add("CO08", "visit_occurrence", c("condition_occurrence", "visit_occurrence", "care_site"), metric = "value", edges = day_edges,
      note = "Select distinct same-person inpatient visits linked by visit ID to the selected condition (defaults31967/8717). No extra condition-date containment is invented. Inclusive visit duration=end-start+1 is reduced to a person mean and public day bins; duplicate condition/site rows cannot multiply a visit.")
  add(c("DER05", "DER06"), "drug_era", c("drug_era", vocab), by_concept = TRUE,
      note = "Distinct person/drug-concept memberships (normally ingredient-level in drug_era): DER05 uses the pinned indication relationship allowlist plus ancestor linkage (default indication21001738); DER06 uses descendants of the selected ancestor (default4324992). Only valid relationships are used. Protected membership counts replace raw percentages; a person can belong to multiple drug concepts, so a sum of memberships is not a distinct-person denominator. Derive percentages only over the admitted protected membership counts.")
  add("DEX10", "drug_exposure", c("drug_exposure", "concept"), by_concept = TRUE,
      note = "Select people exposed to either index_drug_id_1 or index_drug_id_2 in calendar_year (defaults1336825,19047763,2008). Count distinct person/other-drug memberships starting within that same inclusive calendar year, excluding the matching index drug and concept zero. Corrects the source's undefined start_date to the declared window start.")
  add("DEX11", "drug_exposure", c("drug_exposure", "concept", "concept_relationship"), by_concept = TRUE,
      note = "Follow Clinical Drug -> Has tradename, reverse Constitutes, then Has brand name to Brand Name for generic_concept_id (default35606533). concept_id is the brand. Count actual exposures and distinct people, not vocabulary-only LEFT JOIN rows. Valid deduplicated mapping pairs prevent vocabulary duplicates multiplying exposures. Raw brand percentages become protected counts; memberships across brands may overlap.")
  add("DEX14", "drug_exposure", c("drug_exposure", "concept_ancestor"), group = "case_status",
      note = "Among people exposed to descendants of first_ancestor_id (default1539403), case_status1 means at least one same-person exposure to descendants of second_ancestor_id (default974166) with strict interval overlap: second start < first end and second end > first start. Null ends do not match. Release disjoint supported status0/1 counts; corrects the source LEFT JOIN that counted nonmatches. No unprotected overall denominator is returned.")
  add("DEX15", "drug_exposure", c("drug_exposure", "observation_period", "concept_ancestor"), metric = "value", edges = day_edges,
      note = "Anchor at the first-ever observed selected-class exposure (ancestor default1539403). Require a same-person observation period with strictly more than prior_days before and followup_days after (defaults180/365). Use the maximum follow-up days among eligible periods per person; fixed day bins replace source year frequencies and avoid duplicate overlapping-period counts.")
  add("DEX16", "drug_era", c("drug_era", "drug_exposure", "concept", "concept_ancestor"), metric = "value", group = "measure_code",
      edges = c(0, .25, .5, .75, 1, 1.25, 1.5, 2, 5, 10, 30, 90, 180, 365, 730, 1825, 3650, 10957),
      note = "Ingredient default996416: select ingredient eras longer than minimum_era_days (default100), with positive days-supply descendant-drug exposures starting within the inclusive era interval. Reduce each era's days-supply sum/duration, then person means. measure_code1 is adherence ratio;2 is duration in days. Both measures use dsBase mean, sample SD and fixed quantile summaries after person-support checks; exact extrema are excluded. Distinct era IDs prevent equal-start eras merging.")
  add("DEX19", "drug_exposure", c("drug_exposure", vocab),
      note = "Count distinct people exposed to standard RxNorm Drug descendants of indication_ancestor_id. Zero selects the pinned public concept name Tuberculosis with class Ind / CI; a positive ID supplies the explicit ancestor. No free-text input is accepted.")
  add("DEX20", "drug_exposure", c("drug_exposure", "condition_occurrence", vocab),
      note = "Derive first qualifying treatment and first qualifying diagnosis per person, then require diagnosis <= treatment. Treatment uses standard RxNorm Drug descendants; zero indication ancestor selects public Tuberculosis / Ind / CI and zero condition ancestor selects public Tuberculosis concepts. Positive ancestors override those pinned sets.")
  add("DEX21", "drug_exposure", c("drug_exposure", "condition_occurrence", "concept_relationship"),
      note = "Count distinct people with a drug's valid Has CI -> Ind/CI - SNOMED relationship to the same person's condition, with condition start <= exposure start. Semijoins prevent repeated relationship/condition rows multiplying people.")
  add("COC01", "drug_era", c("condition_era", "drug_era", "observation_period", vocab), by_concept = TRUE,
      note = "Use every qualifying condition era (ancestor default432791), not first-ever onset; require prior/follow-up observation (defaults180/180 days inclusive) and an indicated ingredient era starting0..treatment_days later (default30; indication ancestor21003378, Ingredient class). Count unique person/ingredient/drug-era memberships; overlapping eligible index episodes or observation periods cannot multiply one drug era.")
  add("COC02", "drug_era", c("condition_era", "drug_era", "observation_period", vocab), metric = "value", by_concept = TRUE, edges = day_edges,
      note = "Use the pinned34 anemia condition IDs and valid Ingredient descendants of public Indication concepts whose names contain anemia. Every eligible condition era has prior/follow-up observation (defaults180/180 days), then an ingredient era starting0..treatment_days later (default30). Deduplicate drug eras across eligible index episodes; inclusive therapy duration becomes a person/ingredient mean in fixed day bins.")
  add("COC05", "condition_era", c("condition_era", "observation_period", "death", vocab), group = "case_status",
      note = "First eligible infarction era after prior_days observation and with followup_days remaining (defaults180/360), not first-ever infarction. Phenotype ancestor zero resolves valid HOI - SNOMED descendants of OMOP Acute Myocardial Infarction1. case_status1 means death0..outcome_days after index (default360); deaths before index are excluded. Disjoint supported0/1 counts replace the unsafe numerator/total pair.")
  add("COC06", "condition_era", c("condition_era", "observation_period", "death", vocab), metric = "value", edges = day_edges,
      note = "First eligible infarction era with prior_days observation (default180) and index contained in that period. Phenotype default is the pinned OMOP Acute Myocardial Infarction1 HOI mapping. Select first death on/after index, without a fixed outcome horizon; public elapsed-day bins replace exact years/extrema. Corrects source deaths preceding diagnosis and ties/duplicate observation periods.")
  add("COC07", "condition_era", c("condition_era", "procedure_occurrence", vocab),
      note = "Count distinct people with a qualifying aplastic-anemia era and a pinned bone-marrow procedure in the inclusive0..procedure_prior_days before index (default60). Phenotype ancestor zero resolves OMOP Aplastic Anemia1 through valid HOI - SNOMED relationships; no individual event/date rows are released.")
  add("COC08", "condition_era", c("condition_era", "measurement", vocab),
      note = "Count distinct people with a qualifying aplastic-anemia era and measurement concepts3000905,3003282,3010813, unit8961, value <= measurement_upper (default3.5), within plus/minus measurement_window_days (default7), inclusive. Phenotype zero uses the pinned HOI mapping. No individual measurement/date rows are released.")
  add("COC09", "person", c("person", "location", "condition_era", "concept", "concept_relationship"), group = "zip_outcome",
      note = "People must have a linked location. case_status1 uses valid Mapped from relationships from condition eras to ICD9CM088.81 or ICD10CM A69.2-prefix concepts. Release disjoint status0/1 counts by fixed leading ZIP digit0..9/Unknown instead of arbitrary state labels. Calculate a regional rate only when both protected status cells are present; no raw denominator/percentage is returned.")
  add("COC10", "condition_era", c("condition_era", "drug_era", "procedure_occurrence", vocab), metric = "value", group = "treatment_class", edges = day_edges,
      note = "Pinned back-pain mapping ICD9CM724-prefix -> valid Maps to standard SNOMED descendants. Index dates strictly after January1 of calendar_year (default2011); merge same-person/same-date eras using maximum duration. Evaluate pinned surgery, drug and therapy sets0..treatment_days later (default60). Class3=surgery,2=drug+therapy,1=drug only,0=otherwise (including therapy alone, as in source). Person/class mean condition duration uses fixed day bins. Corrects source22614* to CPT422614.")
  add("COC11", "condition_era", c("condition_era", "drug_era", "procedure_occurrence", vocab), group = "treatment_class",
      note = "Same pinned back-pain mapping, calendar-year lower bound, index-date merge and inclusive treatment window as COC10. Class3=surgery,2=drug+therapy,1=drug only,0=otherwise including therapy alone. n_persons is distinct people per class; n_records is qualifying merged index episodes. Flags use same-person semijoins before classification, avoiding Cartesian treatment multiplication.")
  out
}

.omopQueryLibraryClinicalSource <- function(handle, id, params) {
  definitions <- .omopQueryLibraryClinicalParameters(id)
  names(definitions) <- vapply(definitions, `[[`, character(1), "name")
  if (length(setdiff(names(params), names(definitions)))) stop("Unknown clinical QueryLibrary parameter.", call. = FALSE)
  values <- lapply(definitions, function(p) p$default)
  values[names(params)] <- params
  for (name in names(values)) {
    value <- suppressWarnings(as.numeric(values[[name]])); p <- definitions[[name]]
    if (length(value) != 1L || !is.finite(value) || value < p$min || value > p$max ||
        (p$type != "number" && value != floor(value))) stop("Invalid clinical QueryLibrary parameter: ", name, call. = FALSE)
    values[[name]] <- value
  }
  n <- function(name) format(values[[name]], scientific = FALSE, trim = TRUE, decimal.mark = ".")
  tab <- function(name, vocabulary = FALSE) .qualifyTable(handle, name,
    if (vocabulary) handle$vocab_schema %||% handle$cdm_schema else handle$cdm_schema)
  q <- function(x) .quoteLiteral(x, handle)
  diff <- function(later, earlier) paste0("(", .omopDateDiffDays(handle, later, earlier), ")")
  ca <- tab("concept_ancestor", TRUE); cr <- tab("concept_relationship", TRUE); cpt <- tab("concept", TRUE)
  ce <- tab("condition_era"); co <- tab("condition_occurrence"); de <- tab("drug_exposure"); dr <- tab("drug_era")
  op <- tab("observation_period"); death <- tab("death"); pr <- tab("procedure_occurrence")
  descendants <- function(ancestor) paste0("SELECT descendant_concept_id FROM ", ca, " WHERE ancestor_concept_id = ", ancestor)
  named_descendants <- function(where) paste0("SELECT a.descendant_concept_id FROM ", ca, " a JOIN ", cpt, " c ON c.concept_id=a.ancestor_concept_id WHERE ", where)
  inset <- function(column, set) paste0(column, " IN (", set, ")")
  ancestor_or <- function(parameter, fallback) if (values[[parameter]] > 0) descendants(n(parameter)) else fallback
  hoi <- function(label) paste0("SELECT a.descendant_concept_id FROM ", cpt, " c JOIN ", cr,
    " r ON r.concept_id_1=c.concept_id JOIN ", ca, " a ON a.ancestor_concept_id=r.concept_id_2",
    " WHERE c.concept_name=", q(label), " AND r.relationship_id='HOI - SNOMED' AND r.invalid_reason IS NULL")
  observed <- function(person, date, before, after = "0", strict = FALSE) paste0("EXISTS (SELECT 1 FROM ", op,
    " obs WHERE obs.person_id=", person, " AND ", diff(date, "obs.observation_period_start_date"),
    if (strict) " > " else " >= ", before, " AND ", diff("obs.observation_period_end_date", date),
    if (strict) " > " else " >= ", after, ")")
  between_days <- function(later, earlier, lower, upper) paste0(diff(later, earlier), " >= ", lower,
    " AND ", diff(later, earlier), " <= ", upper)
  rxnorm <- function(column) paste0("EXISTS (SELECT 1 FROM ", cpt, " rx WHERE rx.concept_id=", column,
    " AND rx.domain_id='Drug' AND rx.vocabulary_id='RxNorm' AND rx.standard_concept='S')")

  if (id %in% c("CE07", "CE08")) {
    index_set <- ancestor_or("index_ancestor_id", named_descendants("c.vocabulary_id='SNOMED' AND c.concept_code='73211009'"))
    month <- function(date) paste0("(", .omopMonthKeySql(handle, date), " - 100 * ", .omopYearExpr(handle, date), ")")
    period <- function(alias) if (id == "CE08") paste0(" AND ", .omopYearExpr(handle, paste0(alias, ".condition_era_start_date")),
      "=", n("calendar_year"), " AND ", month(paste0(alias, ".condition_era_start_date")), "=", n("calendar_month")) else ""
    onset <- paste0("SELECT e.person_id, MIN(e.condition_era_start_date) AS onset_date FROM ", ce,
      " e WHERE ", inset("e.condition_concept_id", index_set), period("e"), " GROUP BY e.person_id")
    membership <- paste0("SELECT DISTINCT e.person_id, e.condition_concept_id AS concept_id FROM ", ce,
      " e JOIN (", onset, ") ix ON ix.person_id=e.person_id WHERE NOT ", inset("e.condition_concept_id", index_set),
      " AND e.condition_era_start_date > ix.onset_date", period("e"))
    return(if (id == "CE07") membership else paste0("SELECT person_id, COUNT(*) AS value FROM (", membership, ") m GROUP BY person_id"))
  }
  if (id %in% c("CO07", "CO08")) {
    visits <- paste0("SELECT v.* FROM ", tab("visit_occurrence"), " v WHERE EXISTS (SELECT 1 FROM ", tab("care_site"),
      " cs WHERE cs.care_site_id=v.care_site_id AND cs.place_of_service_concept_id=", n("inpatient_concept_id"), ")")
    occurrence <- paste0("SELECT c.* FROM ", co, " c JOIN (", visits,
      ") v ON v.person_id=c.person_id AND v.visit_occurrence_id=c.visit_occurrence_id WHERE c.condition_concept_id=", n("condition_concept_id"))
    if (id == "CO07") return(paste0("SELECT e.person_id, COUNT(DISTINCT e.condition_era_id) AS value FROM ", ce,
      " e WHERE e.condition_concept_id=", n("condition_concept_id"), " AND EXISTS (SELECT 1 FROM (", occurrence,
      ") c WHERE c.person_id=e.person_id AND e.condition_era_start_date <= c.condition_end_date",
      " AND (e.condition_era_end_date IS NULL OR e.condition_era_end_date >= c.condition_start_date)) GROUP BY e.person_id"))
    return(paste0("SELECT DISTINCT v.person_id, v.visit_occurrence_id AS record_key, ", diff("v.visit_end_date", "v.visit_start_date"),
      " + 1 AS value FROM (", visits, ") v WHERE EXISTS (SELECT 1 FROM ", co,
      " c WHERE c.person_id=v.person_id AND c.visit_occurrence_id=v.visit_occurrence_id AND c.condition_concept_id=", n("condition_concept_id"), ")"))
  }
  if (id %in% c("DER05", "DER06")) {
    eligible <- if (id == "DER06") inset("e.drug_concept_id", descendants(n("ancestor_concept_id"))) else paste0(
      "EXISTS (SELECT 1 FROM ", ca, " a JOIN ", cr, " r ON r.concept_id_1=a.descendant_concept_id WHERE a.ancestor_concept_id=e.drug_concept_id",
      " AND r.concept_id_2=", n("indication_concept_id"), " AND r.invalid_reason IS NULL AND r.relationship_id IN ",
      "('Has FDA-appr ind','Has off-label ind','May treat','May prevent','CI by','Is off-label ind of','Is FDA-appr ind of','May be treated by'))")
    return(paste0("SELECT DISTINCT e.person_id, e.drug_concept_id AS concept_id FROM ", dr, " e WHERE ", eligible))
  }
  if (id == "DEX10") {
    begin <- q(sprintf("%04d-01-01", as.integer(values$calendar_year))); end <- q(sprintf("%04d-12-31", as.integer(values$calendar_year)))
    return(paste0("SELECT DISTINCT d.person_id, d.drug_concept_id AS concept_id FROM ", de,
      " d WHERE d.drug_concept_id<>0 AND d.drug_exposure_start_date >= ", begin, " AND d.drug_exposure_start_date <= ", end,
      " AND EXISTS (SELECT 1 FROM ", de, " ix WHERE ix.person_id=d.person_id AND ix.drug_concept_id IN (",
      n("index_drug_id_1"), ",", n("index_drug_id_2"), ") AND ix.drug_concept_id<>d.drug_concept_id",
      " AND ix.drug_exposure_start_date >= ", begin, " AND ix.drug_exposure_start_date <= ", end, ")"))
  }
  if (id == "DEX11") {
    mappings <- paste0("SELECT DISTINCT r1.concept_id_2 AS product_id, brand.concept_id AS brand_id FROM ", cpt,
      " generic JOIN ", cr, " r1 ON r1.concept_id_1=generic.concept_id JOIN ", cr,
      " r2 ON r2.concept_id_2=r1.concept_id_2 JOIN ", cr, " r3 ON r3.concept_id_1=r2.concept_id_1 JOIN ", cpt,
      " brand ON brand.concept_id=r3.concept_id_2 WHERE generic.concept_id=", n("generic_concept_id"),
      " AND generic.concept_class_id='Clinical Drug' AND brand.concept_class_id='Brand Name'",
      " AND r1.relationship_id='Has tradename' AND r2.relationship_id='Constitutes' AND r3.relationship_id='Has brand name'",
      " AND r1.invalid_reason IS NULL AND r2.invalid_reason IS NULL AND r3.invalid_reason IS NULL")
    return(paste0("SELECT d.person_id, m.brand_id AS concept_id FROM ", de, " d JOIN (", mappings, ") m ON m.product_id=d.drug_concept_id"))
  }
  if (id == "DEX14") {
    first <- descendants(n("first_ancestor_id")); second <- descendants(n("second_ancestor_id"))
    eligible <- paste0("SELECT DISTINCT d.person_id FROM ", de, " d WHERE ", inset("d.drug_concept_id", first))
    outcome <- paste0("EXISTS (SELECT 1 FROM ", de, " a WHERE a.person_id=p.person_id AND ", inset("a.drug_concept_id", first),
      " AND EXISTS (SELECT 1 FROM ", de, " b WHERE b.person_id=a.person_id AND ", inset("b.drug_concept_id", second),
      " AND b.drug_exposure_start_date < a.drug_exposure_end_date AND b.drug_exposure_end_date > a.drug_exposure_start_date))")
    return(paste0("SELECT p.person_id, CASE WHEN ", outcome, " THEN 1 ELSE 0 END AS case_status FROM (", eligible, ") p"))
  }
  if (id == "DEX15") {
    index <- paste0("SELECT d.person_id, MIN(d.drug_exposure_start_date) AS index_date FROM ", de,
      " d WHERE ", inset("d.drug_concept_id", descendants(n("ancestor_concept_id"))), " GROUP BY d.person_id")
    return(paste0("SELECT ix.person_id, MAX(", diff("obs.observation_period_end_date", "ix.index_date"), ") AS value FROM (", index,
      ") ix JOIN ", op, " obs ON obs.person_id=ix.person_id WHERE ", diff("ix.index_date", "obs.observation_period_start_date"),
      " > ", n("prior_days"), " AND ", diff("obs.observation_period_end_date", "ix.index_date"), " > ", n("followup_days"), " GROUP BY ix.person_id"))
  }
  if (id == "DEX16") {
    length <- diff("e.drug_era_end_date", "e.drug_era_start_date")
    eras <- paste0("SELECT e.person_id, e.drug_era_id, ", length, " AS duration, 1.0*SUM(d.days_supply)/", length,
      " AS adherence FROM ", dr, " e JOIN ", de, " d ON d.person_id=e.person_id AND d.drug_exposure_start_date >= e.drug_era_start_date",
      " AND d.drug_exposure_start_date <= e.drug_era_end_date WHERE e.drug_concept_id=", n("ingredient_concept_id"),
      " AND ", inset("d.drug_concept_id", descendants(n("ingredient_concept_id"))), " AND d.days_supply>0 AND ", length,
      " > ", n("minimum_era_days"), " AND ", length, " > 0 AND EXISTS (SELECT 1 FROM ", cpt,
      " ingredient WHERE ingredient.concept_id=e.drug_concept_id AND LOWER(ingredient.concept_class_id)='ingredient')",
      " GROUP BY e.person_id,e.drug_era_id,e.drug_era_start_date,e.drug_era_end_date")
    return(paste0("SELECT person_id, 1 AS measure_code, adherence AS value FROM (", eras,
      ") e1 UNION ALL SELECT person_id, 2 AS measure_code, duration AS value FROM (", eras, ") e2"))
  }
  if (id %in% c("DEX19", "DEX20")) {
    indication <- ancestor_or("indication_ancestor_id", named_descendants("c.concept_name='Tuberculosis' AND c.concept_class_id='Ind / CI'"))
    drug_where <- paste0(inset("d.drug_concept_id", indication), " AND ", rxnorm("d.drug_concept_id"))
    if (id == "DEX19") return(paste0("SELECT DISTINCT d.person_id FROM ", de, " d WHERE ", drug_where))
    condition <- ancestor_or("condition_ancestor_id", named_descendants("c.concept_name='Tuberculosis'"))
    treatment <- paste0("SELECT d.person_id, MIN(d.drug_exposure_start_date) AS treatment_date FROM ", de, " d WHERE ", drug_where, " GROUP BY d.person_id")
    diagnosis <- paste0("SELECT c.person_id, MIN(c.condition_start_date) AS diagnosis_date FROM ", co, " c WHERE ", inset("c.condition_concept_id", condition), " GROUP BY c.person_id")
    return(paste0("SELECT t.person_id FROM (", treatment, ") t JOIN (", diagnosis,
      ") c ON c.person_id=t.person_id WHERE c.diagnosis_date<=t.treatment_date"))
  }
  if (id == "DEX21") return(paste0("SELECT DISTINCT d.person_id FROM ", de,
    " d WHERE EXISTS (SELECT 1 FROM ", co, " c WHERE c.person_id=d.person_id AND c.condition_start_date<=d.drug_exposure_start_date",
    " AND EXISTS (SELECT 1 FROM ", cr, " r1 JOIN ", cr, " r2 ON r2.concept_id_1=r1.concept_id_2",
    " WHERE r1.concept_id_1=d.drug_concept_id AND r2.concept_id_2=c.condition_concept_id",
    " AND r1.relationship_id='Has CI' AND r2.relationship_id='Ind/CI - SNOMED' AND r1.invalid_reason IS NULL AND r2.invalid_reason IS NULL))"))

  if (id %in% c("COC01", "COC02")) {
    conditions <- if (id == "COC01") inset("e.condition_concept_id", descendants(n("condition_ancestor_id"))) else
      "e.condition_concept_id IN (137829,138723,140065,140681,4031699,4098027,4098028,4098145,4098760,4100998,4101582,4101583,4120453,4125496,4125497,4125498,4125499,4146086,4146087,4146088,4148471,4177177,4184200,4184758,4186108,4187773,4188208,4211348,4211695,4225810,4228194,4234973,4298690,4345236)"
    ingredients <- if (id == "COC01") paste0("SELECT a.descendant_concept_id FROM ", ca, " a JOIN ", cpt,
      " ingredient ON ingredient.concept_id=a.descendant_concept_id WHERE a.ancestor_concept_id=", n("indication_ancestor_id"),
      " AND ingredient.concept_class_id='Ingredient'") else paste0("SELECT a.descendant_concept_id FROM ", ca,
      " a JOIN ", cpt, " indication ON indication.concept_id=a.ancestor_concept_id JOIN ", cpt,
      " ingredient ON ingredient.concept_id=a.descendant_concept_id WHERE LOWER(indication.concept_name) LIKE '%anemia%'",
      " AND indication.vocabulary_id='Indication' AND ingredient.concept_class_id='Ingredient'",
      " AND indication.invalid_reason IS NULL AND ingredient.invalid_reason IS NULL")
    return(paste0("SELECT DISTINCT rx.person_id, rx.drug_concept_id AS concept_id, rx.drug_era_id AS record_key",
      if (id == "COC02") paste0(", ", diff("rx.drug_era_end_date", "rx.drug_era_start_date"), " + 1 AS value"),
      " FROM ", dr, " rx WHERE ", inset("rx.drug_concept_id", ingredients),
      " AND EXISTS (SELECT 1 FROM ", ce, " e WHERE e.person_id=rx.person_id AND ", conditions,
      " AND ", observed("e.person_id", "e.condition_era_start_date", n("prior_days"), n("followup_days")),
      " AND ", between_days("rx.drug_era_start_date", "e.condition_era_start_date", "0", n("treatment_days")), ")"))
  }
  if (id %in% c("COC05", "COC06")) {
    condition <- ancestor_or("phenotype_ancestor_id", hoi("OMOP Acute Myocardial Infarction 1"))
    index <- paste0("SELECT e.person_id, MIN(e.condition_era_start_date) AS index_date FROM ", ce,
      " e WHERE ", inset("e.condition_concept_id", condition), " AND ", observed("e.person_id", "e.condition_era_start_date",
      n("prior_days"), if (id == "COC05") n("followup_days") else "0"), " GROUP BY e.person_id")
    if (id == "COC05") return(paste0("SELECT ix.person_id, CASE WHEN EXISTS (SELECT 1 FROM ", death,
      " d WHERE d.person_id=ix.person_id AND ", between_days("d.death_date", "ix.index_date", "0", n("outcome_days")),
      ") THEN 1 ELSE 0 END AS case_status FROM (", index, ") ix"))
    return(paste0("SELECT ix.person_id, MIN(", diff("d.death_date", "ix.index_date"), ") AS value FROM (", index,
      ") ix JOIN ", death, " d ON d.person_id=ix.person_id WHERE d.death_date>=ix.index_date GROUP BY ix.person_id"))
  }
  if (id %in% c("COC07", "COC08")) {
    condition <- ancestor_or("phenotype_ancestor_id", hoi("OMOP Aplastic Anemia 1"))
    evidence <- if (id == "COC07") paste0("EXISTS (SELECT 1 FROM ", pr, " pr WHERE pr.person_id=e.person_id",
      " AND pr.procedure_concept_id IN (2002382,2002403,2108452,2108453,2212660,2212662,3045142,3048879,36359239,37586183)",
      " AND ", between_days("e.condition_era_start_date", "pr.procedure_date", "0", n("procedure_prior_days")), ")") else
      paste0("EXISTS (SELECT 1 FROM ", tab("measurement"), " m WHERE m.person_id=e.person_id",
        " AND m.measurement_concept_id IN (3000905,3003282,3010813) AND m.unit_concept_id=8961 AND m.value_as_number<=", n("measurement_upper"),
        " AND ", between_days("m.measurement_date", "e.condition_era_start_date", paste0("-", n("measurement_window_days")), n("measurement_window_days")), ")")
    return(paste0("SELECT DISTINCT e.person_id FROM ", ce, " e WHERE ", inset("e.condition_concept_id", condition), " AND ", evidence))
  }
  if (id == "COC09") return(paste0("SELECT p.person_id, p.location_id, CASE WHEN EXISTS (SELECT 1 FROM ", ce,
    " e WHERE e.person_id=p.person_id AND EXISTS (SELECT 1 FROM ", cr, " r JOIN ", cpt,
    " c ON c.concept_id=r.concept_id_2 WHERE r.concept_id_1=e.condition_concept_id AND r.relationship_id='Mapped from'",
    " AND r.invalid_reason IS NULL AND ((c.vocabulary_id='ICD9CM' AND c.concept_code='088.81')",
    " OR (c.vocabulary_id='ICD10CM' AND c.concept_code LIKE 'A69.2%')))) THEN 1 ELSE 0 END AS case_status FROM ",
    tab("person"), " p WHERE EXISTS (SELECT 1 FROM ", tab("location"), " loc WHERE loc.location_id=p.location_id)"))
  if (id %in% c("COC10", "COC11")) {
    back_pain <- paste0("SELECT a.descendant_concept_id FROM ", ca, " a JOIN ", cr,
      " r ON r.concept_id_2=a.ancestor_concept_id JOIN ", cpt, " source ON source.concept_id=r.concept_id_1 JOIN ", cpt,
      " target ON target.concept_id=r.concept_id_2 WHERE r.relationship_id='Maps to' AND r.invalid_reason IS NULL",
      " AND source.vocabulary_id='ICD9CM' AND source.concept_code LIKE '724%' AND target.vocabulary_id='SNOMED' AND target.standard_concept='S'")
    episodes <- paste0("SELECT e.person_id,e.condition_era_start_date AS index_date, MAX(", diff("e.condition_era_end_date", "e.condition_era_start_date"),
      ") AS value FROM ", ce, " e WHERE ", inset("e.condition_concept_id", back_pain), " AND e.condition_era_start_date > ",
      q(sprintf("%04d-01-01", as.integer(values$calendar_year))), " GROUP BY e.person_id,e.condition_era_start_date")
    procedure_flag <- function(predicate) paste0("EXISTS (SELECT 1 FROM ", pr, " pr WHERE pr.person_id=ix.person_id AND ",
      between_days("pr.procedure_date", "ix.index_date", "0", n("treatment_days")),
      " AND EXISTS (SELECT 1 FROM ", cpt, " c WHERE c.concept_id=pr.procedure_concept_id AND (", predicate, ")))")
    surgery <- procedure_flag("c.vocabulary_id='CPT4' AND c.concept_code IN ('22851','20936','22612','22523','22630','22614','22842','22632','20930','22524','27130','22525')")
    drug <- paste0("(", procedure_flag("c.vocabulary_id='CPT4' AND c.concept_code IN ('20610','20552','207096','20553','20550','20605','20551','20600','23350')"),
      " OR EXISTS (SELECT 1 FROM ", dr, " dr WHERE dr.person_id=ix.person_id AND dr.drug_concept_id IN (1125315,778711,1115008,1177480,1112807,1506270)",
      " AND ", between_days("dr.drug_era_start_date", "ix.index_date", "0", n("treatment_days")), "))")
    therapy <- procedure_flag("(c.vocabulary_id='CPT4' AND c.concept_code IN ('97001','97140','97002')) OR (c.vocabulary_id='HCPCS' AND c.concept_code='G0283')")
    return(paste0("SELECT ix.person_id,ix.value,CASE WHEN ", surgery, " THEN 3 WHEN ", drug, " AND ", therapy,
      " THEN 2 WHEN ", drug, " THEN 1 ELSE 0 END AS treatment_class FROM (", episodes, ") ix"))
  }
  stop("Unknown clinical QueryLibrary port.", call. = FALSE)
}
