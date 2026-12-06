.omopAnalysisRouteDeclaration <- function(entry) {
  list(version = 2L, entry_mode = entry$mode,
       accepts_cohort = isTRUE(entry$scope$accepts_cohort),
       accepts_tables = isTRUE(entry$scope$accepts_tables),
       requires_cohort = isTRUE(entry$scope$requires_cohort),
       disclosure = entry$disclosure)
}
