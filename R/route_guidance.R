# Public declarations only. Do not call .omopToolsReleaseRoute() here: its
# fixed-basis branch reads a private membership generation at execution time.
.omopAnalysisRouteDeclaration <- function(entry) {
  contract <- .omopToolsReleaseContract(entry)
  out <- list(
    version = 1L,
    mode = .dsomopToolsMode(),
    entry_mode = entry$mode,
    accepts_cohort = isTRUE(entry$scope$accepts_cohort),
    accepts_tables = isTRUE(entry$scope$accepts_tables),
    requires_cohort = isTRUE(entry$scope$requires_cohort),
    contract = NULL
  )
  if (!is.null(contract)) {
    # Explicit projection: no functions, SQL, owner components, noise policy,
    # data-generation identifiers, patient values or support counts.
    out$contract <- list(
      name = contract$name,
      class = contract$class,
      has_mechanism = is.function(contract$run) || isTRUE(contract$mixed),
      fixed_basis = isTRUE(contract$fixed_basis),
      mixed = isTRUE(contract$mixed),
      protected_always = isTRUE(contract$protected_always),
      standard_compat = isTRUE(contract$compat),
      masked_scoped = contract$masked_scoped %||% character(0),
      masked_always = contract$masked_always %||% character(0)
    )
  }
  out
}
