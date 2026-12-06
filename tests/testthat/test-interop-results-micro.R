test_that("current count identities remain distinct by database and text setting", {
  h <- create_test_handle(); on.exit(cleanup_handle(h))
  withr::local_options(list(nfilter.subset = 5, nfilter.tab = 3))
  models <- .omopHadesModels(); specs <- .omopHadesCountSpecs()
  for (model in models) {
    spec <- specs[[paste(model$package, model$table, sep = "/")]]
    if (is.null(spec)) next
    keys <- stats::setNames(rep(list(1L), length(spec$keys)), spec$keys)
    counts <- stats::setNames(rep(list(40L), length(spec$counts)), spec$counts)
    x <- as.data.frame(c(keys, counts))
    if ("setting_id" %in% names(x)) x$setting_id <- "settings-a"
    if ("cohort_type" %in% names(x)) x$cohort_type <- "case"
    x <- x[rep(1, 3), ]; x$database_id <- c("one", "two", "small")
    x[[spec$persons]][3] <- 2L
    DBI::dbWriteTable(h$conn, model$table, x, overwrite = TRUE)
    e <- .omopHadesCatalogueEntries(h, list())[[paste0("dsomop:hades.", tolower(model$package), ".", model$table)]]
    out <- .omopAnalysisGate(h, e$compute$fn(h, list(), list()), e)
    expect_equal(nrow(out), 0, info = model$table)
    DBI::dbExecute(h$conn, paste0("DELETE FROM ", model$table, " WHERE database_id = 'small'"))
    out <- .omopAnalysisGate(h, e$compute$fn(h, list(), list()), e)
    expect_equal(nrow(out), 2, info = model$table)
    expect_setequal(out$database_id, c("one", "two"))
    DBI::dbExecute(h$conn, paste0("UPDATE ", model$table, " SET database_id = 'one'"))
    expect_error(e$compute$fn(h, list(), list()), "identit|keys", info = model$table)
  }
})
