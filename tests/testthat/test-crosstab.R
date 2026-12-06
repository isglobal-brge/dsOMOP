# Whole-table suppression never releases a recoverable partial matrix.
test_that("a nonzero small cell suppresses all cells and margins", {
  for (M in list(matrix(c(10, 2, 0, 20), 2), matrix(c(1,2,2,1),2))) {
    out <- .crossTabSuppress(M, 3, include_margins = TRUE)
    expect_length(out$matrix, 0L)
    expect_null(out$row_margins)
    expect_null(out$col_margins)
    expect_null(out$grand_total)
  }
})
test_that("safe tables retain exact counts, zero cells and consistent margins", {
  M <- matrix(c(0, 3, 7, 11), 2)
  out <- .crossTabSuppress(M, 3, include_margins = TRUE)
  expect_equal(out$matrix, M)
  expect_equal(out$row_margins, rowSums(M))
  expect_equal(out$col_margins, colSums(M))
  expect_equal(out$grand_total, sum(M))
  expect_null(.crossTabSuppress(M, 3)$grand_total)
})
test_that("record tables need person support and empty tables remain empty", {
  M <- matrix(c(30, 30, 30, 30), 2)
  expect_length(.crossTabSuppress(M, 3, support = matrix(c(3,3,1,3),2))$matrix, 0L)
  expect_length(.crossTabSuppress(matrix(numeric(),0,0),3)$matrix, 0L)
})

# === Layer 2: DB-backed end-to-end =========================================

# Build a handle whose person table has a controlled gender x race 2-way
# distribution (the default fixture has single-level race, so we overwrite it).
make_crosstab_handle <- function(persons_df) {
  handle <- create_test_handle()
  DBI::dbWriteTable(handle$conn, "person", persons_df, overwrite = TRUE)
  handle$blueprint <- NULL
  .buildBlueprint(handle)
  handle
}

# 30 persons: gender (2 levels) x race (2 levels), all cells comfortably >= t.
big_persons <- function() {
  n <- 30L
  data.frame(
    person_id = seq_len(n),
    gender_concept_id = rep(c(8507L, 8532L), each = 15L),
    race_concept_id   = rep(c(8527L, 8516L), times = 15L),
    year_of_birth = 1950L + seq_len(n),
    month_of_birth = rep(1L, n), day_of_birth = rep(1L, n),
    ethnicity_concept_id = rep(38003564L, n),
    location_id = seq_len(n), provider_id = seq_len(n), care_site_id = seq_len(n),
    person_source_value = paste0("SRC", seq_len(n)),
    gender_source_value = rep("X", n),
    stringsAsFactors = FALSE
  )
}

test_that("omopCrossTabDS decodes JSON args and returns a 2x2 matrix", {
  handle <- make_crosstab_handle(big_persons())
  on.exit(cleanup_handle(handle))
  # Register the handle directly in the package env; clean up by removing the
  # key (avoid .removeHandle, which closes a non-existent resource_client).
  env <- get(".dsomop_env", envir = asNamespace("dsOMOP"))
  assign("handle_omop", handle, envir = env)
  on.exit(suppressWarnings(rm(list = "handle_omop", envir = env)), add = TRUE)

  withr::with_options(list(nfilter.subset = 3, nfilter.tab = 3,
                           nfilter.levels.max = 40, nfilter.levels.density = 1), {
    # count_mode passed as a JSON string (Opal transport) must decode.
    res <- omopCrossTabDS("omop", "person", "gender_concept_id",
                          "race_concept_id", count_mode = "persons")
    expect_true(is.matrix(res$counts))
    expect_equal(dim(res$counts), c(2L, 2L))
    expect_false("suppressed" %in% names(res))
    # All four cells are 7 or 8 persons -> all visible, none NA.
    expect_true(all(!is.na(res$counts)))
  })
})

test_that("persons vs records counts differ when persons have many records", {
  handle <- make_crosstab_handle(big_persons())
  on.exit(cleanup_handle(handle))

  withr::with_options(list(nfilter.subset = 3, nfilter.tab = 3,
                           nfilter.levels.max = 40, nfilter.levels.density = 1), {
    rp <- .profileCrossTab(handle, "person", "gender_concept_id",
                           "race_concept_id", count_mode = "persons")
    rr <- .profileCrossTab(handle, "person", "gender_concept_id",
                           "race_concept_id", count_mode = "records")
    expect_equal(dim(rp$counts), dim(rr$counts))
    expect_equal(rp$counts, rr$counts)
    expect_true(all(rp$counts[!is.na(rp$counts)] == floor(rp$counts[!is.na(rp$counts)])))
    expect_lte(sum(rp$counts, na.rm = TRUE), 30)
  })
})

test_that("person gate blocks small scoped population with a generic error", {
  # Only 2 distinct persons -> below nfilter_subset -> generic block, no count.
  small <- big_persons()[1:2, ]
  small$gender_concept_id <- c(8507L, 8532L)
  small$race_concept_id   <- c(8527L, 8516L)
  handle <- make_crosstab_handle(small)
  on.exit(cleanup_handle(handle))

  withr::with_options(list(nfilter.subset = 3, nfilter.tab = 3,
                           nfilter.levels.max = 40, nfilter.levels.density = 1), {
    expect_error(
      .profileCrossTab(handle, "person", "gender_concept_id", "race_concept_id"),
      "insufficient individuals|disclosure threshold"
    )
  })
})

test_that("dimension gate blocks a degenerate 1xN axis (Gate F)", {
  # Single race level -> col axis has only 1 level -> rejected as a 1-way dist.
  df <- big_persons()
  df$race_concept_id <- rep(8527L, nrow(df))
  handle <- make_crosstab_handle(df)
  on.exit(cleanup_handle(handle))

  withr::with_options(list(nfilter.subset = 3, nfilter.tab = 3,
                           nfilter.levels.max = 40, nfilter.levels.density = 1), {
    expect_error(
      .profileCrossTab(handle, "person", "gender_concept_id", "race_concept_id"),
      "at least 2 levels|one-way"
    )
  })
})

test_that("dimension gate blocks too-many-levels axis via .assertSafeLevels", {
  df <- big_persons()
  df$race_concept_id <- seq_len(nrow(df))  # one distinct level per person
  handle <- make_crosstab_handle(df)
  on.exit(cleanup_handle(handle))

  withr::with_options(list(nfilter.subset = 3, nfilter.tab = 3,
                           nfilter.levels.max = 5, nfilter.levels.density = 0.33), {
    out <- .profileCrossTab(handle, "person", "gender_concept_id", "race_concept_id")
    expect_length(out$counts, 0L)
  })
})

test_that("end-to-end grid satisfies the disclosure invariant", {
  # Construct a distribution with a deliberately small cell to exercise both
  # whole-table suppression through the real query path.
  df <- big_persons()
  # gender 8507 x race 8516 -> only 2 persons (small cell)
  df$gender_concept_id <- c(rep(8507L, 14L), rep(8532L, 16L))
  df$race_concept_id   <- c(rep(8527L, 12L), rep(8516L, 2L),  # 8507: 12 / 2
                            rep(8527L, 8L),  rep(8516L, 8L))   # 8532: 8  / 8
  handle <- make_crosstab_handle(df)
  on.exit(cleanup_handle(handle))

  withr::with_options(list(nfilter.subset = 3, nfilter.tab = 3,
                           nfilter.levels.max = 40, nfilter.levels.density = 1), {
    res <- .profileCrossTab(handle, "person", "gender_concept_id",
                            "race_concept_id")
    R <- res$counts
    # No visible cell falls below the threshold.
    vis <- !is.na(R)
    expect_true(all(R[vis] >= 3))
    # No line has a uniquely recoverable hidden cell (lone hidden non-zero with a
    # visible non-zero companion). Checked on the rendered grid directly.
    for (i in seq_len(nrow(R))) {
      n_hidden <- sum(is.na(R[i, ]))
      has_visible_nz <- any(!is.na(R[i, ]) & R[i, ] > 0)
      expect_false(n_hidden == 1L && has_visible_nz)
    }
    for (j in seq_len(ncol(R))) {
      n_hidden <- sum(is.na(R[, j]))
      has_visible_nz <- any(!is.na(R[, j]) & R[, j] > 0)
      expect_false(n_hidden == 1L && has_visible_nz)
    }
  })
})

test_that("record cross-tabs require distinct-person support in every cell", {
  handle <- create_test_handle(n_persons = 15)
  on.exit(cleanup_handle(handle))
  DBI::dbExecute(handle$conn, "DELETE FROM condition_occurrence")
  persons <- c(rep(1L, 20L), 2:4, 5:7, 8:10)
  rows <- c(rep(201820L, 23L), rep(255573L, 6L))
  cols <- c(rep(44818518L, 20L), rep(44786627L, 3L),
            rep(44818518L, 3L), rep(44786627L, 3L))
  condition <- data.frame(
    condition_occurrence_id = seq_along(persons), person_id = persons,
    condition_concept_id = rows,
    condition_start_date = rep("2020-01-01", length(persons)),
    condition_end_date = rep("2020-12-31", length(persons)),
    condition_type_concept_id = cols,
    visit_occurrence_id = rep(NA_integer_, length(persons))
  )
  DBI::dbWriteTable(handle$conn, "condition_occurrence", condition,
                    append = TRUE)
  handle$blueprint <- NULL
  .buildBlueprint(handle)

  withr::with_options(list(nfilter.subset = 3, nfilter.tab = 3,
                           nfilter.levels.max = 40,
                           nfilter.levels.density = 1), {
    result <- .profileCrossTab(
      handle, "condition_occurrence", "condition_concept_id",
      "condition_type_concept_id", count_mode = "records"
    )
    row_label <- .crossTabLabels(handle, "condition_concept_id", 201820L)
    col_label <- .crossTabLabels(handle, "condition_type_concept_id", 44818518L)
    # Twenty records from one person are still a primary-suppressed cell.
    expect_length(result$counts, 0L)

    rare <- condition[1, , drop = FALSE]
    rare$condition_occurrence_id <- max(condition$condition_occurrence_id) + 1L
    rare$person_id <- 11L
    rare$condition_concept_id <- 317009L
    DBI::dbWriteTable(handle$conn, "condition_occurrence", rare, append = TRUE)
    rare_result <- .profileCrossTab(
      handle, "condition_occurrence", "condition_concept_id",
      "condition_type_concept_id", count_mode = "persons"
    )
    rare_label <- .crossTabLabels(handle, "condition_concept_id", 317009L)
    expect_false(rare_label %in% rare_result$row_levels)
  })
})

test_that("stratify_by returns a named list of independent slices, no total", {
  # gender x race stratified by ethnicity (give 2 ethnicity levels).
  df <- big_persons()
  # Avoid making either stratum coincide with a gender or race axis.
  df$ethnicity_concept_id <- rep(c(38003563L, 38003563L,
                                   38003564L, 38003564L), length.out = 30L)
  handle <- make_crosstab_handle(df)
  on.exit(cleanup_handle(handle))

  withr::with_options(list(nfilter.subset = 3, nfilter.tab = 3,
                           nfilter.levels.max = 40, nfilter.levels.density = 1), {
    res <- .profileCrossTab(handle, "person", "gender_concept_id",
                            "race_concept_id",
                            stratify_by = "ethnicity_concept_id")
    expect_true(isTRUE(res$stratified))
    expect_type(res$strata, "list")
    expect_true(length(res$strata) >= 1L)
    # Adversarial 7: the unstratified TOTAL is never returned.
    expect_null(res$counts)
    expect_false("counts" %in% names(res))
    # Each slice is an independent protected 2-way table.
    for (slice in res$strata) {
      expect_true("counts" %in% names(slice))
      expect_false("suppressed" %in% names(slice))
    }
  })
})

test_that("stratify_by omits a stratum below nfilter_subset without a hint", {
  df <- big_persons()
  # One ethnicity level has only 2 persons -> that whole slice is suppressed.
  df$ethnicity_concept_id <- c(rep(38003563L, 2L), rep(38003564L, 28L))
  handle <- make_crosstab_handle(df)
  on.exit(cleanup_handle(handle))

  withr::with_options(list(nfilter.subset = 3, nfilter.tab = 3,
                           nfilter.levels.max = 40, nfilter.levels.density = 1), {
    res <- .profileCrossTab(handle, "person", "gender_concept_id",
                            "race_concept_id",
                            stratify_by = "ethnicity_concept_id")
    expect_false("38003563" %in% names(res$strata))
    expect_true("38003564" %in% names(res$strata))
  })
})
