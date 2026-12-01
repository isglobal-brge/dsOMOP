test_that("codebook semantic types follow R classes before broad measure roles", {
  frame <- data.frame(text = "label", day = as.Date("2020-01-01"),
                      count = 1L, flag = TRUE)
  columns <- lapply(frame, function(x) list(role = "measure"))
  schema <- .categoryReleaseSchema(list(ir = list()), frame, columns)
  expect_identical(vapply(schema$columns, `[[`, "", "semantic_type"),
                   c("character", "date", "numeric", "logical"))
  expect_identical(vapply(schema$columns[1:2], `[[`, "", "unit"),
                   rep("not_applicable", 2))
})

test_that("non-calendar ordered domains preserve levels without a date class", {
  for (kind in list(NULL, "number")) {
    x <- .presentationOrdered("low", c("low", "high"), kind)
    expect_true(is.ordered(x))
    expect_false(inherits(x, "dsomop_date_factor"))
    expect_identical(levels(x[1, drop = TRUE]), c("low", "high"))
  }
  expect_s3_class(.presentationOrdered("Jan", "Jan", "date"), "dsomop_date_factor")
})
