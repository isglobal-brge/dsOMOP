# Every published DataSHIELD method has a row in the shipped disclosure inventory.
test_that("the disclosure inventory lists every published aggregate and assign method", {
  root <- testthat::test_path("..", "..")
  desc_file <- if (file.exists(file.path(root, "DESCRIPTION"))) file.path(root, "DESCRIPTION") else
    system.file("DESCRIPTION", package = "dsOMOP")
  inv_file <- if (file.exists(file.path(root, "inst", "disclosure-inventory.csv")))
    file.path(root, "inst", "disclosure-inventory.csv") else
    system.file("disclosure-inventory.csv", package = "dsOMOP")
  desc <- read.dcf(desc_file)[1, ]
  methods <- trimws(unlist(strsplit(c(desc[["AggregateMethods"]], desc[["AssignMethods"]]), ",")))
  methods <- methods[nzchar(methods)]
  expect_gt(length(methods), 60L)
  inventory <- utils::read.csv(inv_file, check.names = FALSE, stringsAsFactors = FALSE)
  core <- inventory[["item id"]][inventory$tool == "core"]
  expect_true(all(methods %in% core), info = paste(setdiff(methods, core), collapse = ", "))
  # Retired stubs stay listed, closed.
  closed <- inventory[inventory$tool == "core" & inventory$classification == "DISCLOSIVE", "item id"]
  expect_true(all(c("omopAchillesHeelDS", "omopCohortGetDefinitionDS") %in% closed))
})
