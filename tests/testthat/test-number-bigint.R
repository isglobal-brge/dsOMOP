# Exact integer arithmetic for decimal numeric rounding, checked against gmp.

.big_random_decimal <- function(max_digits = 120L) {
  digits <- sample.int(max_digits, 1L)
  text <- paste(sample(0:9, digits, replace = TRUE), collapse = "")
  text <- sub("^0+", "", text)
  if (!nzchar(text)) text <- "0"
  if (text != "0" && runif(1L) < 0.5) text <- paste0("-", text)
  text
}

test_that("dsOMOP code does not need gmp", {
  imports <- utils::packageDescription("dsOMOP")$Imports
  expect_false(grepl("\\bgmp\\b", imports))
  ns <- asNamespace("dsOMOP")
  uses <- Filter(function(name) {
    f <- get(name, envir = ns)
    is.function(f) && any(grepl("gmp::", deparse(f), fixed = TRUE))
  }, ls(ns, all.names = TRUE))
  expect_identical(uses, character(0))
})

test_that("integers round-trip through numbers and decimal strings", {
  for (x in c(0, 1, -1, 65535, 65536, -65537, 2^53 - 1, -(2^53), 2^300)) {
    expect_identical(.dsomopBigNumeric(.dsomopBigInteger(x)), x)
  }
  expect_identical(.dsomopBigDecimal(2^300), paste0(
    "2037035976334486086268445688409378161051468393665936250636140449354381",
    "299763336706183397376"
  ))
  expect_identical(.dsomopBigDecimal("-000"), "0")
  expect_identical(.dsomopBigDecimal(-0), "0")
  expect_identical(.dsomopBigDecimal("10000"), "10000")
  expect_identical(as.character(.dsomopBigInteger("-18446744073709551617")),
                   "-18446744073709551617")
  expect_error(.dsomopBigInteger(1.5), "exact integer")
  expect_error(.dsomopBigInteger(Inf), "exact integer")
  expect_error(.dsomopBigInteger("1e5"), "exact integer")
})

test_that("integer arithmetic matches gmp on random operands", {
  skip_if_not_installed("gmp")
  set.seed(20261104)
  for (i in seq_len(400L)) {
    a <- .big_random_decimal()
    b <- .big_random_decimal()
    ga <- gmp::as.bigz(a)
    gb <- gmp::as.bigz(b)
    info <- paste(a, b)
    expect_identical(.dsomopBigDecimal(a), as.character(ga), info = info)
    expect_identical(.dsomopBigDecimal(.dsomopBigAdd(a, b)),
                     as.character(ga + gb), info = info)
    expect_identical(.dsomopBigDecimal(.dsomopBigSubtract(a, b)),
                     as.character(ga - gb), info = info)
    expect_identical(.dsomopBigDecimal(.dsomopBigMultiply(a, b)),
                     as.character(ga * gb), info = info)
    expect_identical(.dsomopBigCompare(a, b),
                     if (ga < gb) -1L else if (ga > gb) 1L else 0L,
                     info = info)
    expect_identical(.dsomopBigBitLength(a),
                     as.integer(gmp::sizeinbase(ga, 2L)), info = info)
    expect_identical(.dsomopBigIsOdd(a), isTRUE(abs(ga) %% 2L == 1L),
                     info = info)
    na <- abs(ga)
    nb <- abs(gb)
    if (nb > 0L) {
      expect_identical(
        .dsomopBigDecimal(.dsomopBigDivide(as.character(na), as.character(nb))),
        as.character(na %/% nb), info = info
      )
    }
    shift <- sample(0:200, 1L)
    expect_identical(.dsomopBigDecimal(.dsomopBigShiftLeft(a, shift)),
                     as.character(ga * gmp::as.bigz(2)^shift), info = info)
  }
})
