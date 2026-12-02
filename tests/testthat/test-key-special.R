test_that("NA keys: numeric NA is one key, typed NAs are distinct", {
  d <- RDict()
  d[[NA_integer_]] <- "int-na"
  expect_equal(d[[NA_real_]], "int-na") # NA_integer_ == NA_real_ as a key
  expect_equal(length(d), 1L)
  d[[NA_character_]] <- "char-na"
  d[[NA]] <- "logical-na" # NA is logical
  d[[NA_complex_]] <- "complex-na"
  expect_equal(length(d), 4L)
  expect_equal(d[[NA_character_]], "char-na")
  expect_equal(d[[NA]], "logical-na")
  expect_equal(d[[NA_complex_]], "complex-na")
})

test_that("NaN is its own key, distinct from NA, and findable again", {
  d <- RDict()
  d[[NaN]] <- "nan"
  expect_equal(d[[NaN]], "nan")
  expect_equal(length(d), 1L)
  d[[NA_real_]] <- "na"
  expect_equal(length(d), 2L)
  expect_equal(d[[NaN]], "nan")
  expect_equal(d[[NA_real_]], "na")
  expect_identical(py_repr(NaN), "nan")
})

test_that("-0.0 normalises to 0.0 as a key, including in complex parts", {
  d <- RDict()
  d[[0.0]] <- "zero"
  expect_equal(d[[-0.0]], "zero")
  expect_equal(length(d), 1L)
  expect_identical(d$keys(), list(0.0)) # first spelling kept
  d2 <- RDict()
  d2[[complex(real = 1, imaginary = -0.0)]] <- "c"
  expect_equal(d2[[complex(real = 1, imaginary = 0.0)]], "c")
  expect_equal(length(d2), 1L)
})

test_that("attributes on a key are ignored", {
  d <- RDict()
  d[[c(a = 1)]] <- "named-one" # names ignored: the key is 1
  expect_equal(d[[1]], "named-one")
  expect_equal(length(d), 1L)
  d[[as.Date("2026-01-01")]] <- "date" # Date is its day number
  expect_equal(d[[as.numeric(as.Date("2026-01-01"))]], "date")
  # Names on a tuple key are ignored too: position only.
  d2 <- RDict()
  d2[[c(a = 1, b = 2)]] <- "pair"
  expect_equal(d2[[c(1, 2)]], "pair")
  expect_equal(length(d2), 1L)
})

test_that("tuple keys are checked recursively for hashability", {
  # A nested function, environment, RDict or data frame anywhere
  # inside a tuple key must raise TypeError at set time, not fail
  # later or silently serialise. (Set with [[ <- : the constructor
  # reads a bare list as key/value pairs, so it cannot express a
  # tuple key directly.)
  d <- RDict()
  expect_error(d[[list(list(function() 1), 2)]] <- 1, "TypeError")
  expect_error(d[[list(list(RDict(a = 1)), 2)]] <- 1, "TypeError")
  expect_error(d[[list(list(data.frame(x = 1)), 2)]] <- 1, "TypeError")
  expect_error(d[[list(list(new.env()), 2)]] <- 1, "TypeError")
  expect_error(d[[list(list(list(function() 1)))]] <- 1, "TypeError")
  expect_error(d[[function() 1]] <- 1, "TypeError")
  expect_error(d[[new.env()]] <- 1, "TypeError")
  expect_equal(length(d), 0L) # a failed insert leaves the dict empty
  # But a tuple of hashable values, including NA / NaN, works.
  d2 <- RDict()
  d2[[list(1, NA_real_)]] <- 2
  expect_equal(d2[[list(1, NA_real_)]], 2)
  d2[[list(NaN, "x")]] <- "nan-tuple"
  expect_equal(d2[[list(NaN, "x")]], "nan-tuple")
})
