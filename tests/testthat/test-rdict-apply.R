test_that("rdict_apply returns a dict, same keys and order, transformed values", {
  d <- RDict(a = 1, b = 2, c = 3)
  out <- rdict_apply(d, function(v) v * 10)
  expect_true(is_RDict(out))
  expect_identical(out$keys(), list("a", "b", "c"))
  expect_identical(out$values(), list(10, 20, 30))
  # input is not mutated
  expect_identical(d$values(), list(1, 2, 3))
  expect_equal(length(d), 3L)
})

test_that("rdict_apply passes extra arguments and works on an empty dict", {
  d <- RDict(a = 1, b = 2)
  out <- rdict_apply(d, function(v, n) v + n, 100)
  expect_identical(out$values(), list(101, 102))
  expect_true(is_RDict(rdict_apply(RDict(), function(v) v)))
  expect_equal(length(rdict_apply(RDict(), function(v) v)), 0L)
})

test_that("rdict_apply over keys transforms keys and keeps values", {
  d <- RDict(a = 1, b = 2)
  out <- rdict_apply(d, toupper, over = "keys")
  expect_identical(out$keys(), list("A", "B"))
  expect_identical(out$values(), list(1, 2))
  # duplicate new keys: first position, last value (Python comprehension)
  d2 <- RDict(a = 1, b = 2)
  out2 <- rdict_apply(d2, function(k) "same", over = "keys")
  expect_identical(out2$keys(), list("same"))
  expect_equal(out2[["same"]], 2)
  expect_error(rdict_apply(d, function(k) function() 1, over = "keys"))
})

test_that("rdict_apply over items receives key and value", {
  d <- RDict(a = 1, b = 2)
  out <- rdict_apply(d, function(k, v) paste0(k, "=", v), over = "items")
  expect_identical(out$values(), list("a=1", "b=2"))
  expect_identical(out$keys(), list("a", "b"))
})

test_that("rdict_apply errors name the key and do not mutate the input", {
  d <- RDict(a = 1, b = 2)
  err <- tryCatch(
    dapply(d, function(v) {
      if (v == 2) stop("boom")
      v
    }),
    error = function(e) e
  )
  expect_true(grepl("'b'", conditionMessage(err)))
  expect_true(grepl("boom", conditionMessage(err)))
  expect_identical(d$values(), list(1, 2))
  expect_error(rdict_apply(list(a = 1), identity))
  expect_error(rdict_apply(d, "not a function"))
})

test_that("NULL keys and values survive keys() and values()", {
  d <- RDict()
  d[["a"]] <- NULL
  d[[NULL]] <- "none"
  expect_identical(d$keys(), list("a", NULL))
  expect_identical(d$values(), list(NULL, "none"))
  expect_identical(as.list(d), list(NULL, "none"))
})

test_that("rdict_apply is reachable as a method and via its aliases", {
  d <- RDict(a = 1, b = 2)
  expect_identical(d$dapply(function(v) v * 2)$values(), list(2, 4))
  expect_identical(d$apply(function(v) v * 2)$values(), list(2, 4))
  expect_identical(rdict_apply(d, function(v) v * 2)$values(), list(2, 4))
  expect_identical(dapply(d, function(v) v * 2)$values(), list(2, 4))
  # NULL results survive (values are boxed)
  out <- rdict_apply(d, function(v) NULL)
  expect_identical(out$values(), list(NULL, NULL))
  expect_equal(length(out), 2L)
})
