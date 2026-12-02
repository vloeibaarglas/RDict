# Tests for RDict, testthat edition 3.
#
# The plain-R version of these checks lived in tests/test_pydict.R in
# the pre-rename package; it has been converted to testthat here, as
# the usethis workflow expects, and removed.

expect_key_error <- function(object) {
  err <- tryCatch(
    { force(object); NULL },
    error = function(e) e
  )
  expect_true(!is.null(err) && inherits(err, "KeyError"))
  invisible(err)
}

test_that("construction accepts mappings, pairs and kwargs", {
  expect_equal(length(RDict()), 0L)
  expect_true(is_RDict(RDict()))
  expect_false(is_RDict(list()))

  d <- RDict(a = 1, b = 2)
  expect_equal(length(d), 2L)
  expect_equal(d[["a"]], 1)
  expect_equal(d[["b"]], 2)
  expect_identical(d$keys(), list("a", "b"))

  expect_identical(RDict(list(a = 1, b = 2))$keys(), list("a", "b"))
  expect_equal(RDict(list(list("a", 1), list("b", 2)))[["b"]], 2)
  expect_equal(RDict(RDict(a = 1))[["a"]], 1)
  expect_identical(RDict(list(a = 1), b = 2)$keys(), list("a", "b"))
  expect_identical(rdict_fromkeys(c("x", "y"), 0)$values(), list(0, 0))
  expect_identical(rdict(a = 1)$keys(), list("a"))
  # dict() is deliberately NOT exported: it is a common name and
  # would collide in users' scripts. A user opts in with dict <- RDict.
  expect_false("dict" %in% getNamespaceExports("RDict"))
  expect_identical(RDict:::dict(a = 1)$keys(), list("a"))
})

test_that("get / set / contains use the O(1) hash path", {
  d <- RDict(a = 1)
  expect_equal(d$get("a"), 1)
  expect_null(d$get("zz"))
  expect_equal(d$get("zz", 0), 0)
  expect_equal(length(d), 1L) # get with default does not insert
  expect_true(d$contains("a"))
  expect_false(d$contains("zz"))
  expect_true(rdict_contains(d, "a"))

  d[["b"]] <- 2
  expect_equal(d[["b"]], 2)
  expect_identical(d$keys(), list("a", "b"))
  d[["a"]] <- 10
  expect_equal(d[["a"]], 10)
  expect_identical(d$keys(), list("a", "b")) # update keeps position
  d$a <- 11
  expect_equal(d$a, 11)
  d["c"] <- 3
  expect_equal(d[["c"]], 3)

  expect_key_error(d[["zz"]])
  expect_key_error(d["zz"])
  expect_key_error(d$zz)
})

test_that("assignment aliases; copy() is independent (Python semantics)", {
  d <- RDict(a = 1)
  d2 <- d
  d2[["b"]] <- 2
  expect_true(d$contains("b"))

  d3 <- d$copy()
  d3[["c"]] <- 3
  expect_false(d$contains("c"))
  expect_true(d3$contains("c"))
  expect_equal(d3$a, 1)
})

test_that("keys follow Python hash/equality rules", {
  d <- RDict()
  d[[1L]] <- "int"
  expect_equal(d[[1.0]], "int")
  expect_equal(length(d), 1L)
  expect_identical(d$keys(), list(1L)) # first spelling is kept

  d[[TRUE]] <- "bool"
  expect_equal(length(d), 1L)
  expect_equal(d[[1]], "bool") # TRUE == 1 in Python

  d[["1"]] <- "str"
  expect_equal(length(d), 2L)
  expect_equal(d[["1"]], "str")

  d[[NULL]] <- "none"
  expect_equal(d[[NULL]], "none")

  d[[list("a", 1)]] <- "tuple"
  expect_equal(d[[list("a", 1)]], "tuple")
  d[[c(1, 2)]] <- "numtuple"
  expect_equal(d[[list(1, 2)]], "numtuple")
  expect_false(d$contains(list("a", 2)))
  expect_false(d$contains(c("a", 1))) # ('a', '1') != ('a', 1)

  expect_error(d[[function() 1]] <- 1)
  expect_error(d[[RDict()]] <- 1)
  expect_error(d[[data.frame(x = 1)]] <- 1)
})

test_that("insertion order, delete, pop and popitem", {
  d <- RDict(a = 1, b = 2, c = 3)
  rdict_set(d, "b", 20)
  expect_identical(d$keys(), list("a", "b", "c"))

  expect_equal(d$pop("b"), 20)
  expect_identical(d$keys(), list("a", "c"))
  expect_equal(d$pop("zz", 99), 99)
  expect_key_error(d$pop("zz"))

  d[["b"]] <- 2
  expect_identical(d$keys(), list("a", "c", "b")) # re-adding moves to end

  item <- d$popitem()
  expect_equal(item$key, "b")
  expect_equal(item$value, 2)
  expect_identical(d$keys(), list("a", "c")) # LIFO: last inserted

  expect_equal(d$setdefault("a", 99), 1)
  expect_equal(d[["a"]], 1)
  expect_equal(d$setdefault("z", 7), 7)
  expect_equal(d[["z"]], 7)
})

test_that("update, merge and equality", {
  d <- RDict(a = 1)
  d$update(RDict(b = 2), c = 3)
  expect_identical(d$keys(), list("a", "b", "c"))
  d$update(list(list("d", 4)))
  expect_equal(d[["d"]], 4)

  expect_true(RDict(a = 1, b = 2) == RDict(b = 2, a = 1))
  expect_true(RDict(a = 1) != RDict(a = 2))
  expect_true(RDict(a = 1) != list(a = 1))

  merged <- RDict(a = 1) | RDict(a = 2, b = 3)
  expect_equal(merged[["a"]], 2)
  expect_equal(merged[["b"]], 3)
  expect_equal(length(RDict(a = 1)), 1L) # | does not mutate
})

test_that("keys, values, items, clear and subsetting", {
  d <- RDict(a = 1, b = 2, c = 3)
  expect_identical(d$values(), list(1, 2, 3))
  items <- d$items()
  expect_equal(items[[2]]$key, "b")
  expect_equal(items[[2]]$value, 2)
  expect_identical(names(d), c("a", "b", "c"))
  expect_identical(as.list(d), list(a = 1, b = 2, c = 3))

  sub <- d[c("c", "a")]
  expect_true(is_RDict(sub))
  expect_identical(sub$keys(), list("c", "a"))
  expect_match(capture.output(print(d))[1], "'a': 1", fixed = TRUE)
  expect_equal(py_repr("x"), "'x'")
  expect_equal(py_repr(1L), "1")
  expect_equal(py_repr(TRUE), "True")
  expect_equal(py_repr(NULL), "None")

  d$clear()
  expect_equal(length(d), 0L)
  expect_identical(d$keys(), list())
  expect_key_error(d$popitem())
})

test_that("a key literally named like a method is reachable via [[", {
  d <- RDict()
  d[["get"]] <- 42
  expect_equal(d[["get"]], 42)
  expect_true(is.function(d$get)) # $get is the method, not the key
})

test_that("O(1) structure invariants hold", {
  # The hot path must be a hashed env + a stored count + a linked
  # list, not a scanned order vector. These invariants are what make
  # the O(1) claim true; if they regress, lookup regresses with them.
  d <- RDict()
  for (i in 1:200) d[[paste0("k", i)]] <- i
  state <- get(".state", envir = d, inherits = FALSE)
  expect_true(is.environment(state$table))
  expect_equal(length(d), 200L)
  expect_equal(state$n, 200L)
  expect_false(".order" %in% ls(state, all.names = TRUE))
  expect_equal(d[["k200"]], 200)
  expect_equal(d[["k1"]], 1)
})

test_that("lookup time does not grow linearly with dict size", {
  skip_on_cran() # timing is environment-dependent, not a CRAN check
  d <- RDict()
  for (i in 1:200) d[[paste0("k", i)]] <- i
  big <- RDict()
  for (i in 1:20000) big[[paste0("k", i)]] <- i
  t_small <- system.time(for (i in 1:20000) d[["k100"]])["elapsed"]
  t_big <- system.time(for (i in 1:20000) big[["k10000"]])["elapsed"]
  expect_lt(t_big, max(5 * t_small, t_small + 0.5))
})
