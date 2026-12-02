test_that("aliasing shares the dict; copy() is independent and shallow", {
  d <- RDict(a = 1, b = 2)
  d2 <- d
  d2[["a"]] <- 99
  expect_equal(d[["a"]], 99) # aliasing: mutation visible in d
  c1 <- d$copy()
  c1[["a"]] <- 7
  expect_equal(d[["a"]], 99) # copy is independent
  expect_equal(length(c1), 2L)
  expect_identical(c1$keys(), list("a", "b"))
  # Shallow: a stored list is the same object in both.
  d3 <- RDict(x = list(1))
  c3 <- d3$copy()
  expect_identical(c3[["x"]], d3[["x"]])
})

test_that("keys literally named like methods are stored keys, not methods", {
  d <- RDict()
  for (nm in c("keys", "values", "items", "get", "pop", "clear", "copy")) {
    d[[nm]] <- paste0("value-", nm)
  }
  expect_equal(length(d), 7L)
  for (nm in c("keys", "values", "items", "get", "pop", "clear", "copy")) {
    expect_equal(d[[nm]], paste0("value-", nm))
  }
  # d$keys is still the method; d[["keys"]] is the stored key.
  expect_true(is.function(d$keys))
  expect_identical(d$keys(), list("keys", "values", "items", "get",
                                  "pop", "clear", "copy"))
  # The standalone wrappers are never shadowed by a stored key.
  expect_identical(rdict_keys(d), d$keys())
  expect_equal(rdict_get(d, "get"), "value-get")
  expect_true(rdict_contains(d, "pop"))
  expect_true(rdict_has_key(d, "clear"))
  expect_equal(rdict_pop(d, "pop"), "value-pop")
  expect_false(rdict_contains(d, "pop"))
})

test_that("re-inserting a deleted key moves it to the end; updating keeps position", {
  d <- RDict(a = 1, b = 2, c = 3)
  d[["b"]] <- 20 # update: position unchanged
  expect_identical(d$keys(), list("a", "b", "c"))
  expect_equal(d[["b"]], 20)
  d2 <- RDict(a = 1, b = 2, c = 3)
  d2[["b"]] <- NULL # delete by setting? no: delete explicitly
  expect_equal(length(d2), 3L) # [[<- NULL stores NULL, it does not delete
  d3 <- RDict(a = 1, b = 2, c = 3)
  rdict_pop(d3, "b")
  expect_identical(d3$keys(), list("a", "c"))
  d3[["b"]] <- 2 # re-insert: goes to the end
  expect_identical(d3$keys(), list("a", "c", "b"))
})

test_that("key equivalence keeps the first-inserted spelling", {
  d <- RDict()
  d[[TRUE]] <- "bool"
  d[[1L]] <- "int"
  d[[1.0]] <- "double"
  expect_equal(length(d), 1L)
  expect_identical(d$keys(), list(TRUE))
  expect_equal(d[[1]], "double") # last value, first key spelling
  expect_error(d[["1"]], "KeyError") # "1" is a different key: absent
  expect_false(d$contains("1"))
  d[["1"]] <- "string-one"
  expect_equal(length(d), 2L)
})

test_that("empty-dict transitions: single delete, popitem, clear, copy", {
  # Deleting the single remaining element empties the dict cleanly.
  d <- RDict(only = 1)
  rdict_pop(d, "only")
  expect_equal(length(d), 0L)
  expect_identical(d$keys(), list())
  d[["new"]] <- 2 # insert after emptying works
  expect_identical(d$keys(), list("new"))
  # popitem on an empty dict is a KeyError.
  expect_error(rdict_popitem(RDict()), "KeyError")
  # popitem on a single-element dict empties it.
  d2 <- RDict(only = 1)
  expect_equal(rdict_popitem(d2), list(key = "only", value = 1))
  expect_equal(length(d2), 0L)
  # clear() then new inserts, and copy() of an empty dict.
  d3 <- RDict(a = 1, b = 2)
  rdict_clear(d3)
  expect_equal(length(d3), 0L)
  d3[["x"]] <- 1
  d3[["y"]] <- 2
  expect_identical(d3$keys(), list("x", "y"))
  expect_equal(length(rdict_copy(RDict())), 0L)
  expect_true(is_RDict(rdict_copy(RDict())))
})

test_that("fromkeys returns a new dict and never mutates", {
  d <- RDict(a = 1)
  out <- rdict_fromkeys(c("x", "y"), 0)
  expect_identical(out$keys(), list("x", "y"))
  expect_identical(d$keys(), list("a")) # d unchanged
  out2 <- d$fromkeys(c("p", "q"), 5) # method form: ignores d, new dict
  expect_identical(out2$keys(), list("p", "q"))
  expect_identical(d$keys(), list("a"))
  expect_equal(length(d), 1L)
})

test_that("operators: | is non-mutating, == handles non-RDicts cleanly", {
  d1 <- RDict(a = 1, b = 2)
  d2 <- RDict(b = 20, c = 3)
  merged <- d1 | d2
  expect_identical(merged$keys(), list("a", "b", "c"))
  expect_equal(merged[["b"]], 20) # right wins
  expect_identical(d1$keys(), list("a", "b")) # neither operand mutated
  expect_identical(d2$keys(), list("b", "c"))
  expect_true(is_RDict(merged))
  # == / != against a non-RDict: FALSE / TRUE, never a deep failure.
  expect_false(d1 == list(a = 1, b = 2))
  expect_false(d1 == 1)
  expect_false(list(a = 1) == d1)
  expect_true(d1 != list(a = 1, b = 2))
  expect_true(d1 != 1)
  expect_error(d1 | list(a = 1), "TypeError")
  expect_error(list(a = 1) | d1, "TypeError")
  # | has lower precedence than ==: parenthesise the merge.
  expect_true((d1 | d2) == RDict(a = 1, b = 20, c = 3))
})

test_that("as.list, print and str are documented behaviours", {
  d <- RDict(a = 1, b = 2)
  # All-string keys: as.list is named, in insertion order.
  expect_identical(as.list(d), list(a = 1, b = 2))
  # Any non-string key: as.list is unnamed (R lists cannot be
  # named by a non-string key), values still in insertion order.
  d2 <- RDict()
  d2[[1]] <- "one"
  d2[["a"]] <- "ay"
  expect_identical(as.list(d2), list("one", "ay"))
  expect_null(names(as.list(d2)))
  # print() is Python style; doubles show .0 in the dict, while a
  # direct access returns the R double (printed by R as 1).
  expect_output(print(d), "{'a': 1.0, 'b': 2.0}", fixed = TRUE)
  expect_equal(d[["a"]], 1)
  # str() is a one-line summary, not an internal dump.
  expect_output(str(d), "RDict of 2 entries: {'a': 1.0, 'b': 2.0}",
                fixed = TRUE)
  expect_output(str(RDict()), "RDict of 0 entries: {}", fixed = TRUE)
})
