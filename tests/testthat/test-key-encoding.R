test_that("ASCII fast path: same key across encoding marks", {
  d <- RDict()
  a_utf8 <- "abc"; Encoding(a_utf8) <- "UTF-8"
  a_latin1 <- "abc"; Encoding(a_latin1) <- "latin1"
  a_bytes <- "abc"; Encoding(a_bytes) <- "bytes"
  a_unknown <- "abc"; Encoding(a_unknown) <- "unknown"
  rdict_set(d, a_utf8, 1)
  expect_equal(rdict_get(d, a_latin1), 1)
  expect_equal(rdict_get(d, a_bytes), 1)
  expect_equal(rdict_get(d, a_unknown), 1)
  expect_equal(length(d), 1L)
  # and the other direction: stored latin1, looked up UTF-8
  d2 <- RDict()
  rdict_set(d2, a_latin1, 2)
  expect_equal(rdict_get(d2, a_utf8), 2)
  expect_equal(length(d2), 1L)
})

test_that("ASCII fast path: encoding strings", {
  expect_equal(RDict:::.encode_key("abc"), "a:abc")
  expect_equal(RDict:::.encode_key(""), "a:")
  # "NA" as a string must not collide with NA_character_
  expect_false(RDict:::.encode_key("NA") == RDict:::.encode_key(NA_character_))
  expect_equal(RDict:::.encode_key(NA_character_), "s:NA")
  # non-ASCII still takes the hex path
  expect_true(startsWith(RDict:::.encode_key("caf\u00e9"), "s:"))
})

test_that("non-ASCII keys are mark-independent (hex path)", {
  cafe_utf8 <- "caf\u00e9"; Encoding(cafe_utf8) <- "UTF-8"
  cafe_latin1 <- iconv("caf\u00e9", "UTF-8", "latin1")
  expect_equal(Encoding(cafe_latin1), "latin1")
  d <- RDict()
  rdict_set(d, cafe_utf8, 1)
  expect_equal(rdict_get(d, cafe_latin1), 1)
  expect_equal(length(d), 1L)
})

test_that("strings containing \\x1f take the hex path and tuples stay unambiguous", {
  s1 <- "a\x1fb"
  expect_true(startsWith(RDict:::.encode_key(s1), "s:"))
  d <- RDict()
  rdict_set(d, s1, 1)
  expect_equal(rdict_get(d, s1), 1)
  # the two tuples differ only in where the \x1f falls; they must be
  # different keys even though their joined parts look alike
  t1 <- list("a\x1fb", "c")
  t2 <- list("a", "b\x1fc")
  expect_false(RDict:::.encode_key(t1) == RDict:::.encode_key(t2))
  rdict_set(d, t1, 2)
  rdict_set(d, t2, 3)
  expect_equal(rdict_get(d, t1), 2)
  expect_equal(rdict_get(d, t2), 3)
})

test_that("integer keys take the fast path and stay exact", {
  expect_equal(RDict:::.encode_key(1L), "num:1")
  expect_equal(RDict:::.encode_key(NA_integer_), "num:NA")
  # integer NA is the same key as numeric NA, as before
  expect_equal(RDict:::.encode_key(NA_integer_), RDict:::.encode_key(NA_real_))
  d <- RDict()
  rdict_set(d, 1L, "one")
  expect_equal(rdict_get(d, 1.0), "one")
  expect_equal(rdict_get(d, TRUE), "one")
  expect_equal(length(d), 1L)
})

test_that("fast path does not change key equivalence", {
  # spot-check the equivalence classes the old hex-only encoding had
  expect_equal(RDict:::.encode_key(1L), RDict:::.encode_key(1.0))
  expect_equal(RDict:::.encode_key(1L), RDict:::.encode_key(TRUE))
  expect_false(RDict:::.encode_key(1L) == RDict:::.encode_key("1"))
  expect_equal(RDict:::.encode_key(NULL), "none:")
  expect_false(RDict:::.encode_key(NaN) == RDict:::.encode_key(NA_real_))
  expect_equal(RDict:::.encode_key(-0.0), RDict:::.encode_key(0.0))
  expect_equal(RDict:::.encode_key(list("a", 1L)),
               RDict:::.encode_key(list("a", 1.0)))
})
