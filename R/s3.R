# S3 methods --------------------------------------------------------------
#
# These make a RDict behave like a Python dict in R syntax, while
# keeping every hot path O(1):
#   d[["a"]]          value, or KeyError            (Python d["a"])
#   d[["a"]] <- v     set (existing keys keep their place)
#   d["a"]            value for one key; a new RDict for several keys
#   d$a / d$a <- v    key access, except that a method name (get, keys,
#                     ...) returns the method -- use d[["get"]] for a
#                     key literally named "get", as in Python where
#                     d.get is the method and d["get"] is the key.
#   length(d)         stored count, O(1) -- never ls().
#   d1 == d2          same key/value pairs, any order (Python ==).
#   d1 | d2           new merged dict, right wins (Python 3.9+).
#   print(d)          {'a': 1, 'b': 2}

#' S3 methods for RDict
#'
#' Indexing, printing, length, equality and merging for `RDict`.
#' See [RDict()] for the full API.
#'
#' @details
#' ## `as.list()`
#' `as.list(d)` returns the values as a plain list, in insertion
#' order. It is **named** (with the string keys) exactly when every
#' key is a string; if any key is non-string (`NULL`, numeric, a
#' tuple, ...), the result is unnamed, because an R list cannot be
#' named by a non-string key. This is the method `lapply()`,
#' `sapply()` and `vapply()` go through, which is why those work
#' on a dict -- they see the values only, and return a plain list
#' or vector, not a dict. For a dict-returning apply, use
#' [rdict_apply()].
#'
#' ## `print()` and `str()`
#' `print(d)` shows the dict in Python style -- doubles print with
#' `.0`, strings in single quotes, `NULL` as `None`, exactly as
#' [py_repr()] formats them. A direct access like `d[["a"]]`
#' returns the R value itself (a double `1`, printed by R as `1`),
#' so the `.0` appears only in the dict's printed form, not in the
#' value you get back. `str(d)` is a one-line summary (the entry
#' count followed by the same Python-style dict); it does not dump
#' the internal state environment.
#'
#' ## `$` and dynamic names
#' `d$get` returns the *method*, while `d[["get"]]` returns a
#' stored key literally named `"get"` (as in Python, where `d.get`
#' is the method and `d["get"]` is the key). Code that looks up a
#' dynamic name must therefore use `d[[name]]` for keys, or one of
#' the standalone `rdict_*()` wrappers (`rdict_get()`,
#' `rdict_set()`, `rdict_pop()`, `rdict_keys()`, ...), which cannot
#' be shadowed by a stored key.
#'
#' ## Operators
#' `d1 == d2` compares key/value pairs ignoring order, and returns
#' `FALSE` (rather than an error) when the other side is not an
#' `RDict`; `!=` is its negation. `d1 | d2` returns a **new**
#' merged dict, right wins, and mutates neither operand. `|` has
#' lower precedence than `==` in R, so `d1 | d2 == d3` parses as
#' `d1 | (d2 == d3)` -- always parenthesise, `(d1 | d2) == d3`.
#'
#' @name RDict-methods
#' @param x,e1,e2 An `RDict`.
#' @param object An `RDict` (the argument name of the `str()` generic).
#' @param i A single key (value access), or a vector / list of keys
#'   (a new `RDict` subset, in the order given).
#' @param j Not supported: a `RDict` is one-dimensional, so a second
#'   index raises `TypeError`. Present only for generic compatibility.
#' @param drop Ignored; present for generic compatibility.
#' @param name A method name (returns the method) or a string key.
#' @param value A value to store, or values matching `i`.
#' @param exact Ignored; present for generic compatibility.
#' @param ... Ignored.
#' @return `[[` / single-key `[` return the stored value, or raise
#'   `KeyError`. Multi-key `[` returns a new `RDict`. `length()` is
#'   O(1). `==` / `!=` compare key/value pairs ignoring order;
#'   `|` returns a new merged dict, mutating neither operand.
#' @examples
#' d <- RDict(a = 1, b = 2)
#' d[["a"]]
#' length(d)
#' d == RDict(b = 2, a = 1)
NULL

#' @rdname RDict-methods
#' @exportS3Method "print" RDict
print.RDict <- function(x, ...) {
  cat(.py_repr(x), "\n", sep = "")
  invisible(x)
}

#' @rdname RDict-methods
#' @importFrom utils str
#' @exportS3Method "str" RDict
str.RDict <- function(object, ...) {
  cat(sprintf("RDict of %d %s: %s\n", length(object),
              if (length(object) == 1L) "entry" else "entries",
              .py_repr(object)))
  invisible(object)
}

#' @rdname RDict-methods
#' @exportS3Method "length" RDict
length.RDict <- function(x) .state(x)$n

#' @rdname RDict-methods
#' @exportS3Method "names" RDict
names.RDict <- function(x) {
  keys <- .rdict_keys_list(x)
  vapply(keys, function(k) {
    if (is.character(k) && length(k) == 1L && !is.na(k)) k else .py_repr(k)
  }, character(1L))
}

#' @rdname RDict-methods
#' @exportS3Method "as.list" RDict
as.list.RDict <- function(x, ...) {
  values <- .rdict_values_list(x)
  keys <- .rdict_keys_list(x)
  if (length(keys) > 0L &&
      all(vapply(keys, function(k) is.character(k) && length(k) == 1L && !is.na(k),
                 logical(1L)))) {
    names(values) <- vapply(keys, as.character, character(1L))
  }
  values
}

# KeyError with its class, for [[ / [ / pop.
.key_error_for <- function(key) .key_error(key)

#' @rdname RDict-methods
#' @exportS3Method "[[" RDict
`[[.RDict` <- function(x, i, exact = TRUE) {
  if (missing(i)) stop("TypeError: [[ requires a key", call. = FALSE)
  node <- .lookup_node(x, .encode_key(i))
  if (is.null(node)) stop(.key_error(i))
  .node_value(node)
}

#' @rdname RDict-methods
#' @exportS3Method "[[<-" RDict
`[[<-.RDict` <- function(x, i, value) {
  if (missing(i)) stop("TypeError: [[<- requires a key", call. = FALSE)
  .rdict_set(x, i, value)
  x
}

#' @rdname RDict-methods
#' @exportS3Method "[" RDict
# Signature matches the `[` generic exactly (x, i, j, ..., drop):
# a dict is one-dimensional, so a second index is an error, and
# drop is ignored (there is no dimension to drop).
`[.RDict` <- function(x, i, j, ..., drop = TRUE) {
  if (!missing(j)) {
    stop("TypeError: a RDict is one-dimensional; a second index is not supported",
         call. = FALSE)
  }
  if (missing(i)) return(rdict_copy(x))
  # A list, or an atomic vector of length > 1, is a list of keys.
  if (is.list(i) || (is.atomic(i) && length(i) > 1L)) {
    keys <- if (is.list(i)) i else as.list(i)
    out <- .new_RDict(size = max(29L, length(keys)))
    for (k in keys) {
      node <- .lookup_node(x, .encode_key(k))
      if (is.null(node)) stop(.key_error(k))
      .rdict_set(out, k, .node_value(node))
    }
    return(out)
  }
  # One key: the value itself, as in Python.
  node <- .lookup_node(x, .encode_key(i))
  if (is.null(node)) stop(.key_error(i))
  .node_value(node)
}

#' @rdname RDict-methods
#' @exportS3Method "[<-" RDict
# Signature matches the `[<-` generic exactly (x, i, j, ..., value):
# a dict is one-dimensional, so a second index is an error.
`[<-.RDict` <- function(x, i, j, ..., value) {
  if (!missing(j)) {
    stop("TypeError: a RDict is one-dimensional; a second index is not supported",
         call. = FALSE)
  }
  if (missing(i)) stop("TypeError: [<- requires a key", call. = FALSE)
  if (is.list(i) || (is.atomic(i) && length(i) > 1L)) {
    keys <- if (is.list(i)) i else as.list(i)
    values <- if (is.list(value)) value else as.list(value)
    if (length(values) != length(keys)) {
      stop("ValueError: number of values does not match number of keys", call. = FALSE)
    }
    for (idx in seq_along(keys)) .rdict_set(x, keys[[idx]], values[[idx]])
    return(x)
  }
  .rdict_set(x, i, value)
  x
}

#' @rdname RDict-methods
#' @exportS3Method "$" RDict
`$.RDict` <- function(x, name) {
  # Method first (O(1) hash lookup in the method table), then key.
  # This is the Python distinction: d.get is the method, d["get"] is
  # the key.  R has no separate attribute/item syntax, so $ does both.
  if (exists(name, envir = .rdict_methods, inherits = FALSE)) {
    f <- get(name, envir = .rdict_methods, inherits = FALSE)
    return(function(...) f(x, ...))
  }
  node <- .lookup_node(x, .encode_key(name))
  if (is.null(node)) stop(.key_error(name))
  .node_value(node)
}

#' @rdname RDict-methods
#' @exportS3Method "$<-" RDict
`$<-.RDict` <- function(x, name, value) {
  .rdict_set(x, name, value)
  x
}

#' @rdname RDict-methods
#' @exportS3Method "Ops" RDict
Ops.RDict <- function(e1, e2) {
  op <- .Generic
  # Both operands are checked first: a non-RDict on either side must
  # give a clean FALSE / TRUE / TypeError, never a failure deep
  # inside list traversal (e.g. .state() on a plain list).
  if (op == "==") {
    if (!is_RDict(e1) || !is_RDict(e2)) return(FALSE)
    return(.rdict_equal(e1, e2))
  }
  if (op == "!=") {
    if (!is_RDict(e1) || !is_RDict(e2)) return(TRUE)
    return(!.rdict_equal(e1, e2))
  }
  if (op == "|") {
    if (!is_RDict(e1) || !is_RDict(e2)) {
      stop("TypeError: '|' is only supported between two RDicts", call. = FALSE)
    }
    return(rdict_merge(e1, e2))
  }
  stop(sprintf("TypeError: unsupported operand type(s) for %s: 'RDict'", op),
       call. = FALSE)
}
