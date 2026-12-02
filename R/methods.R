# Public API --------------------------------------------------------------
#
# Two spellings for everything, on purpose:
#   * R functions:  rdict_get(d, "a"), rdict_keys(d), ...
#   * Python methods: d$get("a"), d$keys(), ...
# Both call the same implementation below.  The method spelling is
# implemented by $.RDict, which looks the name up in the hashed
# .rdict_methods table (O(1)) and returns a closure bound to d.

.key_error <- function(key) {
  cond <- structure(
    list(message = sprintf("KeyError: %s", .py_repr(key)), call = NULL),
    class = c("KeyError", "error", "condition")
  )
  cond
}
.stop_key_error <- function(key) stop(.key_error(key))

# --- collection helpers: O(n) total, preallocated, one list walk ------

.rdict_keys_list <- function(d) {
  n <- .state(d)$n
  out <- vector("list", n)
  i <- 0L
  # Single-bracket assignment, not out[[i]] <- k: assigning NULL with
  # [[<- deletes the element, so a NULL key would vanish from keys().
  .walk(d, function(k, v) { i <<- i + 1L; out[i] <<- list(k) })
  out
}

.rdict_values_list <- function(d) {
  n <- .state(d)$n
  out <- vector("list", n)
  i <- 0L
  # Single-bracket assignment, not out[[i]] <- v: assigning NULL with
  # [[<- deletes the element, so a NULL value would vanish from values().
  .walk(d, function(k, v) { i <<- i + 1L; out[i] <<- list(v) })
  out
}

.rdict_items_list <- function(d) {
  n <- .state(d)$n
  out <- vector("list", n)
  i <- 0L
  .walk(d, function(k, v) {
    i <<- i + 1L
    out[[i]] <<- list(key = k, value = v)
  })
  out
}

# --- equality (Python ==) ----------------------------------------------

.py_family <- function(x) {
  if (is.logical(x) || is.integer(x) || is.double(x)) return("num")
  if (is.character(x)) return("str")
  if (is.complex(x)) return("complex")
  if (is.raw(x)) return("raw")
  "other"
}

.py_equal <- function(a, b) {
  if (is_RDict(a) || is_RDict(b)) {
    return(is_RDict(a) && is_RDict(b) && .rdict_equal(a, b))
  }
  if (is.list(a) || is.list(b)) {
    if (!is.list(a) || !is.list(b) || length(a) != length(b)) return(FALSE)
    if (!identical(names(a), names(b))) return(FALSE)
    for (i in seq_along(a)) {
      if (!.py_equal(a[[i]], b[[i]])) return(FALSE)
    }
    return(TRUE)
  }
  if (is.atomic(a) && is.atomic(b)) {
    if (length(a) != length(b)) return(FALSE)
    if (length(a) == 0L) return(TRUE)
    if (.py_family(a) != .py_family(b)) return(FALSE)
    for (i in seq_along(a)) {
      ai <- a[[i]]; bi <- b[[i]]
      if (is.na(ai) || is.na(bi)) {
        # NA == NA (same kind) is TRUE here; NaN only equals NaN.
        if (!(is.na(ai) && is.na(bi) && is.nan(ai) == is.nan(bi))) return(FALSE)
      } else if (!isTRUE(ai == bi)) {
        return(FALSE)
      }
    }
    return(TRUE)
  }
  identical(a, b)
}

.rdict_equal <- function(d1, d2) {
  if (!is_RDict(d2)) return(FALSE)
  if (.state(d1)$n != .state(d2)$n) return(FALSE)
  equal <- TRUE
  .walk(d1, function(k, v) {
    if (!equal) return()
    node <- .lookup_node(d2, .encode_key(k))
    if (is.null(node) || !.py_equal(v, .node_value(node))) equal <<- FALSE
  })
  equal
}

# --- update --------------------------------------------------------------

.rdict_update_from <- function(d, other) {
  if (is.null(other)) return(invisible(d))
  if (is_RDict(other)) {
    .walk(other, function(k, v) .rdict_set(d, k, v))
    return(invisible(d))
  }
  if (is.environment(other)) {
    other <- as.list(other, all.names = TRUE)
  }
  if (is.list(other)) {
    nm <- names(other)
    if (!is.null(nm) && all(nzchar(nm))) {
      # A mapping: names are the (string) keys.
      for (i in seq_along(other)) .rdict_set(d, nm[[i]], other[[i]])
      return(invisible(d))
    }
    if (is.null(nm) || all(!nzchar(nm))) {
      # An iterable of pairs: each element is a length-2 key/value.
      for (pair in other) {
        if (!is.list(pair) && !is.atomic(pair)) {
          stop("TypeError: cannot convert dictionary update sequence element to a sequence",
               call. = FALSE)
        }
        if (length(pair) != 2L) {
          stop(sprintf("ValueError: dictionary update sequence element has length %d; 2 is required",
                       length(pair)), call. = FALSE)
        }
        .rdict_set(d, pair[[1L]], pair[[2L]])
      }
      return(invisible(d))
    }
    stop("TypeError: update() argument must be a mapping or an iterable of pairs",
         call. = FALSE)
  }
  stop("TypeError: update() argument must be a mapping or an iterable of pairs",
       call. = FALSE)
}

# --- constructor ---------------------------------------------------------

#' Create a Python-style dictionary
#'
#' @description
#' `RDict()` creates a mutable, insertion-ordered dictionary backed by
#' a hashed R environment. Lookup, insertion of a new key, deletion and
#' `popitem()` are all O(1); see the package README for the design.
#'
#' @param ... At most one mapping / iterable of pairs, plus named
#'   arguments, which are taken as string keys (Python's **kwargs).
#'   `RDict(a = 1, b = 2)`, `RDict(list(a = 1))`,
#'   `RDict(list(list("a", 1), list("b", 2)))` and
#'   `RDict(other_dict)` are all accepted.
#' @param .size Initial hash-table size; the table grows as needed.
#'   It is only a starting size, never a capacity limit.
#' @return An `RDict`: a mutable, insertion-ordered mapping.
#'   Assignment aliases it (as in Python); use `copy()` for an
#'   independent dict.
#' @details
#' `dict` is a common variable name in R scripts and in other
#' packages, so this package deliberately does **not** export
#' `dict()`. The constructors are `RDict()` and `rdict()`. If you
#' want the short name in your own script, opt in explicitly with
#' `dict <- RDict` -- that assignment is yours, not the package's.
#'
#' Keys: see the package README for the full key rules. In short,
#' `1L`, `1.0` and `TRUE` are one key; `"1"` is a different key;
#' `NULL` is `None`; a list / vector is a tuple key, checked
#' recursively for hashability. `NA` equals `NA` as a key within
#' its typed family (numeric `NA` is one key for `NA_integer_` and
#' `NA_real_`; character, logical and complex `NA`s are distinct
#' keys); `NaN` is its own key, distinct from `NA`, and is findable
#' again. `-0.0` normalises to `0.0`. Names, class and other
#' attributes on a key are ignored.
#' @examples
#' d <- RDict(a = 1, b = 2)
#' d[["a"]]
#' d$get("missing", 0)
#' @export
RDict <- function(..., .size = 29L) {
  args <- list(...)
  arg_names <- names(args)
  if (is.null(arg_names)) arg_names <- rep("", length(args))
  unnamed <- which(!nzchar(arg_names))
  if (length(unnamed) > 1L) {
    stop("TypeError: dict expected at most 1 argument, got 2", call. = FALSE)
  }
  d <- .new_RDict(size = .size)
  if (length(unnamed) == 1L) .rdict_update_from(d, args[[unnamed]])
  kwargs <- args[nzchar(arg_names)]
  if (length(kwargs) > 0L) .rdict_update_from(d, kwargs)
  d
}

#' @rdname RDict
#' @export
rdict <- RDict

# `dict` is intentionally NOT exported (see the @details above):
# it is a common name and exporting it would collide in users'
# scripts and packages. It exists in the namespace only so the
# package's own code and tests can use the short spelling, and so
# a user can opt in with `dict <- RDict` in their own script.
dict <- RDict

#' Test whether an object is an RDict
#'
#' @param x Any object.
#' @return `TRUE` if `x` is an `RDict`, `FALSE` otherwise.
#' @export
is_RDict <- function(x) inherits(x, "RDict")

# --- standalone (R-spelled) functions -----------------------------------

#' @rdname RDict
#' @param d A \code{RDict}.
#' @param key A hashable key (see \code{?RDict} for what counts).
#' @param default Value to return when \code{key} is absent.
#' @export
rdict_get <- function(d, key, default = NULL) {
  node <- .lookup_node(d, .encode_key(key))
  if (is.null(node)) default else .node_value(node)
}

#' @rdname RDict
#' @param value Any R object (values need not be hashable).
#' @export
rdict_set <- function(d, key, value) {
  .rdict_set(d, key, value)
}

#' @rdname RDict
#' @export
rdict_contains <- function(d, key) .rdict_contains(d, key)

#' @rdname RDict
#' @export
rdict_has_key <- function(d, key) .rdict_contains(d, key)

#' @rdname RDict
#' @export
rdict_keys <- function(d) .rdict_keys_list(d)

#' @rdname RDict
#' @export
rdict_values <- function(d) .rdict_values_list(d)

#' @rdname RDict
#' @export
rdict_items <- function(d) .rdict_items_list(d)

#' @rdname RDict
#' @export
rdict_copy <- function(d) {
  out <- .new_RDict(size = max(29L, .state(d)$n))
  .walk(d, function(k, v) .rdict_set(out, k, v))
  out
}

#' @rdname RDict
#' @export
rdict_clear <- function(d) {
  # O(1) reset: install a fresh table instead of deleting n nodes.
  state <- .state(d)
  state$table <- new.env(hash = TRUE, parent = emptyenv(),
                         size = max(29L, state$n))
  state$head <- .EMPTY_LINK
  state$tail <- .EMPTY_LINK
  state$n <- 0L
  invisible(d)
}

#' @rdname RDict
#' @export
rdict_pop <- function(d, key, default = .MISSING) {
  ekey <- .encode_key(key)
  node <- .lookup_node(d, ekey)
  if (is.null(node)) {
    if (!identical(default, .MISSING)) return(default)
    .stop_key_error(key)
  }
  value <- .node_value(node)
  .unlink_node(d, ekey, node)
  value
}

#' @rdname RDict
#' @export
rdict_popitem <- function(d) {
  state <- .state(d)
  if (state$n == 0L) {
    stop(structure(list(message = "KeyError: 'popitem(): dictionary is empty'", call = NULL),
                   class = c("KeyError", "error", "condition")))
  }
  ekey <- state$tail # LIFO: last inserted, as in Python 3.7+
  node <- get(ekey, envir = state$table, inherits = FALSE)
  out <- list(key = .node_key(node), value = .node_value(node))
  .unlink_node(d, ekey, node)
  out
}

#' @rdname RDict
#' @export
rdict_setdefault <- function(d, key, default = NULL) {
  node <- .lookup_node(d, .encode_key(key))
  if (!is.null(node)) return(.node_value(node))
  .rdict_set(d, key, default)
  default
}

#' @rdname RDict
#' @param other A mapping, an iterable of pairs, or a \code{RDict}.
#' @param ... Named arguments: further string keys to set.
#' @export
rdict_update <- function(d, other = NULL, ...) {
  .rdict_update_from(d, other)
  kwargs <- list(...)
  if (length(kwargs) > 0L) {
    if (is.null(names(kwargs)) || any(!nzchar(names(kwargs)))) {
      stop("TypeError: update() keywords must be named", call. = FALSE)
    }
    .rdict_update_from(d, kwargs)
  }
  invisible(d)
}

#' Create a dict from keys, all sharing one value (Python's fromkeys)
#'
#' @details
#' Like Python's `dict.fromkeys(keys, v)`, this **constructs a new**
#' dict; it never mutates an existing one. `d$fromkeys(keys)` is
#' the same construction spelled as a method: it ignores `d`
#' entirely and returns a fresh `RDict` -- `d` itself is unchanged.
#'
#' @param keys A vector, list, or \code{RDict} (whose keys are used).
#' @param value The value shared by every key.
#' @return A new \code{RDict}.
#' @export
rdict_fromkeys <- function(keys, value = NULL) {
  d <- .new_RDict()
  if (is_RDict(keys)) keys <- .rdict_keys_list(keys)
  if (is.atomic(keys) && !is.list(keys)) keys <- as.list(keys)
  if (!is.list(keys)) {
    stop("TypeError: fromkeys() argument must be iterable", call. = FALSE)
  }
  for (k in keys) .rdict_set(d, k, value)
  d
}

#' Merge two dicts without mutating either (Python's d1 | d2)
#'
#' @param d1,d2 \code{RDict}s (or mappings accepted by update()).
#' @return A new \code{RDict}; keys in \code{d2} win on collision.
#' @export
rdict_merge <- function(d1, d2) {
  out <- rdict_copy(d1)
  .rdict_update_from(out, d2)
  out
}

# --- method table: d$get(...), d$keys(), ... -----------------------------
# Looked up by $.RDict in a hashed env: method dispatch is O(1) too.

.rdict_methods <- new.env(hash = TRUE, parent = emptyenv())
assign("get", function(d, key, default = NULL) rdict_get(d, key, default),
       envir = .rdict_methods)
assign("set", function(d, key, value) rdict_set(d, key, value),
       envir = .rdict_methods)
assign("contains", function(d, key) rdict_contains(d, key),
       envir = .rdict_methods)
assign("has_key", function(d, key) rdict_contains(d, key),
       envir = .rdict_methods)
assign("keys", function(d) rdict_keys(d), envir = .rdict_methods)
assign("values", function(d) rdict_values(d), envir = .rdict_methods)
assign("items", function(d) rdict_items(d), envir = .rdict_methods)
assign("copy", function(d) rdict_copy(d), envir = .rdict_methods)
assign("clear", function(d) rdict_clear(d), envir = .rdict_methods)
assign("pop", function(d, key, default = .MISSING) rdict_pop(d, key, default),
       envir = .rdict_methods)
assign("popitem", function(d) rdict_popitem(d), envir = .rdict_methods)
assign("setdefault", function(d, key, default = NULL) rdict_setdefault(d, key, default),
       envir = .rdict_methods)
assign("update", function(d, other = NULL, ...) rdict_update(d, other, ...),
       envir = .rdict_methods)
assign("merge", function(d, other) rdict_merge(d, other),
       envir = .rdict_methods)
# fromkeys is a class method in Python: d$fromkeys(keys) ignores d
# and returns a NEW dict; it never mutates d (see rdict_fromkeys).
assign("fromkeys", function(d, keys, value = NULL) rdict_fromkeys(keys, value),
       envir = .rdict_methods)
# rdict_apply: apply FUN over the dict and keep the dict (see R/apply.R).
assign("dapply", function(d, FUN, ..., over = c("values", "keys", "items")) {
  rdict_apply(d, FUN, ..., over = over)
}, envir = .rdict_methods)
assign("apply", function(d, FUN, ..., over = c("values", "keys", "items")) {
  rdict_apply(d, FUN, ..., over = over)
}, envir = .rdict_methods)
