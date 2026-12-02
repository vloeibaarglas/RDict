# rdict_apply: apply a function over a dict and keep the dict -------
#
# lapply() / sapply() do not retain the input class: they go through
# as.list() and return a plain list / vector. rdict_apply() is the
# dict version: it returns a new RDict, same keys, same insertion
# order, transformed values (or keys). It never mutates the input.
# Naming: standalone helpers are rdict_* across the board;
# `dapply()` is the short alias for this one function.

#' Apply a function over a dict, returning a dict
#'
#' @description
#' `rdict_apply()` is the dict analogue of `lapply()`: it walks the
#' dict once, in insertion order, applies `FUN`, and returns a new
#' `RDict`. Unlike `lapply()` / `sapply()`, the result keeps the dict
#' structure -- same keys, same order, still an `RDict`.
#'
#' @param d An `RDict`.
#' @param FUN A function. What it receives depends on `over`:
#'   * `"values"` (default): `FUN(value, ...)`; the return value
#'     becomes the new value for the same key.
#'   * `"keys"`: `FUN(key, ...)`; the return value becomes the new
#'     key for the same value. The new key must be hashable (see
#'     [RDict()]); a duplicate new key keeps the position of its
#'     first occurrence and the value of its last, as in a Python
#'     dict comprehension.
#'   * `"items"`: `FUN(key, value, ...)`; the return value becomes
#'     the new value for the same key.
#' @param ... Extra arguments passed to `FUN`.
#' @param over What to apply `FUN` over: `"values"`, `"keys"`, or
#'   `"items"`.
#' @return A new `RDict`. The input `d` is not modified.
#' @examples
#' d <- RDict(a = 1, b = 2)
#' rdict_apply(d, function(v) v * 10)
#' rdict_apply(d, toupper, over = "keys")
#' rdict_apply(d, function(k, v) paste0(k, "=", v), over = "items")
#' @export
rdict_apply <- function(d, FUN, ..., over = c("values", "keys", "items")) {
  if (!is_RDict(d)) {
    stop("TypeError: rdict_apply() requires an RDict", call. = FALSE)
  }
  if (!is.function(FUN)) {
    stop("TypeError: FUN must be a function", call. = FALSE)
  }
  over <- match.arg(over)
  out <- .new_RDict(size = max(29L, .state(d)$n))
  .walk(d, function(k, v) {
    new_value <- if (over == "keys") {
      v
    } else if (over == "items") {
      tryCatch(
        FUN(k, v, ...),
        error = function(e) {
          stop(sprintf("Error in FUN for key %s: %s",
                       .py_repr(k), conditionMessage(e)),
               call. = FALSE)
        }
      )
    } else {
      tryCatch(
        FUN(v, ...),
        error = function(e) {
          stop(sprintf("Error in FUN for key %s: %s",
                       .py_repr(k), conditionMessage(e)),
               call. = FALSE)
        }
      )
    }
    if (over == "keys") {
      new_key <- tryCatch(
        FUN(k, ...),
        error = function(e) {
          stop(sprintf("Error in FUN for key %s: %s",
                       .py_repr(k), conditionMessage(e)),
               call. = FALSE)
        }
      )
      .rdict_set(out, new_key, v)
    } else {
      .rdict_set(out, k, new_value)
    }
  })
  out
}

#' @rdname rdict_apply
#' @export
dapply <- rdict_apply
