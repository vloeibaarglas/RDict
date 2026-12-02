# Python-style repr -----------------------------------------------------
#
# py_repr() renders a value the way Python's repr() would, for the
# types a dict most often holds.  R-only values keep an R spelling
# (NA stays NA, not Python's nan/None) rather than being silently
# re-interpreted.  Used by print.RDict and by KeyError messages.

.py_escape_str <- function(x) {
  x <- gsub("\\", "\\\\", x, fixed = TRUE)
  x <- gsub("'", "\\'", x, fixed = TRUE)
  x <- gsub("\n", "\\n", x, fixed = TRUE)
  x <- gsub("\t", "\\t", x, fixed = TRUE)
  x <- gsub("\r", "\\r", x, fixed = TRUE)
  x
}

.py_repr_scalar <- function(x) {
  if (is.null(x)) return("None")
  if (is.character(x)) {
    if (is.na(x)) return("NA")
    return(paste0("'", .py_escape_str(x), "'"))
  }
  if (is.logical(x)) {
    if (is.na(x)) return("NA")
    return(if (x) "True" else "False")
  }
  if (is.integer(x)) {
    if (is.na(x)) return("NA")
    return(as.character(x))
  }
  if (is.double(x)) {
    # is.na(NaN) is TRUE in R, so test NaN first (as in .encode_key).
    if (is.nan(x)) return("nan")
    if (is.na(x)) return("NA")
    if (is.infinite(x)) return(if (x > 0) "inf" else "-inf")
    if (x == trunc(x) && abs(x) < 1e15) return(paste0(format(x, scientific = FALSE, trim = TRUE), ".0"))
    return(as.character(x))
  }
  if (is.complex(x)) {
    if (is.na(x)) return("NA")
    return(paste0("(", as.character(x), ")"))
  }
  if (is.raw(x)) return(paste0("b'", paste(sprintf("%02x", as.integer(x)), collapse = ""), "'"))
  if (is.factor(x)) return(.py_repr_scalar(as.character(x)))
  # Fallback: R's deparse, which is at least unambiguous.
  paste(deparse(x, width.cutoff = 500L), collapse = "")
}

#' Python-style repr of a value
#'
#' @param x Any R object.
#' @param ... Ignored; present for future extension.
#' @return A single character string.
#' @examples
#' py_repr("a")
#' py_repr(list(1L, "x"))
#' @export
py_repr <- function(x, ...) {
  .py_repr(x)
}

.py_repr <- function(x, is_tuple = FALSE) {
  if (is_RDict(x)) {
    if (length(x) == 0L) return("{}")
    parts <- character(length(x))
    i <- 0L
    .walk(x, function(k, v) {
      i <<- i + 1L
      parts[i] <<- paste0(.py_repr(k, is_tuple = is.list(k)), ": ", .py_repr(v))
    })
    return(paste0("{", paste(parts, collapse = ", "), "}"))
  }
  if (is.null(x)) return("None")
  if (is.list(x)) {
    if (length(x) == 0L) return(if (is_tuple) "()" else "[]")
    parts <- vapply(x, function(elt) .py_repr(elt), character(1L))
    if (!is.null(names(x)) && any(nzchar(names(x)))) {
      # A named list is dict-like in R; render it as a dict.
      keys <- ifelse(nzchar(names(x)), paste0("'", names(x), "'"), "''")
      parts <- paste0(keys, ": ", parts)
      return(paste0("{", paste(parts, collapse = ", "), "}"))
    }
    if (is_tuple) {
      if (length(x) == 1L) return(paste0("(", parts, ",)"))
      return(paste0("(", paste(parts, collapse = ", "), ")"))
    }
    return(paste0("[", paste(parts, collapse = ", "), "]"))
  }
  if (is.atomic(x) && length(x) != 1L) {
    if (length(x) == 0L) return(if (is_tuple) "()" else "[]")
    parts <- vapply(as.list(x), .py_repr_scalar, character(1L))
    if (is_tuple) {
      if (length(x) == 1L) return(paste0("(", parts, ",)"))
      return(paste0("(", paste(parts, collapse = ", "), ")"))
    }
    return(paste0("[", paste(parts, collapse = ", "), "]"))
  }
  .py_repr_scalar(x)
}
