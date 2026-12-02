# Key encoding ------------------------------------------------------------
#
# Python rule: a key must be hashable, and two keys are the same key iff
# they are equal *and* hash equal.  R environments only accept string
# names, so every admissible R key is mapped to one canonical string
# (the "encoded key") that is used as the name in the hash table.
#
# The encoding is injective *within* the equivalence Python defines,
# and it is O(len(key)) -- O(1) for a scalar -- never O(n) in the size
# of the dict.  In particular it never scans the dict, calls match(),
# ls(), or '%in%' on the stored keys.
#
# Equivalence, following Python:
#   * 1L, 1.0 and TRUE are the SAME key (hash(1) == hash(1.0) == hash(True)).
#     The first-inserted spelling is kept, exactly as in Python:
#     d <- RDict(TRUE = "a"); d[1] <- "b"  keeps the key TRUE.
#   * "1" is a DIFFERENT key from 1.
#   * NULL is Python's None: one key, spelled None.
#   * A list / an atomic vector of length > 1 is Python's tuple: the
#     key is the tuple of its (hashable, scalar) elements, recursively.
#     A list is unhashable in Python, so this is the one deliberate
#     R mapping: R has no tuple type, a list is its stand-in.
#   * NA / NaN: Python has no NA, so this is an explicit R decision.
#     NA equals NA as a key (same typed family): a numeric NA
#     (NA_integer_ and NA_real_ are the same key, like 1L and 1.0)
#     is findable again, and so are NA_character_, NA (logical) and
#     NA_complex_ -- each typed family is a distinct key, so a
#     numeric NA is NOT the same key as a character NA.  NaN is its
#     own key, distinct from NA: NaN != NaN in Python, but a NaN key
#     that could never be found again would be useless in R, so
#     here NaN is findable again, like NA.  -0.0 normalises to 0.0
#     (same key, as in Python: hash(-0.0) == hash(0.0)), and the
#     same normalisation applies to the real / imaginary parts of a
#     complex key.
#   * Attributes do NOT affect key equality.  Names, class (Date,
#     POSIXct, ...), dim and any other attribute on a key are
#     stripped before encoding: c(a = 1) is the key 1, and a Date
#     is the key of its underlying day number.  Only the value
#     (and, for a tuple, the values of its elements) matters.
#   * Anything else -- a function, an environment / RDict, a data
#     frame, a list containing one of those -- is unhashable and raises
#     a TypeError, as in Python.  Tuple keys are checked recursively:
#     every element, at every depth, must itself be hashable.
#
# Strings are hex-encoded from their UTF-8 bytes, unless they are
# pure ASCII (see the fast path in .encode_scalar).  Hex makes the
# encoding independent of R's per-string encoding mark (UTF-8 vs
# latin1 vs "bytes"), which is exactly the mark that makes
# duplicated()/match() miss in R's own string hash (see the R
# Lean-verify work: a bytes-marked string takes a different hash path).
# Two strings that are equal as text encode to the same bytes; two
# strings that differ in any byte encode differently.  ASCII needs no
# hex: its bytes are identical in every encoding, so the fast path
# uses the string verbatim (with its own "a:" prefix, so it can never
# collide with the hex "s:" encodings or with "s:NA").

.hex_of_utf8 <- function(x) {
  raw <- charToRaw(enc2utf8(x))
  if (length(raw) == 0L) return("")
  paste(sprintf("%02x", as.integer(raw)), collapse = "")
}

.num_encode <- function(x) {
  # x: a single finite/non-finite double (already normalised to double).
  # is.na(NaN) is TRUE in R, so test NaN first or NaN collapses to NA.
  # Kept as a helper for the double branch of .encode_scalar; the
  # integer branch below bypasses it (as.character on an integer is
  # exact and C-level, no sprintf needed).
  if (is.nan(x)) return("num:NaN")
  if (is.na(x)) return("num:NA")
  if (is.infinite(x)) return(if (x > 0) "num:Inf" else "num:-Inf")
  if (x == 0) return("num:0") # -0.0 == 0.0 in Python, same hash
  paste0("num:", sprintf("%.17g", x)) # %.17g round-trips a double
}

# Encode one scalar hashable.  Returns the encoded key, or stops.
.encode_scalar <- function(key) {
  if (is.null(key)) return("none:")
  if (is.factor(key)) key <- as.character(key)
  # Attributes never affect key equality: strip them (names, class,
  # dim, ...). A Date / POSIXct key is its underlying number.
  if (is.atomic(key)) attributes(key) <- NULL
  if (length(key) != 1L) {
    stop("TypeError: unhashable type: key must be a scalar (or a tuple, see ?RDict)",
         call. = FALSE)
  }
  if (is.character(key)) {
    if (is.na(key)) return("s:NA")
    # Fast path: a pure-ASCII string is encoding-invariant — its bytes
    # are identical in UTF-8, latin1 and native encodings — so it can
    # be used verbatim (normalised to UTF-8 first, so both set and get
    # take the same path whatever mark the caller passed). The "a:"
    # prefix keeps it distinct from the hex path ("s:") and from the
    # "s:NA" encoding of NA_character_. The \x1f byte is excluded
    # because it is the tuple-part separator (see .encode_key): a
    # fast-path part containing it could make two different tuples
    # encode identically. Anything non-ASCII, or containing \x1f,
    # takes the hex path, which canonicalises the encoding mark.
    u <- enc2utf8(key)
    raw <- charToRaw(u)
    # NB: max() does not accept raw vectors in R; compare as integers
    # (one C-level call) instead.
    if (length(raw) == 0L ||
        (all(as.integer(raw) < 128L) && !any(raw == as.raw(0x1f)))) {
      return(paste0("a:", u))
    }
    return(paste0("s:", .hex_of_utf8(key)))
  }
  if (is.logical(key)) {
    if (is.na(key)) return("l:NA")
    return(if (key) "num:1" else "num:0") # True == 1, False == 0
  }
  # Integers bypass sprintf: as.character on an integer is exact and
  # C-level (and paste0("num:", NA_integer_) is "num:NA", as before).
  if (is.integer(key)) return(paste0("num:", key))
  if (is.double(key)) return(.num_encode(key))
  if (is.complex(key)) {
    re <- Re(key); im <- Im(key)
    if (is.nan(re) || is.nan(im)) return("c:NaN")
    if (is.na(re) || is.na(im)) return("c:NA")
    if (re == 0) re <- 0 # normalise -0
    if (im == 0) im <- 0
    return(paste0("c:", sprintf("%.17g", re), ":", sprintf("%.17g", im)))
  }
  if (is.raw(key)) {
    return(paste0("raw:", paste(sprintf("%02x", as.integer(key)), collapse = "")))
  }
  stop(sprintf("TypeError: unhashable type: '%s'", class(key)[1L]), call. = FALSE)
}

# Encode any admissible key.  Lists / vectors of length != 1 are tuples.
.encode_key <- function(key) {
  if (is.null(key)) return("none:")
  if (is.data.frame(key)) {
    stop("TypeError: unhashable type: 'data.frame'", call. = FALSE)
  }
  if (is.factor(key)) key <- as.character(key)
  # Attributes never affect key equality (see above): strip them from
  # an atomic tuple key, and ignore a list's names (position only).
  if (is.atomic(key)) attributes(key) <- NULL
  # A tuple: a list, or an atomic vector with length 0 or > 1.
  # (length-1 atomic vectors fall through to the scalar case.)
  if (is.list(key) || (is.atomic(key) && length(key) != 1L)) {
    if (length(key) == 0L) return("tuple:0:")
    parts <- vector("character", length(key))
    for (i in seq_along(key)) {
      # as.list() on an atomic vector gives scalar elements; on a list
      # it gives the elements themselves (which may be nested tuples).
      elt <- if (is.list(key)) key[[i]] else as.list(key)[[i]]
      parts[i] <- .encode_key(elt) # recursion: nested tuples allowed
    }
    return(paste0("tuple:", length(key), ":", paste(parts, collapse = "\x1f")))
  }
  .encode_scalar(key)
}

# Is this object usable as a key at all?  Used only for a clear error
# message before encoding; .encode_key() itself is the authority.
.is_hashable_key <- function(key) {
  ok <- tryCatch({ .encode_key(key); TRUE },
                 error = function(e) FALSE)
  ok
}
