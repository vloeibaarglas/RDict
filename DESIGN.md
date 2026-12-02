# RDict design

This is the detailed design behind the short version in `README.md`.
The README states the principles; this file states the exact rules.

## Storage

- The dict is an R environment with one private binding, `.state`,
  holding `$table`, `$head`, `$tail` and `$n`.
- `$table` is `new.env(hash = TRUE)` — the hash table is the only
  lookup path. `get`, set-on-existing-key, `contains`, `delete` and
  `pop` are one environment lookup: O(1), independent of dict size.
- `length(d)` reads the stored counter `$n`: O(1), never `ls()`.
- `clear()` is O(1): it installs a fresh table.
- `RDict(..., .size = 29L)` takes an initial hash-table size. It is
  only a starting size, never a capacity limit; the table grows as
  needed.

## Order

- Insertion order is kept by a doubly-linked list threaded through
  the hash table. Each node is an environment with `key_box`,
  `value_box`, `prev` and `nxt` (the field is `nxt` because `next`
  is a reserved word in R).
- Insert appends at the tail, delete unlinks, `popitem()` removes
  the tail: all O(1).
- Updating an existing key keeps its position; deleting then
  re-adding a key moves it to the end.
- `keys()`, `values()` and `items()` walk the list, so they are
  O(n) total, O(1) per element, in insertion order.

## Keys

A key must be hashable, and two keys are the same key iff they are
equal *and* hash equal, as in Python. R environments only accept
string names, so every admissible key is mapped to one canonical
encoded string used as the name in the hash table. The encoding is
injective within the equivalence Python defines, and O(len(key)) —
O(1) for a scalar — never O(n) in the size of the dict. It never
scans the dict, calls `match()`, `ls()`, or `%in%` on the stored keys.

- `1L`, `1.0` and `TRUE` are the same key (as `hash(1) ==
  hash(1.0) == hash(True)` in Python). The first-inserted spelling
  is kept, exactly as in Python: `RDict(TRUE = "a")` then `d[1] <-
  "b"` keeps the key `TRUE`. `"1"` is a different key from `1`.
- `NULL` is Python's `None`: one key.
- A list, or an atomic vector of length 0 or > 1, is Python's
  tuple: the key is the tuple of its elements, checked recursively
  for hashability at every depth. R has no tuple type, so a list
  is its stand-in — the one deliberate R mapping. A length-1
  atomic vector is a scalar key, not a tuple.
- `NA` equals `NA` as a key within its typed family: numeric `NA`
  (`NA_integer_` and `NA_real_` are one key, like `1L` and `1.0`),
  and character, logical and complex `NA`s are each distinct keys.
  `NaN` is its own key, distinct from `NA`, and findable again —
  Python has no `NA`, so this is an explicit R decision; a `NaN`
  key that could never be found again would be useless.
- `-0.0` normalises to `0.0` (same key, as in Python:
  `hash(-0.0) == hash(0.0)`), including the real and imaginary
  parts of a complex key.
- Strings are hex-encoded from their UTF-8 bytes, independent of
  R's per-string encoding mark (UTF-8 vs latin1 vs "bytes") —
  except pure-ASCII strings, which take a fast path: ASCII bytes
  are identical in every encoding, so the string is used verbatim
  (normalised to UTF-8, own `"a:"` prefix, `\x1f` excluded because
  it is the tuple-part separator). Numbers are encoded with
  `sprintf("%.17g", x)`, which round-trips a double (integers
  bypass `sprintf`: `as.character` on an integer is exact).
  `Inf` / `-Inf` have their own encodings.
- Attributes do not affect key equality. Names, class (Date,
  POSIXct, …), `dim` and any other attribute on a key are stripped
  before encoding: `c(a = 1)` is the key `1`, and a Date is the key
  of its underlying day number. Only the value matters (and, for a
  tuple, the values of its elements). A factor key is converted to
  character first.
- Anything else — a function, an environment / `RDict`, a data
  frame, or a list containing one of those — is unhashable and
  raises `TypeError`, as in Python.

## Values

- Values need not be hashable: any R object can be a value,
  including `NULL` and unhashable objects.
- Keys and values are boxed in `list(...)` inside nodes, so `NULL`
  keys and `NULL` values survive — a plain `out[[i]] <- NULL`
  would delete a list element, so `keys()` / `values()` build their
  results with single-bracket assignment.

## References

- Assignment aliases, as in Python: `d2 <- d` makes `d2` the same
  dict, and a mutation through either name is visible through the
  other.
- `d$copy()` is a shallow independent copy: the new dict has its
  own table and list, but the values themselves are shared.
- `rdict_fromkeys(keys, value)` constructs a new dict and never
  mutates; `d$fromkeys()` ignores `d` entirely (Python classmethod
  semantics).

## Methods and dispatch

- Every operation exists as a standalone `rdict_*()` function and
  as a `d$` method; the methods are thin wrappers in one hashed
  method table (`.rdict_methods`) calling the same function, not a
  separate implementation.
- `d$get` returns the method; `d[["get"]]` returns a stored key
  literally named `"get"`.
- `dict()` is deliberately not exported: it is a common variable
  name in R scripts and other packages. Opt in with
  `dict <- RDict` in your own script.
- S3 methods: `print`, `length`, `names`, `as.list`, `str`, `[[`,
  `[[<-`, `[`, `[<-`, `$`, `$<-`, `Ops`. `[` / `[<-` signatures
  match the generics exactly; a second index raises `TypeError`.
- `Ops` guards both operands: `==` / `!=` against a non-`RDict`
  return `FALSE` / `TRUE` instead of erroring, and `|` with a
  non-`RDict` raises a clear `TypeError`. `d1 | d2` returns a new
  dict, right wins, and mutates neither.
- `lapply` / `sapply` / `vapply` work as-is through
  `as.list.RDict`: they iterate values only, in insertion order,
  and do not mutate the dict. Only their output loses dict-ness —
  that is what `rdict_apply` is for. It returns a new `RDict`,
  same keys and order, input never mutated; `over = "values"`
  (default), `"keys"`, or `"items"`. With `over = "keys"`, duplicate
  new keys keep the first position and the last value. `FUN`
  errors are wrapped naming the key via `py_repr`.

## Errors

- Missing key: class `KeyError`, message `KeyError: 'a'`.
- Unhashable key, bad index, `|` with a non-dict: class
  `TypeError`, with a message naming the offending type.

## Complexity

| Operation | Cost |
|---|---|
| get / contains / set existing / delete / pop / popitem / length / clear | O(1) |
| set new key | O(1) |
| keys / values / items / copy / update / `==` | O(n) total, O(1) per element |

O(n) only where the output is O(n).

## Verification

- testthat edition 3: 223 checks (`tests/testthat/`).
- `R CMD check --as-cran --no-manual`: 0 errors, 0 warnings
  (NOTEs: New submission; README cannot be checked without pandoc;
  MIT is a template license, so R notes that it wants
  `MIT + file LICENSE`).
