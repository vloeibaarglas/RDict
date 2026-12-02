# RDict 0.1.0

* Initial release.
* A mutable, insertion-ordered dictionary backed by a hashed R
  environment (`new.env(hash = TRUE)`) plus a doubly-linked list
  threaded through it: lookup, insert, delete and `popitem()` are
  O(1); `length()` is O(1); iteration is O(n) total.
* Python `dict` API: `get()`, `setdefault()`, `pop()`, `popitem()`,
  `update()`, `keys()`, `values()`, `items()`, `clear()`, `copy()`,
  `fromkeys()`, equality ignoring order, merging with `|`, and
  `KeyError` on a missing key.
* Keys follow Python's hash/equality rules: `1L`, `1.0` and `TRUE`
  are one key, `"1"` is a different key, `NULL` is `None`, and a
  list / vector is a tuple key.
* `rdict_apply()` (short alias `dapply()`) applies a function over a
  dict and returns a dict; `lapply()` / `sapply()` / `vapply()` also
  work via `as.list()`, returning a plain list / vector.
* `dict()` is deliberately not exported (`RDict()` / `rdict()` are
  the constructors); `NA` / `NaN` / `-0.0` key rules and attribute
  handling are decided explicitly and documented; `str()` has a
  one-line method; `|` / `==` handle non-`RDict` operands cleanly.
* Standalone helpers are named `rdict_*()` throughout, including
  `rdict_apply()` and `rdict_has_key()`; the `$` method table is
  the same API, and `rdict_fromkeys()` / `d$fromkeys()` construct a
  new dict and never mutate.
