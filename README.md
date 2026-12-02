# RDict — a Python-style dict for R

[![R-CMD-check](https://github.com/vloeibaarglas/RDict/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/vloeibaarglas/RDict/actions/workflows/R-CMD-check.yaml)
[![R](https://img.shields.io/github/languages/top/vloeibaarglas/RDict)](https://github.com/vloeibaarglas/RDict)
[![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](https://opensource.org/licenses/MIT)
[![R](https://img.shields.io/badge/R-%3E%3D%204.0.0-blue.svg)](https://www.r-project.org/)
[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html)
[![Last commit](https://img.shields.io/github/last-commit/vloeibaarglas/RDict)](https://github.com/vloeibaarglas/RDict/commits/main)

> **Warning: this package is in development. The API is not final
> and may break at any time.**

## What is this package

A mutable, insertion-ordered dictionary for R whose lookup is O(1).
The API mirrors Python's `dict` — `get()`, `setdefault()`, `pop()`,
`popitem()`, `update()`, `keys()`, `values()`, `items()`, `clear()`,
`copy()`, `fromkeys()`, equality, merging with `|`, and `KeyError`
on a missing key — with no dependencies beyond base R and `utils`
(for the `str()` generic).

## Design

- **Hash table only.** Storage is `new.env(hash = TRUE)`: lookup,
  insert, delete and `length()` are O(1).
- **Order is a linked list.** Nodes are threaded through the hash
  table, so inserts and deletes stay O(1) and order is insertion
  order. Updating a key keeps its place; deleting then re-adding
  moves it to the end.
- **Keys.** `1L`, `1.0` and `TRUE` are one key; `NULL` is one key;
  a list / vector is a tuple key. `NA` equals `NA` in its family,
  `NaN` is its own key, `-0.0` → `0.0`. Attributes on a key are
  ignored. Functions, environments, dicts and data frames are
  unhashable.
- **References.** `d2 <- d` aliases; `d$copy()` is independent;
  `clear()` is O(1).

### Complexity

| Operation | Cost |
|---|---|
| get / contains / set existing / delete / pop / popitem / length / clear | O(1) |
| set new key | O(1) |
| keys / values / items / copy / update / `==` | O(n) total, O(1) per element |

## Getting started

```r
install.packages("pak")                 # once
pak::pkg_install("vloeibaarglas/RDict")
library(RDict)

d <- RDict(a = 1, b = 2)
d[["a"]]       # 1
d$get("zz", 0) # 0, nothing inserted
d["c"] <- 3
d$keys()       # list("a", "b", "c"), insertion order
d$pop("b")     # 2
d              # {'a': 1.0, 'c': 3.0}
```

`RDict(a = 1, b = 2)` stores R doubles, so `d$pop("b")` returns the
double `2` (R prints `2`). Only the dict's printed form uses Python
repr, where doubles show `.0`.

## API mapping

Every operation exists as a standalone `rdict_*()` function and
as a `d$` method; the two are the same function. Use the standalone
form for dynamic names — `d$get` is the method, `d[["get"]]` is a
stored key literally named `"get"`.

### Constructors and helpers

| Function | `$` method | What it does | Python |
|---|---|---|---|
| `RDict(...)` | — | New dict, from kwargs, a list, pairs, or another dict | `dict(...)` |
| `rdict(...)` | — | Alias for `RDict()` | `dict(...)` |
| `is_RDict(x)` | — | `TRUE` iff `x` is a `RDict` | `isinstance(x, dict)` |
| `py_repr(x)` | — | Python-style repr of a value | `repr(x)` |

`dict()` is deliberately not exported (a common variable name);
opt in with `dict <- RDict` in your own script.

### Core operations

| Function | `$` method | What it does | Python |
|---|---|---|---|
| `rdict_get(d, k, default)` | `d$get(k, default)` | Value, or default without inserting | `d.get(k, default)` |
| `rdict_set(d, k, v)` | `d$set(k, v)` | Set (existing keys keep position) | `d[k] = v` |
| `rdict_contains(d, k)` | `d$contains(k)` / `d$has_key(k)` | Key present? | `k in d` |
| `rdict_keys(d)` | `d$keys()` | Keys, insertion order | `d.keys()` |
| `rdict_values(d)` | `d$values()` | Values, insertion order | `d.values()` |
| `rdict_items(d)` | `d$items()` | `list(key, value)` pairs, in order | `d.items()` |
| `rdict_pop(d, k, default)` | `d$pop(k, default)` | Remove and return a value | `d.pop(k)` |
| `rdict_popitem(d)` | `d$popitem()` | Remove and return the last pair (LIFO) | `d.popitem()` |
| `rdict_setdefault(d, k, v)` | `d$setdefault(k, v)` | Insert `v` only if `k` is absent; return the value | `d.setdefault(k, v)` |
| `rdict_update(d, other, ...)` | `d$update(other, ...)` | Merge another dict / list / kwargs into `d` | `d.update(...)` |
| `rdict_copy(d)` | `d$copy()` | Shallow independent copy | `d.copy()` |
| `rdict_clear(d)` | `d$clear()` | Empty the dict, O(1) | `d.clear()` |
| `rdict_merge(d1, d2)` | `d$merge(d2)` | New merged dict, right wins, neither mutated | `d1 \| d2` |
| `rdict_fromkeys(keys, v)` | `d$fromkeys(keys, v)` | New dict from keys, all sharing `v`; never mutates | `dict.fromkeys(keys, v)` |

### Apply, indexing and operators

| Function | Spelling | What it does |
|---|---|---|
| `rdict_apply(d, FUN, over)` | `dapply(d, FUN, over)`, `d$dapply(...)`, `d$apply(...)` | New dict, same keys and order; `over = "values"` (default), `"keys"`, or `"items"` |
| `lapply(d, FUN)` etc. | — | Works via `as.list()`; returns a plain list / vector, values only, not a dict |
| `d[[k]]`, `d[[k]] <- v` | — | Value access / set; missing key raises `KeyError` |
| `d[k]`, `d[k] <- v` | — | One key: the value; several keys: a new `RDict` subset |
| `d$k`, `d$k <- v` | — | Method if `k` is a method name, else a string key |
| `length(d)`, `names(d)` | — | Stored count (O(1)); keys as character (non-strings via Python repr) |
| `as.list(d)` | — | Values in order; named iff every key is a string |
| `print(d)`, `str(d)` | — | Python-style dict; one-line summary |
| `d1 == d2`, `d1 != d2` | — | Same pairs, any order; `FALSE`/`TRUE` (not an error) vs a non-`RDict` |
| `d1 \| d2` | — | Same as `rdict_merge`; parenthesise — `\|` binds looser than `==` |

## Development

Usethis + roxygen2 workflow: docs and `NAMESPACE` are generated
from roxygen comments in `R/`, never edited by hand.

```r
roxygen2::roxygenise()   # regenerate man/ and NAMESPACE
testthat::test_local()   # 223 checks
```

No runtime dependencies beyond base R (R ≥ 4.0) and `utils` (for
`str()`). `testthat (>= 3.0.0)` is suggested, tests only. Verified
against GNU R 4.6.2; `R CMD check --as-cran`: 0 errors, 0 warnings.

## License

MIT — see [LICENSE.md](LICENSE.md). Copyright (c) 2026 vloeibaarglas.
