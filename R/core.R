# Core storage ------------------------------------------------------------
#
# A RDict is an environment (class "RDict") holding exactly one
# binding, ".state".  Everything else lives in that private state env,
# so user code can never collide with internals by choosing a key, and
# no method ever has to scan the dict's own bindings.
#
# state:
#   $table  a hashed environment, new.env(hash = TRUE): the hash table.
#           encoded key  ->  node environment.  Lookup is env lookup:
#           O(1) average, O(1) amortised, independent of dict size.
#   $head   encoded key of the first-inserted live node, "" if empty.
#   $tail   encoded key of the last-inserted live node, "" if empty.
#   $n      integer count of live nodes.  length(d) reads this field:
#           O(1).  It never calls ls() / length(ls(table)), which
#           would be O(n) on every length() call.
#
# A node is a small plain environment:
#   $key_box    list(key)         -- a 1-element list, so a NULL key
#                                   (None) or a NULL value survives:
#                                   assigning NULL to an env binding
#                                   would delete the binding.
#   $value_box  list(value)       -- same reason.
#   $prev       encoded key of the previous node, "" if none.
#   $nxt        encoded key of the next node, "" if none.
#
# The nodes form a doubly-linked list in insertion order, threaded
# through the hash table -- the same shape as CPython's dict
# (compact insertion-ordered entries + hash index) and as a
# LinkedHashMap.  Consequences, all by construction:
#   * lookup / insert of an existing key / contains : O(1), hash only.
#   * insert of a new key                         : O(1), append at tail.
#   * delete / pop / popitem (tail)               : O(1), unlink only.
#     No step scans, filters, or rebuilds an order vector, so there
#     is no hidden O(n) in any of those operations.
#   * keys() / values() / items() / copy() / ==  : O(n) total, O(1)
#     per element, by walking the list once.  O(n) is unavoidable
#     there -- the output itself has n elements.
#   * clear()                                     : O(1) to reset
#     (a fresh table is installed; the old one is garbage-collected).
#
# Reference semantics, as in Python: a RDict is an environment, so
# `d2 <- d` aliases the same dict -- mutating d2 mutates d.  Use
# copy() for a (shallow) independent dict, as in Python.

.MISSING <- structure(list(), class = "RDictMissing") # sentinel: no default given
.EMPTY_LINK <- "" # sentinel: no prev / next node

.state <- function(d) {
  get(".state", envir = d, inherits = FALSE)
}

.table <- function(d) .state(d)$table

.new_RDict <- function(size = 29L) {
  if (!is.numeric(size) || length(size) != 1L || is.na(size) || size < 1) {
    stop("TypeError: size must be a positive integer", call. = FALSE)
  }
  d <- new.env(hash = FALSE, parent = emptyenv())
  class(d) <- "RDict"
  state <- new.env(hash = FALSE, parent = emptyenv())
  state$table <- new.env(hash = TRUE, parent = emptyenv(), size = as.integer(size))
  state$head <- .EMPTY_LINK
  state$tail <- .EMPTY_LINK
  state$n <- 0L
  assign(".state", state, envir = d)
  d
}

# Node helpers.  A node is never exposed to the user.
.node_new <- function(key, value, prev = .EMPTY_LINK, nxt = .EMPTY_LINK) {
  node <- new.env(hash = FALSE, parent = emptyenv())
  node$key_box <- list(key) # list(NULL) has length 1: None survives
  node$value_box <- list(value)
  node$prev <- prev
  node$nxt <- nxt
  node
}
.node_key <- function(node) node$key_box[[1L]]
.node_value <- function(node) node$value_box[[1L]]

# O(1) hash lookup.  Returns the node env, or NULL if absent.
# This is the ONLY lookup path: every get / contains / set / delete
# goes through here, and it never touches any other node.
# [[ on an environment returns NULL for a missing name, so one
# subscript replaces the old exists() + get() pair (measured: the
# pair cost ~5.6us per lookup, most of it the two R calls, not the
# hash).  Stored nodes are environments, never NULL, so NULL can
# only mean "absent".
.lookup_node <- function(d, ekey) {
  .table(d)[[ekey]]
}

# Insert a brand-new node at the tail.  Caller guarantees ekey is absent.
# O(1): three env assignments and two link writes, no scan.
.link_append <- function(d, ekey, node) {
  state <- .state(d)
  assign(ekey, node, envir = state$table)
  if (state$tail == .EMPTY_LINK) {
    state$head <- ekey
    state$tail <- ekey
  } else {
    tail_node <- get(state$tail, envir = state$table, inherits = FALSE)
    tail_node$nxt <- ekey
    node$prev <- state$tail
    state$tail <- ekey
  }
  state$n <- state$n + 1L
  invisible(d)
}

# Unlink a live node and remove it from the table.  O(1).
.unlink_node <- function(d, ekey, node) {
  state <- .state(d)
  prev <- node$prev
  nxt <- node$nxt
  if (prev != .EMPTY_LINK) {
    # Bind the neighbour to a name first: R cannot assign through
    # get(...)$nxt <- ... (no `get<-`), but a node is an environment,
    # so writing through the bound name mutates it in place, O(1).
    prev_node <- get(prev, envir = state$table, inherits = FALSE)
    prev_node$nxt <- nxt
  } else {
    state$head <- nxt
  }
  if (nxt != .EMPTY_LINK) {
    next_node <- get(nxt, envir = state$table, inherits = FALSE)
    next_node$prev <- prev
  } else {
    state$tail <- prev
  }
  rm(list = ekey, envir = state$table)
  state$n <- state$n - 1L
  invisible(d)
}

# Walk the linked list once, in insertion order, calling f(key, value).
# O(n) total, O(1) per element.  Preallocation is the caller's job.
.walk <- function(d, f) {
  state <- .state(d)
  ekey <- state$head
  while (ekey != .EMPTY_LINK) {
    node <- get(ekey, envir = state$table, inherits = FALSE)
    nxt <- node$nxt # read before f(): f() may delete this node
    f(.node_key(node), .node_value(node))
    ekey <- nxt
  }
  invisible(d)
}

# --- primitive operations (all O(1) except where noted) ----------------

.rdict_set <- function(d, key, value) {
  ekey <- .encode_key(key)
  node <- .lookup_node(d, ekey)
  if (!is.null(node)) {
    # Existing key: replace the value in place, keep its position.
    # Python: d[k] = v on an existing k does NOT move k.
    node$value_box <- list(value)
  } else {
    .link_append(d, ekey, .node_new(key, value))
  }
  invisible(d)
}

.rdict_contains <- function(d, key) {
  !is.null(.lookup_node(d, .encode_key(key)))
}

.rdict_del <- function(d, key) {
  ekey <- .encode_key(key)
  node <- .lookup_node(d, ekey)
  if (is.null(node)) stop(.key_error(key))
  .unlink_node(d, ekey, node)
  invisible(d)
}
