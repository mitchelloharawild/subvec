# ------------------------------------------------------------------------------
# Equality, comparison and ordering
# ------------------------------------------------------------------------------
#
# A position of a subvec is identified by what it refers to: furled element `i`
# and sub-element `j` within it. Two positions are equal when their furled
# elements are equal (by the vctrs equality proxy of the furled class) and they
# refer to the same sub-element of it. The values of sub-elements (as from
# sv_subindex()) aren't compared: they are often summaries of the furled
# element (e.g. the marginals of a multivariate distribution), so different
# sub-elements can have equal values, and materialising them can be costly.
# (For a list, positions compare by their values instead, see sv_subequal().)
#
# The furled class decides each proxy with a generic:
#
# * equality (vec_proxy_equal(), `==`, unique(), match()): sv_subequal().
# * ordering (vec_proxy_order(), sort(), order(), xtfrm(), and `<`, `<=`, `>`,
#   `>=`): sv_suborder(), which only orders positions within one subvec (it
#   may sort by first appearance in `@x`). Its ranks are grouped by equality,
#   so equal positions always share a rank (sv_order_rank()). `x < y` ranks
#   the positions of x and y combined (sv_compare_ranks()), so it agrees with
#   sort().
# * comparison of two subvecs with vctrs (vec_proxy_compare(), vec_compare()):
#   sv_subcompare(), which must mean the same for every subvec, so it errors
#   for furled classes that only sort by first appearance.
#
# vctrs compares the equality and comparison proxies of two subvecs column by
# column, after casting both to their common type (which casts their furled
# vectors to a common furled type, see sv_cast()), so the proxies of different
# subvecs (with different `@x`) compare correctly. By default each is a data
# frame with columns:
#
# * x: the proxy of the furled element of each position, i.e. the rows of the
#   proxy of `@x` at `i`.
# * j: the position of the sub-element within it.
#
# A missing position (NA index) is missing in every column, so
# vec_detect_missing() finds it and missing positions are equal to each other.

# The proxy of a subvec with no furled vector, whose positions are all missing,
# in the layout of the default proxies.
sv_proxy_missing <- function(n) {
  data_frame(x = vec_init(logical(), n), j = rep(NA_integer_, n), .name_repair = "minimal")
}

# The vctrs proxy (from `proxy_fn`) of a furled vector, without classes (see
# sv_bare_proxy()), for the default equality and order proxies of positions.
# vctrs has no proxy for a furled vector it treats as a scalar (one that only
# has `[` and `length()`), so its class must say how to compare positions.
#
# @param what What is being done, for the error: "compare", "order" or "match".
# @param generic The subvec generic a furled class can implement instead.
sv_furled_proxy <- function(x, proxy_fn, what, ..., generic = NULL) {
  if (!obj_is_vector(x)) {
    cls <- class(x)[[1L]]
    hint <- if (is.null(generic)) {
      "Give {.cls {cls}} a {.fn vctrs::vec_proxy} method, so vctrs treats it as a vector."
    } else {
      "Define a {.fn subvec::{generic}} method for {.cls {cls}}, or give it a \\
        {.fn vctrs::vec_proxy} method so vctrs treats it as a vector."
    }
    cli::cli_abort(
      c(
        "Can't {what} positions of a {.cls subvec} of {.cls {cls}}.",
        "i" = "By default, positions are identified by their furled elements, \\
          and vctrs treats {.cls {cls}} as a scalar, not a vector.",
        "i" = hint
      ),
      call = NULL
    )
  }
  sv_bare_proxy(proxy_fn(x, ...))
}

# A proxy without the classes of its atomic vectors, which vctrs would
# otherwise compare with base R (e.g. an S7 object whose proxy is itself).
sv_bare_proxy <- function(p) {
  if (is.data.frame(p)) {
    p[] <- lapply(p, sv_bare_proxy)
    return(p)
  }
  if (is.atomic(p) && !is.null(attributes(p))) attributes(p) <- NULL
  p
}

# How a position is identified for equality is up to the furled class, with
# sv_subequal(): by default its furled element and sub-element (above); for a
# list, the value of its sub-element.
method(vec_proxy_equal, class_subvec) <- function(x, ...) {
  furled <- sv_get_x(x)
  at <- sv_decode(x)
  if (is.null(furled)) return(sv_proxy_missing(length(at$i)))
  sv_subequal(furled, at$i, at$j, ...)
}

# Comparing positions of two subvecs (vec_compare()) uses sv_subcompare(): by
# default their furled elements by the comparison proxy of the furled class,
# then their positions within them. Furled classes that vctrs can't compare
# (e.g. records with list fields) error.
method(vec_proxy_compare, class_subvec) <- function(x, ...) {
  furled <- sv_get_x(x)
  at <- sv_decode(x)
  if (is.null(furled)) return(sv_proxy_missing(length(at$i)))
  tryCatch(
    sv_subcompare(furled, at$i, at$j, ...),
    vctrs_error_unsupported = function(cnd) {
      cli::cli_abort(
        c(
          "Can't compare positions of a {.cls subvec} of {.cls {class(furled)[[1L]]}}.",
          "i" = "Positions are compared by their furled elements, which vctrs can't compare.",
          "i" = "{.fn sort} and the comparison operators order them within one subvec, or \\
            define a {.fn subvec::sv_subcompare} method."
        ),
        parent = cnd,
        call = NULL
      )
    }
  )
}

# Sorting (vec_order(), vec_rank(), sort(), order(), xtfrm()) is within one
# subvec, by the ranks from sv_order_rank(). (Base rank() instead compares
# pairs of positions sliced on their own with `==` and `>`, which can't see an
# order of first appearance.)
method(vec_proxy_order, class_subvec) <- function(x, ...) sv_order_rank(x, ...)

method(xtfrm, class_subvec) <- function(x) {
  vec_rank(x, ties = "min", incomplete = "na")
}

# The rank of each position of `x` in sorted order (NA for missing positions).
# The furled class orders positions with sv_suborder(): by default by their
# furled elements (as vctrs sorts `@x`) and then by position within them;
# furled classes that vctrs can't compare (such as records with list fields)
# sort in order of first appearance in `@x`. Positions that are equal (by
# vec_proxy_equal()) then get the lowest rank of any of them, so `==` and
# sorting agree even when the order proxy separates equal positions (e.g.
# equal furled elements at different positions of `@x`).
sv_order_rank <- function(x, ...) {
  at <- sv_decode(x)
  furled <- sv_get_x(x)
  if (is.null(furled)) return(rep(NA_integer_, length(at$i)))
  rank <- vec_rank(sv_suborder(furled, at$i, at$j, ...), ties = "dense", incomplete = "na")

  group <- vec_group_id(x)
  by_rank <- order(rank, na.last = TRUE)
  first <- by_rank[!duplicated(group[by_rank])]
  lowest <- rep(NA_integer_, attr(group, "n"))
  lowest[group[first]] <- rank[first]
  rank <- lowest[as.integer(group)]
  rank[is.na(at$i)] <- NA_integer_
  rank
}

# `<`, `<=`, `>` and `>=` for two subvecs (already cast to a common type):
# compare the ranks of their positions when sorted together, so comparisons
# agree with sort(). They're ranked combined because the order of positions
# (e.g. by first appearance in `@x`) only means something within one subvec.
sv_compare_ranks <- function(op, x, y) {
  args <- unname(vec_recycle_common(x, y))
  n <- vec_size(args[[1L]])
  rank <- sv_order_rank(vec_c(!!!args))
  do.call(op, list(rank[seq_len(n)], rank[n + seq_len(n)]))
}

# Base match() and %in% call mtfrm() on each side separately, so equal
# positions need equal keys in any subvec: a string per row of the equality
# proxy (see sv_proxy_key()). Missing positions are NA, so they match each
# other, as in vctrs::vec_match().
method(mtfrm, class_subvec) <- function(x) sv_proxy_key(vec_proxy_equal(x))

# A string for each row of a proxy, equal for equal rows. Atomic columns are
# encoded exactly (doubles in hexadecimal); elements of list columns are
# hashed.
sv_proxy_key <- function(p) {
  cols <- lapply(sv_proxy_columns(p), sv_key_column)
  key <- if (length(cols)) {
    do.call(paste, base::c(unname(cols), sep = "\u001f"))
  } else {
    rep("", vec_size(p))
  }
  key[vec_detect_missing(p)] <- NA_character_
  key
}

# The columns of a proxy, with data frame columns flattened.
sv_proxy_columns <- function(p) {
  if (!is.data.frame(p)) return(list(p))
  unlist(lapply(unname(as.list(p)), sv_proxy_columns), recursive = FALSE)
}

sv_key_column <- function(v) {
  if (is.list(v)) return(vapply(v, rlang::hash, character(1L)))
  v <- unclass(v)
  attributes(v) <- NULL
  switch(
    typeof(v),
    double = sv_key_double(v),
    complex = paste(sv_key_double(Re(v)), sv_key_double(Im(v))),
    character = encodeString(enc2utf8(v), quote = "\""),
    as.character(v)
  )
}

sv_key_double <- function(v) {
  # 0 and -0 are equal
  v[which(v == 0)] <- 0
  sprintf("%a", v)
}

# Base R's duplicate detection would act on the index, which differs for equal
# positions of different furled elements (e.g. after c(x, x)).
method(duplicated, class_subvec) <- function(x, incomparables = FALSE, fromLast = FALSE, ...) {
  if (!isFALSE(incomparables)) {
    cli::cli_abort("{.arg incomparables} isn't supported for a {.cls subvec}.")
  }
  if (fromLast) {
    n <- vec_size(x)
    return(rev(vec_duplicate_detect_first(vec_slice(x, rev(seq_len(n))))))
  }
  vec_duplicate_detect_first(x)
}

method(anyDuplicated, class_subvec) <- function(x, incomparables = FALSE, ...) {
  dup <- which(duplicated(x, incomparables = incomparables, ...))
  if (length(dup)) dup[[1L]] else 0L
}

method(unique, class_subvec) <- function(x, incomparables = FALSE, ...) {
  x[!duplicated(x, incomparables = incomparables, ...)]
}

# Whether each element is a repeat of an earlier one.
vec_duplicate_detect_first <- function(x) {
  id <- vec_duplicate_id(x)
  id != seq_along(id)
}
