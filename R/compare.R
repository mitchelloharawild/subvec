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
#
# vctrs compares the proxies of two subvecs column by column, after casting
# both to their common type (which casts their furled vectors to a common
# furled type, see sv_cast()), so the proxies of different subvecs (with
# different `@x`) compare correctly. Each proxy is a data frame with columns:
#
# * x: the proxy of the furled element of each position, i.e. the rows of the
#   proxy of `@x` at `i`.
# * j: the position of the sub-element within it.
#
# (for a list, the proxy has the columns type, num, chr and obj instead, see
# sv_subequal()).
#
# A missing position (NA index) is missing in every column, so
# vec_detect_missing() finds it and missing positions are equal to each other.

# The default equality proxy of positions: the proxy (of kind `proxy_fn`) of the furled element and sub-element of each
# position of `x`.
sv_proxy_identity <- function(x, proxy_fn, ...) {
  at <- sv_decode(x)
  furled <- sv_get_x(x)
  el <- if (is.null(furled)) {
    # No furled vector, so every position is missing.
    vec_init(logical(), length(at$i))
  } else {
    vec_slice(sv_furled_proxy(furled, proxy_fn, "compare", ...), at$i)
  }
  data_frame(x = el, j = at$j, .name_repair = "minimal")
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
  if (is.null(furled)) {
    return(data_frame(x = vec_init(logical(), length(at$i)), j = at$j, .name_repair = "minimal"))
  }
  sv_subequal(furled, at$i, at$j, ...)
}

# Comparing two positions (vec_compare(), and so `<` in vctrs) compares their
# furled elements by the comparison proxy of the furled class, then their
# positions within them. Furled classes that can't be compared (e.g. lists)
# error.
method(vec_proxy_compare, class_subvec) <- function(x, ...) {
  furled <- sv_get_x(x)
  tryCatch(
    sv_proxy_identity(x, vec_proxy_compare, ...),
    vctrs_error_unsupported = function(cnd) {
      cli::cli_abort(
        c(
          "Can't compare positions of a {.cls subvec} of {.cls {class(furled)[[1L]]}}.",
          "i" = "Positions are compared by their furled elements, which can't be compared."
        ),
        parent = cnd,
        call = NULL
      )
    }
  )
}

# Sorting (vec_order(), sort(), order(), rank(), xtfrm()) is within one subvec,
# so the furled class decides it with sv_suborder(). By default, positions sort
# by their furled elements (as vctrs sorts `@x`) and then by position within
# them; furled classes that vctrs can't compare (such as lists) sort in order of
# first appearance in `@x`.
method(vec_proxy_order, class_subvec) <- function(x, ...) {
  at <- sv_decode(x)
  furled <- sv_get_x(x)
  if (is.null(furled)) return(vec_init(logical(), length(at$i)))
  sv_suborder(furled, at$i, at$j, ...)
}

method(xtfrm, class_subvec) <- function(x) {
  vec_rank(x, ties = "min", incomplete = "na")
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
