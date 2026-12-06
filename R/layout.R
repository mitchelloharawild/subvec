# ------------------------------------------------------------------------------
# How a subvec is stored
# ------------------------------------------------------------------------------
#
# A subvec is a bare integer vector (the global cumsum-based index of each
# position into the concatenated sub-elements of the furled vector) with
# attributes:
#
# * `x`: the furled vector. This is where S7 stores the `x` property, so S7
#   treats it as one (S7_data() drops it, and str() shows it as `@x`).
# * `subvec_breaks`: a cache of `cumsum(c(0, sv_widths(x)))`, so that decoding
#   indices into (i, j) pairs doesn't dispatch sv_widths() every time (see
#   sv_breaks()).
# * `dim`, `dimnames` and `names`, kept on the data as base R does.
#
# The breaks depend only on `x`, and both live in the attributes of the same
# object. So C code that copies a vector's data and then its attributes
# (vctrs, data.table, serialization, ...) keeps them in step, and changing the
# index (e.g. S7_data<-, `[`) never invalidates them. Every path in this package
# that sets `x` goes through sv_new_data() (constructor, `@x<-`, `[`, `[<-`,
# c(), vec_restore()), which recomputes or carries over the breaks. The only
# way to get them out of step is to bypass the property, e.g.
# `attr(sv, "x") <- value`; a subvec without the cache (e.g. one saved by an
# older version) recomputes it on demand.

sv_layout_attrs <- c("dim", "dimnames", "names")
sv_x_attr <- "x"
sv_breaks_attr <- "subvec_breaks"

# Cumulative widths of a furled vector: `c(0, cumsum(sv_widths(x)))`, so element
# `i` holds the global indices `(breaks[i] + 1):breaks[i + 1]`.
sv_compute_breaks <- function(x) {
  w <- sv_widths(x)
  if (anyNA(w) || any(w < 0L)) {
    cli::cli_abort("{.fn sv_widths} must return non-negative, non-missing widths.")
  }
  as.integer(cumsum(c(0L, as.integer(w))))
}

# The cached breaks of a subvec (recomputed if absent).
sv_breaks <- function(sv) {
  attr(sv, sv_breaks_attr, exact = TRUE) %||% sv_compute_breaks(sv_get_x(sv))
}

# Total number of sub-elements in the furled vector of a subvec.
sv_total <- function(breaks) breaks[[length(breaks)]]

# The index of a subvec, with only its layout attributes (dim, dimnames, names).
sv_index <- function(sv) {
  at <- attributes(sv)
  attributes(sv) <- at[names(at) %in% sv_layout_attrs]
  sv
}

# The index of a subvec as a bare integer vector.
sv_index_bare <- function(sv) {
  attributes(sv) <- NULL
  sv
}

# Decode global indices into element (i) and within-element (j) positions.
sv_locate <- function(idx, breaks) {
  i <- findInterval(idx - 1L, breaks)
  j <- idx - breaks[i]
  list(i = i, j = as.integer(j))
}

# Combine a list of furled vectors, as c() does for subvecs (with vec_c()). NULL (the furled
# vector of an empty prototype) is dropped, so it doesn't strip the class of
# the others.
sv_combine_x <- function(xs) {
  xs <- xs[!vapply(xs, is.null, logical(1L))]
  if (length(xs) == 0L) return(NULL)
  if (length(xs) == 1L) return(xs[[1L]])
  xs <- unname(xs)
  # Callers check that the furled vectors have a common type (see
  # sv_furled_ptype2()). Classes vctrs can't combine (e.g. without vctrs
  # methods) are combined by their own c() method.
  tryCatch(
    vec_c(!!!xs),
    vctrs_error_incompatible_type = function(cnd) do.call(base::c, xs),
    vctrs_error_scalar_type = function(cnd) do.call(base::c, xs)
  )
}

# A subvec like `sv` (same class and other attributes, e.g. of subclasses) with
# furled vector `x` and index `index`. The dim, dimnames and names of `index`
# are used for the result. Not validated: callers build valid indices.
sv_rebuild <- function(sv, x, index, breaks = NULL) {
  at <- attributes(sv)
  at <- at[!names(at) %in% c(sv_layout_attrs, sv_x_attr, sv_breaks_attr)]
  out <- sv_new_data(x, index, breaks)
  attributes(out) <- c(attributes(out), at)
  out
}

# Drop furled elements that `idx` doesn't reference and remap `idx` to match.
# Sub-elements within a kept element are all kept, since `j` is relative to its
# element.
#
# @param x The furled vector.
# @param idx A bare integer index (may contain NA).
# @param breaks The breaks of `x`.
# @return A list with `x`, `idx` and `breaks`.
sv_compact <- function(x, idx, breaks) {
  k <- length(breaks) - 1L
  if (k == 0L) return(list(x = x, idx = idx, breaks = breaks))
  i <- sv_locate(idx, breaks)$i
  used <- tabulate(i, nbins = k) > 0L
  if (all(used)) return(list(x = x, idx = idx, breaks = breaks))

  keep <- which(used)
  widths <- diff(breaks)
  new_breaks <- as.integer(cumsum(c(0L, widths[keep])))
  new_i <- match(i, keep)
  idx <- as.integer(idx - breaks[i] + new_breaks[new_i])
  list(x = vec_slice(x, keep), idx = idx, breaks = new_breaks)
}

# Rebuild `sv` with `index` (into the same furled vector), dropping furled
# elements no longer referenced.
sv_reindex <- function(sv, index) {
  bare <- index
  attributes(bare) <- NULL
  cmp <- sv_compact(sv_get_x(sv), as.integer(bare), sv_breaks(sv))
  layout <- attributes(index)
  attributes(cmp$idx) <- layout[names(layout) %in% sv_layout_attrs]
  sv_rebuild(sv, cmp$x, cmp$idx, cmp$breaks)
}

# ------------------------------------------------------------------------------
# Entry points for class_subvec
# ------------------------------------------------------------------------------
#
# Packages that extend class_subvec keep the copy of it they were installed
# with (S7 classes are stored by value), whose constructor, property accessors
# and validator call these functions by name. Keep their names and arguments
# stable: sv_new_data(), sv_get_x(), sv_set_x(), sv_validate().

# The data and subvec attributes for a subvec of furled vector `x` indexed by
# `i`. The layout attributes (dim, dimnames, names) of `i` are kept.
sv_new_data <- function(x, i, breaks = NULL) {
  layout <- attributes(i)
  layout <- layout[names(layout) %in% sv_layout_attrs]
  i <- as.integer(i)
  attributes(i) <- NULL
  breaks <- breaks %||% sv_compute_breaks(x)
  at <- c(layout, list(subvec_breaks = breaks))
  if (!is.null(x)) at[[sv_x_attr]] <- x
  attributes(i) <- at
  i
}

# The furled vector of a subvec (`@x`).
sv_get_x <- function(sv) attr(sv, sv_x_attr, exact = TRUE)

# Replace the furled vector of a subvec (`@x<-`). The global indices are kept,
# so every index must still address a sub-element of the new furled vector.
sv_set_x <- function(sv, value) {
  breaks <- sv_compute_breaks(value)
  total <- sv_total(breaks)
  idx <- sv_index(sv)
  top <- suppressWarnings(max(idx, na.rm = TRUE))
  if (is.finite(top) && top > total) {
    cli::cli_abort(
      c(
        "Can't set {.code @x} of a {.cls subvec}: it has too few sub-elements.",
        "i" = "The subvec refers to sub-element {top}, but the new {.code @x} has {total}.",
        "i" = "Replacing {.code @x} keeps the global indices of the subvec."
      ),
      call = NULL
    )
  }
  sv_rebuild(sv, value, idx, breaks)
}

# Validate a subvec.
sv_validate <- function(sv) {
  idx <- sv_index_bare(sv)
  if (!is.integer(idx)) {
    return("the data of a subvec must be an integer index")
  }
  total <- sv_total(sv_breaks(sv))
  valid <- idx[!is.na(idx)]
  if (length(valid) == 0L) return(NULL)
  if (total == 0L) {
    return("`@x` has no sub-elements, so every index must be missing (NA)")
  }
  if (min(valid) < 1L || max(valid) > total) {
    return(paste0("indices must be in 1:", total, " (the total width of `@x`)"))
  }
  NULL
}
