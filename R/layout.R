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
# * `dim`, `dimnames` and `names`, kept on the data as base R does.
#
# The widths of the furled vector aren't stored: decoding indices into (i, j)
# pairs computes them with sv_widths() (see sv_breaks()). A cache could get out
# of step with `x` (e.g. when C code or other packages copy or modify
# attributes), so each operation computes the breaks once, from `x`, and passes
# them to the internal helpers that need them.

#
# Index access: code outside this file reads and writes the data of a subvec
# only through these accessors (and sv_decode(), built on them): sv_index(),
# sv_index_bare(), sv_layout(), sv_with_index_layout(), sv_get_x(),
# sv_breaks(), sv_new_data(), sv_rebuild(), sv_rebuild_data(),
# sv_normalise_data() and sv_reindex(). Nothing else
# calls S7_data(), attributes() or attr() on a subvec, or relies on its data
# being the index. So another storage form (e.g. one whose data are the values
# of a single-type list, see _dev/DESIGN-vecvec.md) only changes this file.
# tests/testthat/test-layout.R checks this for the package sources.

sv_layout_attrs <- c("dim", "dimnames", "names")
sv_x_attr <- "x"

# Cumulative widths of a furled vector: `c(0, cumsum(sv_widths(x)))`, so element
# `i` holds the global indices `(breaks[i] + 1):breaks[i + 1]`.
sv_compute_breaks <- function(x) {
  w <- sv_widths(x)
  if (anyNA(w) || any(w < 0L)) {
    cli::cli_abort("{.fn sv_widths} must return non-negative, non-missing widths.")
  }
  as.integer(cumsum(c(0L, as.integer(w))))
}

# The breaks of the furled vector of a subvec. Computed (with sv_widths()) on
# each call, so compute them once per operation and pass them on.
sv_breaks <- function(sv) {
  sv_compute_breaks(sv_get_x(sv))
}

# Total number of sub-elements in the furled vector of a subvec.
sv_total <- function(breaks) breaks[[length(breaks)]]

# The index of a subvec, with only its layout attributes (dim, dimnames, names).
sv_index <- function(sv) {
  at <- attributes(sv)
  attributes(sv) <- at[names(at) %in% sv_layout_attrs]
  sv
}

# The layout attributes (dim, dimnames, names) of a subvec, as a list.
sv_layout <- function(sv) {
  at <- attributes(sv)
  at[names(at) %in% sv_layout_attrs]
}

# `value` (a vector of the size of `sv`, without attributes) with the layout of
# `sv`, as base R keeps dim, dimnames and names in format(), is.na(), ...
sv_with_index_layout <- function(value, sv) {
  attributes(value) <- sv_layout(sv)
  value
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

# The size of a furled vector, and a slice of it. vctrs is used where it can
# be, but a furled vector needn't be a vctrs vector: one that vctrs treats as a
# scalar (e.g. a list-based S3 object without a vec_proxy() method) only needs
# `length()` and `[`.
sv_size <- function(x) {
  if (obj_is_vector(x)) vec_size(x) else length(x)
}

sv_slice <- function(x, i) {
  if (obj_is_vector(x)) vec_slice(x, i) else x[i]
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
#
# Every operation's result is built here, so this is where the class decides
# its canonical form (sv_canonical(), e.g. merging elements for a vecvec).
# Intermediate objects that aren't results (whose index doesn't yet refer to
# what they'll hold) use sv_rebuild_data().
sv_rebuild <- function(sv, x, index) {
  sv_canonical(sv_rebuild_data(sv, x, index))
}

sv_rebuild_data <- function(sv, x, index) {
  at <- attributes(sv)
  at <- at[!names(at) %in% c(sv_layout_attrs, sv_x_attr)]
  out <- sv_new_data(x, index)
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
  list(x = sv_slice(x, keep), idx = idx, breaks = new_breaks)
}

# Rebuild `sv` with `index` (into the same furled vector), dropping furled
# elements no longer referenced.
sv_reindex <- function(sv, index) {
  cmp <- sv_compact(sv_get_x(sv), as.integer(sv_index_bare(index)), sv_breaks(sv))
  sv_rebuild(sv, cmp$x, sv_with_index_layout(cmp$idx, index))
}

# Merge the furled elements of `sv` with sv_merge() and drop the sub-elements
# no position uses (see sv_normalise()). The layout is kept.
sv_normalise_data <- function(sv) {
  x <- sv_get_x(sv)
  if (is.null(x)) return(sv)
  total <- sv_total(sv_compute_breaks(x))
  idx <- sv_index_bare(sv)
  used <- tabulate(idx, nbins = total) > 0L
  merged <- sv_merge(x, used)
  if (is.null(merged)) return(sv)
  map <- merged$map
  new_total <- sv_total(sv_compute_breaks(merged$x))
  if (!is.integer(map) || length(map) != total ||
      any(map < 1L | map > new_total, na.rm = TRUE)) {
    cli::cli_abort(
      c(
        "{.fn sv_merge} must return a {.code map} with a new position per sub-element.",
        "i" = "Expected an integer vector of length {total} with values in 1:{new_total} or {.code NA}."
      ),
      call = NULL
    )
  }
  sv_rebuild_data(sv, merged$x, sv_with_index_layout(map[idx], sv))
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
sv_new_data <- function(x, i) {
  layout <- attributes(i)
  at <- as.list(layout[names(layout) %in% sv_layout_attrs])
  i <- as.integer(i)
  attributes(i) <- NULL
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
  sv_rebuild(sv, value, idx)
}

# Validate a subvec.
sv_validate <- function(sv) {
  idx <- sv_index_bare(sv)
  if (!is.integer(idx)) {
    return("the data of a subvec must be an integer index")
  }
  # Computing the breaks also checks that `@x` has valid widths.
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

# ------------------------------------------------------------------------------
# Outdated copies of class_subvec
# ------------------------------------------------------------------------------
#
# A package extending class_subvec keeps the copy of the class it was
# installed with. When a change to subvec breaks those copies (the class
# changes shape, or an entry point above is renamed or removed), they must say
# which package to reinstall rather than fail obscurely. As in vecvec:
#
# * Retired entry points stay defined as stubs that call
#   sv_abort_outdated_class(), e.g. `sv_old_entry <- function(x) sv_abort_outdated_class()`.
#   (None are retired yet.)
# * sv_register(), which extension packages call in .onLoad(), checks the copy
#   with sv_class_is_outdated() and errors at load time.

# Is `cls` (an S7 class extending class_subvec) built on an outdated copy of
# class_subvec? Copies from before the stable entry points have an S7 base
# class (class_integer) as parent and don't build their data with
# sv_new_data().
sv_class_is_outdated <- function(cls) {
  while (inherits(cls, "S7_class")) {
    if (identical(cls@name, "subvec") && identical(cls@package, "subvec")) {
      if (identical(cls, class_subvec)) return(FALSE)
      parent <- cls@parent
      base_parent <- inherits(parent, "S7_base_class")
      uses_entry_points <- "sv_new_data" %in% all.names(body(cls@constructor))
      return(base_parent || !uses_entry_points)
    }
    cls <- cls@parent
  }
  FALSE
}

# Error for a package whose copy of class_subvec no longer matches subvec.
# `pkgs` defaults to the packages of the S7 classes being called (constructors
# of subclasses, when called from a copy's constructor).
sv_abort_outdated_class <- function(pkgs = NULL, call = NULL) {
  if (is.null(pkgs)) {
    for (k in seq_len(sys.nframe())) {
      f <- sys.function(k)
      if (inherits(f, "S7_class")) pkgs <- base::c(pkgs, f@package)
    }
  }
  pkgs <- unique(setdiff(pkgs, "subvec"))
  version <- as.character(utils::packageVersion("subvec"))
  why <- "Packages copy the subvec class when they're installed, and this copy no longer matches."
  msg <- if (length(pkgs)) {
    c(
      "{.pkg {pkgs}} was installed with an older version of {.pkg subvec}.",
      "i" = why,
      "i" = "Reinstall {.pkg {pkgs}} to use it with {.pkg subvec} {version}."
    )
  } else {
    c(
      "A package extending {.pkg subvec} was installed with an older version of it.",
      "i" = why,
      "i" = "Reinstall that package to use it with {.pkg subvec} {version}."
    )
  }
  cli::cli_abort(msg, call = call, class = "subvec_error_outdated_class")
}
