# vctrs compatibility methods for class_subvec

# ------------------------------------------------------------------------------
# proxy / restore
# ------------------------------------------------------------------------------
#
# The proxy is a data frame with a row per position:
#
# * x: the furled vector of the subvec the row came from (every row of one
#   subvec refers to the same object, so this is cheap).
# * i: the global index of the position into that furled vector.
#
# vctrs slices and combines these rows (after casting all subvecs to their
# common type, which casts their furled vectors to a common furled type), so
# restoring groups rows by the furled vector they refer to, offsets the indices
# of each group past the furled vectors of earlier groups, and combines those
# furled vectors. The widths of each distinct furled vector are computed once,
# when restoring. Rows initialised by vctrs (e.g. with vec_init()) hold NULL in
# `x` and NA in `i`.

method(vec_proxy, class_subvec) <- function(x, ...) {
  i <- sv_index_bare(x)
  n <- length(i)
  new_data_frame(
    list(
      x = rep(list(sv_get_x(x)), n),
      i = i
    ),
    n = n
  )
}

method(vec_restore, class_subvec) <- function(x, to, ...) {
  if (is_subvec(x)) return(x)
  idx <- x$i
  if (length(idx) == 0L) return(sv_ptype(to))

  # Group rows by the furled vector they refer to (the same object, so cheap
  # to compare), keeping groups in order of first appearance. Equal but
  # distinct objects are separate groups, which is still valid.
  sources <- x$x
  addrs <- vapply(sources, rlang::obj_address, character(1L))
  first <- which(!duplicated(addrs))
  grp <- match(addrs, addrs[first])

  # Rows without a furled vector are missing positions (e.g. from vec_init())
  # and have no sub-elements to offset past.
  furled <- sources[first]
  has_x <- !vapply(furled, is.null, logical(1L))
  if (!any(has_x)) {
    # Missing positions only: keep the furled type of `to`.
    return(sv_rebuild(to, sv_furled_ptype(to), idx))
  }

  breaks <- lapply(furled[has_x], sv_compute_breaks)
  out <- sv_combine_sources(furled[has_x], breaks)
  offset <- rep(0L, length(furled))
  offset[has_x] <- out$offsets
  idx <- idx + offset[grp]

  cmp <- sv_compact(out$x, idx, out$breaks)
  sv_rebuild(to, cmp$x, cmp$idx)
}

# Combine furled vectors (with their breaks) for a combined subvec. The indices
# of the subvec with the `k`th furled vector are offset by `offsets[k]`.
sv_combine_sources <- function(furled, breaks) {
  totals <- vapply(breaks, sv_total, integer(1L))
  offsets <- as.integer(cumsum(c(0L, totals)))
  all_breaks <- c(
    list(0L),
    .mapply(function(b, off) b[-1L] + off, list(breaks, offsets[-length(offsets)]), NULL)
  )
  list(
    x = sv_combine_x(furled),
    breaks = as.integer(unlist(all_breaks)),
    offsets = offsets[-length(offsets)]
  )
}

# ------------------------------------------------------------------------------
# ptype labels
# ------------------------------------------------------------------------------
method(vec_ptype_full, class_subvec) <- function(x, ...) {
  furled <- sv_get_x(x)
  if (is.null(furled)) "subvec" else paste0("sv<", vec_ptype_full(furled), ">")
}
method(vec_ptype_abbr, class_subvec) <- function(x, ...) {
  furled <- sv_get_x(x)
  if (is.null(furled)) "sv" else paste0("sv<", vec_ptype_abbr(furled), ">")
}

# ------------------------------------------------------------------------------
# Prototypes
# ------------------------------------------------------------------------------
#
# The prototype of a subvec is a zero-length subvec of its class whose furled
# vector is the zero-length prototype of its furled vector (or NULL, for a
# subvec of no furled type, which is compatible with any). Two subvecs have a
# common type when one's class is the other's or extends it (the result has the
# more specific class), and their furled vectors have a common type.

# The zero-length prototype of the furled vector of a subvec (NULL if none).
sv_furled_ptype <- function(x) {
  furled <- sv_get_x(x)
  if (is.null(furled)) NULL else sv_slice(furled, 0L)
}

# A zero-length subvec like `x`, holding the prototype of its furled vector.
sv_ptype <- function(x) {
  sv_rebuild(x, sv_furled_ptype(x), integer())
}

# The common type of two furled vectors. Like vctrs' own combining, vectors of
# the same class without vctrs methods (or that vctrs treats as scalars) are
# compatible.
sv_furled_ptype2 <- function(fx, fy, x, y, x_arg = "", y_arg = "") {
  incompatible <- function(cnd = NULL) {
    if (identical(class(fx), class(fy))) return(sv_slice(fx, 0L))
    stop_incompatible_type(
      x, y,
      x_arg = x_arg, y_arg = y_arg,
      details = paste0(
        "Their furled vectors have incompatible types <",
        vec_ptype_full(fx), "> and <", vec_ptype_full(fy), ">."
      )
    )
  }
  if (is.null(fx) || is.null(fy)) return(sv_slice(fx %||% fy, 0L))
  if (!obj_is_vector(fx) || !obj_is_vector(fy)) return(incompatible())
  tryCatch(
    vec_ptype2(fx, fy),
    vctrs_error_incompatible_type = incompatible
  )
}

# The common type of two subvecs.
sv_ptype2_subvec <- function(x, y, ..., x_arg = "", y_arg = "") {
  # The more specific class, if one extends the other.
  base <- if (all(class(x) %in% class(y))) {
    y
  } else if (all(class(y) %in% class(x))) {
    x
  } else {
    stop_incompatible_type(
      x, y,
      x_arg = x_arg, y_arg = y_arg,
      details = "Neither subvec class extends the other."
    )
  }
  furled <- sv_furled_ptype2(sv_get_x(x), sv_get_x(y), x, y, x_arg, y_arg)
  sv_rebuild(base, furled, integer())
}

# The common type of two subvecs, or of a subvec and another vector (the
# default `f_ptype2` of sv_register()). See "Other types" below.
sv_ptype2 <- function(x, y, ..., x_arg = "", y_arg = "") {
  if (is_subvec(x) && is_subvec(y)) {
    return(sv_ptype2_subvec(x, y, ..., x_arg = x_arg, y_arg = y_arg))
  }
  sv_first <- is_subvec(x)
  sv <- if (sv_first) x else y
  other <- if (sv_first) y else x

  # The furled type holds the other values: the common type is a subvec.
  wrapped <- sv_wrap_value(sv, vec_ptype(other))
  if (!is.null(wrapped)) {
    fsv <- sv_get_x(sv)
    furled <- if (sv_first) {
      sv_furled_ptype2(fsv, wrapped, x, y, x_arg, y_arg)
    } else {
      sv_furled_ptype2(wrapped, fsv, x, y, x_arg, y_arg)
    }
    return(sv_rebuild(sv, furled, integer()))
  }

  # Otherwise, the common type of the values of the sub-elements and the other
  # values.
  values <- sv_values_ptype(sv)
  tryCatch(
    if (sv_first) {
      vec_ptype2(values, y, ..., x_arg = x_arg, y_arg = y_arg)
    } else {
      vec_ptype2(x, values, ..., x_arg = x_arg, y_arg = y_arg)
    },
    vctrs_error_incompatible_type = function(cnd) {
      stop_incompatible_type(
        x, y, ...,
        x_arg = x_arg, y_arg = y_arg,
        details = paste0(
          "The values of the subvec have type <", vec_ptype_full(values),
          ">, which has no common type with <", vec_ptype_full(other), ">, ",
          "and `sv_wrap()` can't wrap <", vec_ptype_full(other),
          "> in its furled type."
        )
      )
    }
  )
}

# ------------------------------------------------------------------------------
# Casting
# ------------------------------------------------------------------------------
#
# A subvec casts to a subvec type by casting its furled vector to the furled
# type of `to` (keeping the index), and taking the class of `to`.

sv_cast <- function(x, to, ..., x_arg = "", to_arg = "") {
  if (!is_subvec(x) || !is_subvec(to)) {
    stop_incompatible_cast(x, to, x_arg = x_arg, to_arg = to_arg)
  }
  fx <- sv_get_x(x)
  fto <- sv_get_x(to)
  if (!is.null(fto)) {
    incompatible <- function(cnd = NULL) {
      # Same class without vctrs methods (see sv_furled_ptype2())
      if (identical(class(fx), class(fto))) return(fx)
      stop_incompatible_cast(
        x, to,
        x_arg = x_arg, to_arg = to_arg,
        details = paste0(
          "Can't cast its furled vector of type <", vec_ptype_full(fx),
          "> to <", vec_ptype_full(fto), ">."
        )
      )
    }
    fx <- if (is.null(fx)) {
      sv_slice(fto, 0L)
    } else if (!obj_is_vector(fx) || !obj_is_vector(fto)) {
      incompatible()
    } else {
      tryCatch(
        vec_cast(fx, fto, x_arg = x_arg, to_arg = to_arg),
        vctrs_error_incompatible_type = incompatible
      )
    }
  }
  sv_rebuild(to, fx, sv_index(x))
}

# ------------------------------------------------------------------------------
# Other types
# ------------------------------------------------------------------------------
#
# How a subvec combines with other types is decided by sv_wrap(), for the
# furled type of the subvec:
#
# * if it wraps the other values in the furled type (as for lists), the common
#   type is a subvec, and the values are cast to it as a subvec with a position
#   per value (sv_cast_to()).
# * otherwise the common type is that of the values of the sub-elements (see
#   subvalues()) and the other values, and the subvec is cast to it with
#   subvalues() (sv_cast_from()). This errors when they have no common type.
#
# These are the defaults of sv_register(), which registers them against every
# type vctrs has vec_ptype2() and vec_cast() methods for. A subclass can
# replace them.

# `value` in the furled type of `sv` (with sv_wrap()), or NULL if it can't
# hold it. A subvec without a furled type (all missing) doesn't wrap anything.
sv_wrap_value <- function(sv, value) {
  furled <- sv_get_x(sv)
  if (is.null(furled)) return(NULL)
  out <- sv_wrap(furled, value)
  if (is.null(out)) return(NULL)
  total <- sv_total(sv_compute_breaks(out))
  n <- vec_size(value)
  if (total != n) {
    cli::cli_abort(
      c(
        "{.fn sv_wrap} must return a furled vector with a sub-element per value.",
        "x" = "It returned {total} sub-element{?s} for {n} value{?s}."
      ),
      call = NULL
    )
  }
  out
}

# The type of the values of the sub-elements of a subvec, from its zero-length
# prototype. A subvec without a furled type has values of no particular type.
sv_values_ptype <- function(sv) {
  if (is.null(sv_get_x(sv))) return(unspecified())
  vec_ptype(subvalues(sv_ptype(sv)))
}

# Cast another vector to a subvec type (the default `f_cast_to` of
# sv_register()): wrap it in the furled type of `to`, with a position per
# value. Missing values are missing positions.
sv_cast_to <- function(x, to, ..., x_arg = "", to_arg = "") {
  if (is_subvec(x)) return(sv_cast(x, to, ..., x_arg = x_arg, to_arg = to_arg))
  wrapped <- sv_wrap_value(to, x)
  if (is.null(wrapped)) {
    stop_incompatible_cast(
      x, to, ...,
      x_arg = x_arg, to_arg = to_arg,
      details = "`sv_wrap()` can't wrap it in the furled type of the subvec."
    )
  }
  idx <- seq_len(vec_size(x))
  idx[vec_detect_missing(x)] <- NA_integer_
  value <- sv_reindex(sv_rebuild(to, wrapped, integer()), idx)
  sv_cast(value, to, ..., x_arg = x_arg, to_arg = to_arg)
}

# Cast a subvec to another type (the default `f_cast_from` of sv_register()):
# the values of its sub-elements, cast to `to`.
sv_cast_from <- function(x, to, ..., x_arg = "", to_arg = "") {
  vec_cast(subvalues(x), to, ..., x_arg = x_arg, to_arg = to_arg)
}

#' The values of the sub-elements of a subvec
#'
#' `subvalues()` materialises the value of the sub-element at each position of
#' a subvec, with [sv_subindex()]. For a subvec of multivariate distributions,
#' these are the marginal distributions of its variates.
#'
#' This is lossy (the values don't keep what they're sub-elements of, such as
#' the joint distribution of variates). It is what a subvec becomes when it is
#' combined with (or cast to) another type that [sv_wrap()] can't wrap in its
#' furled type, as in `vctrs::vec_c(sv, value)`.
#'
#' @param x A `class_subvec` object.
#' @param ptype Optionally, a prototype to cast the values to with
#'   [vctrs::vec_cast()].
#'
#' @seealso [sv_apply()] to compute on the furled objects instead.
#'
#' @return A vector of the size of `x`, of the type returned by
#'   [sv_subindex()] for the furled vector of `x` (or `ptype`). Missing
#'   positions are missing.
#'
#' @examples
#' \dontrun{
#' subvalues(unfurl(obj))
#' }
#' @export
subvalues <- function(x, ptype = NULL) {
  if (!is_subvec(x)) {
    cli::cli_abort("{.arg x} must be a {.cls subvec}, not {.obj_type_friendly {x}}.")
  }
  at <- sv_decode(x)
  furled <- sv_get_x(x)
  ok <- which(!is.na(at$i))
  out <- if (is.null(furled)) {
    vec_init(ptype %||% logical(), length(at$i))
  } else {
    # sv_subindex() methods needn't handle missing positions.
    values <- sv_subindex(furled, at$i[ok], at$j[ok])
    if (length(ok) == length(at$i)) {
      values
    } else {
      vec_assign(vec_init(values, length(at$i)), ok, values)
    }
  }
  if (!is.null(ptype)) out <- vec_cast(out, ptype)
  out
}
