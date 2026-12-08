# ------------------------------------------------------------------------------
# Coercion to base types
# ------------------------------------------------------------------------------
#
# Without these methods, base R would convert the index (e.g. as.double(sv) is
# the positions' global indices, and stats::sd() calls as.double()). Coercing
# is an explicit request for values, so it materialises the sub-elements with
# subvalues() and converts those, for every furled type, as the drop path of
# vctrs casting does (see sv_cast_from()). Like base R, the results have no
# attributes.

sv_coerce_fn <- function(as_fn) {
  force(as_fn)
  function(x, ...) {
    out <- as_fn(subvalues(x), ...)
    if (is.null(attr(out, "class", exact = TRUE))) attributes(out) <- NULL
    out
  }
}

#' @method as.logical subvec::subvec
#' @export
`as.logical.subvec::subvec` <- sv_coerce_fn(as.logical)
#' @method as.integer subvec::subvec
#' @export
`as.integer.subvec::subvec` <- sv_coerce_fn(as.integer)
# as.numeric() dispatches to as.double() methods.
#' @method as.double subvec::subvec
#' @export
`as.double.subvec::subvec` <- sv_coerce_fn(as.double)
#' @method as.complex subvec::subvec
#' @export
`as.complex.subvec::subvec` <- sv_coerce_fn(as.complex)
#' @method as.raw subvec::subvec
#' @export
`as.raw.subvec::subvec` <- sv_coerce_fn(as.raw)

method(as.Date, class_subvec) <- function(x, ...) as.Date(subvalues(x), ...)
method(as.POSIXct, class_subvec) <- function(x, tz = "", ...) {
  as.POSIXct(subvalues(x), tz = tz, ...)
}
method(as.POSIXlt, class_subvec) <- function(x, tz = "", ...) {
  as.POSIXlt(subvalues(x), tz = tz, ...)
}

# A data frame with the subvec as its column, named after the argument (as for
# base vectors).
method(as.data.frame, class_subvec) <- function(
  x,
  row.names = NULL,
  optional = FALSE,
  ...,
  nm = paste(deparse(substitute(x), width.cutoff = 500L), collapse = " ")
) {
  force(nm)
  cols <- list(x)
  if (!optional) names(cols) <- nm
  out <- new_data_frame(cols, n = vec_size(x))
  if (!is.null(row.names)) attr(out, "row.names") <- row.names
  out
}
