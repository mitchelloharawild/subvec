# ------------------------------------------------------------------------------
# Arithmetic, maths and summaries
# ------------------------------------------------------------------------------
#
# The data of a subvec is an index into its furled vector, so base R's
# arithmetic, maths and summaries would silently act on the index (and could
# build invalid subvecs). Instead they call sv_compute(), dispatched on the
# furled vector, which errors unless the furled class supports the computation
# (usually with sv_apply()). Equality uses vctrs, which compares positions.

# sv_compute() for the furled vector of the first subvec in `args`.
sv_dispatch_compute <- function(generic, args) {
  sv <- Find(is_subvec, args)
  sv_compute(sv_get_x(sv), generic, args)
}

#' @method Ops subvec::subvec
#' @export
`Ops.subvec::subvec` <- function(e1, e2) {
  if (.Generic %in% c("==", "!=") && !missing(e2)) {
    eq <- vec_equal(e1, e2)
    # Missing positions compare as NA, as for base vectors
    args <- vec_recycle_common(e1, e2)
    eq[is.na(args[[1L]]) | is.na(args[[2L]])] <- NA
    return(if (.Generic == "==") eq else !eq)
  }
  args <- if (missing(e2)) list(e1 = e1) else list(e1 = e1, e2 = e2)
  sv_dispatch_compute(.Generic, args)
}

#' @method Math subvec::subvec
#' @export
`Math.subvec::subvec` <- function(x, ...) {
  sv_dispatch_compute(.Generic, list(x = x, ...))
}

#' @method Summary subvec::subvec
#' @export
`Summary.subvec::subvec` <- function(..., na.rm = FALSE) {
  sv_dispatch_compute(.Generic, list(..., na.rm = na.rm))
}

#' @method mean subvec::subvec
#' @export
`mean.subvec::subvec` <- function(x, ...) {
  sv_dispatch_compute("mean", list(x = x, ...))
}

#' @importFrom stats median
#' @method median subvec::subvec
#' @export
`median.subvec::subvec` <- function(x, na.rm = FALSE, ...) {
  sv_dispatch_compute("median", list(x = x, na.rm = na.rm, ...))
}
