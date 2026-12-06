# ------------------------------------------------------------------------------
# Arithmetic, maths and summaries
# ------------------------------------------------------------------------------
#
# The data of a subvec is an index into its furled vector, so base R's
# arithmetic, maths and summaries would silently act on the index (and could
# build invalid subvecs). They error until computation is routed through the
# furled class (via `sv_apply()`). Equality uses vctrs, which compares values.

sv_abort_compute <- function(fn, sv) {
  furled <- if (is_subvec(sv)) sv_get_x(sv)
  furled_cls <- if (is.null(furled)) "unknown" else class(furled)[[1L]]
  cli::cli_abort(
    c(
      "Can't compute {.code {fn}} for a {.cls subvec} of {.cls {furled_cls}}.",
      "i" = "The data of a subvec is an index into its furled objects, not their values.",
      "i" = "The furled class {.cls {furled_cls}} needs to implement {.code {fn}} via {.fn sv_apply}."
    ),
    call = NULL
  )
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
  sv_abort_compute(.Generic, if (is_subvec(e1)) e1 else e2)
}

#' @method Math subvec::subvec
#' @export
`Math.subvec::subvec` <- function(x, ...) {
  sv_abort_compute(paste0(.Generic, "()"), x)
}

#' @method Summary subvec::subvec
#' @export
`Summary.subvec::subvec` <- function(..., na.rm = FALSE) {
  sv <- Find(is_subvec, list(...))
  sv_abort_compute(paste0(.Generic, "()"), sv)
}

#' @method mean subvec::subvec
#' @export
`mean.subvec::subvec` <- function(x, ...) sv_abort_compute("mean()", x)

#' @importFrom stats median
#' @method median subvec::subvec
#' @export
`median.subvec::subvec` <- function(x, na.rm = FALSE, ...) {
  sv_abort_compute("median()", x)
}
