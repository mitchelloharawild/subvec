#' Decode global indices into (i, j) pairs
#'
#' Given a `class_subvec` object, returns a list with:
#' - `$i` — integer vector: which element of `@x` each global index maps to
#' - `$j` — integer vector: within-element sub-index
#'
#' Uses the cumulative widths cached on the subvec, so [sv_widths()] isn't
#' called again.
#'
#' @param sv A `class_subvec` object.
#' @return A list with integer vectors `$i` and `$j`, both the same length as
#'   `sv`.
#' @keywords internal
sv_decode <- function(sv) {
  sv_locate(sv_index_bare(sv), sv_breaks(sv))
}
