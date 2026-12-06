#' Decode global indices into (i, j) pairs
#'
#' Given a `class_subvec` object, returns a list with:
#' - `$i` — integer vector: which element of `@x` each global index maps to
#' - `$j` — integer vector: within-element sub-index
#'
#' @param sv A `class_subvec` object.
#' @return A list with integer vectors `$i` and `$j`, both the same length as
#'   `sv`.
#' @keywords internal
sv_decode <- function(sv) {
  w      <- sv_widths(sv@x)             # per-element widths
  breaks <- cumsum(c(0L, w))            # cumsum breaks, length = length(@x) + 1
  idx    <- S7_data(sv)
  i      <- findInterval(idx - 1L, breaks)  # element index (1-based)
  j      <- idx - breaks[i]                 # within-element sub-index (1-based)
  list(i = i, j = j)
}
