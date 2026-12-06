
#' S7 class for subvec
#'
#' `class_subvec` is the underlying S7 class for subvec objects. It is an
#' integer vector (global cumsum-based sub-indices) with one property:
#'
#' - `@x` — a single vector of objects; each element must support [sv_widths()]
#'   and [sv_subindex()].
#'
#' `S7_data(sv)[k]` gives the **global** (cumsum-based) sub-index for position
#' `k`. Given the per-element widths of `@x`, the element index `i` and
#' within-element sub-index `j` can be recovered via [sv_decode()].
#'
#' Direct construction via `class_subvec()` is intended for developers who need
#' maximum performance. End-users should prefer [subvec()].
#'
#' @param x A vector of objects. Each element must implement [sv_widths()] and
#'   [sv_subindex()].
#' @param idx An integer vector of global sub-indices (values in
#'   `1:sum(sv_widths(x))`). Defaults to the natural sequence `1:sum(widths)`.
#'
#' @return An S7 object of class `class_subvec`.
#'
#' @examples
#' # Prototype (zero-length)
#' class_subvec()
#'
#' @export
class_subvec <- new_class(
  "subvec",
  parent = class_integer,
  properties = list(
    x = class_any   # single furled vector
  ),
  constructor = function(
    x   = NULL,
    idx = seq_len(sum(sv_widths(x)))
  ) {
    new_object(as.integer(idx), x = x)
  },
  validator = function(self) {
    w     <- sv_widths(self@x)
    total <- sum(w)
    idx       <- S7_data(self)
    valid_idx <- idx[!is.na(idx)]
    if (length(valid_idx) > 0L && (min(valid_idx) < 1L ||
                                   max(valid_idx) > total)) {
      return(paste0(
        "`S7_data` values must be in 1:", total,
        " (the total width of `@x`)"
      ))
    }
    NULL
  }
)
