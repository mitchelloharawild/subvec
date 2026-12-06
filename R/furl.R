
#' Create a sub-indexed vector
#'
#' @description
#' `unfurl()` wraps a furled vector `x` into a compact `class_subvec`. Each
#' position in the result is described by a global cumsum-based index into the
#' concatenated sequence of all sub-elements across `x`.
#'
#' The inverse operation — extracting the sliced furled vector from an
#' existing `subvec` — is [furl()].
#'
#' @param x A vector of objects. Each element must implement [sv_widths()] and
#'   [sv_subindex()]. If `x` is already a `class_subvec`, it is returned
#'   unchanged.
#' @param ... Additional arguments passed to methods.
#'
#' @return A `class_subvec` object.
#'
#' @seealso [furl()] to extract the sliced furled vector from a `subvec`;
#'   [is_subvec()] to test membership; [sv_widths()] and [sv_subindex()] for
#'   the extension generics.
#'
#' @examples
#' \dontrun{
#' # Given a class with sv_widths / sv_subindex methods:
#' sv <- unfurl(obj)
#' sv
#' furl(sv)
#'
#' # unfurl() is idempotent for subvec inputs
#' identical(unfurl(sv), sv)  # TRUE
#' }
#'
#' @export
unfurl <- new_generic("unfurl", "x", function(x, ...) S7_dispatch())

method(unfurl, class_any) <- function(x, ...) {
  w <- sv_widths(x)
  class_subvec(x = x, idx = seq_len(sum(w)))
}

method(unfurl, class_subvec) <- function(x, ...) {
  x
}

#' Extract the sliced furled vector from a subvec
#'
#' @description
#' `furl()` is the inverse of [unfurl()]: given a `class_subvec`, it returns
#' the internal furled vector `@x` sliced and ordered to match the positions
#' referenced by the `subvec`. Slicing is delegated to [sv_subslice()].
#'
#' References to each furled element must appear in a single contiguous block
#' within the `subvec`; if they are interleaved an error is raised.
#'
#' @param sv A `class_subvec` object.
#' @param ... Passed to [sv_subslice()].
#'
#' @return A vector of the same class as `sv@x`, containing only the
#'   referenced sub-elements in the order they appear in `sv`.
#'
#' @seealso [unfurl()] to go from a furled vector to a `subvec`;
#'   [sv_subslice()] for the per-class slicing generic.
#'
#' @examples
#' \dontrun{
#' sv <- unfurl(obj)
#' furl(sv)          # returns obj, possibly sliced/reordered
#' }
#'
#' @export
furl <- new_generic("furl", "sv", function(sv, ...) S7_dispatch())

method(furl, class_any) <- function(sv, ...) {
  cli::cli_abort("{.arg sv} must be a {.cls subvec} object.")
}

method(furl, class_subvec) <- function(sv, ...) {
  if (length(sv) == 0L) {
    return(sv_subslice(sv@x, integer(0L), integer(0L)))
  }

  dec <- sv_decode(sv)
  i   <- dec$i
  j   <- dec$j

  # Contiguity check: all references to a given furled element must form a
  # single unbroken run; interleaved references cannot be represented as a
  # plain furled-vector slice.
  runs <- rle(i)
  if (anyDuplicated(runs$values)) {
    cli::cli_abort(c(
      "References to each furled element must be contiguous in {.arg sv}.",
      x = "Element index {runs$values[anyDuplicated(runs$values)]} appears in more than one run."
    ))
  }

  sv_subslice(sv@x, i, j, ...)
}
