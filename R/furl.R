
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
  class_subvec(x = x, i = seq_len(sum(w)))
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
#' Positions are grouped by the furled element they refer to, in order of
#' first appearance: each group becomes one element of the result, sliced to
#' the sub-elements the group refers to, in the order they appear. Positions
#' of different furled elements may be interleaved (as after reordering a
#' data frame), and a furled element may be reordered within itself.
#'
#' Positions that can't be represented are an error: a furled element can't
#' contain the same sub-element twice, so a `subvec` that repeats a position
#' (e.g. from [rep()]) can't be furled (use [vctrs::vec_unique()] first), and
#' missing positions can't be furled (remove them first). The mapping from
#' positions to elements of the result is not returned; it is determined by the
#' order of first appearance of each furled element.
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

  if (anyNA(i) || anyNA(j)) {
    cli::cli_abort(c(
      "Can't {.fn furl} a {.cls subvec} with missing positions.",
      i = "Missing positions: {which(is.na(i) | is.na(j))}.",
      i = "Remove them first, e.g. with {.code sv[!is.na(sv)]}."
    ))
  }

  # A sub-element can appear only once in a furled element.
  dup <- vctrs::vec_duplicate_detect(data_frame(i = i, j = j))
  if (any(dup)) {
    cli::cli_abort(c(
      "Can't {.fn furl} a {.cls subvec} that refers to a sub-element more than once.",
      x = "Positions {which(dup)} refer to a sub-element that appears \\
           more than once in {.arg sv}.",
      i = "A furled element can't contain the same sub-element twice.",
      i = "Use {.fn vctrs::vec_unique} to remove repeats, or keep the repeats \\
           in the {.cls subvec} (e.g. from {.fn rep})."
    ))
  }

  # Group positions by furled element, in order of first appearance. Within a
  # group the sub-elements keep the order they appear in.
  ord <- order(match(i, unique(i)))
  sv_subslice(sv@x, i[ord], j[ord], ...)
}
