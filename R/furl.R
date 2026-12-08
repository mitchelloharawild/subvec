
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
  class_subvec(x = x)
}

method(unfurl, class_subvec) <- function(x, ...) {
  x
}

#' Extract the sliced furled vector from a subvec
#'
#' @description
#' `furl()` is the inverse of [unfurl()]: given a `class_subvec`, it returns
#' the furled vector `@x` sliced to the positions referenced by the `subvec`.
#'
#' `furl()` only decodes the positions to the furled element (`i`) and the
#' sub-element within it (`j`), and passes them to [sv_subslice()] in position
#' order, including missing positions. The method for the furled class decides
#' how positions are grouped into elements of the result, in what order, and
#' whether repeated or missing positions are allowed (see
#' [sv_subslice_groups()] for the usual choices).
#'
#' For a list, positions are grouped by the furled element they refer to, in
#' order of first appearance: each group becomes one element of the result,
#' sliced to the sub-elements the group refers to, in the order they appear.
#' Repeated positions are kept (a list element can hold a value twice) and
#' missing positions are an error (remove them first, e.g. with
#' `sv[!is.na(sv)]`).
#'
#' The mapping from positions to elements of the result is not returned.
#'
#' @param sv A `class_subvec` object.
#' @param ... Passed to [sv_subslice()].
#'
#' @return A furled vector of the class `sv_subslice()` returns for `sv@x`
#'   (usually the class of `sv@x`). For a `subvec` with no furled vector (all
#'   positions missing, or empty), `NULL`.
#'
#' @seealso [unfurl()] to go from a furled vector to a `subvec`;
#'   [sv_subslice()] for the per-class slicing generic.
#'
#' @examples
#' sv <- unfurl(list(1:3, letters[1:2]))
#' furl(sv)
#' furl(sv[c(4, 2, 5, 2)])
#'
#' @export
furl <- new_generic("furl", "sv", function(sv, ...) S7_dispatch())

method(furl, class_any) <- function(sv, ...) {
  cli::cli_abort("{.arg sv} must be a {.cls subvec} object.")
}

method(furl, class_subvec) <- function(sv, ...) {
  at <- sv_decode(sv)
  sv_subslice(sv_get_x(sv), at$i, at$j, ...)
}

#' Group positions for slicing a furled vector
#'
#' `sv_subslice_groups()` does the common grouping and checks for an
#' [sv_subslice()] method: it groups positions by the furled element they refer
#' to, in order of first appearance, keeping the order of the sub-elements
#' within each group. It optionally errors on missing or repeated positions.
#'
#' @param i An integer vector of element indices, one per position (may be
#'   `NA`).
#' @param j An integer vector of within-element sub-indices, the same length as
#'   `i` (may be `NA`).
#' @param na What to do with missing positions (`NA` in `i` or `j`): `"error"`
#'   or `"drop"` them.
#' @param repeats What to do when a sub-element is referenced by more than one
#'   position: `"error"` or `"allow"` them (each repeat is kept in its group).
#' @param call The execution environment for errors, see
#'   [rlang::abort()].
#'
#' @return A list with:
#'   - `i`: the furled element of each group, an integer vector in order of
#'     first appearance;
#'   - `j`: a list of integer vectors, the sub-elements of each group in the
#'     order they appear.
#'
#'   Element `k` of the result of `sv_subslice()` is usually element `i[[k]]`
#'   of `x` sliced to `j[[k]]`.
#'
#' @seealso [sv_subslice()], [furl()].
#'
#' @examples
#' sv_subslice_groups(c(2L, 1L, 2L), c(1L, 3L, 2L))
#' sv_subslice_groups(c(1L, NA, 1L), c(2L, NA, 2L), na = "drop", repeats = "allow")
#'
#' # In an sv_subslice() method
#' \dontrun{
#' S7::method(sv_subslice, my_class) <- function(x, i, j, ...) {
#'   g <- sv_subslice_groups(i, j)
#'   my_class(Map(function(i, j) x[[i]][j], g$i, g$j))
#' }
#' }
#'
#' @export
sv_subslice_groups <- function(i, j, na = c("error", "drop"),
                               repeats = c("error", "allow"), call = NULL) {
  na <- rlang::arg_match(na)
  repeats <- rlang::arg_match(repeats)
  i <- as.integer(i)
  j <- as.integer(j)
  if (length(i) != length(j)) {
    cli::cli_abort("{.arg i} and {.arg j} must have the same length.", call = call)
  }

  miss <- is.na(i) | is.na(j)
  if (any(miss)) {
    if (na == "error") {
      cli::cli_abort(c(
        "Can't {.fn furl} a {.cls subvec} with missing positions.",
        i = "Missing positions: {which(miss)}.",
        i = "Remove them first, e.g. with {.code sv[!is.na(sv)]}."
      ), call = call)
    }
    i <- i[!miss]
    j <- j[!miss]
  }

  if (repeats == "error") {
    dup <- vec_duplicate_detect(data_frame(i = i, j = j))
    if (any(dup)) {
      cli::cli_abort(c(
        "Can't {.fn furl} a {.cls subvec} that refers to a sub-element more than once.",
        x = "Positions {which(!miss)[dup]} refer to a sub-element that appears \\
             more than once in {.arg sv}.",
        i = "A furled element of this type can't contain the same sub-element twice.",
        i = "Use {.fn vctrs::vec_unique} to remove repeats first."
      ), call = call)
    }
  }

  groups <- vec_group_loc(i)
  list(i = groups$key, j = lapply(groups$loc, function(loc) j[loc]))
}
