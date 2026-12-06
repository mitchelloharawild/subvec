
#' Widths of sub-indexable objects
#'
#' `sv_widths()` is an S7 generic that returns the number of addressable
#' sub-elements for each element of a vector `x`. It is the sub-indexing
#' analogue of [base::lengths()].
#'
#' Package authors who want their class to participate in the subvec system
#' must implement this generic. The method should return an integer vector of
#' the same length as `x`, where each element gives the number of sub-indices
#' available within that element.
#'
#' @param x A vector of objects.
#' @param ... Additional arguments passed to methods.
#'
#' @return An integer vector of widths, the same length as `x`.
#'
#' @seealso [sv_subindex()] for the complementary extractor generic;
#'   [subvec()] for the constructor.
#'
#' @examples
#' # Implementing sv_widths for a custom class:
#' \dontrun{
#' S7::method(sv_widths, my_class) <- function(x, ...) {
#'   # return integer vector of widths, one per element of x
#' }
#' }
#'
#' @export
sv_widths <- new_generic("sv_widths", "x")

method(sv_widths, class_list) <- function(x, ...) lengths(x)
method(sv_widths, class_any)  <- function(x, ...) {
  if (is.null(x)) return(integer(0L))
  cli::cli_abort(
    "No {.fn sv_widths} method found for class {.cls {class(x)[[1]]}}. \\
    Objects of this class cannot be unfurled. \\
    Implement {.code method(sv_widths, <your_class>)} to register support."
  )
}

#' Extract sub-elements from a furled vector by index
#'
#' `sv_subindex()` is an S7 generic that extracts sub-elements from a furled
#' vector `x`. It is called internally by subvec when resolving a
#' `class_subvec` to its realised values.
#'
#' Package authors who want their class to participate in the subvec system
#' must implement this generic. The method receives:
#' - `i` — integer vector of element indices into `x` (same length as `j`)
#' - `j` — integer vector of within-element positions to extract
#'
#' The return value should be a vector of the same length as `i` and `j`.
#'
#' @param x A vector of objects (the single furled vector stored in `@x`).
#' @param i An integer vector of element indices into `x`.
#' @param j An integer vector of within-element positions to extract.
#' @param ... Additional arguments passed to methods.
#'
#' @return A vector of extracted sub-elements. The class of the return value is
#'   determined by the implementing method.
#'
#' @seealso [sv_widths()] for the complementary width generic; [subvec()] for
#'   the constructor; [unfurl()] to materialise a full subvec.
#'
#' @examples
#' # Implementing sv_subindex for a custom class:
#' \dontrun{
#' S7::method(sv_subindex, my_class) <- function(x, i, j, ...) {
#'   # extract sub-elements at position j within element i of x
#' }
#' }
#'
#' @export
sv_subindex <- new_generic("sv_subindex", "x", function(x, i, j, ...) S7_dispatch())

# For a plain list, sv_widths() uses lengths(), so sub-elements are list items.
method(sv_subindex, class_list) <- function(x, i, j, ...) {
  mapply(function(el, jj) el[[jj]], x[i], j, SIMPLIFY = TRUE)
}

#' Format sub-elements of a furled vector
#'
#' `sv_subformat()` is an S7 generic used by [unfurl()]'s `format` method to
#' produce display strings for each position in a `subvec`. The default method
#' formats each parent element and appends `[j]` to show the within-element
#' sub-index.
#'
#' @param x A furled vector (the `@x` slot of a `class_subvec`).
#' @param i An integer vector of element indices into `x`.
#' @param j An integer vector of within-element sub-indices.
#' @param ... Additional arguments passed to [base::format()].
#'
#' @return A character vector of the same length as `i` and `j`.
#'
#' @export
sv_subformat <- new_generic("sv_subformat", "x", function(x, i, j, ...) S7_dispatch())

method(sv_subformat, class_any) <- function(x, i, j, ...) {
  parent_fmt <- as.character(x)[i]
  paste0(parent_fmt, "[", j, "]")
}

#' Slice a furled vector to a selection of sub-elements
#'
#' `sv_subslice()` is an S7 generic called by [furl()] to produce a new
#' furled vector containing only the referenced sub-elements, in the order
#' they appear in the `subvec`. References must be contiguous per element
#' (checked by `furl()` before dispatch).
#'
#' The method receives flat `i`/`j` vectors (same length, one entry per
#' `subvec` position) and must return a new furled vector whose elements
#' correspond to each run of equal `i` values, sliced to the positions given
#' by the corresponding `j` values.
#'
#' @param x A furled vector (the `@x` slot of a `class_subvec`).
#' @param i An integer vector of element indices (contiguous runs guaranteed).
#' @param j An integer vector of within-element sub-indices.
#' @param ... Additional arguments passed to methods.
#'
#' @return A new furled vector of the same class as `x`, with
#'   `length(unique(i))` elements.
#'
#' @export
sv_subslice <- new_generic("sv_subslice", "x", function(x, i, j, ...) S7_dispatch())

