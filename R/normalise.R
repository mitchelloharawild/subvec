#' Merge the elements of a furled vector
#'
#' `sv_merge()` is an optional S7 generic that merges the elements of a furled
#' vector into fewer, larger ones, and drops sub-elements that no position of
#' the subvec uses. It is how [sv_normalise()] puts a subvec in a canonical
#' form: for a list, one element per type, holding only the values used (as the
#' vecvec package stores its values).
#'
#' A method returns `NULL` when there is nothing to change, or a list with
#'
#' * `x`: the new furled vector, and
#' * `map`: an integer vector with one entry per sub-element of the old `x`
#'   (length `sum(sv_widths(x))`), giving its global index in the new `x`, or
#'   `NA` if it was dropped (or became a missing value).
#'
#' The value at each mapped sub-element must not change: [sv_subindex()] of
#' the new `x` at the mapped position gives what it gave for the old one. The
#' number and widths of the elements may change. Sub-elements that `used`
#' marks as used must be kept, or mapped to `NA` only when they are missing
#' values.
#'
#' The default returns `NULL`: elements of other furled types (such as joint
#' distributions, whose sub-elements depend on each other) are never merged.
#' For a list, elements of the same type (identical prototypes, ignoring
#' names) are combined with [vctrs::vec_c()] in order of first
#' appearance, unused sub-elements are dropped, and elements that are only
#' missing values of no particular type (bare logical `NA`s, as from
#' `vec_c(sv, NA)`) become missing positions when other elements are used.
#'
#' Merging changes which positions share an element, so [furl()] of a merged
#' list subvec returns the merged elements. That is why subvecs aren't merged
#' unless asked to (with [sv_normalise()]), or a subclass's [sv_canonical()]
#' method does so for every result.
#'
#' @param x A furled vector (the `@x` slot of a `class_subvec`).
#' @param used A logical vector with one entry per sub-element of `x`: whether
#'   a position of the subvec refers to it.
#' @param ... Additional arguments passed to methods.
#'
#' @return `NULL`, or a list with elements `x` and `map`.
#'
#' @examples
#' sv_merge(list(1:2, 3:4, "a"), rep(TRUE, 5))
#' sv_merge(list(1:2, 3:4), c(TRUE, FALSE, FALSE, TRUE))
#'
#' @export
sv_merge <- new_generic("sv_merge", "x", function(x, used, ...) S7_dispatch())

method(sv_merge, class_any) <- function(x, used, ...) NULL

method(sv_merge, class_list) <- function(x, used, ...) {
  k <- length(x)
  if (k == 0L) return(NULL)
  widths <- vctrs::list_sizes(x)
  elem_of <- rep.int(seq_len(k), widths)
  n_used <- tabulate(elem_of[used], nbins = k)
  live <- n_used > 0L

  # Elements holding only missing values of no particular type don't keep an
  # element of their own next to values of other types.
  unspec <- logical(k)
  unspec[live] <- vapply(.subset(x, live), sv_is_unspecified, logical(1L))
  if (any(unspec) && !all(unspec[live])) live <- live & !unspec

  # Group the live elements by type, in order of first appearance.
  grp <- rep_len(NA_integer_, k)
  key <- vapply(.subset(x, live), sv_merge_key, integer(1L))
  grp[live] <- match(key, unique(key))

  if (all(live) && all(widths == n_used) && !anyDuplicated(grp)) return(NULL)

  # New positions: sub-elements that are kept, ordered by group then by
  # position.
  keep <- which(used & live[elem_of])
  ord <- keep[order(grp[elem_of[keep]], keep)]
  map <- rep_len(NA_integer_, length(elem_of))
  map[ord] <- seq_along(ord)

  members <- split(which(live), grp[live])
  out <- lapply(unname(members), function(e) {
    el <- if (length(e) == 1L) .subset2(x, e) else vctrs::vec_c(!!!unname(.subset(x, e)))
    u <- used[elem_of %in% e]
    if (all(u)) el else vctrs::vec_slice(el, u)
  })
  # Keep the class of a classed list (e.g. a list_of).
  if (is.object(x)) out <- vctrs::vec_restore(out, x)
  list(x = out, map = map)
}

# Is a list element only missing values of no particular type (a bare logical
# vector of NAs)?
sv_is_unspecified <- function(el) {
  is.logical(el) && is.null(attributes(el)) && all(is.na(el))
}

# The key list elements are merged by: elements with the same key have the
# same type and combine with vec_c(). Names are ignored.
sv_merge_key <- function(el) {
  sv_type_id(vctrs::vec_set_names(vec_ptype(el), NULL))
}

#' Put a subvec in canonical form
#'
#' `sv_normalise()` merges the furled elements of a subvec with [sv_merge()]
#' and drops the sub-elements no position uses, keeping the values at every
#' position. For a list, the result has one element per type, so operations
#' that cost an R call per element are as fast as for a single element.
#'
#' `sv_canonical()` is an S7 generic, dispatched on the subvec, called on the
#' result of every operation that builds a subvec (subsetting, combining,
#' casting, arithmetic, ...). The default returns `x` unchanged, so a subvec
#' keeps its elements and [furl()] can return them. A subclass that is always
#' canonical (as a vecvec, one element per type) defines
#' `method(sv_canonical, class_mine) <- function(x, ...) sv_normalise(x)`.
#' Construct it in canonical form too (e.g. call `sv_normalise()` in its
#' [unfurl()] method or constructor function).
#'
#' @param x A `subvec`.
#' @param ... Additional arguments passed to methods.
#'
#' @return A `subvec` of the same class, layout and values.
#'
#' @examples
#' x <- unfurl(list(1:2, 3:4, "a"))
#' furl(x)
#' furl(sv_normalise(x))
#' furl(sv_normalise(x[c(1, 4)]))
#'
#' @export
sv_normalise <- function(x) {
  if (!is_subvec(x)) {
    cli::cli_abort("{.arg x} must be a {.cls subvec}, not {.obj_type_friendly {x}}.")
  }
  sv_normalise_data(x)
}

#' @rdname sv_normalise
#' @export
sv_canonical <- new_generic("sv_canonical", "x", function(x, ...) S7_dispatch())

method(sv_canonical, class_any) <- function(x, ...) x
