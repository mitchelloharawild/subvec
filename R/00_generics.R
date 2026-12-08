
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
#'   [unfurl()] to wrap a furled vector in a subvec.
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

method(sv_widths, class_list) <- function(x, ...) vctrs::list_sizes(x)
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
#' @seealso [sv_widths()] for the complementary width generic; [unfurl()] to wrap a
#'   furled vector in a subvec.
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

# For a list, sv_widths() uses vctrs::list_sizes(), so sub-elements are the
# vctrs "rows" of each list element (vector elements, data frame rows, ...).
# Slicing uses vec_slice() and combining uses vec_c(), so classes are kept.
method(sv_subindex, class_list) <- function(x, i, j, ...) {
  values <- sv_list_values_at(x, i, j)
  if (!is.null(values)) return(values)
  # Elements of incompatible types cannot share a vector: keep each
  # sub-element as a length-1 slice in a list.
  sv_list_pieces(x, i, j)
}

# The values of the sub-elements of a list at (i, j), when the elements
# referenced have a common type (otherwise NULL). Computed with one vec_c() of
# the referenced elements and one vec_slice(), so the cost doesn't depend on
# the number of positions per element. Missing positions are missing values
# (of the type of the first element when none is referenced).
sv_list_values_at <- function(x, i, j) {
  ref <- sv_list_used(x, i)
  used <- ref$used
  if (length(used) == 0L) {
    proto <- if (length(x)) .subset2(x, 1L) else logical()
    return(vctrs::vec_slice(proto, rep_len(NA_integer_, length(i))))
  }
  elements <- unname(.subset(x, used))
  flat <- tryCatch(
    vctrs::vec_c(!!!elements),
    vctrs_error_incompatible_type = function(cnd) NULL
  )
  if (is.null(flat)) return(NULL)
  offsets <- cumsum(base::c(0L, vctrs::list_sizes(elements)))
  vctrs::vec_slice(flat, offsets[ref$at] + j)
}

# The elements of a list that `i` refers to (`used`, in order), and the
# position in `used` of each `i` (`at`, NA where `i` is). Counting rather than
# hashing, as `i` is in 1:length(x).
sv_list_used <- function(x, i) {
  k <- length(x)
  used <- which(tabulate(i, nbins = k) > 0L)
  slot <- rep_len(NA_integer_, k)
  slot[used] <- seq_along(used)
  list(used = used, at = slot[i])
}

# The type of the element each position refers to (NA for missing positions),
# numbered by sv_type_id(), computed once per element.
sv_list_types_at <- function(x, i) {
  ref <- sv_list_used(x, i)
  ids <- vapply(ref$used, function(e) sv_type_id(vec_ptype(.subset2(x, e))), integer(1L))
  ids[ref$at]
}

# The sub-elements of a list at (i, j), each as a length-1 slice (for elements
# of incompatible types). Computed by type, with sv_list_values_at().
sv_list_pieces <- function(x, i, j) {
  n <- length(i)
  pieces <- vector("list", n)
  type <- sv_list_types_at(x, i)
  for (g in unique(type[!is.na(type)])) {
    r <- which(type == g)
    pieces[r] <- vec_chop(sv_list_values_at(x, i[r], j[r]))
  }
  # Unknown elements: NA of the type of the first element.
  miss <- which(is.na(type))
  if (length(miss)) {
    pieces[miss] <- list(if (length(x)) vctrs::vec_slice(.subset2(x, 1L), NA_integer_) else NA)
  }
  pieces
}

#' Order sub-elements of a furled vector
#'
#' `sv_suborder()` is an S7 generic that gives the order of positions of a
#' `subvec`, used by [vctrs::vec_order()], [vctrs::vec_rank()], [sort()],
#' [order()], [xtfrm()] and the comparison operators `<`, `<=`, `>` and `>=`.
#' It returns an order proxy (see [vctrs::vec_proxy_order()]): a vector or
#' data frame, the same size as `i`, that vctrs can order.
#'
#' The proxy only needs to order positions within one `subvec`: `x < y`
#' combines `x` and `y` first and compares the ranks of their positions in the
#' combined `subvec`, so comparisons always agree with `sort()`. Positions that
#' are equal (by [sv_subequal()]) get the same rank, the lowest of any of them,
#' even when the order proxy separates them, so sorting also needs
#' [sv_subequal()] to work for `x`.
#'
#' When the order depends on the other positions (such as the default's order
#' of first appearance), a comparison of two positions on their own puts the
#' left one first, so `a < b` and `b < a` can both be `TRUE`. Base [rank()]
#' compares positions in pairs like this: use [vctrs::vec_rank()] or
#' `rank(xtfrm(x))` instead.
#'
#' The default orders positions by their furled elements (by the vctrs order
#' proxy of `x`, so a furled class that vctrs can't compare, such as a list,
#' sorts its elements in order of first appearance) and then by `j`, the
#' position within each element. The values of sub-elements aren't compared,
#' as they may not be orderable on their own (e.g. the marginals of a
#' multivariate distribution). Implement a method to order positions by the
#' values of sub-elements instead.
#'
#' The default needs the vctrs order proxy of `x`, so it errors for a furled
#' class that vctrs treats as a scalar (e.g. one with only `[` and `length()`
#' methods): implement a method for such a class.
#'
#' For a list, positions are ordered by the values of their sub-elements. When
#' these have no common type, they are ordered by type (in order of first
#' appearance) and then by value within each type.
#'
#' @param x A furled vector (the `@x` slot of a `class_subvec`).
#' @param i An integer vector of element indices into `x` (may be `NA`).
#' @param j An integer vector of within-element sub-indices (may be `NA`).
#' @param ... Additional arguments passed to methods.
#'
#' @return An order proxy (a vector or data frame) of the same size as `i`, in
#'   which missing positions are missing.
#'
#' @seealso [sv_subcompare()] for comparing positions of different subvecs
#'   with [vctrs::vec_compare()].
#'
#' @export
sv_suborder <- new_generic("sv_suborder", "x", function(x, i, j, ...) S7_dispatch())

method(sv_suborder, class_any) <- function(x, i, j, ...) {
  proxy <- sv_furled_proxy(x, vec_proxy_order, "order", generic = "sv_suborder")
  data_frame(x = vec_slice(proxy, i), j = j, .name_repair = "minimal")
}

method(sv_suborder, class_list) <- function(x, i, j, ...) {
  values <- sv_list_values_at(x, i, j)
  if (!is.null(values)) return(sv_bare_proxy(vec_proxy_order(values)))

  # No common type: order by type (in order of first appearance), then by value
  # within each type.
  type <- sv_list_types_at(x, i)
  type <- match(type, unique(type[!is.na(type)]))
  rank <- rep(NA_integer_, length(i))
  for (g in unique(type[!is.na(type)])) {
    r <- which(type == g)
    rank[r] <- vec_rank(sv_list_values_at(x, i[r], j[r]), ties = "min", incomplete = "na")
  }
  type[is.na(rank)] <- NA_integer_
  data_frame(type = type, rank = rank)
}

#' Compare sub-elements of furled vectors
#'
#' `sv_subcompare()` is an S7 generic that gives the comparison proxy of
#' positions of a `subvec` (see [vctrs::vec_proxy_compare()]), used by
#' [vctrs::vec_compare()]. Unlike the order proxy of [sv_suborder()], it
#' compares positions of different subvecs, so it can't depend on the other
#' positions of `x` (such as their order of first appearance): it must have
#' the same layout (columns and their types) for every furled vector of a
#' class, and mean the same for each.
#'
#' It should agree with [sv_suborder()] wherever it can be defined. The
#' comparison operators (`<`, `<=`, `>` and `>=`) don't use it: they rank both
#' sides together with [sv_suborder()], so they also work for furled classes
#' that can't be compared on their own.
#'
#' The default compares the furled elements of positions by the vctrs
#' comparison proxy of `x`, and then `j`. It errors when vctrs can't compare
#' the furled class (e.g. a list or a record with list fields, which sort by
#' first appearance instead), or treats it as a scalar.
#'
#' For a list, positions compare by the values of their sub-elements, which
#' must have a common type (numbers compare as doubles).
#'
#' @inheritParams sv_suborder
#'
#' @return A comparison proxy (a vector or data frame) of the same size as
#'   `i`, in which missing positions are missing.
#'
#' @export
sv_subcompare <- new_generic("sv_subcompare", "x", function(x, i, j, ...) S7_dispatch())

method(sv_subcompare, class_any) <- function(x, i, j, ...) {
  proxy <- sv_furled_proxy(x, vec_proxy_compare, "compare", ..., generic = "sv_subcompare")
  # Missing positions are missing in every column.
  j[is.na(i)] <- NA_integer_
  data_frame(x = vec_slice(proxy, i), j = j, .name_repair = "minimal")
}

method(sv_subcompare, class_list) <- function(x, i, j, ...) {
  values <- tryCatch(
    sv_list_values_at(x, i, j) %||% vctrs::vec_c(!!!sv_list_pieces(x, i, j)),
    vctrs_error_incompatible_type = function(cnd) {
      cli::cli_abort(
        c(
          "Can't compare positions of a {.cls subvec} of {.cls list} whose values \\
            have no common type.",
          "i" = "{.fn sort} orders them by type first, within one subvec."
        ),
        parent = cnd,
        call = NULL
      )
    }
  )
  p <- sv_bare_proxy(vec_proxy_compare(values %||% logical(), ...))
  # Numbers of different types (e.g. integer and double) compare as numbers.
  if (is.logical(p) || is.integer(p)) p <- as.double(p)
  p
}

#' Format sub-elements of a furled vector
#'
#' `sv_subformat()` is an S7 generic used by [unfurl()]'s `format` method to
#' produce display strings for each position in a `subvec`. The default method
#' formats each parent element and appends `[j]` (omitted when the element has width 1) to show the within-element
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
  parent_fmt <- format(x, trim = TRUE, justify = "none")[i]
  suffix <- ifelse(sv_widths(x)[i] == 1L, "", paste0("[", j, "]"))
  out <- paste0(parent_fmt, suffix)
  out[is.na(i) | is.na(j)] <- NA_character_
  out
}

# For a list, format the value of each sub-element.
method(sv_subformat, class_list) <- function(x, i, j, ...) {
  values <- sv_subindex(x, i, j)
  fmt_one <- function(v) {
    if (is.data.frame(v)) {
      do.call(paste, c(lapply(v, format), sep = " "))
    } else {
      paste(format(v, ...), collapse = " ")
    }
  }
  if (is.data.frame(values)) {
    out <- fmt_one(values)
  } else if (is.list(values) && !is.object(values)) {
    out <- vapply(values, fmt_one, character(1L))
  } else {
    out <- format(values, ...)
  }
  out <- as.character(out)
  out[is.na(i) | is.na(j)] <- NA_character_
  out
}

#' Slice a furled vector to a selection of sub-elements
#'
#' `sv_subslice()` is an S7 generic called by [furl()] to produce a new
#' furled vector containing only the referenced sub-elements.
#'
#' The method receives flat `i`/`j` vectors (same length, one entry per
#' `subvec` position, in position order, including missing positions) and
#' decides how to represent them: how positions are grouped into elements of
#' the result and in what order, and whether repeated positions (the same
#' `(i, j)` more than once) and missing positions (`NA`) are allowed, kept or
#' an error. [sv_subslice_groups()] does the usual grouping (by furled element,
#' in order of first appearance) and checks.
#'
#' For a list, positions are grouped by element in order of first appearance,
#' each group is the [vctrs::vec_slice()] of its element at its `j`s (so
#' repeats are kept), and missing positions are an error. For `NULL` (a
#' `subvec` with no furled vector) the result is `NULL`, and missing positions
#' are an error.
#'
#' @param x A furled vector (the `@x` slot of a `class_subvec`).
#' @param i An integer vector of element indices into `x` (may be `NA`).
#' @param j An integer vector of within-element sub-indices (may be `NA`).
#' @param ... Additional arguments passed to methods.
#'
#' @return A new furled vector, usually of the same class as `x`.
#'
#' @seealso [sv_subslice_groups()] to group positions in a method.
#'
#' @export
sv_subslice <- new_generic("sv_subslice", "x", function(x, i, j, ...) S7_dispatch())

# For a list, each element of x at its first appearance becomes the
# vec_slice() of that element at its j (repeats are kept, NA is an error).
method(sv_subslice, class_list) <- function(x, i, j, ...) {
  g <- sv_subslice_groups(i, j, repeats = "allow")
  .mapply(function(i, j) vctrs::vec_slice(x[[i]], j), list(g$i, g$j), NULL)
}

method(sv_subslice, NULL) <- function(x, i, j, ...) {
  sv_subslice_groups(i, j)
  NULL
}


#' Equality of sub-elements of a furled vector
#'
#' `sv_subequal()` is an S7 generic that gives the equality proxy of positions
#' of a `subvec`, used by [vctrs::vec_proxy_equal()] and so by `==`, [unique()],
#' [duplicated()], [vctrs::vec_match()], [vctrs::vec_unique()] and friends. It
#' returns an equality proxy (see [vctrs::vec_proxy_equal()]): a vector or data
#' frame, the same size as `i`, in which equal positions have equal rows.
#'
#' The default identifies a position by what it refers to: the equality proxy
#' of its furled element `i`, and `j`. Sub-elements are often summaries of
#' their furled element (e.g. the marginals of a multivariate distribution), so
#' their values aren't compared: the variates of an independent multivariate
#' normal are different even when their marginals are equal.
#'
#' The default needs the vctrs equality proxy of `x`, so it errors for a furled
#' class that vctrs treats as a scalar (e.g. one with only `[` and `length()`
#' methods): implement a method for such a class.
#'
#' For a list, sub-elements are independent values (as in the vecvec package),
#' so positions are equal when their values are equal. Values of different
#' types (by [vctrs::vec_ptype()]) are never equal.
#'
#' The proxy must have the same layout (columns and their types) for every
#' furled vector of a class, as proxies of different `subvec`s are compared.
#' Missing positions (`NA` in `i` or `j`) must be missing in every column.
#'
#' @param x A furled vector (the `@x` slot of a `class_subvec`).
#' @param i An integer vector of element indices into `x` (may be `NA`).
#' @param j An integer vector of within-element sub-indices (may be `NA`).
#' @param ... Additional arguments passed to methods.
#'
#' @return An equality proxy (a vector or data frame) of the same size as `i`.
#'
#' @export
sv_subequal <- new_generic("sv_subequal", "x", function(x, i, j, ...) S7_dispatch())

method(sv_subequal, class_any) <- function(x, i, j, ...) {
  proxy <- sv_furled_proxy(x, vec_proxy_equal, "match", ..., generic = "sv_subequal")
  at_i <- vec_slice(proxy, i)
  # Missing positions are missing in every column.
  at_j <- j
  at_j[is.na(i)] <- NA_integer_
  data_frame(x = at_i, j = at_j, .name_repair = "minimal")
}

# For a list, positions are equal when their values are equal. As in vecvec,
# the proxy has a type (numbered in the order types are first seen in the
# session, the same for every list), numeric and character columns for values
# of those types, and an object column for other values.
method(sv_subequal, class_list) <- function(x, i, j, ...) {
  n <- length(i)
  type <- rep_len(NA_integer_, n)
  num <- rep_len(0, n)
  chr <- rep_len("", n)
  obj <- rep(list(FALSE), n)

  known <- !is.na(i) & !is.na(j)
  if (any(known)) {
    row_type <- sv_list_types_at(x, i)
    for (g in unique(row_type[known])) {
      r <- which(known & row_type == g)
      values <- sv_list_values_at(x, i[r], j[r])
      p <- vec_proxy_equal(values, ...)
      if (is.data.frame(p) || !typeof(p) %in% c("logical", "integer", "double", "character")) {
        obj[r] <- vec_chop(p)
      } else {
        v <- unclass(p)
        attributes(v) <- NULL
        if (is.character(v)) chr[r] <- v else num[r] <- as.double(v)
      }
      type[r] <- g
      miss <- r[vec_detect_missing(p)]
      known[miss] <- FALSE
    }
  }

  # Missing positions and values are missing in every column. A missing double
  # keeps its value, so NA and NaN differ (as in vctrs).
  miss <- !known
  type[miss] <- NA_integer_
  num[miss & !is.na(num)] <- NA_real_
  chr[miss] <- NA_character_
  obj[miss] <- list(NULL)
  data_frame(type = type, num = num, chr = chr, obj = obj)
}

# Types are numbered in the order they're first seen in the session; types are
# the same when their prototypes are identical.
sv_types <- new.env(parent = emptyenv())
sv_types$ptypes <- list()

sv_type_id <- function(ptype) {
  for (k in seq_along(sv_types$ptypes)) {
    if (identical(sv_types$ptypes[[k]], ptype)) return(k)
  }
  id <- length(sv_types$ptypes) + 1L
  sv_types$ptypes[[id]] <- ptype
  id
}

#' Wrap other values in the type of a furled vector
#'
#' `sv_wrap()` is an optional S7 generic that decides how a `subvec` combines
#' with, is cast from, or is assigned values that aren't subvecs (as in
#' [vctrs::vec_c()], `dplyr::bind_rows()`, `[<-` and `==`). It returns `value`
#' as a furled vector of the type of `x`, or `NULL` if that type can't hold it.
#'
#' * When it returns a furled vector, `value` becomes a `subvec` (each value is
#'   one position), so combining gives a `subvec`.
#' * When it returns `NULL`, combining drops the `subvec` to the values of its
#'   sub-elements (see [subvalues()]) and gives their common type with `value`.
#'   This errors when there is no common type.
#'
#' The default returns `NULL`. For a list, `value` is wrapped as `list(value)`
#' (a single element holding the values, as the vecvec package does), so
#' subvecs of lists combine with anything.
#'
#' The furled vector returned must have one sub-element per value of `value`,
#' in order (its [sv_widths()] must sum to `vctrs::vec_size(value)`). It is
#' also called with zero-length prototypes, to find the common type. Values
#' that are missing (by [vctrs::vec_detect_missing()]) become missing positions.
#'
#' `x` is only used for dispatch and may be a zero-length prototype. A subclass
#' of `class_subvec` can also replace the vctrs methods (see [sv_register()]).
#'
#' @param x A furled vector (the `@x` slot of a `class_subvec`).
#' @param value A vector that isn't a `subvec`.
#' @param ... Additional arguments passed to methods.
#'
#' @return A furled vector of the type of `x` holding `value`, or `NULL`.
#'
#' @examples
#' sv_wrap(list(), 1:3)
#' sv_wrap(letters, "a")
#'
#' # Lists wrap, so combining gives a subvec
#' vctrs::vec_c(unfurl(list(1:2)), 3)
#'
#' @export
sv_wrap <- new_generic("sv_wrap", "x", function(x, value, ...) S7_dispatch())

method(sv_wrap, class_any) <- function(x, value, ...) NULL

method(sv_wrap, class_list) <- function(x, value, ...) list(value)
