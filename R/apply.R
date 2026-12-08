# ------------------------------------------------------------------------------
# Computing on the furled objects
# ------------------------------------------------------------------------------
#
# The sub-elements of a subvec are parts of its furled objects (e.g. the
# variates of a multivariate distribution), which often can't be computed on
# separately without losing their joint structure. So computation goes through
# the furled vector: sv_apply() calls a function once on the furled elements
# that are referenced, and either re-wraps the result (a furled vector of the
# same widths) as a subvec, or picks the part of the result for each position
# with an explicit `.part` function (sv_part_matrix(), sv_part_cols(),
# sv_part_index() or the method author's own). sv_mapply() does the same for
# several subvecs, once per combination of furled elements.

#' Compute on the furled objects of a subvec
#'
#' `sv_apply()` computes `.f` on the furled objects of a subvec. `.f` is called
#' once, on the furled elements that `x` refers to (in order of `@x`, each
#' once), so the work is proportional to the number of furled objects rather
#' than the number of positions, and the joint structure of each furled object
#' (e.g. the correlation between the variates of a multivariate distribution)
#' is available to `.f`.
#'
#' What is returned depends on `.part`:
#'
#' - With `.part = NULL`, `.f` must return a furled vector with the same
#'   widths (see [sv_widths()]) as the furled vector it was given, such as a
#'   linear transformation of multivariate distributions. The result is a
#'   subvec of the same class and positions as `x`, whose furled vector is the
#'   result of `.f`, so joint structure is kept.
#' - Otherwise `.part(result, i, j)` picks the value of each position `(i, j)`
#'   (furled element `i` of the vector `.f` was given, and its sub-element `j`)
#'   from the result of `.f`. The method author knows the shape of the result,
#'   so says how to index it: [sv_part_matrix()] for a matrix with a row per
#'   furled element and a column per sub-element, [sv_part_cols()] for a list
#'   with a matrix per furled element, [sv_part_index()] for a furled vector,
#'   or any function of `(x, i, j)`.
#'
#' If `x` refers to no furled elements (it is empty, or all its positions are
#' missing), `.f` isn't called: the result is `x` without furled values (for
#' `.part = NULL`), or a logical vector of `NA`.
#'
#' @param x A `class_subvec` object.
#' @param .f A function (or anything [rlang::as_function()] accepts, such as
#'   the name of a function or a formula) called once with the furled elements
#'   referenced by `x` as its first argument.
#' @param ... Further arguments passed to `.f`.
#' @param .part `NULL`, or a function of `(x, i, j)` returning the part of the
#'   result `x` of `.f` for each position `(i, j)`, as a vector of the size of
#'   `i`. It is never given missing positions.
#'
#' @return With `.part = NULL`, a subvec like `x` whose furled vector is the
#'   result of `.f`. Otherwise a vector of the size of `x` with the part of
#'   the result for each position, missing (`NULL` for a list) at missing
#'   positions.
#'
#' @seealso [sv_apply_fn()] to define methods with `sv_apply()`;
#'   [sv_mapply()] for several subvecs; [subvalues()] for the sub-elements
#'   themselves.
#'
#' @examples
#' sv <- unfurl(list(c(1, 2), c(10, 20, 30)))
#'
#' # A furled vector with the same widths: re-wrapped as a subvec
#' sv_apply(sv, function(x) lapply(x, function(v) v / sum(v)))
#'
#' # The part of a matrix result for each position
#' means <- function(x) {
#'   out <- matrix(NA_real_, length(x), max(lengths(x)))
#'   for (r in seq_along(x)) out[r, seq_along(x[[r]])] <- cumsum(x[[r]])
#'   out
#' }
#' sv_apply(rev(sv), means, .part = sv_part_matrix)
#' @export
sv_apply <- function(x, .f, ..., .part = NULL) {
  if (!is_subvec(x)) {
    cli::cli_abort("{.arg x} must be a {.cls subvec}, not {.obj_type_friendly {x}}.")
  }
  .f <- rlang::as_function(.f)
  if (!is.null(.part)) .part <- rlang::as_function(.part)

  index <- sv_index(x)
  furled <- sv_get_x(x)
  breaks <- sv_compute_breaks(furled)
  bare <- sv_index_bare(x)
  n <- length(bare)
  ok <- which(!is.na(bare))

  # Nothing is referenced: .f isn't called on zero furled elements.
  if (length(ok) == 0L) {
    if (is.null(.part)) return(sv_rebuild(x, NULL, index))
    return(rep(NA, n))
  }

  # Only the referenced furled elements are computed on, each once.
  cmp <- sv_compact(furled, bare, breaks)
  res <- .f(cmp$x, ...)

  if (is.null(.part)) {
    sv_check_widths(res, diff(cmp$breaks), "{.arg .f}")
    attributes(cmp$idx) <- attributes(index)
    return(sv_rebuild(x, res, cmp$idx))
  }

  at <- sv_locate(cmp$idx[ok], cmp$breaks)
  values <- .part(res, at$i, at$j)
  if (vec_size(values) != length(ok)) {
    cli::cli_abort(
      c(
        "{.arg .part} must return a value for each position it is given.",
        "i" = "It was given {length(ok)} position{?s}, and returned {vec_size(values)}."
      ),
      call = rlang::caller_env()
    )
  }
  if (length(ok) == n) return(values)
  vec_assign(vec_init(values, n), ok, values)
}

# Check that `res` is a furled vector with widths `widths`.
sv_check_widths <- function(res, widths, what, call = rlang::caller_env(2L)) {
  res_widths <- tryCatch(sv_widths(res), error = function(cnd) NULL)
  if (is.null(res_widths)) {
    cli::cli_abort(
      c(
        paste(what, "must return a furled vector (with an {.fn sv_widths} method), not {.obj_type_friendly {res}}."),
        "i" = "Give {.arg .part} to pick the value of each position from another result."
      ),
      call = call
    )
  }
  if (!identical(as.integer(res_widths), as.integer(widths))) {
    cli::cli_abort(
      c(
        paste(what, "must return a furled vector with the same widths as the one it is given."),
        "i" = "It was given widths {widths}, and returned widths {res_widths}.",
        "i" = "Give {.arg .part} to pick the value of each position from another result."
      ),
      call = call
    )
  }
  invisible(res)
}

#' Define a function that computes on the furled objects of a subvec
#'
#' `sv_apply_fn()` is a function factory that wraps `.f` for subvecs: the
#' returned function has the arguments of `.f`, and calls [sv_apply()] on its
#' first argument (a subvec) with the other arguments and `.part`. It is a
#' convenient way to define methods for a subclass of [class_subvec].
#'
#' @param .f A function whose first argument is the furled vector (not `...`).
#' @inheritParams sv_apply
#'
#' @return A function with the same arguments as `.f`, whose first argument is
#'   a subvec.
#'
#' @examples
#' cumsum_parts <- sv_apply_fn(function(x, scale = 1) lapply(x, function(v) cumsum(v) * scale))
#' cumsum_parts(unfurl(list(1:3, 4:5)), scale = 10)
#'
#' \dontrun{
#' # A method for a subclass of class_subvec, whose furled vector has a
#' # mean() method giving a matrix of means (furled elements x sub-elements)
#' `mean.mypkg::variates` <- sv_apply_fn(mean, .part = sv_part_matrix)
#' }
#' @export
sv_apply_fn <- function(.f, .part = NULL) {
  if (!is.function(.f)) {
    cli::cli_abort("{.arg .f} must be a function, not {.obj_type_friendly {(.f)}}.")
  }
  if (!is.null(.part) && !is.function(.part)) {
    cli::cli_abort("{.arg .part} must be a function or {.code NULL}, not {.obj_type_friendly {(.part)}}.")
  }
  fmls <- formals(args(.f))
  if (length(fmls) == 0L || names(fmls)[[1L]] == "...") {
    cli::cli_abort(
      "{.arg .f} must have a first argument (other than {.code ...}) to pass the furled vector to."
    )
  }
  arg_names <- names(fmls)[-1L]
  call_args <- rlang::syms(arg_names)
  names(call_args) <- arg_names
  # `...` is passed on unnamed
  names(call_args)[arg_names == "..."] <- ""

  rlang::new_function(
    args = fmls,
    body = rlang::expr(
      subvec::sv_apply(!!rlang::sym(names(fmls)[[1L]]), .f, !!!call_args, .part = .part)
    ),
    env = rlang::new_environment(list(.f = .f, .part = .part), parent = rlang::caller_env())
  )
}

#' Parts of a result for positions of a subvec
#'
#' These functions are `.part` arguments of [sv_apply()] and [sv_apply_fn()]:
#' they pick, from the result of a function computed on furled elements, the
#' part for each position `(i, j)` (furled element `i`, sub-element `j`).
#'
#' - `sv_part_matrix()`: `x[i, j]` of a matrix (or data frame) with a row per
#'   furled element and a column per sub-element (padded, e.g. with `NA`, for
#'   narrower elements). For example, the means of multivariate distributions.
#' - `sv_part_cols()`: column `j` of `x[[i]]`, for a list with a matrix (or
#'   data frame) per furled element, and a column per sub-element. The result
#'   is a list with a vector per position. For example, random draws from
#'   multivariate distributions (a row per draw), which keep their joint
#'   structure across positions that share a furled element.
#' - `sv_part_index()`: [sv_subindex()] of `x`, for a result that is itself a
#'   furled vector (but with different widths, so it can't be re-wrapped).
#'
#' @param x The result of a function computed on furled elements.
#' @param i An integer vector of furled element indices into `x`.
#' @param j An integer vector of sub-element positions (the same size as `i`).
#'
#' @return A vector of the same size as `i`.
#'
#' @examples
#' m <- matrix(c(1, 10, 2, 20, NA, 30), nrow = 2)
#' sv_part_matrix(m, i = c(2, 1, 2), j = c(1, 2, 3))
#'
#' draws <- list(matrix(1:4, 2), matrix(1:6, 2))
#' sv_part_cols(draws, i = c(2, 1), j = c(3, 1))
#'
#' sv_part_index(list(1:2, 3:5), i = c(2, 1), j = c(3, 1))
#' @name sv_part
NULL

#' @rdname sv_part
#' @export
sv_part_matrix <- function(x, i, j) {
  if (is.data.frame(x)) return(sv_part_df(x, i, j))
  if (length(dim(x)) != 2L) {
    cli::cli_abort(
      "{.fn sv_part_matrix} needs a matrix or data frame, not {.obj_type_friendly {x}}.",
      call = NULL
    )
  }
  sv_check_part_rows(i, nrow(x), "a matrix")
  sv_check_part_cols(j, ncol(x), "a matrix")
  x[cbind(i, j)]
}

#' @rdname sv_part
#' @export
sv_part_cols <- function(x, i, j) {
  if (!vec_is_list(x)) {
    cli::cli_abort(
      "{.fn sv_part_cols} needs a list of matrices or data frames, not {.obj_type_friendly {x}}.",
      call = NULL
    )
  }
  sv_check_part_rows(i, length(x), "a list")
  .mapply(
    function(ii, jj) {
      el <- x[[ii]]
      if (!is.data.frame(el) && length(dim(el)) != 2L) {
        cli::cli_abort(
          "{.fn sv_part_cols} needs a list of matrices or data frames, not a list of {.obj_type_friendly {el}}.",
          call = NULL
        )
      }
      sv_check_part_cols(jj, ncol(el), "a list element")
      if (is.data.frame(el)) el[[jj]] else el[, jj]
    },
    list(i, j),
    NULL
  )
}

#' @rdname sv_part
#' @export
sv_part_index <- function(x, i, j) {
  sv_subindex(x, i, j)
}

sv_check_part_rows <- function(i, n, what) {
  if (length(i) && max(i) > n) {
    cli::cli_abort(
      c(
        "Can't find furled element {max(i)} in {what} with {n} row{?s}.",
        "i" = "Results need a row (or element) for each furled element they're computed on."
      ),
      call = NULL
    )
  }
}

sv_check_part_cols <- function(j, ncol, what) {
  if (length(j) && max(j) > ncol) {
    cli::cli_abort(
      c(
        "Can't find sub-element {max(j)} in {what} with {ncol} column{?s}.",
        "i" = "Results need a column for each sub-element of the widest furled element."
      ),
      call = NULL
    )
  }
}

# Row `i`, column `j` of a data frame, combined across columns.
sv_part_df <- function(x, i, j) {
  sv_check_part_rows(i, nrow(x), "a data frame")
  sv_check_part_cols(j, length(x), "a data frame")
  if (length(i) == 0L) return(vec_ptype_common(!!!unname(as.list(x))))
  pos <- split(seq_along(j), j)
  pieces <- lapply(names(pos), function(col) vec_slice(x[[as.integer(col)]], i[pos[[col]]]))
  out <- vec_c(!!!pieces)
  vec_slice(out, order(unlist(pos, use.names = FALSE)))
}

# ------------------------------------------------------------------------------
# Several subvecs
# ------------------------------------------------------------------------------

#' Compute on the furled objects of several subvecs
#'
#' `sv_mapply()` is the analogue of [sv_apply()] for several subvecs, as
#' `vecvec_mapply()` is in the vecvec package. The subvecs in `.l` are recycled
#' to a common size, and their positions are grouped by the combination of
#' furled objects they refer to (one from each subvec). `.f` is called once
#' per group, for all of its positions, as
#'
#' ```
#' .f(x, i, j, ...)
#' ```
#'
#' - `x`: a list with an element for each subvec in `.l`: the furled object
#'   (a furled vector of size one) it refers to in this group.
#' - `i`: an integer vector with a value for each subvec in `.l`, identifying
#'   its furled object. Subvecs with the same value of `i` refer to the same
#'   furled object, so their positions are jointly related (e.g. variates of
#'   one multivariate distribution), and `.f` can use that joint structure.
#' - `j`: a list with an integer vector for each subvec in `.l`: the
#'   sub-element of its furled object at each position of the group.
#'
#' Furled objects are identified by value, as positions are for `==` (see
#' [sv_subequal()]): equal furled objects are the same object, wherever they
#' are stored.
#'
#' Arguments of `.l` that aren't subvecs are treated as a subvec of a list
#' with a single element: the value, `unfurl(list(value))`.
#'
#' Positions where any subvec is missing aren't passed to `.f`, and are
#' missing in the result.
#'
#' @param .l A list of subvecs (or other vectors) of sizes that recycle to a
#'   common size.
#' @param .f A function called once for each group of positions, as described
#'   above.
#' @param ... Further arguments passed to `.f`.
#' @param .simplify If `FALSE` (the default), `.f` returns a furled vector of
#'   size one, whose sub-elements are the values of the group's positions (in
#'   order), and the result is a subvec of these. Joint structure within a
#'   group (such as the covariance of sums of variates of the same
#'   distributions) is kept; groups are independent. If `TRUE`, `.f` returns a
#'   vector with a value for each position of the group, and the result is a
#'   vector of these.
#'
#' @return If `.simplify` is `FALSE`, a subvec with the class of the first
#'   subvec in `.l`. Otherwise a vector. Either is of the common size of `.l`.
#'
#' @seealso [sv_apply()] for a single subvec.
#'
#' @examples
#' a <- unfurl(list(1:3, c(10, 20)))
#' b <- unfurl(list(c(100, 200), 1000))
#'
#' # Called once per combination of furled elements
#' sv_mapply(list(a, b[c(1, 2, 3, 1, 2)]), function(x, i, j) {
#'   list(x[[1]][[1]][j[[1]]] + x[[2]][[1]][j[[2]]])
#' })
#'
#' # Whether positions share a furled object
#' sv_mapply(list(a, a[c(2, 1, 4, 3, 5)]), function(x, i, j) {
#'   rep(i[[1]] == i[[2]], length(j[[1]]))
#' }, .simplify = TRUE)
#' @export
sv_mapply <- function(.l, .f, ..., .simplify = FALSE) {
  if (!vec_is_list(.l) || length(.l) == 0L) {
    cli::cli_abort("{.arg .l} must be a list of at least one vector.")
  }
  .f <- rlang::as_function(.f)
  .l <- unname(.l)
  is_sv <- vapply(.l, is_subvec, logical(1L))
  .l[!is_sv] <- lapply(.l[!is_sv], function(v) unfurl(list(v)))
  template <- .l[[which(is_sv)[1L] %|% 1L]]

  # Decode each subvec, and recycle the positions to a common size.
  at <- lapply(.l, function(sv) {
    loc <- sv_decode(sv)
    data_frame(i = loc$i, j = loc$j)
  })
  at <- vec_recycle_common(!!!at, .call = rlang::caller_env())
  n <- vec_size(at[[1L]])

  # Identify the furled objects of every subvec by value, and key each
  # position by the combination of furled objects it refers to.
  ids <- sv_furled_ids(lapply(.l, sv_get_x), lapply(at, `[[`, "i"))
  keys <- new_data_frame(stats::setNames(ids$keys, paste0("k", seq_along(.l))), n = n)
  groups <- vec_group_loc(keys)
  # Groups where any subvec is missing aren't computed on.
  missing <- vapply(
    groups$loc,
    function(pos) anyNA(vapply(keys, function(k) k[[pos[[1L]]]], integer(1L))),
    logical(1L)
  )

  results <- vector("list", length(groups$loc))
  for (g in which(!missing)) {
    pos <- groups$loc[[g]]
    first <- pos[[1L]]
    x <- lapply(seq_along(.l), function(k) ids$objects[[keys[[k]][[first]]]])
    key <- vapply(keys, function(k) k[[first]], integer(1L))
    i <- match(key, unique(key))
    j <- lapply(at, function(a) a$j[pos])
    res <- .f(x, i, j, ...)
    results[[g]] <- sv_check_mapply_result(res, length(pos), .simplify)
  }

  done <- which(!missing)
  if (.simplify) {
    if (length(done) == 0L) return(rep(NA, n))
    values <- vec_c(!!!results[done])
    out <- vec_init(values, n)
    return(vec_assign(out, unlist(groups$loc[done]), values))
  }

  index <- rep(NA_integer_, n)
  if (length(done) == 0L) return(sv_rebuild(template, NULL, index))
  sizes <- lengths(groups$loc[done])
  offsets <- cumsum(c(0L, sizes))[seq_along(done)]
  for (k in seq_along(done)) {
    index[groups$loc[[done[[k]]]]] <- offsets[[k]] + seq_len(sizes[[k]])
  }
  sv_rebuild(template, sv_combine_x(results[done]), index)
}

`%|%` <- function(x, y) if (length(x) == 0L || is.na(x)) y else x

# Identify the furled objects referenced by a list of furled vectors (one per
# subvec, with element indices `i`), by value. Returns `objects`, a list of
# the distinct furled objects (furled vectors of size one), and `keys`, for
# each subvec the index into `objects` of each position (NA where missing).
sv_furled_ids <- function(furled, i) {
  pieces <- list()
  local_keys <- vector("list", length(furled))
  for (k in seq_along(furled)) {
    used <- unique(i[[k]][!is.na(i[[k]])])
    local_keys[[k]] <- length(pieces) + match(i[[k]], used)
    pieces <- base::c(pieces, lapply(used, function(e) sv_slice(furled[[k]], e)))
  }
  if (length(pieces) == 0L) {
    return(list(objects = list(), keys = local_keys))
  }
  # Equal furled objects share an id, in order of first appearance.
  pieces_bare <- lapply(pieces, sv_strip_names)
  gid <- vec_group_id(pieces_bare)
  first <- match(seq_len(attr(gid, "n")), gid)
  gid <- as.integer(gid)
  list(
    objects = pieces[first],
    keys = lapply(local_keys, function(lk) gid[lk])
  )
}

sv_strip_names <- function(x) {
  if (!is.null(names(x))) names(x) <- NULL
  x
}

sv_check_mapply_result <- function(res, size, simplify, call = rlang::caller_env()) {
  if (simplify) {
    if (vec_size(res) != size) {
      cli::cli_abort(
        c(
          "{.arg .f} must return a value for each position of the group it is called on.",
          "i" = "It returned {vec_size(res)} value{?s} for a group of {size} position{?s}."
        ),
        call = call
      )
    }
    return(res)
  }
  sv_check_widths(res, size, "{.arg .f}", call = call)
  res
}
