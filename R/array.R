# ------------------------------------------------------------------------------
# Arrays (D14)
# ------------------------------------------------------------------------------
#
# A subvec array is a subvec whose index has `dim` (and `dimnames`) attributes,
# as for base vectors. Arrays only rearrange the index, so they are on for every
# furled type. Base `dim<-` and `dimnames<-` set the attributes (no methods are
# needed), `[` and `[<-` subset the index with them, and the functions here
# bind and permute the index. A subclass that can't support arrays overrides
# `dim<-` (and `cbind()` / `rbind()`) to error: every function here sets the
# dimensions of its result with `dim<-`, so they error too.

# as.vector() is used by array() and as.matrix(): without a method it returns
# the index. With `mode = "any"` the subvec is kept (without dim, dimnames or
# names, as for an atomic vector); other modes convert as as.list(),
# as.character() or subvalues() do.
#' @method as.vector subvec::subvec
#' @export
`as.vector.subvec::subvec` <- function(x, mode = "any") {
  switch(
    mode,
    any = sv_drop_layout(x),
    list = as.list(sv_drop_layout(x)),
    character = as.character(x),
    as.vector(subvalues(x), mode = mode)
  )
}

# `x` without its dim, dimnames and names.
sv_drop_layout <- function(x) {
  sv_rebuild(x, sv_get_x(x), sv_index_bare(x))
}

# Transposing and permuting rearrange the index, as base t() and aperm() do
# for the data of a vector. The dimensions are set with `dim<-`.
sv_with_layout <- function(x, index) {
  out <- sv_rebuild(x, sv_get_x(x), as.vector(index))
  dim(out) <- dim(index)
  dimnames(out) <- dimnames(index)
  out
}

#' @method t subvec::subvec
#' @export
`t.subvec::subvec` <- function(x) {
  sv_with_layout(x, t(sv_index(x)))
}

#' @method aperm subvec::subvec
#' @export
`aperm.subvec::subvec` <- function(a, perm = NULL, ...) {
  sv_with_layout(a, aperm(sv_index(a), perm = perm, ...))
}

# ------------------------------------------------------------------------------
# Binding (cbind / rbind / sv_abind)
# ------------------------------------------------------------------------------

# Expand `d` to `ndim` dimensions by inserting a length-1 dim at `along`: how a
# plain vector becomes a single row/column/slice when bound into an array.
sv_pad_dim <- function(d, along, ndim) {
  if (length(d) == ndim) return(d)
  if (length(d) < ndim - 1L) d <- base::c(d, rep(1L, ndim - 1L - length(d)))
  append(d, 1L, after = along - 1L)
}

# Concatenate equal-rank arrays along `along`, by permuting it to be the last
# dimension (so concatenating column-major data does the job), then permuting
# back.
sv_bind_arrays <- function(arrs, along) {
  ndim <- length(dim(arrs[[1L]]))
  perm <- base::c(seq_len(ndim)[-along], along)
  moved <- lapply(arrs, aperm, perm = perm)
  along_sizes <- vapply(moved, function(m) dim(m)[[ndim]], integer(1L))

  out <- unlist(moved, use.names = FALSE)
  dim(out) <- base::c(dim(moved[[1L]])[-ndim], sum(along_sizes))
  aperm(out, order(perm))
}

# Names for the `along` dimension: each argument's own dimnames (if full-rank,
# so unaffected by padding), else its `...` name, suffixed if it spans more
# than one slice.
sv_abind_along_names <- function(dots, fdims, nms, along) {
  parts <- .mapply(
    function(x, fd, nm) {
      size <- fd[[along]]
      d <- dim(x)
      if (!is.null(d) && length(d) == length(fd)) {
        dn <- dimnames(x)
        if (!is.null(dn) && !is.null(dn[[along]])) return(dn[[along]])
      }
      if (nzchar(nm)) {
        if (size == 1L) nm else paste0(nm, seq_len(size))
      } else {
        rep("", size)
      }
    },
    list(dots, fdims, nms),
    NULL
  )

  out <- unlist(parts, use.names = FALSE)
  if (all(!nzchar(out))) NULL else out
}

# Names for the other dimensions: from the first argument that has them. An
# argument of full rank keeps its dimensions; one with a dimension less (padded
# at `along`) has them shifted past `along`; a vector bound into a matrix uses
# its names.
sv_abind_other_names <- function(dots, fdims, other, along) {
  ndim <- length(fdims[[1L]])
  lapply(other, function(k) {
    for (i in seq_along(dots)) {
      d <- dim(dots[[i]])
      if (is.null(d) && ndim == 2L) {
        # A vector's names name the other dimension, as in cbind() / rbind().
        nms <- names(dots[[i]])
        if (!is.null(nms)) return(nms)
        next
      }
      dn <- dimnames(dots[[i]])
      if (is.null(d) || is.null(dn)) next
      src <- if (length(d) == ndim) {
        k
      } else if (length(d) == ndim - 1L) {
        if (k < along) k else k - 1L
      } else {
        next
      }
      if (!is.null(dn[[src]])) return(dn[[src]])
    }
    NULL
  })
}

# A value without dimensions, for combining with vec_c().
sv_flatten <- function(x) {
  if (is_subvec(x)) return(sv_drop_layout(x))
  if (!is.null(dim(x))) {
    dim(x) <- NULL
    dimnames(x) <- NULL
  }
  x
}

#' Combine subvec arrays along a dimension
#'
#' @description
#' `sv_abind()` generalises [cbind()] and [rbind()] to arrays of any number of
#' dimensions, combining `...` along the dimension `along`. The `cbind()` and
#' `rbind()` methods for subvecs call it with `along = 2` and `along = 1`, and
#' [t()] and [aperm()] permute a subvec array. These only rearrange the index,
#' so they work for every furled type: base `dim<-`, `dimnames<-`, [array()],
#' [as.matrix()] and matrix subsetting (`m[1, ]`, `m[, 2, drop = FALSE]`,
#' `m[i, j] <- value`) work as for base vectors. ([matrix()] drops the class
#' of any object, so use [array()] or `dim<-`.)
#'
#' The values of `...` are combined as [vctrs::vec_c()] combines them, so other
#' types follow [sv_wrap()]: a list subvec wraps them and the result is a
#' subvec array; other furled types drop to an array of the common type of
#' their [subvalues()] and the other values, and error when there is none.
#'
#' A subclass of `class_subvec` that can't be an array overrides `dim<-`,
#' `cbind()` and `rbind()` to error. `sv_abind()`, [t()] and [aperm()] set the
#' dimensions of their result with `dim<-`, so they error too.
#'
#' @param ... Subvecs, subvec arrays, or other values to combine. A value
#'   without `dim` is treated as having a single dimension of length 1 at
#'   `along`, so a vector becomes a column (`along = 2`), a row (`along = 1`)
#'   or a slice (`along > 2`), as in [cbind()] and [rbind()]. Every dimension
#'   other than `along` must match (after this padding). Names of `...` name
#'   the positions along `along`.
#' @param along The dimension to combine along. Defaults to `1` (as
#'   [rbind()]). The result has at least `max(2, along)` dimensions, so binding
#'   vectors makes a matrix; use [vctrs::vec_c()] to concatenate.
#'
#' @return An array (usually a subvec) whose dimension `along` is the sum of
#'   that of `...` (after padding), and whose other dimensions match `...`.
#'   `cbind()` and `rbind()` ignore `deparse.level`: name the arguments to name
#'   the columns or rows.
#'
#' @examples
#' x <- unfurl(list(1:3, letters[1:3]))
#' cbind(a = x[1:3], b = x[4:6])
#' rbind(x[1:3], x[4:6])
#'
#' # Stack two matrices into a 3D array
#' m <- array(x, dim = c(2, 3))
#' sv_abind(m, t(t(m)), along = 3)
#' @export
sv_abind <- function(..., along = 1L) {
  dots <- rlang::list2(...)
  dots <- dots[!vapply(dots, is.null, logical(1L))]
  if (length(dots) == 0L) return(class_subvec())
  along <- vec_cast(along, integer(), x_arg = "along")
  if (length(along) != 1L || is.na(along) || along < 1L) {
    cli::cli_abort("{.arg along} must be a single positive integer.")
  }

  nms <- names(dots) %||% character(length(dots))
  nms[is.na(nms)] <- ""
  dots <- unname(dots)

  dims <- lapply(dots, function(x) dim(x) %||% vec_size(x))
  ndim <- max(2L, along, lengths(dims))
  fdims <- lapply(dims, sv_pad_dim, along = along, ndim = ndim)

  other <- seq_len(ndim)[-along]
  ref <- fdims[[1L]][other]
  bad <- !vapply(fdims, function(d) identical(as.integer(d[other]), as.integer(ref)), logical(1L))
  if (any(bad)) {
    k <- which(bad)[1L]
    cli::cli_abort(
      c(
        "All arguments must have matching dimensions, other than {.arg along} ({along}).",
        "i" = "Argument {k} has dimensions {.val {fdims[[k]]}}, but expected \\
          {.val {ref}} at the other dimensions."
      )
    )
  }

  # Combine the values as vec_c() does (so other types follow sv_wrap()), and
  # bind the positions of each argument into the arrangement of the result.
  values <- vec_c(!!!lapply(dots, sv_flatten))
  sizes <- vapply(fdims, prod, numeric(1L))
  offsets <- cumsum(base::c(0, sizes))
  pos <- .mapply(
    function(fd, off) array(seq_len(prod(fd)) + as.integer(off), dim = fd),
    list(fdims, offsets[-length(offsets)]),
    NULL
  )
  pos <- if (length(pos) == 1L) pos[[1L]] else sv_bind_arrays(pos, along = along)

  out <- vec_slice(values, as.vector(pos))
  dim(out) <- dim(pos)

  along_nms <- sv_abind_along_names(dots, fdims, nms, along)
  other_dn <- sv_abind_other_names(dots, fdims, other, along)
  if (!is.null(along_nms) || any(!vapply(other_dn, is.null, logical(1L)))) {
    dn <- vector("list", ndim)
    dn[along] <- list(along_nms)
    dn[other] <- other_dn
    dimnames(out) <- dn
  }
  out
}

#' @rdname sv_abind
#' @param deparse.level Ignored.
#' @method cbind subvec::subvec
#' @export
`cbind.subvec::subvec` <- function(..., deparse.level = 1) {
  sv_abind(..., along = 2L)
}

#' @rdname sv_abind
#' @method rbind subvec::subvec
#' @export
`rbind.subvec::subvec` <- function(..., deparse.level = 1) {
  sv_abind(..., along = 1L)
}
