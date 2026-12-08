# ------------------------------------------------------------------------------
# Replacement
# ------------------------------------------------------------------------------

# Replacement values for `x` as a subvec: a subvec as is, missing values of no
# particular type (a bare logical vector of NAs, as vctrs treats them) as
# missing positions, and other values wrapped in the furled type of `x` when
# sv_wrap() can (as vctrs casts them, see sv_cast_to()).
sv_as_value <- function(value, x) {
  if (is_subvec(value)) return(value)
  if (is.logical(value) && is.null(attributes(value)) && all(is.na(value))) {
    return(class_subvec(NULL, i = rep_len(NA_integer_, length(value))))
  }
  ptype <- sv_ptype(x)
  if (obj_is_vector(value) && !is.null(sv_wrap_value(ptype, vec_ptype(value)))) {
    return(sv_cast_to(value, ptype, x_arg = "value"))
  }
  cli::cli_abort(
    c(
      "Can't assign {.obj_type_friendly {value}} to a {.cls subvec}.",
      "i" = "Assign a subvec, e.g. made with {.fn unfurl}, or values that \\
        {.fn sv_wrap} wraps in its furled type."
    ),
    call = NULL
  )
}

# The furled vector of `value` is combined after that of `x` (as c() does) and
# the replaced positions point at its sub-elements. Furled elements no longer
# referenced are dropped. Assigning past the end extends `x` with missing
# positions.
#' @method [<- subvec::subvec
#' @export
`[<-.subvec::subvec` <- function(x, i, ..., value) {
  # When i is missing (e.g. x[] <- v), replace every position.
  if (missing(i)) {
    i <- if (...length() > 0L) seq_len(dim(x)[1L]) else seq_len(length(x))
  }

  # Treat NA positions in a logical index as FALSE, as base R does
  if (is.logical(i)) i[is.na(i)] <- FALSE

  idx <- sv_index(x)
  n <- length(idx[i, ...])
  if (n == 0L) return(x)

  # Cast the replacement to the type of `x` (checks the furled types are
  # compatible, and casts its furled vector).
  value <- vec_cast(sv_as_value(value, x), sv_ptype(x), x_arg = "value")
  value_idx <- vec_recycle(sv_index_bare(value), n, x_arg = "value")

  x_breaks <- sv_breaks(x)
  value_breaks <- sv_breaks(value)
  offset <- sv_total(x_breaks)
  new_x <- sv_combine_x(list(sv_get_x(x), sv_get_x(value)))
  new_breaks <- c(x_breaks, value_breaks[-1L] + offset)

  idx[i, ...] <- value_idx + offset

  bare <- idx
  attributes(bare) <- NULL
  cmp <- sv_compact(new_x, bare, new_breaks)
  attributes(cmp$idx) <- attributes(idx)[names(attributes(idx)) %in% sv_layout_attrs]
  sv_rebuild(x, cmp$x, cmp$idx)
}

#' @method [[<- subvec::subvec
#' @export
`[[<-.subvec::subvec` <- function(x, i, value) {
  if (length(i) != 1L) {
    cli::cli_abort(
      c(
        "Can't replace more than one position of a {.cls subvec} with {.code [[<-}.",
        "i" = "Use {.code [<-} to replace several positions at once."
      ),
      call = NULL
    )
  }
  x[i] <- value
  x
}
