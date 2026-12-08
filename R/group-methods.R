# ------------------------------------------------------------------------------
# Arithmetic, maths and summaries
# ------------------------------------------------------------------------------
#
# The data of a subvec is an index into its furled vector, so base R's
# arithmetic, maths and summaries would silently act on the index (and could
# build invalid subvecs). These methods are defaults that a subclass of
# class_subvec overrides with its own S3 (or S7) methods:
#
# * a subvec of a list behaves as vecvec does: maths and arithmetic apply to
#   the elements of the list and re-wrap (with sv_apply() and sv_mapply()),
#   and summaries act on subvalues().
# * anything else errors, pointing to defining a method on a subclass.
#
# Comparisons work for any type: `==` and `!=` compare positions with vctrs
# (sv_subequal()), and `<`, `<=`, `>` and `>=` rank positions as sort() does
# (sv_suborder(), see sv_compare_ranks()).

# Whether the furled vector of a subvec is a list (or absent, for a subvec of
# missing positions only).
sv_is_list <- function(x) {
  furled <- sv_get_x(x)
  is.null(furled) || vec_is_list(furled)
}

sv_abort_compute <- function(generic, x) {
  furled <- sv_get_x(x)
  furled_cls <- class(furled)[[1L]]
  fn <- if (grepl("^[[:alpha:].]", generic)) paste0(generic, "()") else generic
  cli::cli_abort(
    c(
      "Can't compute {.code {fn}} for a {.cls subvec} of {.cls {furled_cls}}.",
      "i" = "The data of a subvec is an index into its furled objects, not their values.",
      "i" = "Define a {.code {fn}} method for a subclass of {.code class_subvec} \\
        (e.g. with {.fn subvec::sv_apply_fn}), or compute on the furled objects \\
        with {.fn subvec::sv_apply}."
    ),
    call = NULL
  )
}

#' @method Ops subvec::subvec
#' @export
`Ops.subvec::subvec` <- function(e1, e2) {
  generic <- .Generic

  # Compute on vectors, and give the result the layout (dim, dimnames, names)
  # base R would: see sv_ops_layout().
  if (missing(e2)) {
    return(sv_ops_layout(sv_ops_compute(generic, sv_flatten(e1)), e1))
  }
  res <- sv_ops_compute(generic, sv_flatten(e1), sv_flatten(e2))
  sv_ops_layout(res, e1, e2)
}

# The result of `generic` on subvecs without dim, dimnames and names.
sv_ops_compute <- function(generic, e1, e2) {

  # Comparisons, for any furled type. A subvec and another vector are cast as
  # vctrs combines them: if sv_wrap() wraps the other vector, it's a subvec
  # (and compares as one below); otherwise both are compared as values of
  # their common type, which agrees with sorting them combined (vec_c() drops
  # to the same values).
  cmp_op <- generic %in% c("==", "!=", "<", ">", "<=", ">=")
  if (cmp_op && !missing(e2)) {
    if (xor(is_subvec(e1), is_subvec(e2))) {
      ptype <- vec_ptype2(e1, e2, x_arg = "e1", y_arg = "e2")
      args <- vec_cast_common(e1, e2, .to = ptype)
      if (!is_subvec(ptype)) return(do.call(generic, unname(args)))
      e1 <- args[[1L]]
      e2 <- args[[2L]]
    }

    if (generic %in% c("==", "!=")) {
      # Missing positions (and values) compare as NA, as for base vectors: their
      # equality proxies are missing.
      eq <- vec_equal(e1, e2)
      return(if (generic == "==") eq else !eq)
    }

    # Ordering comparisons agree with sort(): see sv_compare_ranks().
    return(sv_compare_ranks(generic, e1, e2))
  }

  # Unary operators: on each element of the list, keeping the index.
  if (missing(e2)) {
    if (!sv_is_list(e1)) sv_abort_compute(generic, e1)
    return(sv_apply(e1, function(x) lapply(x, generic)))
  }

  for (arg in list(e1, e2)) {
    if (is_subvec(arg) && !sv_is_list(arg)) sv_abort_compute(generic, arg)
  }
  bool_op <- generic %in% c("&", "|")
  op <- function(a, b) do.call(generic, list(a, b))

  # A list subvec and a single value: one call on each element of the list,
  # keeping the index (as vecvec does).
  if (!bool_op && xor(is_subvec(e1), is_subvec(e2))) {
    value <- if (is_subvec(e1)) e2 else e1
    if (vec_size(value) == 1L) {
      sv <- if (is_subvec(e1)) e1 else e2
      f <- if (is_subvec(e1)) function(v) op(v, value) else function(v) op(value, v)
      return(sv_apply(sv, function(x) lapply(x, f)))
    }
  }

  # Otherwise on the values of the positions: see sv_list_binary().
  sv_list_binary(op, e1, e2, bool_op)
}

# A binary operator on two list subvecs (or a list subvec and a vector, as
# `unfurl(list(value))`). The values of a list are independent, so positions
# are grouped by the combination of the types of their values (not of their
# list elements, as sv_mapply() would) and `op` is called once per group on the
# values. So the cost doesn't depend on the number of list elements. The result
# is a subvec of a list with an element per group (or, for `&` and `|`, a
# logical vector). Missing positions are missing in the result.
sv_list_binary <- function(op, e1, e2, bool_op) {
  args <- lapply(list(e1, e2), function(a) if (is_subvec(a)) a else unfurl(list(a)))
  template <- if (is_subvec(e1)) e1 else e2
  at <- lapply(args, function(a) {
    loc <- sv_decode(a)
    data_frame(i = loc$i, j = loc$j)
  })
  at <- vec_recycle_common(!!!at, .call = rlang::caller_env())
  n <- vec_size(at[[1L]])
  furled <- lapply(args, sv_get_x)
  types <- .mapply(function(x, a) sv_list_types_at(x, a$i), list(furled, at), NULL)
  groups <- vec_group_loc(data_frame(t1 = types[[1L]], t2 = types[[2L]]))
  done <- which(!is.na(groups$key$t1) & !is.na(groups$key$t2))

  results <- lapply(groups$loc[done], function(pos) {
    values <- .mapply(
      function(x, a) sv_list_values_at(x, a$i[pos], a$j[pos]),
      list(furled, at),
      NULL
    )
    res <- op(values[[1L]], values[[2L]])
    if (bool_op) res else list(res)
  })
  pos <- unlist(groups$loc[done], use.names = FALSE)

  if (bool_op) {
    out <- rep(NA, n)
    if (length(done)) out[pos] <- vec_c(!!!results)
    return(out)
  }
  index <- rep(NA_integer_, n)
  if (length(done) == 0L) return(sv_rebuild(template, NULL, index))
  index[pos] <- seq_along(pos)
  sv_rebuild(template, sv_combine_x(results), index)
}

#' @method Math subvec::subvec
#' @export
`Math.subvec::subvec` <- function(x, ...) {
  generic <- .Generic
  if (!sv_is_list(x)) sv_abort_compute(generic, x)
  if (generic %in% c("cumsum", "cumprod", "cummax", "cummin")) {
    cli::cli_abort(
      c(
        "{.fn {generic}} is not supported for a {.cls subvec} of a list.",
        "i" = "It would accumulate within each element of the list, not along the positions.",
        "i" = "Call {.fn subvalues} first."
      ),
      call = NULL
    )
  }
  sv_apply(x, function(furled) lapply(furled, function(v) do.call(generic, list(v, ...))))
}

#' @method Summary subvec::subvec
#' @export
`Summary.subvec::subvec` <- function(..., na.rm = FALSE) {
  generic <- .Generic
  args <- rlang::list2(...)
  args <- lapply(args, function(arg) {
    if (!is_subvec(arg)) return(arg)
    if (!sv_is_list(arg)) sv_abort_compute(generic, arg)
    subvalues(arg)
  })
  do.call(generic, base::c(args, list(na.rm = na.rm)))
}

# Re(), Im(), Mod(), Arg() and Conj() of the values of a list subvec, computed
# once on each element (as vecvec, the result is a vector of values, keeping
# dim, dimnames and names).
#' @method Complex subvec::subvec
#' @export
`Complex.subvec::subvec` <- function(z) {
  generic <- .Generic
  if (!sv_is_list(z)) sv_abort_compute(generic, z)
  out <- sv_apply(z, function(x) lapply(x, generic), .part = sv_part_index)
  sv_with_index_layout(out, z)
}

#' @method mean subvec::subvec
#' @export
`mean.subvec::subvec` <- function(x, ...) {
  if (!sv_is_list(x)) sv_abort_compute("mean", x)
  mean(subvalues(x), ...)
}

#' @importFrom stats median
#' @method median subvec::subvec
#' @export
`median.subvec::subvec` <- function(x, na.rm = FALSE, ...) {
  if (!sv_is_list(x)) sv_abort_compute("median", x)
  stats::median(subvalues(x), na.rm = na.rm, ...)
}

# The layout of the result of an operator, as base R gives it: the dim and
# dimnames of an array operand (both must match when both are arrays),
# otherwise the names of the first operand of the size of the result, or of the
# second.
sv_ops_layout <- function(res, e1, e2 = NULL) {
  n <- length(res)
  d1 <- dim(e1)
  d2 <- dim(e2)
  if (!is.null(d1) && !is.null(d2) && !identical(as.integer(d1), as.integer(d2))) {
    cli::cli_abort("Can't compute on non-conformable arrays (dimensions {d1} and {d2}).", call = NULL)
  }
  src <- if (!is.null(d1) && length(e1) == n) e1 else if (!is.null(d2) && length(e2) == n) e2
  if (!is.null(src)) {
    dim(res) <- dim(src)
    dimnames(res) <- dimnames(src)
    return(res)
  }
  nms <- if (length(e1) == n && !is.null(names(e1))) names(e1) else if (length(e2) == n) names(e2)
  if (!is.null(nms)) names(res) <- nms
  res
}
