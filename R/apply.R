# ------------------------------------------------------------------------------
# Computing on the furled objects
# ------------------------------------------------------------------------------
#
# The sub-elements of a subvec are parts of its furled objects (e.g. the
# variates of a multivariate distribution), which often can't be computed on
# separately without losing their joint structure. So computation goes through
# the furled vector: sv_apply() calls a function once on the furled elements
# that are referenced, then picks the part of the result for each position
# with sv_subresult().

#' Compute on the furled objects of a subvec
#'
#' `sv_apply()` computes `.f` on the furled objects of a subvec, and returns
#' the part of the result for each of its positions. `.f` is called once, on
#' the furled elements that `x` refers to (in order of `@x`, each once), so
#' the work is proportional to the number of furled objects rather than the
#' number of positions, and the joint structure of each furled object (e.g.
#' the correlation between the variates of a multivariate distribution) is
#' available to `.f`.
#'
#' The result of `.f` must have one element (in the vctrs sense: a row of a
#' matrix or data frame) per furled element it was given, in the same order.
#' The part for position `(i, j)` (furled element `i`, sub-element `j`) is
#' found with [sv_subresult()]: element `[i, j]` of a matrix, column `j` of
#' each matrix in a list (e.g. random draws, one row per replicate), and so on.
#'
#' @param x A `class_subvec` object.
#' @param .f A function (or anything [rlang::as_function()] accepts, such as
#'   the name of a function or a formula) called once with the furled elements
#'   referenced by `x` as its first argument.
#' @param ... Further arguments passed to `.f`.
#'
#' @return A vector of the size of `x`: the part of the result of `.f` for each
#'   position (see [sv_subresult()]). Missing positions are missing (`NULL` for
#'   a list).
#'
#' @seealso [sv_apply_fn()] to define methods with `sv_apply()`;
#'   [sv_compute()] to support arithmetic, maths and summaries; [subvalues()]
#'   for the sub-elements themselves.
#'
#' @examples
#' # The positions of each furled element, computed on the elements themselves
#' sv <- unfurl(list(c(1, 2), c(10, 20, 30)))
#' sv_apply(sv, function(x) lapply(x, cumsum))
#' sv_apply(rev(sv), function(x) lapply(x, function(v) v / sum(v)))
#' @export
sv_apply <- function(x, .f, ...) {
  if (!is_subvec(x)) {
    cli::cli_abort("{.arg x} must be a {.cls subvec}, not {.obj_type_friendly {x}}.")
  }
  .f <- rlang::as_function(.f)
  at <- sv_decode(x)
  n <- length(at$i)
  furled <- sv_get_x(x)
  if (is.null(furled)) return(rep(NA, n))

  # Only the referenced furled elements are computed on, each once.
  ok <- which(!is.na(at$i))
  k <- vec_size(furled)
  keep <- which(tabulate(at$i[ok], nbins = k) > 0L)
  if (length(keep) < k) furled <- vec_slice(furled, keep)
  i <- match(at$i[ok], keep)
  j <- at$j[ok]

  res <- .f(furled, ...)
  size <- vec_size(res)
  if (size != length(keep)) {
    cli::cli_abort(
      c(
        "{.arg .f} must return one element per furled element it is given.",
        "i" = "It was given {length(keep)} furled element{?s}, and returned {size}.",
        "i" = "For several values per furled element, return a matrix with a row \\
          per furled element, or a list."
      ),
      call = rlang::caller_env()
    )
  }

  values <- sv_subresult(res, i, j)
  if (length(ok) == n) return(values)
  vec_assign(vec_init(values, n), ok, values)
}

#' Define a function that computes on the furled objects of a subvec
#'
#' `sv_apply_fn()` is a function factory that wraps `.f` for subvecs: the
#' returned function has the arguments of `.f`, and calls [sv_apply()] on its
#' first argument (a subvec) with the other arguments. It is a convenient way
#' to define methods for a subvec of your furled class, e.g. for a subclass of
#' [class_subvec] or with [sv_compute()].
#'
#' @param .f A function whose first argument is the furled vector (not `...`).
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
#' mean.mypkg_variates <- sv_apply_fn(mean)
#' }
#' @export
sv_apply_fn <- function(.f) {
  if (!is.function(.f)) {
    cli::cli_abort("{.arg .f} must be a function, not {.obj_type_friendly {(.f)}}.")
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
      subvec::sv_apply(!!rlang::sym(names(fmls)[[1L]]), .f, !!!call_args)
    ),
    env = rlang::new_environment(list(.f = .f), parent = rlang::caller_env())
  )
}

#' The parts of a result for positions of a subvec
#'
#' `sv_subresult()` is an S7 generic used by [sv_apply()] to pick, from the
#' result of a function computed on furled elements, the part for each
#' position `(i, j)`: furled element `i` and its sub-element `j`. The result
#' has one element per furled element (in the vctrs sense), and:
#'
#' - a **matrix** has a row per furled element and a column per sub-element
#'   (padded with `NA` for narrower elements): the part is `x[i, j]`. For
#'   example, the means of multivariate distributions.
#' - a **data frame** likewise has a row per furled element and a column per
#'   sub-element: the part is `x[[j]][i]`, combined with [vctrs::vec_c()].
#' - a **list of matrices or data frames** has, for each furled element, a
#'   column per sub-element (and, e.g., a row per replicate): the part is
#'   column `j` of `x[[i]]`, and the result is a list with one vector per
#'   position. For example, random draws from multivariate distributions,
#'   keeping their joint structure across positions that share a furled
#'   element.
#' - any other **list**, or an object with an [sv_subindex()] method (such as
#'   a transformed furled vector), is indexed by [sv_subindex()]: sub-element
#'   `j` of element `i`.
#' - any other **vector** has one value per furled element, so it can only be
#'   used when every position refers to a furled element with one sub-element
#'   (`j` is `1`): the part is `x[i]`.
#'
#' Implement a method for a result class that needs other indexing. Missing
#' positions are filled in by `sv_apply()`, so methods are never given them.
#'
#' @param x The result of a function computed on furled elements.
#' @param i An integer vector of furled element indices into `x` (rows).
#' @param j An integer vector of sub-element positions (the same size as `i`).
#' @param ... Additional arguments passed to methods.
#'
#' @return A vector of the same size as `i`.
#'
#' @export
sv_subresult <- new_generic("sv_subresult", "x", function(x, i, j, ...) S7_dispatch())

method(sv_subresult, class_any) <- function(x, i, j, ...) {
  if (is.data.frame(x)) return(sv_subresult_df(x, i, j))
  if (length(dim(x)) == 2L) {
    sv_check_subresult_cols(j, ncol(x), "a matrix")
    out <- x[cbind(i, j)]
    return(out)
  }
  if (vec_is_list(x)) {
    els <- unique(i)
    two_d <- vapply(x[els], function(el) is.data.frame(el) || length(dim(el)) == 2L, logical(1L))
    if (length(els) && all(two_d)) return(sv_subresult_cols(x, i, j))
    return(sv_subindex(x, i, j, ...))
  }
  if (is.object(x) && sv_has_method(sv_subindex, x)) {
    return(sv_subindex(x, i, j, ...))
  }
  if (!vec_is(x)) {
    cli::cli_abort(
      "Can't find the parts of {.obj_type_friendly {x}} for positions of a {.cls subvec}.",
      call = NULL
    )
  }
  if (any(j != 1L)) {
    cli::cli_abort(
      c(
        "Can't find the parts of a vector with one value per furled element for sub-elements beyond the first.",
        "i" = "Return a matrix (a row per furled element, a column per sub-element) or a list instead."
      ),
      call = NULL
    )
  }
  vec_slice(x, i)
}

# Whether the S7 generic has a method for `x` (including class_any).
sv_has_method <- function(generic, x) {
  !is.null(tryCatch(S7::method(generic, object = x), error = function(cnd) NULL))
}

sv_check_subresult_cols <- function(j, ncol, what) {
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
sv_subresult_df <- function(x, i, j) {
  sv_check_subresult_cols(j, length(x), "a data frame")
  if (length(i) == 0L) return(vec_ptype_common(!!!unname(as.list(x))))
  pos <- split(seq_along(j), j)
  pieces <- lapply(names(pos), function(col) vec_slice(x[[as.integer(col)]], i[pos[[col]]]))
  out <- vec_c(!!!pieces)
  vec_slice(out, order(unlist(pos, use.names = FALSE)))
}

# Column `j` of element `i` (a matrix or data frame) of a list.
sv_subresult_cols <- function(x, i, j) {
  .mapply(
    function(ii, jj) {
      el <- x[[ii]]
      sv_check_subresult_cols(jj, ncol(el), "a list element")
      if (is.data.frame(el)) el[[jj]] else el[, jj]
    },
    list(i, j),
    NULL
  )
}

#' Support arithmetic, maths and summaries for subvecs of a furled class
#'
#' The data of a subvec is an index into its furled objects, so arithmetic
#' ([Ops]), maths ([Math]), summaries ([Summary]), [mean()] and
#' [stats::median()] of a subvec error by default. They call `sv_compute()`,
#' an S7 generic dispatched on the furled vector, so a furled class can
#' support them, usually with [sv_apply()] or [sv_apply_fn()]. (`==` and `!=`
#' compare positions, see [vctrs::vec_equal()], and don't call it.)
#'
#' Alternatively, a subclass of [class_subvec] can implement S3 methods for
#' these generics directly, e.g. `mean.mypkg_variates <- sv_apply_fn(mean)`.
#'
#' @param x The furled vector of the subvec being computed on (the first
#'   subvec argument of the call).
#' @param generic The name of the function called, e.g. `"mean"`, `"exp"` or
#'   `"+"`.
#' @param args The arguments of the call, as a list: `list(x = <subvec>, ...)`
#'   for maths, `mean()` and `median()` (with their other arguments);
#'   `list(e1 = , e2 = )` for arithmetic and comparison (without `e2` for unary
#'   operators); and the arguments followed by `na.rm` for summaries.
#' @param ... Not used: for extensions.
#'
#' @return The result of the computation. The default method errors.
#'
#' @examples
#' \dontrun{
#' # Means of the furled elements are a matrix (furled elements x
#' # sub-elements), so mean() of a subvec gives the mean of each position.
#' S7::method(sv_compute, class_mydist) <- function(x, generic, args, ...) {
#'   if (generic %in% c("mean", "median")) {
#'     return(do.call(sv_apply_fn(match.fun(generic)), args))
#'   }
#'   # Other computations error as usual
#'   S7::method(sv_compute, S7::class_any)(x, generic, args, ...)
#' }
#' }
#' @export
sv_compute <- new_generic("sv_compute", "x", function(x, generic, args, ...) S7_dispatch())

method(sv_compute, class_any) <- function(x, generic, args, ...) {
  furled_cls <- if (is.null(x)) "NULL" else class(x)[[1L]]
  fn <- if (grepl("^[[:alpha:].]", generic)) paste0(generic, "()") else generic
  cli::cli_abort(
    c(
      "Can't compute {.code {fn}} for a {.cls subvec} of {.cls {furled_cls}}.",
      "i" = "The data of a subvec is an index into its furled objects, not their values.",
      "i" = "Compute on the furled objects with {.fn subvec::sv_apply}, or implement \\
        a {.fn subvec::sv_compute} method for {.cls {furled_cls}} to support {.code {fn}}."
    ),
    call = NULL
  )
}
