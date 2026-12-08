# ------------------------------------------------------------------------------
# Statistics
# ------------------------------------------------------------------------------
#
# As for mean() and median() (R/group-methods.R), these are defaults that a
# subclass of class_subvec overrides: a subvec of a list computes on the values
# of its sub-elements (subvalues()), as vecvec does, and other furled types
# error pointing to defining a method.

# The values of a list subvec, for computing `generic`.
sv_list_values <- function(x, generic) {
  if (!is_subvec(x)) return(x)
  if (!sv_is_list(x)) sv_abort_compute(generic, x)
  subvalues(x)
}

#' @importFrom stats quantile
method(quantile, class_subvec) <- function(x, ...) {
  stats::quantile(sv_list_values(x, "quantile"), ...)
}

#' @importFrom stats weighted.mean
method(weighted.mean, class_subvec) <- function(x, w, ...) {
  x <- sv_list_values(x, "weighted.mean")
  if (missing(w)) return(stats::weighted.mean(x, ...))
  stats::weighted.mean(x, w = sv_list_values(w, "weighted.mean"), ...)
}

method(summary, class_subvec) <- function(object, ...) {
  summary(sv_list_values(object, "summary"), ...)
}

# Mask the stats::cor family, which isn't generic and would compute on the
# index (as vecvec does).

#' Correlation, variance and covariance
#'
#' @description
#' `var()`, `cov()` and `cor()` compute the variance of `x` and the covariance
#' or correlation of `x` and `y`. They mask and wrap [stats::var()],
#' [stats::cov()] and [stats::cor()] (which aren't generic, and would compute
#' on the index of a subvec) as S7 generics with methods for subvecs.
#'
#' A subvec of a list computes on the values of its sub-elements (see
#' [subvalues()]), as the vecvec package does. Other furled types error: a
#' subclass of [class_subvec] can define its own methods. Other objects use
#' the stats functions.
#'
#' `stats::sd()` works on subvecs of lists without masking, as it converts
#' them with [as.double()].
#'
#' @inheritParams stats::cor
#' @param ... Further arguments passed to [stats::var()], [stats::cov()] and
#'   [stats::cor()].
#'
#' @return As [stats::var()], [stats::cov()] and [stats::cor()].
#'
#' @seealso [stats::var()], [stats::cov()], [stats::cor()]
#'
#' @examples
#' sv <- unfurl(list(c(1, 2, 4), c(8, 16)))
#' var(sv)
#' cor(sv, 1:5)
#' @name masked-cor
#' @export
var <- new_generic("var", "x")
method(var, class_subvec) <- function(x, y = NULL, ...) {
  stats::var(sv_list_values(x, "var"), y = sv_list_values(y, "var"), ...)
}
method(var, class_any) <- function(x, ...) stats::var(x, ...)

#' @rdname masked-cor
#' @export
cov <- new_generic("cov", "x")
method(cov, class_subvec) <- function(x, y = NULL, ...) {
  stats::cov(sv_list_values(x, "cov"), y = sv_list_values(y, "cov"), ...)
}
method(cov, class_any) <- function(x, ...) stats::cov(x, ...)

#' @rdname masked-cor
#' @export
cor <- new_generic("cor", "x")
method(cor, class_subvec) <- function(x, y = NULL, ...) {
  stats::cor(sv_list_values(x, "cor"), y = sv_list_values(y, "cor"), ...)
}
method(cor, class_any) <- function(x, ...) stats::cor(x, ...)

# ------------------------------------------------------------------------------
# Differences and comparison
# ------------------------------------------------------------------------------

# Lagged differences, as base diff() computes them (with `-` and subsetting),
# for any subvec whose furled type has a `-` (as lists do).
method(diff, class_subvec) <- function(x, lag = 1L, differences = 1L, ...) {
  if (length(lag) != 1L || length(differences) != 1L || lag < 1L || differences < 1L) {
    cli::cli_abort("{.arg lag} and {.arg differences} must be integers >= 1.", call = NULL)
  }
  drop <- -seq_len(lag)
  if (is.matrix(x)) {
    for (k in seq_len(differences)) {
      x <- x[drop, , drop = FALSE] - x[seq_len(max(nrow(x) - lag, 0L)), , drop = FALSE]
    }
  } else {
    for (k in seq_len(differences)) {
      x <- x[drop] - `length<-`(x, max(length(x) - lag, 0L))
    }
  }
  x
}

# Positions are compared, as vecvec does, after checking lengths and which are
# missing: once per combination of furled elements (with sv_mapply()). For a
# list, the values of the positions are compared with all.equal(); for other
# furled types, their furled objects and sub-elements. A non-subvec `current`
# is wrapped for a list (unfurl(list(current))), and otherwise compared with
# the values of `target` (subvalues()).
method(all.equal, class_subvec) <- function(target, current, ...) {
  if (!is_subvec(current)) {
    if (!sv_is_list(target)) return(all.equal(subvalues(target), current, ...))
    current <- unfurl(list(current))
  }

  lt <- length(target)
  lc <- length(current)
  if (lt != lc) return(paste0("Lengths (", lt, ", ", lc, ") differ"))
  if (lt == 0L) return(TRUE)

  msg <- character()
  na_t <- is.na(sv_index_bare(target))
  na_c <- is.na(sv_index_bare(current))
  if ((n_na <- sum(na_t != na_c)) > 0L) {
    msg <- base::c(msg, sprintf("%d out of %d elements are missing in only one object", n_na, lt))
  }
  pos <- which(!na_t & !na_c)
  if (length(pos) == 0L) return(if (length(msg)) msg else TRUE)

  lists <- sv_is_list(target) && sv_is_list(current)
  dots <- list(...)
  sv_mapply(
    list(sv_drop_layout(target[pos]), sv_drop_layout(current[pos])),
    function(x, i, j) {
      res <- if (lists) {
        do.call(all.equal, base::c(
          list(vec_slice(x[[1L]][[1L]], j[[1L]]), vec_slice(x[[2L]][[1L]], j[[2L]])),
          dots
        ))
      } else if (!identical(j[[1L]], j[[2L]])) {
        "Positions refer to different sub-elements of their furled objects"
      } else {
        do.call(all.equal, base::c(list(x[[1L]], x[[2L]]), dots))
      }
      if (!isTRUE(res)) msg <<- base::c(msg, res)
      rep(NA, length(j[[1L]]))
    },
    .simplify = TRUE
  )
  if (length(msg)) msg else TRUE
}
