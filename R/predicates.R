# ------------------------------------------------------------------------------
# Missing and non-finite values
# ------------------------------------------------------------------------------
#
# A position is missing when its index is NA. For a subvec of a list, whose
# sub-elements are plain values (as in vecvec), a position is also missing when
# its value is (vctrs::vec_detect_missing(), so NaN too, as is.na() does).
# Other furled types aren't inspected, which would need materialising their
# sub-elements: a subclass overrides is.na() to say when they are missing.
#
# is.finite(), is.infinite() and is.nan() are computed on the elements of a
# list, once each, and error for other furled types. Missing positions are
# neither finite, infinite nor NaN, as for NA in base R. Like base R, these keep
# dim, dimnames and names.

method(is.na, class_subvec) <- function(x) {
  out <- is.na(sv_index(x))
  if (sv_is_list(x)) out <- out | sv_list_detect(x, vec_detect_missing)
  out
}

method(anyNA, class_subvec) <- function(x, recursive = FALSE) {
  if (anyNA(sv_index_bare(x))) return(TRUE)
  sv_is_list(x) && any(sv_list_detect(x, vec_detect_missing))
}

method(is.finite, class_subvec) <- function(x) sv_list_predicate(x, is.finite, "is.finite")
method(is.infinite, class_subvec) <- function(x) sv_list_predicate(x, is.infinite, "is.infinite")
method(is.nan, class_subvec) <- function(x) sv_list_predicate(x, is.nan, "is.nan")

# `.f` (a predicate returning a logical vector the size of its argument) on the
# sub-elements of a list subvec, computed once on each referenced element. FALSE
# at missing positions, without dim, dimnames or names.
sv_list_detect <- function(x, .f) {
  out <- sv_apply(x, function(furled) lapply(furled, .f), .part = sv_part_index)
  out <- as.logical(out)
  out[is.na(out)] <- FALSE
  out
}

sv_list_predicate <- function(x, .f, generic) {
  if (!sv_is_list(x)) sv_abort_compute(generic, x)
  sv_with_index_layout(sv_list_detect(x, .f), x)
}

# Base na.fail() uses complete.cases(), which reads the index.
#' @importFrom stats na.fail
method(na.fail, class_subvec) <- function(object, ...) {
  if (anyNA(object)) {
    cli::cli_abort(
      c(
        "Missing values in a {.cls subvec}.",
        "i" = "Use {.fn na.omit} or {.fn na.exclude} to remove missing values."
      ),
      call = NULL
    )
  }
  object
}
