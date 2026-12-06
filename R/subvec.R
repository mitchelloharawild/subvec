#' Test if an object is a subvec
#'
#' @param x Object to test.
#' @return `TRUE` if `x` inherits from `class_subvec`, `FALSE` otherwise.
#' @export
# `inherits()` on the S7 class vector is equivalent to S7_inherits() here and
# avoids S7's per-call overhead.
is_subvec <- function(x) inherits(x, "subvec::subvec")
