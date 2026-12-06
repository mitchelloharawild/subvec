
#' Test if an object is a subvec
#'
#' @param x Object to test.
#' @return `TRUE` if `x` inherits from `class_subvec`, `FALSE` otherwise.
#' @export
is_subvec <- function(x) S7_inherits(x, class_subvec)
