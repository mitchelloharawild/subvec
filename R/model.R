# ------------------------------------------------------------------------------
# Base R modelling (lm(), glm(), model.matrix(), ...)
# ------------------------------------------------------------------------------
#
# The data of a subvec is an integer index into its furled vector, which C code
# in modelling functions would read as the values. Modelling errors for a
# subvec rather than silently fitting on the index: model.frame() calls
# makepredictcall() on every variable, which is where the error comes from for
# formula interfaces.

#' @importFrom stats makepredictcall
#' @method makepredictcall subvec::subvec
#' @export
`makepredictcall.subvec::subvec` <- function(var, call) {
  var_name <- paste(deparse(call, width.cutoff = 500L), collapse = " ")
  furled <- sv_get_x(var)
  furled_cls <- if (is.null(furled)) "NULL" else class(furled)[[1L]]
  cli::cli_abort(
    c(
      "Can't use {.var {var_name}} in a model: it is a {.cls subvec} of {.cls {furled_cls}}.",
      "i" = "Its data is an index into the furled objects, not their values.",
      "i" = "Extract the values you want to model first."
    ),
    call = NULL
  )
}

# A subvec isn't numeric: its data is an index.
method(is.numeric, class_subvec) <- function(x) FALSE
