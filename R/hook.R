# Register an S3 method for `generic` from package `pkg`, now (if `pkg` is
# loaded) and whenever `pkg` is loaded again.
register_s3_method <- function(pkg, generic, class, fun) {
  stopifnot(is.character(pkg), length(pkg) == 1L)
  stopifnot(is.character(generic), length(generic) == 1L)
  stopifnot(is.character(class), length(class) == 1L)
  stopifnot(is.function(fun))

  if (pkg %in% loadedNamespaces()) {
    registerS3method(generic, class, fun, envir = asNamespace(pkg))
  }
  setHook(
    packageEvent(pkg, "onLoad"),
    function(...) registerS3method(generic, class, fun, envir = asNamespace(pkg))
  )
}

# Whether the S7 class `x` is class_subvec or extends it. Checked on the class
# (not an instance), since a subclass constructor may need arguments.
sv_class_extends_subvec <- function(x) {
  while (inherits(x, "S7_class")) {
    if (identical(x@name, "subvec") && identical(x@package, "subvec")) return(TRUE)
    x <- x@parent
  }
  FALSE
}

#' Register vctrs methods for a subvec subclass
#'
#' Call `sv_register()` inside your package's `.onLoad()` to hook a
#' `class_subvec` subclass into vctrs. vctrs finds [vctrs::vec_ptype2()] and
#' [vctrs::vec_cast()] methods by the first class of each argument, so a
#' subclass doesn't inherit those of `class_subvec`. `sv_register()` registers:
#'
#' - `vec_ptype2()` between two vectors of the subclass, and between the
#'   subclass and [class_subvec] (both ways). The common type of a subclass and
#'   `class_subvec` is the subclass.
#' - `vec_cast()` between two vectors of the subclass, and from the subclass to
#'   [class_subvec] and back.
#'
#' Subvecs are only combined with and cast to subvecs (see [subvalues()]), so
#' no methods are registered for other types. Unrelated subclasses (neither
#' extending the other) are incompatible.
#'
#' `class_subvec` itself has these methods already.
#'
#' @param x An S7 class object that extends [class_subvec].
#' @param f_ptype2 The `vec_ptype2()` method. The default checks that the
#'   furled vectors have a common type, and returns a zero-length subvec of the
#'   more specific class holding the prototype of that type.
#' @param f_cast The `vec_cast()` method. The default casts the furled vector of
#'   `x` to the furled type of `to`, and gives the result the class (and other
#'   properties) of `to`.
#'
#' @return `NULL`, invisibly. Called for its side-effects.
#'
#' @examples
#' \dontrun{
#' class_myvec <- S7::new_class("myvec", parent = subvec::class_subvec)
#'
#' .onLoad <- function(libname, pkgname) {
#'   S7::methods_register()
#'   subvec::sv_register(class_myvec)
#' }
#' }
#' @export
sv_register <- function(x, f_ptype2 = sv_ptype2, f_cast = sv_cast) {
  if (!sv_class_extends_subvec(x)) {
    cli::cli_abort(
      c(
        "{.arg x} must be an S7 class extending {.cls class_subvec}.",
        "i" = "Create one with {.code S7::new_class(parent = subvec::class_subvec)}."
      ),
      call = NULL
    )
  }

  pkg <- x@package
  cls <- if (is.null(pkg)) x@name else paste0(pkg, "::", x@name)
  base <- "subvec::subvec"

  # vctrs looks methods up as vec_ptype2.<x>.<y> and vec_cast.<to>.<x>.
  register_s3_method("vctrs", "vec_ptype2", paste0(cls, ".", cls), f_ptype2)
  register_s3_method("vctrs", "vec_cast", paste0(cls, ".", cls), f_cast)

  if (cls != base) {
    register_s3_method("vctrs", "vec_ptype2", paste0(cls, ".", base), f_ptype2)
    register_s3_method("vctrs", "vec_ptype2", paste0(base, ".", cls), f_ptype2)
    register_s3_method("vctrs", "vec_cast", paste0(cls, ".", base), f_cast)
    register_s3_method("vctrs", "vec_cast", paste0(base, ".", cls), f_cast)
  }

  invisible(NULL)
}
