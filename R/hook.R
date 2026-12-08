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
#' subclass doesn't inherit those of `class_subvec`. `sv_register()` registers,
#' as `vecvec::vecvec_register()` does:
#'
#' - `vec_ptype2()` and `vec_cast()` between two vectors of the subclass, and
#'   between the subclass and [class_subvec] (both ways). The common type of a
#'   subclass and `class_subvec` is the subclass. Unrelated subclasses (neither
#'   extending the other) are incompatible. These methods are fixed.
#' - `vec_ptype2()` (with `f_ptype2`) in both directions between the subclass
#'   and every type vctrs exports `vec_ptype2()` methods for (logical, integer,
#'   double, character, factors, dates, lists, data frames, ...).
#' - `vec_cast()` from those types to the subclass (with `f_cast_to`) and from
#'   the subclass to them (with `f_cast_from`).
#'
#' Other types need their own methods. `class_subvec` itself is registered when
#' subvec is loaded.
#'
#' A package keeps the copy of `class_subvec` it was installed with (S7
#' classes are stored by value). If that copy no longer matches subvec (it was
#' built by an older version with a different layout), `sv_register()` errors
#' when the package loads, saying which package to reinstall.
#'
#' By default, the direction is decided by [sv_wrap()] for the furled type: if
#' it wraps the other values (as for lists), they become a subvec; otherwise
#' the subvec drops to the values of its sub-elements (see [subvalues()]) and
#' combining gives their common type with the other values (an error if there
#' is none). Pass your own functions to decide differently for a subclass.
#'
#' `vctrs::vec_c(1, sv)` follows these methods, but `c(1, sv)` doesn't: base R
#' dispatches `c()` on its first argument only, so it treats `sv` as its
#' (integer) index. Use `vctrs::vec_c()` when the first argument may not be a
#' subvec. (`c(sv, 1)` calls `vctrs::vec_c()`.)
#'
#' @param x An S7 class object that extends [class_subvec].
#' @param f_ptype2 The `vec_ptype2(x, y, ...)` method between the subclass and
#'   other types (one of `x` and `y` is a subvec of the subclass). The default
#'   gives a zero-length subvec when [sv_wrap()] wraps the other type, and
#'   otherwise the common type of the values of the sub-elements and the other
#'   type.
#' @param f_cast_to The `vec_cast(x, to, ...)` method from other types to the
#'   subclass. The default wraps `x` with [sv_wrap()] (one position per value,
#'   missing values become missing positions), and errors if it can't.
#' @param f_cast_from The `vec_cast(x, to, ...)` method from the subclass to
#'   other types. The default casts the values of the sub-elements
#'   ([subvalues()]) to `to`.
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
#'
#' # A subclass that always drops to the values of its sub-elements
#' .onLoad <- function(libname, pkgname) {
#'   S7::methods_register()
#'   subvec::sv_register(
#'     class_myvec,
#'     f_ptype2 = function(x, y, ...) {
#'       if (subvec::is_subvec(x)) x <- subvec::subvalues(x)
#'       if (subvec::is_subvec(y)) y <- subvec::subvalues(y)
#'       vctrs::vec_ptype2(x, y, ...)
#'     },
#'     f_cast_to = function(x, to, ...) vctrs::stop_incompatible_cast(x, to, ...)
#'   )
#' }
#' }
#' @export
sv_register <- function(
  x,
  f_ptype2 = sv_ptype2,
  f_cast_to = sv_cast_to,
  f_cast_from = sv_cast_from
) {
  if (!sv_class_extends_subvec(x)) {
    cli::cli_abort(
      c(
        "{.arg x} must be an S7 class extending {.cls class_subvec}.",
        "i" = "Create one with {.code S7::new_class(parent = subvec::class_subvec)}."
      ),
      call = NULL
    )
  }
  if (sv_class_is_outdated(x)) sv_abort_outdated_class(x@package)
  for (f in list(f_ptype2, f_cast_to, f_cast_from)) {
    if (!is.function(f)) {
      cli::cli_abort("{.arg f_ptype2}, {.arg f_cast_to} and {.arg f_cast_from} must be functions.", call = NULL)
    }
  }

  pkg <- x@package
  cls <- if (is.null(pkg)) x@name else paste0(pkg, "::", x@name)
  base <- "subvec::subvec"

  # vctrs looks methods up as vec_ptype2.<x>.<y> and vec_cast.<to>.<x>.
  reg <- function(generic, class, fun) register_s3_method("vctrs", generic, class, fun)

  # Between subvecs
  reg("vec_ptype2", paste0(cls, ".", cls), sv_ptype2)
  reg("vec_cast", paste0(cls, ".", cls), sv_cast)
  if (cls != base) {
    reg("vec_ptype2", paste0(cls, ".", base), sv_ptype2)
    reg("vec_ptype2", paste0(base, ".", cls), sv_ptype2)
    reg("vec_cast", paste0(cls, ".", base), sv_cast)
    reg("vec_cast", paste0(base, ".", cls), sv_cast)
  }

  # With the types vctrs has methods for: e.g. "double" from vec_ptype2.double
  exports <- getNamespaceExports("vctrs")
  ptype2_types <- sub("^vec_ptype2\\.", "", exports[startsWith(exports, "vec_ptype2.")])
  cast_types <- sub("^vec_cast\\.", "", exports[startsWith(exports, "vec_cast.")])
  for (type in ptype2_types) {
    reg("vec_ptype2", paste0(cls, ".", type), f_ptype2)
    reg("vec_ptype2", paste0(type, ".", cls), f_ptype2)
  }
  for (type in cast_types) {
    reg("vec_cast", paste0(cls, ".", type), f_cast_to)
    reg("vec_cast", paste0(type, ".", cls), f_cast_from)
  }

  invisible(NULL)
}
