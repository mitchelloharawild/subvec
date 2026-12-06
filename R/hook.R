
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

#' Register vctrs methods for a subvec subclass
#'
#' Call `sv_register()` inside your package's `.onLoad()` to hook a custom
#' `class_subvec` subclass into the vctrs system. Registers only the specific
#' `vec_cast` and `vec_ptype2` S3 methods needed for `<cls> <-> subvec::subvec`
#' and `<cls> <-> <cls>` conversions.
#'
#' @param x An S7 class object that extends [class_subvec].
#' @param f_ptype2 Ptype2 handler. Defaults to `sv_ptype2()`.
#' @param f_cast Cast handler (identity cast within the same subvec type).
#'   Defaults to a function that returns `x` unchanged.
#'
#' @return `NULL`, invisibly. Called for its side-effects.
#' @export
sv_register <- function(x, f_ptype2 = sv_ptype2, f_cast = NULL) {
  if (!S7_inherits(x(), class_subvec)) {
    cli::cli_abort("{.arg x} must be an S7 class extending {.cls class_subvec}.")
  }

  pkg <- attr(x, "package", exact = TRUE)
  nm  <- attr(x, "name",    exact = TRUE)
  cls <- paste0(pkg, "::", nm)

  f_cast <- f_cast %||% function(x, to, ...) x

  # vec_ptype2: <cls> <-> <cls>
  register_s3_method("vctrs", paste0("vec_ptype2.", cls), cls, f_ptype2)

  # vec_ptype2: <cls> <-> subvec::subvec (both directions), when cls is a strict subclass
  if (cls != "subvec::subvec") {
    register_s3_method("vctrs", paste0("vec_ptype2.", cls), "subvec::subvec", f_ptype2)
    register_s3_method("vctrs", "vec_ptype2.subvec::subvec", cls, f_ptype2)
  }

  # vec_cast.<cls>: outer dispatcher (mirrors vec_cast.subvec::subvec in vctrs.R)
  outer_fn <- local({
    g <- paste0("vec_cast.", cls)
    function(x, to, ...) UseMethod(g, to)
  })
  register_s3_method("vctrs", "vec_cast", cls, outer_fn)

  # vec_cast.<cls>.<cls>: inner dispatch — identity cast
  register_s3_method("vctrs", paste0("vec_cast.", cls), cls, f_cast)

  # vec_cast.subvec::subvec.<cls>: inner dispatch for cast-to-subclass,
  # registered in the subvec namespace so UseMethod in vec_cast.subvec::subvec
  # can find it.
  register_s3_method("subvec", "vec_cast.subvec::subvec", cls, f_cast)

  invisible(NULL)
}
