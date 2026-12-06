
# ------------------------------------------------------------------------------
# format / print
# ------------------------------------------------------------------------------
method(format, class_subvec) <- function(x, ...) {
  if (length(x) == 0L) return(character(0L))

  dec <- sv_decode(x)
  sv_subformat(x@x, dec$i, dec$j, ...)
}

method(print, class_subvec) <- function(x, max = getOption("max.print"), ...) {
  furled_cls <- if (!is.null(x@x) && length(x@x) > 0L) class(x@x)[1L] else "?"
  n    <- length(x)
  cat(sprintf("<subvec<%s>[%d]>\n", furled_cls, n))
  shown <- min(n, max)
  if (shown > 0L) {
    print(format(x[seq_len(shown)], ...), quote = FALSE)
  }
  if (n > max) {
    cat(
      "[ reached 'max' / getOption(\"max.print\") -- omitted",
      n - max, "entries ]\n"
    )
  }
  invisible(x)
}

# ------------------------------------------------------------------------------
# length<-
# ------------------------------------------------------------------------------
# Shortening drops positions (and furled elements no longer referenced);
# lengthening adds missing (NA) positions.
#' @exportS3Method base::`length<-` subvec::subvec
#' @rawNamespace S3method(`length<-`,"subvec::subvec")
`length<-.subvec::subvec` <- function(x, value) x[seq_len(value)]

# ------------------------------------------------------------------------------
# Subsetting
# ------------------------------------------------------------------------------
method(`[`, class_subvec) <- function(x, i, ...) {
  # Subset the global indices, keeping only the furled elements they still
  # reference (whole elements: within-element positions are relative, so the
  # sub-elements of a kept element all stay). Out-of-range positions are NA.
  sv_reindex(x, sv_index(x)[i, ...])
}

method(`[[`, class_subvec) <- function(x, i, ...) {
  if (length(i) != 1L) {
    cli::cli_abort("{.code [[} requires a single scalar index; use {.code [} for multiple positions.")
  }
  at <- sv_locate(sv_index_bare(x)[i], sv_breaks(x))
  sv_subindex(sv_get_x(x), at$i, at$j)
}

# ------------------------------------------------------------------------------
# Missing values, coercion and repetition
# ------------------------------------------------------------------------------
# A position is missing when its index is NA (the furled values themselves
# aren't inspected, which would need materialising them).
method(is.na, class_subvec) <- function(x) is.na(sv_index(x))
method(anyNA, class_subvec) <- function(x, recursive = FALSE) {
  anyNA(sv_index_bare(x))
}

method(as.character, class_subvec) <- function(x, ...) format(x)

# Repeating positions repeats their indices, sharing the furled vector.
method(rep, class_subvec) <- function(x, ...) {
  sv_reindex(x, rep(sv_index(x), ...))
}

# ------------------------------------------------------------------------------
# Combining
# ------------------------------------------------------------------------------
method(c, class_subvec) <- function(..., recursive = FALSE) {
  dots <- rlang::list2(...)
  is_sv <- vapply(dots, is_subvec, logical(1L))
  if (!all(is_sv)) {
    cli::cli_abort("All arguments to {.fn c} must be {.cls subvec} objects.")
  }

  # Combine furled vectors with the furled class's own c() method, and offset
  # each subvec's global indices by the total width of the preceding @x.
  new_x <- sv_combine_x(lapply(dots, sv_get_x))
  total_widths <- vapply(dots, function(d) sv_total(sv_breaks(d)), integer(1L))
  offsets      <- c(0L, cumsum(total_widths[-length(total_widths)]))

  new_idx <- unlist(
    .mapply(
      function(d, off) sv_index_bare(d) + off,
      list(dots, offsets),
      NULL
    )
  )

  S7_class(dots[[1L]])(x = new_x, i = as.integer(new_idx))
}

# ------------------------------------------------------------------------------
# Array helpers
# ------------------------------------------------------------------------------
#' @exportS3Method base::as.vector subvec::subvec
#' @rawNamespace S3method(as.vector,"subvec::subvec")
`as.vector.subvec::subvec` <- function(x, mode = "any") x

#' @exportS3Method base::`dim<-` subvec::subvec
#' @rawNamespace S3method(`dim<-`,"subvec::subvec")
`dim<-.subvec::subvec` <- function(x, value) {
  attr(x, "dim") <- value
  x
}

#' @exportS3Method base::`dimnames<-` subvec::subvec
#' @rawNamespace S3method(`dimnames<-`,"subvec::subvec")
`dimnames<-.subvec::subvec` <- function(x, value) {
  attr(x, "dimnames") <- value
  x
}

