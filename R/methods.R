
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
#' @exportS3Method base::`length<-` subvec::subvec
#' @rawNamespace S3method(`length<-`,"subvec::subvec")
`length<-.subvec::subvec` <- function(x, value) x[seq_len(value)]

# ------------------------------------------------------------------------------
# Subsetting
# ------------------------------------------------------------------------------
method(`[`, class_subvec) <- function(x, i, ...) {
  # The furled vector is shared — just filter the global indices.
  new_idx <- S7_data(x)[i]
  S7_class(x)(x = x@x, idx = new_idx)
}

method(`[[`, class_subvec) <- function(x, i, ...) {
  if (length(i) != 1L) {
    cli::cli_abort("{.code [[} requires a single scalar index; use {.code [} for multiple positions.")
  }
  dec <- sv_decode(x)
  sv_subindex(x@x, dec$i[i], dec$j[i])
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

  # Combine furled vectors using base c() so no vctrs ptype2 is needed for the
  # inner type.  The inner class is responsible for its own c() method.
  new_x <- do.call(base::c, lapply(dots, function(d) d@x))

  # Offset each subvec's global indices by the total width of preceding @x
  total_widths <- vapply(dots, function(d) sum(sv_widths(d@x)), integer(1L))
  offsets      <- c(0L, cumsum(total_widths[-length(total_widths)]))

  new_idx <- unlist(
    .mapply(
      function(d, off) S7_data(d) + off,
      list(dots, offsets),
      NULL
    )
  )

  S7_class(dots[[1L]])(x = new_x, idx = as.integer(new_idx))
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

