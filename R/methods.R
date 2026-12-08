
# ------------------------------------------------------------------------------
# format / print
# ------------------------------------------------------------------------------
method(format, class_subvec) <- function(x, ...) {
  if (length(x) == 0L) return(character(0L))

  # sv_subformat() methods needn't handle missing positions.
  at <- sv_decode(x)
  out <- rep(NA_character_, length(at$i))
  ok <- which(!is.na(at$i))
  if (length(ok)) out[ok] <- sv_subformat(sv_get_x(x), at$i[ok], at$j[ok], ...)
  # Keep the layout (dim, dimnames and names), as format() does for vectors.
  sv_with_index_layout(out, x)
}

method(print, class_subvec) <- function(x, max = getOption("max.print"), ...) {
  furled <- sv_get_x(x)
  furled_cls <- if (!is.null(furled)) class(furled)[1L] else "?"
  n <- length(x)
  d <- dim(x)
  cat(sprintf("<subvec<%s>[%s]>\n", furled_cls, paste0(d %||% n, collapse = ",")))
  shown <- min(n, max)
  if (shown == 0L) return(invisible(x))

  if (is.null(d)) {
    # Format only the positions shown.
    print(format(x[seq_len(shown)], ...), quote = FALSE)
    if (n > max) {
      cat(
        "[ reached 'max' / getOption(\"max.print\") -- omitted",
        n - max, "entries ]\n"
      )
    }
  } else if (shown < n) {
    # An array prints by row: format only the positions of the first `shown`
    # in that order (base print() then omits the rest).
    by_row <- aperm(array(seq_len(n), d), base::c(2L, 1L, seq_along(d)[-(1:2)]))
    at <- by_row[seq_len(shown)]
    out <- character(n)
    out[at] <- format(x[at], ...)
    dim(out) <- d
    dimnames(out) <- dimnames(x)
    print(out, quote = FALSE, max = shown)
  } else {
    print(format(x, ...), quote = FALSE, max = max)
  }
  invisible(x)
}

# ------------------------------------------------------------------------------
# length<-
# ------------------------------------------------------------------------------
# Shortening drops positions (and furled elements no longer referenced);
# lengthening adds missing (NA) positions.
#' @method length<- subvec::subvec
#' @export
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
# is.na() and anyNA() are in R/predicates.R.

# The values of a list as strings (as vecvec), otherwise the formatted
# positions; missing positions are NA.
method(as.character, class_subvec) <- function(x, ...) {
  out <- if (sv_is_list(x)) {
    # Element by element, so lists of values of different types work.
    out <- sv_apply(x, function(furled) lapply(furled, as.character), .part = sv_part_index)
    as.character(out)
  } else {
    format(x)
  }
  attributes(out) <- NULL
  out
}

# A list of the value of each position, as `x[[k]]` gives it (from
# sv_subindex(), called once per position). Missing positions are a missing
# value of the type of the first known value (or a logical NA).
method(as.list, class_subvec) <- function(x, ...) {
  at <- sv_decode(x)
  furled <- sv_get_x(x)
  out <- vector("list", length(at$i))
  ok <- which(!is.na(at$i))
  for (k in ok) out[[k]] <- sv_subindex(furled, at$i[[k]], at$j[[k]])
  missing <- which(is.na(at$i))
  if (length(missing)) {
    proto <- if (length(ok)) vec_init(out[[ok[[1L]]]]) else NA
    out[missing] <- list(proto)
  }
  names(out) <- names(x)
  out
}

# Repeating positions repeats their indices, sharing the furled vector.
method(rep, class_subvec) <- function(x, ...) {
  sv_reindex(x, rep(sv_index(x), ...))
}

# ------------------------------------------------------------------------------
# Combining
# ------------------------------------------------------------------------------
method(c, class_subvec) <- function(..., recursive = FALSE) {
  dots <- rlang::list2(...)
  dots <- dots[!vapply(dots, is.null, logical(1L))]
  # With other types, combine as vctrs does: see sv_wrap(). (c() dispatches on
  # its first argument only, so c(1, sv) can't get here.)
  is_sv <- vapply(dots, is_subvec, logical(1L))
  if (!all(is_sv)) return(vec_c(!!!dots))

  # The common type: subvec classes must be the same or extend one another,
  # and furled vectors must have a common type. Each is cast to it (casting
  # its furled vector), as vctrs would.
  ptype <- Reduce(vec_ptype2, dots)
  dots <- lapply(dots, vec_cast, to = ptype)

  # Combine furled vectors, and offset each subvec's global indices by the
  # total width of the preceding furled vectors.
  out <- sv_combine_sources(lapply(dots, sv_get_x), lapply(dots, sv_breaks))
  idx <- unlist(
    .mapply(function(d, off) sv_index_bare(d) + off, list(dots, out$offsets), NULL)
  )

  sv_rebuild(ptype, out$x, as.integer(idx))
}

