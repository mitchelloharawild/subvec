
# vctrs compatibility methods for class_subvec

# proxy / restore -------------------------------------------------------
method(vec_proxy, class_subvec) <- function(x, ...) {
  data_frame(
    x   = list(x@x),
    idx = sv_index_bare(x)
  )
}

method(vec_restore, class_subvec) <- function(x, to, ...) {
  if (is_subvec(x)) return(x)
  if (vec_size(x) == 0L) return(S7_class(to)())

  xs <- x$x  # list column: each of n rows holds a reference to its source @x

  # Group rows by which @x object they reference.  Because the proxy recycles
  # a single-element list column, all rows from the same source share the same
  # R object, so obj_address() gives an O(n) identity-based grouping without
  # repeated identical() calls.  Identical-but-distinct objects are treated as
  # separate groups (still valid; just stores @x twice).
  addrs     <- vapply(xs, rlang::obj_address, character(1L))
  uniq_pos  <- which(!duplicated(addrs))
  unique_xs <- xs[uniq_pos]
  grp_id    <- match(addrs, addrs[uniq_pos])

  if (length(unique_xs) == 1L) {
    # Fast path: all rows reference the same @x
    out <- S7_class(to)(x = unique_xs[[1L]], i = as.integer(x$idx))
    # As for `[`, drop furled elements no longer referenced.
    return(sv_reindex(out, sv_index(out)))
  }

  # Multi-source: offset each group's indices so they address into combined_x
  grp_widths  <- vapply(unique_xs, function(xi) sv_total(sv_compute_breaks(xi)), integer(1L))
  grp_offsets <- c(0L, cumsum(grp_widths[-length(grp_widths)]))
  new_idx     <- as.integer(x$idx) + grp_offsets[grp_id]
  combined_x  <- sv_combine_x(unique_xs)

  out <- S7_class(to)(x = combined_x, i = new_idx)
  sv_reindex(out, sv_index(out))
}

# equality / comparison -------------------------------------------------
method(vec_proxy_equal, class_subvec) <- function(x, ...) {
  dec      <- sv_decode(x)
  expanded <- sv_subindex(x@x, dec$i, dec$j)
  data_frame(x = as.list(expanded), na = ifelse(is.na(sv_index_bare(x)), NA, FALSE))
}

# ptype labels ----------------------------------------------------------
method(vec_ptype_full, class_subvec) <- function(x, ...) {
  if (is.null(x@x) || length(x@x) == 0L) "subvec"
  else paste0("sv<", vec_ptype_full(x@x), ">")
}
method(vec_ptype_abbr, class_subvec) <- function(x, ...) {
  if (is.null(x@x) || length(x@x) == 0L) "sv"
  else paste0("sv<", vec_ptype_abbr(x@x), ">")
}

# ptype2 / cast helpers ------------------------------------------------
sv_ptype2 <- function(x, y, ...) {
  if (!is_subvec(x) || !is_subvec(y)) {
    vctrs::stop_incompatible_type(x, y, ...)
  }
  # Build an empty prototype directly — no need to actually combine, which
  # would recurse back through the c() method.  The inner @x carries the type
  # information; zero indices mean no data is ever accessed.
  S7_class(x)(x = x@x, i = integer())
}

#' @export
`vec_ptype2.subvec::subvec.subvec::subvec` <- sv_ptype2

sv_cast_to <- function(x, to, ...) {
  # Materialise the subvec and forward to the target type's cast.
  dec    <- sv_decode(x)
  result <- sv_subindex(x@x, dec$i, dec$j)
  vctrs::vec_cast(result, to, ...)
}

sv_cast_from <- function(x, to, ...) {
  # No sensible default for casting an arbitrary type into a subvec.
  vctrs::stop_incompatible_cast(x, to, ...)
}

#' @method vec_cast subvec::subvec
#' @export
`vec_cast.subvec::subvec` <- function(x, to, ...) {
  UseMethod("vec_cast.subvec::subvec", to)
}

#' @method vec_cast.subvec::subvec subvec::subvec
#' @export
`vec_cast.subvec::subvec.subvec::subvec` <- function(x, to, ...) x

