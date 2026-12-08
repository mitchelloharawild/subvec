
#' S7 class for subvec
#'
#' `class_subvec` is the underlying S7 class for subvec objects. Its data is an
#' integer vector of global (cumsum-based) sub-indices, and it has one
#' property:
#'
#' - `@x` — a single vector of objects; each element must support [sv_widths()]
#'   and [sv_subindex()].
#'
#' Position `k` of a subvec refers to sub-element `idx[k]` of the concatenated
#' sub-elements of `@x`. Given the per-element widths of `@x`, the element
#' index `i` and within-element sub-index `j` are recovered on demand.
#'
#' The index is an implementation detail: a subvec is not numeric
#' (`is.numeric()` is `FALSE`, and `class()` does not include `"integer"`),
#' arithmetic never acts on the index, and modelling functions such as
#' [stats::lm()] error rather than fit on it.
#'
#' Subclasses are the extension point: a package defines
#' `S7::new_class("variates", parent = class_subvec)`, an [unfurl()] method
#' for its furled class returning it, S3 or S7 methods on it (often with
#' [sv_apply_fn()], [sv_apply()] and [sv_mapply()]), and calls
#' [sv_register()] in `.onLoad()`. The `Ops`, `Math`, `Summary`, [mean()] and
#' [stats::median()] methods of `class_subvec` are defaults for subclasses to
#' override: a subvec of a list computes on the elements of the list (maths
#' and arithmetic re-wrap, as in the vecvec package; summaries act on
#' [subvalues()]), and other furled types error. The same holds for
#' [quantile()], [weighted.mean()], [summary()], [var()], [cov()], [cor()],
#' the `Complex` group, [is.finite()], [is.infinite()] and [is.nan()]. For a
#' list, [is.na()] also finds missing values of its elements. Coercion
#' ([as.double()], [as.integer()], ...) converts [subvalues()] for every
#' furled type. [diff()] uses `-`, and [all.equal()] compares the values
#' (lists) or the furled objects positions refer to. Operators keep `dim`,
#' `dimnames` and names as base R does.
#'
#' Subsetting (`[`, [vctrs::vec_slice()]) and replacement (`[<-`) drop furled
#' elements that are no longer referenced, so `@x` must be sliceable: with
#' [vctrs::vec_slice()] when vctrs treats it as a vector, otherwise with `[`
#' and `length()`. Furled vectors are combined with [vctrs::vec_c()], or their
#' own `c()` method. A furled class that vctrs treats as a scalar needs
#' [sv_subequal()] and [sv_suborder()] methods to compare and sort positions
#' (and [sv_subcompare()] for [vctrs::vec_compare()]).
#'
#' Equality (`==`, [unique()], [match()], `%in%`) compares positions with
#' [sv_subequal()]. `<`, `<=`, `>` and `>=` agree with [sort()]: they rank the
#' positions of both sides combined with [sv_suborder()], and equal positions
#' always have the same rank. [as.list()] gives the value of each position, as
#' `sv[[k]]` does.
#'
#' Subvecs combine with (and are cast to and from) other types as decided by
#' [sv_wrap()] for the furled type: a list wraps the other values, so the
#' result is a subvec; other furled types drop to the common type of the
#' values of their sub-elements ([subvalues()]) and the other values. The same
#' rules apply to `[<-`, `[[<-`, `==` and the comparisons. Base `c()`
#' dispatches on its first argument only, so `c(1, sv)` treats `sv` as its
#' integer index: use [vctrs::vec_c()] instead.
#'
#' The widths of `@x` aren't stored: they are computed with [sv_widths()]
#' when needed, so `sv_widths()` methods should be fast.
#'
#' Subvecs can be arrays: `dim<-`, `dimnames<-`, [array()], matrix
#' subsetting, `cbind()`, `rbind()`, [t()], [aperm()] and [sv_abind()]
#' rearrange the index, so they work for every furled type. A subclass that
#' can't be an array overrides `dim<-`, `cbind()` and `rbind()` to error.
#'
#' A subvec whose positions are all missing (`NA`) needs no furled values, so
#' `@x` may be `NULL` (as from [vctrs::vec_init()] of an untyped subvec).
#'
#' Replacing `@x` keeps the global indices, so the new furled vector must have
#' at least as many sub-elements as the largest index.
#'
#' Direct construction via `class_subvec()` is intended for developers. End
#' users should prefer [unfurl()].
#'
#' @param x A vector of objects. Each element must implement [sv_widths()] and
#'   [sv_subindex()].
#' @param i An integer vector of global sub-indices (values in
#'   `1:sum(sv_widths(x))`, or `NA`). Defaults to the natural sequence
#'   `1:sum(widths)`.
#'
#' @return An S7 object of class `class_subvec`.
#'
#' @examples
#' # Prototype (zero-length)
#' class_subvec()
#'
#' @export
class_subvec <- new_class(
  "subvec",
  # The data of a subvec is an integer index, but it isn't an integer vector:
  # an S3 parent without classes allows the integer data without adding
  # "integer" to `class()`, so base R doesn't treat the index as the values.
  parent = new_S3_class(character(), constructor = function(.data = integer()) .data),
  # Packages that extend this class keep a copy of it from when they were
  # installed (S7 classes are stored by value), and these functions are run
  # from those copies. So they only call the stable entry points in
  # R/layout.R, which must keep their names and arguments.
  properties = list(
    x = new_property(
      class_any,
      getter = function(self) sv_get_x(self),
      setter = function(self, value) sv_set_x(self, value)
    )
  ),
  constructor = function(x = NULL, i = seq_len(sum(sv_widths(x)))) {
    new_object(sv_new_data(x, i))
  },
  validator = function(self) sv_validate(self)
)
