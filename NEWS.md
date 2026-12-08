# subvec 0.0.0.9000

* New `sv_merge()` generic merges the elements of a furled vector and drops
  sub-elements no position uses, and `sv_normalise()` applies it to a subvec,
  keeping its values and layout. For a list, elements of the same type are
  combined (one element per type, as vecvec stores its values), so subvecs of
  many small list elements become as fast as those of a single element. Other
  furled types (such as joint distributions) are never merged.
* New `sv_canonical()` generic, dispatched on the subvec, is called on the
  result of every operation. The default leaves it unchanged, so plain subvecs
  keep their elements and `furl()` returns them. A subclass that should always
  be canonical (such as vecvec rebuilt on subvec) defines a method calling
  `sv_normalise()`.

* Subvecs of lists match the vecvec package for predicates, coercion,
  statistics, `diff()` and `all.equal()`:
  * `is.na()` and `anyNA()` also find missing values in the elements of a list
    (other furled types still only look at the index), and `is.finite()`,
    `is.infinite()` and `is.nan()` compute on the elements (erroring for other
    furled types). They keep `dim`, `dimnames` and names. `na.fail()` and
    `na.omit()` use them.
  * `as.logical()`, `as.integer()`, `as.double()` / `as.numeric()`,
    `as.complex()`, `as.raw()`, `as.Date()`, `as.POSIXct()` and
    `as.POSIXlt()` convert the values of the sub-elements (`subvalues()`), for
    every furled type, rather than the index (so `stats::sd()` works too).
    `as.character()` of a list converts its values. `as.data.frame()` names
    the column after the argument.
  * `quantile()`, `weighted.mean()` and `summary()` compute on the values of a
    list and error for other furled types, as `mean()` and `median()` do.
    `Re()`, `Im()`, `Mod()`, `Arg()` and `Conj()` (the `Complex` group) do too.
  * New `var()`, `cov()` and `cor()` mask those of stats (which aren't generic
    and would compute on the index) as S7 generics, as vecvec does.
  * `diff()` works with `-` (so for lists), and `all.equal()` compares the
    values of positions (lists) or the furled objects and sub-elements they
    refer to (other types), once per combination of furled elements.
* `Ops` keep `dim`, `dimnames` and names as base R does (e.g. `m == m` of a
  subvec matrix is a logical matrix), and `<`, `>`, `<=` and `>=` work for
  subvec arrays. Arrays with different dimensions error.
* `sv_register()` errors when a package's copy of `class_subvec` (S7 stores
  classes by value) was built by an older, incompatible subvec, saying which
  package to reinstall (as vecvec does).
* Faster: restoring from vctrs (`vec_slice()`, `vec_c()`, dplyr verbs) groups
  rows by the identity of their furled vector in C (ported from vecvec), and
  list subvecs read values, compare, sort and compute binary operators with a
  call per type of value rather than per position or list element.
  subvec now has compiled code.
* Equality of list subvecs distinguishes `NA` from `NaN` values, as vctrs does.

* Subvecs can be arrays, for every furled type, since arrays only rearrange
  the index. New `sv_abind(..., along)` binds subvecs (and subvec arrays) along
  any dimension, and the new `cbind()`, `rbind()`, `t()` and `aperm()` methods
  bind and permute the index, combining the furled vectors as `c()` does.
  Binding with other values combines them as `vctrs::vec_c()` does, following
  `sv_wrap()`: lists wrap them into a subvec array, other furled types drop to
  an array of the common type of their `subvalues()` and the values (erroring
  when there is none). Base `dim<-`, `dimnames<-`, `array()`, `as.matrix()` and
  matrix subsetting and replacement keep the subvec (`matrix()` can't: use
  `array()`). A subclass that can't be an array overrides `dim<-`, `cbind()`
  and `rbind()` to error.
* `format()` keeps `dim`, `dimnames` and `names`, and a subvec array prints as
  an array (with its dimensions in the header). `as.character()` drops them.
* `as.vector(sv)` drops `dim`, `dimnames` and names and keeps the subvec,
  rather than returning it unchanged; other modes convert (`"list"` as
  `as.list()`, `"character"` as `as.character()`, others from `subvalues()`).
  The `dim<-` and `dimnames<-` methods are removed (base R's are used).
* `furl()` passes every position, in position order and including missing
  positions, to `sv_subslice()`, which now decides how positions are grouped
  and ordered and whether repeats and missing positions are allowed.
  `furl()` no longer regroups positions or checks them itself.
* New `sv_subslice_groups(i, j, na, repeats)` groups positions by furled
  element in order of first appearance, optionally erroring on (or dropping)
  missing positions and erroring on repeats, for `sv_subslice()` methods.
* Subvecs of lists furl as before (grouped by element in order of first
  appearance; missing positions are an error) but now keep repeated positions,
  e.g. `furl(rep(sv, 2))`. A subvec with no furled vector furls to `NULL`.
* `<`, `<=`, `>` and `>=` now agree with `sort()` for every furled type: both
  sides are cast to a common type, combined, and their positions compared by
  rank (with `sv_suborder()`). Positions that are equal (`==`) always get the
  same rank, in comparisons and in `sort()`, `order()`, `xtfrm()` and
  `vec_order()`, even when the order proxy would separate them (e.g. equal
  furled objects at different positions of `@x`). Subvecs of lists compare by
  value as before; other furled types no longer error. When the order is by
  first appearance, a comparison of two positions on their own puts the left
  one first, and base `rank()` (which compares pairs) can't see the order: use
  `vctrs::vec_rank()`.
* New generic `sv_subcompare()` gives the comparison proxy used by
  `vctrs::vec_compare()`. The default compares furled elements by their vctrs
  comparison proxy, then `j`; lists compare values with a common type. It
  still errors for furled classes vctrs can't compare.
* `match()` and `%in%` compare positions by their equality proxy (a `mtfrm()`
  method), as `vctrs::vec_match()` does, rather than their formatted strings.
* `as.list(sv)` returns a list of the value of each position (`sv[[k]]`),
  keeping names.
* subvec now depends on R >= 4.1.0 (for the base pipe and `mtfrm()`).
* Subvecs combine with other types. The new optional generic `sv_wrap(x, value)`,
  dispatched on the furled vector, returns `value` as a furled vector or
  `NULL`. Lists wrap (`list(value)`, as vecvec does), so `vec_c(sv, value)`,
  `vec_c(value, sv)` and `bind_rows()` give a subvec; other furled types drop
  to the common type of `subvalues(sv)` and `value` (erroring when there is
  none). Missing values become missing positions. `c()` calls `vec_c()` when an
  argument isn't a subvec, `[<-` and `[[<-` accept values that `sv_wrap()`
  wraps, and `==`, `!=`, `<`, `>`, `<=` and `>=` cast by the same rules.
  `c(1, sv)` still acts on the index (base R dispatches on the first argument):
  use `vec_c()`.
* `sv_register(x, f_ptype2, f_cast_to, f_cast_from)` now has the signature of
  `vecvec_register()` and registers against every `vec_ptype2.*` / `vec_cast.*`
  type vctrs exports, so a subclass can replace the direction. `class_subvec`
  itself is registered on load. The `f_cast` argument is removed.
* `class_subvec` now has a classless S3 parent, so a subvec is no longer an
  integer: `class()` doesn't include `"integer"`, `is.numeric()` is `FALSE`, and
  `mean()`, `sum()`, arithmetic and models no longer act on the index, and
  models error.
* Subclasses of `class_subvec` are the extension point: define one, return it
  from an `unfurl()` method for the furled class, write S3/S7 methods for it,
  and call `sv_register()` in `.onLoad()`. `sv_compute()` is removed.
* The `Ops`, `Math`, `Summary`, `mean()` and `median()` methods of
  `class_subvec` are defaults for subclasses to override. Subvecs of lists
  compute as vecvec does: maths and arithmetic apply to the list elements and
  re-wrap (binary operations by position, with `sv_mapply()`), comparisons give
  logical vectors, and summaries act on `subvalues()`. Other furled types error,
  pointing to defining a method on a subclass.
* `sv_apply(x, .f, ..., .part = NULL)`: with `.part = NULL`, `.f` returns a
  furled vector with the same widths, re-wrapped as a subvec with the same
  positions (e.g. a linear transformation of multivariate distributions stays
  joint); otherwise `.part(result, i, j)` picks each position's value.
  `sv_apply()` no longer calls `.f` when nothing is referenced.
  `sv_apply_fn()` gains `.part`.
* `sv_subresult()` and its shape guessing are replaced by explicit `.part`
  helpers: `sv_part_matrix()`, `sv_part_cols()` and `sv_part_index()`.
* New `sv_mapply()`, the analogue of `vecvec_mapply()`: calls `.f(x, i, j, ...)`
  once per combination of furled objects of several subvecs, with `i` telling
  `.f` which subvecs share a furled object (for joint results, such as the
  variance of a sum of two variates of one distribution).
* The furled vector `x` is stored as an attribute of the index, and the class
  constructor, property accessors and validator call stable internal entry
  points, so packages extending `class_subvec` keep working across subvec
  updates. Widths aren't cached: they are computed with `sv_widths()` when
  needed (once per furled vector in each operation), so they can't get out of
  step with `x`.
* Furled vectors that vctrs treats as scalars (e.g. list-based S3 classes with
  only `[` and `length()` methods) are supported: they are sliced with `[`,
  sized with `length()` and combined with `c()`. Comparing or sorting their
  positions needs `sv_subequal()` / `sv_suborder()` methods, and errors with a
  pointer to them otherwise.
* Subvecs whose positions are all missing may have no furled vector
  (`@x` is `NULL`), and work with `[`, `c()`, `vec_c()`, `vec_init()`, matching
  and joins, and `format()`.
* `subvalues()` materialises sub-elements.
* New generics `sv_subequal()` and `sv_suborder()`. Equality,
  ordering, `unique()` and `duplicated()` compare what positions refer to
  (the furled element and the position in it), not only their marginal values.
* `sv_widths()` and the list methods use vctrs (`list_sizes()`, `vec_slice()`,
  `vec_c()`), so classes of list elements (dates, data frames) are kept.
* `[` and `[<-` drop furled elements that are no longer referenced; `[<-`
  and `length<-` can extend a subvec with `NA`.
* `furl()` groups positions by furled element (so reordering is allowed).
* Added `c()`, `rep()`, `as.character()`, `is.na()`, `names`, `dim`,
  `unique()`, `duplicated()` and `xtfrm()` methods.
* `R CMD check` is clean: fixed duplicate `S3method()` entries and links to a
  nonexistent `subvec()` constructor.
