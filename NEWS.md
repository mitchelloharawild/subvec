# subvec 0.0.0.9000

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
* `furl()` groups positions by furled element (so reordering is allowed) and
  errors on repeated or missing positions.
* Added `c()`, `rep()`, `as.character()`, `is.na()`, `names`, `dim`,
  `unique()`, `duplicated()` and `xtfrm()` methods.
* `R CMD check` is clean: fixed duplicate `S3method()` entries and links to a
  nonexistent `subvec()` constructor.
