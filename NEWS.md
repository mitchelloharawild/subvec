# subvec 0.0.0.9000

* `class_subvec` now has a classless S3 parent, so a subvec is no longer an
  integer: `class()` doesn't include `"integer"`, `is.numeric()` is `FALSE`, and
  `mean()`, `sum()`, arithmetic and models no longer act on the index. They
  call `sv_compute()` on the furled vector (or error), and models error.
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
* New `sv_apply()`, `sv_apply_fn()` and `sv_subresult()` compute on the
  furled objects (keeping the joint structure of e.g. multivariate
  distributions), and `subvalues()` materialises sub-elements.
* New generics `sv_subequal()`, `sv_suborder()` and `sv_compute()`. Equality,
  ordering, `unique()` and `duplicated()` compare what positions refer to
  (the furled element and the position in it), not only their marginal values.
* `sv_widths()` and the list methods use vctrs (`list_sizes()`, `vec_slice()`,
  `vec_c()`), so classes of list elements (dates, data frames) are kept.
* `[` and `[<-` drop furled elements that are no longer referenced; `[<-`
  and `length<-` can extend a subvec with `NA`.
* `furl()` groups positions by furled element (so reordering is allowed) and
  errors on repeated or missing positions.
* Added `c()`, `rep()`, `as.character()`, `is.na()`, `names`, `dim`,
  `unique()`, `duplicated()` and `xtfrm()` methods, and full vctrs
  registration (`vec_ptype2()` and `vec_cast()` in both directions) in
  `sv_register()`.
* `R CMD check` is clean: fixed duplicate `S3method()` entries and links to a
  nonexistent `subvec()` constructor.
