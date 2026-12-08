
<!-- README.md is generated from README.Rmd. Please edit that file -->

# subvec

<!-- badges: start -->

[![R-CMD-check](https://github.com/mitchelloharawild/subvec/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/mitchelloharawild/subvec/actions/workflows/R-CMD-check.yaml)
[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
<!-- [![CRAN status](https://www.r-pkg.org/badges/version/subvec)](https://CRAN.R-project.org/package=subvec) -->
<!-- badges: end -->

Some objects naturally describe several values together, and pulling
them apart throws away important structure. A multivariate normal
distribution is a good example: its covariance matrix ties all its
variates to one another, so splitting it into separate univariate
objects loses that shared information. `subvec` solves this by letting a
single object span multiple elements of a vector, keeping it whole while
still presenting each value individually. The two key verbs are:

- `unfurl()` takes a vector of furled objects and expands it into a
  `subvec`, presenting each sub-element as its own position while
  keeping the source objects intact underneath.
- `furl()` is the inverse: it takes a `subvec` and packs it back into
  the original furled form, with sub-elements ordered to match their
  position in the `subvec`.

This package is primarily aimed at R package developers who want to
create new vector types whose elements can be furled and unfurled. Any
vector with methods defined for the S7 generics `sv_widths()` and
`sv_subslice()` can be unfurled and furled.

## Installation

You can install the development version of subvec from GitHub with:

``` r
# install.packages("pak")
pak::pak("mitchelloharawild/subvec")
```

## Example

Two methods must be implemented for a class to be furled and unfurled:

- `sv_widths(x)` returns how many sub-elements each furled object
  contains.
- `sv_subslice(x, i, j)` produces a new furled vector containing only
  the referenced sub-elements.

Because these are S7 generics, methods can be registered for any S3, S4,
or S7 class.

The `class_tokens` example here treats unfurls character strings into
individual characters. The number of sub-elements is the the number of
characters in each string (`nchar()`), and `strsplit()` is used to
repack the unfurled characters back into strings in the appropriate
order.

``` r
library(subvec)
#> 
#> Attaching package: 'subvec'
#> The following objects are masked from 'package:stats':
#> 
#>     cor, cov, var
library(S7)

# An S7 class: a character vector whose sub-elements are individual characters
class_tokens <- new_class("tokens", parent = class_character)

method(sv_widths, class_tokens) <- function(x, ...) {
  nchar(S7_data(x))
}

# Needed by furl(): sv_subslice_groups() groups positions by element (erroring
# on missing or repeated positions), then each string keeps its j characters
method(sv_subslice, class_tokens) <- function(x, i, j, ...) {
  g <- sv_subslice_groups(i, j)
  strings <- S7_data(x)[g$i]
  class_tokens(mapply(function(s, j) paste(substring(s, j, j), collapse = ""), strings, g$j, USE.NAMES = FALSE))
}

# Needed by subvalues() and `[[`: the sub-element at each position
method(sv_subindex, class_tokens) <- function(x, i, j, ...) {
  substring(S7_data(x)[i], j, j)
}

# Subsetting drops furled elements that are no longer referenced, so furled
# vectors must be sliceable with vctrs::vec_slice() or `[` (and combine with c())
method(`[`, class_tokens) <- function(x, i, ...) class_tokens(S7_data(x)[i])
method(c, class_tokens) <- function(..., recursive = FALSE) {
  class_tokens(do.call(base::c, lapply(list(...), S7_data)))
}
```

`i` selects which element of the furled vector to index into; `j` is the
position within that element. The package handles all the bookkeeping
that maps global sub-indices to `(i, j)` pairs — each method only does
its own part of the work.

We start with a plain `class_tokens` object, a character vector whose
sub-elements are its individual characters. This is the *furled* form:
two strings compactly representing five individual characters.

``` r
# Two strings; sub-elements are the individual characters
toks <- class_tokens(c("ab", "xyz"))
toks
#> <tokens> chr [1:2] "ab" "xyz"
sv_widths(toks)  # nchar() per element -> widths 2 and 3
#> [1] 2 3
```

`unfurl()` wraps the furled object into a `subvec`, recording a global
sub-index for every one of the `n = 5` character positions without
copying the underlying strings:

``` r
sv <- unfurl(toks)
sv
#> <subvec<tokens>[5]>
#> [1] ab[1]  ab[2]  xyz[1] xyz[2] xyz[3]
```

Each position is displayed by `sv_subformat()` as `parent[j]`, showing
which furled element it comes from and its within-element index. The
`class_tokens` default is inherited from `sv_subformat`’s `class_any`
method.

Subsetting works as expected and is cheap — only the index vector
changes; the furled strings are never copied:

``` r
sv[c(2, 4, 5)]   # "b", "y", "z"
#> <subvec<tokens>[3]>
#> [1] ab[2]  xyz[2] xyz[3]
```

`furl()` is the inverse of `unfurl()`: given a `subvec`, it calls
`sv_subslice()` with the `(i, j)` of every position to recover the
furled object sliced to only the referenced sub-elements. The method
decides how positions are grouped; here `sv_subslice_groups()` groups
them by furled element, so positions may be reordered, and a sub-element
can’t be referenced twice.

``` r
furl(sv)                  # all elements referenced -> identical to toks
#> <tokens> chr [1:2] "ab" "xyz"

sub <- sv[c(1, 3, 5)]     # "a", "x", "z" — one from each furled string
furl(sub)                 # furled vector is now tokens("a", "xz") — sliced
#> <tokens> chr [1:2] "a" "xz"
```

Positions of one furled element may be interleaved with others: they are
grouped by furled element, in order of first appearance. A repeated
sub-element can’t be furled, and raises an informative error:

``` r
furl(sv[c(1, 3, 2)])  # ab[1], xyz[1], ab[2] -> tokens("ab", "x")
#> <tokens> chr [1:2] "ab" "x"
furl(sv[c(1, 1, 3)])  # ab[1] twice
#> Error:
#> ! Can't `furl()` a <subvec> that refers to a sub-element more than once.
#> ✖ Positions 1 and 2 refer to a sub-element that appears more than once in `sv`.
#> ℹ A furled element of this type can't contain the same sub-element twice.
#> ℹ Use `vctrs::vec_unique()` to remove repeats first.
```

Because the data of a `subvec` is an index rather than the values,
arithmetic and summaries don’t act on it (except for subvecs of lists,
which compute on the list elements as vecvec does). Use `subvalues()` to
get the sub-elements, or `sv_apply()` to compute once on the furled
objects. With `.part`, `sv_apply()` picks the value of each position
`(i, j)` from the result:

``` r
subvalues(sv)
#> [1] "a" "b" "x" "y" "z"
sv_apply(sv[c(1, 3)], function(x) toupper(S7_data(x)), .part = function(x, i, j) substring(x[i], j, j))
#> [1] "A" "X"
```

Combining a `subvec` with other types (with `vctrs::vec_c()`,
`dplyr::bind_rows()`, `[<-` or `==`) is decided by `sv_wrap()` for the
furled type. A list wraps other values in a new element, so the result
is still a `subvec` (as in vecvec). Other furled types drop to the
common type of their sub-element values and the other values:

``` r
vctrs::vec_c(sv[1:2], "q")              # tokens don't wrap: a character vector
#> [1] "a" "b" "q"
vctrs::vec_c(unfurl(list(1:2)), 3L)     # lists wrap: a subvec
#> <subvec<list>[3]>
#> [1] 1 2 3
```

Base `c()` dispatches on its first argument only, so `c(sv, "q")`
combines as `vec_c()` does, but `c("q", sv)` treats `sv` as its integer
index. Use `vctrs::vec_c()` when the first argument may not be a
`subvec`.

A `subvec` keeps the furled elements it was given, so `furl()` returns
them. For lists, `sv_normalise()` merges elements of the same type and
drops values no position uses, which makes subvecs of many small
elements faster. A subclass can do this after every operation with an
`sv_canonical()` method:

``` r
l <- unfurl(list(1:2, "a", 3:4))
furl(sv_normalise(l))
#> [[1]]
#> [1] 1 2 3 4
#> 
#> [[2]]
#> [1] "a"
furl(sv_normalise(l[c(1, 5)]))
#> [[1]]
#> [1] 1 4
```

To give a furled type its own arithmetic, maths and summaries, define a
subclass of `class_subvec`, return it from an `unfurl()` method for the
furled class, and write methods for the subclass with `sv_apply_fn()`,
`sv_apply()` and `sv_mapply()`. `sv_mapply()` computes on several
subvecs at once, and tells the function which positions share a furled
object (e.g. to use the covariance of two variates of the same
distribution).
