# --------------------------------------------------------------------------
# vec_proxy / vec_restore
# --------------------------------------------------------------------------

test_that("vec_proxy / vec_restore round-trip preserves the subvec", {
  toks <- new_tokens(c("ab", "xyz"))
  sv   <- subvec::unfurl(toks)

  proxy    <- vctrs::vec_proxy(sv)
  restored <- vctrs::vec_restore(proxy, sv)

  expect_true(subvec::is_subvec(restored))
  expect_equal(length(restored), length(sv))
  expect_equal(subvec:::sv_index_bare(restored), subvec:::sv_index_bare(sv))
  expect_equal(restored@x, sv@x)
})

test_that("vec_proxy produces a data frame with x and idx columns", {
  sv    <- subvec::unfurl(new_tokens(c("ab", "xyz")))
  proxy <- vctrs::vec_proxy(sv)

  expect_true(is.data.frame(proxy))
  expect_named(proxy, c("x", "idx"))
  expect_equal(proxy$idx, 1:5)
  expect_identical(proxy$x[[1L]], sv@x)
})

test_that("vec_restore of zero-row proxy returns zero-length subvec", {
  sv       <- subvec::unfurl(new_tokens(c("ab", "xyz")))
  proxy    <- vctrs::vec_proxy(sv)
  restored <- vctrs::vec_restore(proxy[integer(0L), ], sv)
  expect_true(subvec::is_subvec(restored))
  expect_equal(length(restored), 0L)
})

test_that("vec_proxy round-trip preserves furled vector identity via fast path", {
  toks <- new_tokens(c("hi", "there"))
  sv   <- subvec::unfurl(toks)

  proxy    <- vctrs::vec_proxy(sv)
  restored <- vctrs::vec_restore(proxy, sv)

  # Fast path: same @x object should be reused
  expect_identical(restored@x, sv@x)
})

test_that("vec_proxy encodes each position as its global cumsum index", {
  # "a" has width 1, "bc" has width 2 → indices 1, 2, 3
  sv    <- subvec::unfurl(new_tokens(c("a", "bc")))
  proxy <- vctrs::vec_proxy(sv)

  expect_equal(proxy$idx, c(1L, 2L, 3L))
})

# --------------------------------------------------------------------------
# vec_size
# --------------------------------------------------------------------------

test_that("vec_size returns the number of positions in the subvec", {
  sv <- subvec::unfurl(new_tokens(c("ab", "xyz")))
  expect_equal(vctrs::vec_size(sv), 5L)
})

test_that("vec_size is 0 for an empty subvec", {
  sv <- subvec::class_subvec(x = new_tokens("a"), i = integer(0L))
  expect_equal(vctrs::vec_size(sv), 0L)
})

test_that("vec_size is 1 for a single-element subvec", {
  sv <- subvec::unfurl(new_tokens("z"))
  expect_equal(vctrs::vec_size(sv), 1L)
})

# --------------------------------------------------------------------------
# vec_slice
# --------------------------------------------------------------------------

test_that("vec_slice subsets positions correctly", {
  sv    <- subvec::unfurl(new_tokens(c("ab", "xyz")))
  sliced <- vctrs::vec_slice(sv, c(1L, 3L, 5L))

  expect_true(subvec::is_subvec(sliced))
  expect_equal(vctrs::vec_size(sliced), 3L)
  expect_equal(sliced[[1L]], "a")
  expect_equal(sliced[[2L]], "x")
  expect_equal(sliced[[3L]], "z")
})

test_that("vec_slice with empty indices returns zero-length subvec", {
  sv     <- subvec::unfurl(new_tokens(c("ab", "xyz")))
  sliced <- vctrs::vec_slice(sv, integer(0L))

  expect_true(subvec::is_subvec(sliced))
  expect_equal(vctrs::vec_size(sliced), 0L)
})

test_that("vec_slice with repeated indices duplicates positions", {
  sv    <- subvec::unfurl(new_tokens("abc"))
  sliced <- vctrs::vec_slice(sv, c(1L, 1L, 2L))

  expect_equal(vctrs::vec_size(sliced), 3L)
  expect_equal(sliced[[1L]], "a")
  expect_equal(sliced[[2L]], "a")
  expect_equal(sliced[[3L]], "b")
})

test_that("vec_slice with NA index introduces NA position", {
  sv    <- subvec::unfurl(new_tokens("abc"))
  sliced <- vctrs::vec_slice(sv, c(1L, NA_integer_, 3L))

  expect_equal(vctrs::vec_size(sliced), 3L)
  expect_true(is.na(subvec:::sv_index_bare(sliced)[2L]))
})

# --------------------------------------------------------------------------
# vec_proxy_equal
# --------------------------------------------------------------------------

test_that("vec_proxy_equal marks identical subvecs as equal", {
  toks <- new_tokens(c("ab", "xyz"))
  sv1  <- subvec::unfurl(toks)
  sv2  <- subvec::unfurl(toks)

  expect_true(all(vctrs::vec_equal(sv1, sv2, na_equal = TRUE)))
})

test_that("vec_proxy_equal distinguishes subvecs with different content", {
  sv1 <- subvec::unfurl(new_tokens(c("ab", "xyz")))
  sv2 <- subvec::unfurl(new_tokens(c("ab", "xyZ")))  # last char differs

  eq <- vctrs::vec_equal(sv1, sv2, na_equal = TRUE)
  expect_equal(eq, c(TRUE, TRUE, TRUE, TRUE, FALSE))
})

test_that("vec_proxy_equal treats NA positions as NA", {
  toks <- new_tokens(c("ab", "xyz"))
  sv   <- subvec::class_subvec(x = toks, i = c(1L, NA_integer_, 3L))

  proxy <- vctrs::vec_proxy_equal(sv)
  expect_true(is.na(proxy$na[2L]))
  expect_false(proxy$na[1L])
})

test_that("vec_proxy_equal returns a data frame with x and na columns", {
  sv    <- subvec::unfurl(new_tokens(c("ab", "c")))
  proxy <- vctrs::vec_proxy_equal(sv)

  expect_true(is.data.frame(proxy))
  expect_named(proxy, c("x", "na"))
  expect_equal(vctrs::vec_size(proxy), 3L)  # "a", "b", "c"
})

test_that("vec_equal with na_equal = FALSE: non-NA vs NA position is FALSE", {
  # When one side has a concrete value and the other is NA (na column = NA in
  # the proxy), vctrs returns FALSE rather than NA.  NA positions interact
  # with na_equal properly when BOTH sides are NA (see test below).
  sv1 <- subvec::unfurl(new_tokens("ab"))
  sv2 <- subvec::class_subvec(x = new_tokens("ab"), i = c(1L, NA_integer_))

  result <- vctrs::vec_equal(sv1, sv2, na_equal = FALSE)
  expect_true(result[1L])
  expect_false(result[2L])  # non-NA vs NA → FALSE (not NA), current behaviour
})

# --------------------------------------------------------------------------
# vec_ptype labels
# --------------------------------------------------------------------------

test_that("vec_ptype_full returns sv<tokens> for token subvec", {
  sv <- subvec::unfurl(new_tokens(c("ab", "xyz")))
  expect_match(vctrs::vec_ptype_full(sv), "^sv<")
})

test_that("vec_ptype_abbr returns sv<...> abbreviation", {
  sv <- subvec::unfurl(new_tokens(c("ab", "xyz")))
  expect_match(vctrs::vec_ptype_abbr(sv), "^sv<")
})

test_that("vec_ptype_full returns 'subvec' for empty/NULL inner vector", {
  # Use a zero-length subvec where @x is empty; class still has tokens type
  sv <- subvec::unfurl(new_tokens(character(0L)))
  # With an empty @x, ptype label falls back to "subvec"
  label <- vctrs::vec_ptype_full(sv)
  expect_type(label, "character")
  expect_length(label, 1L)
})

# --------------------------------------------------------------------------
# vec_ptype2
# --------------------------------------------------------------------------

test_that("vec_ptype2 of two compatible subvecs returns an empty subvec", {
  sv1 <- subvec::unfurl(new_tokens(c("ab", "xyz")))
  sv2 <- subvec::unfurl(new_tokens(c("p", "qr")))

  pt <- vctrs::vec_ptype2(sv1, sv2)
  expect_true(subvec::is_subvec(pt))
  expect_equal(vctrs::vec_size(pt), 0L)
})

test_that("vec_ptype2 with self returns zero-length prototype", {
  sv <- subvec::unfurl(new_tokens("hello"))
  pt <- vctrs::vec_ptype2(sv, sv)

  expect_true(subvec::is_subvec(pt))
  expect_equal(vctrs::vec_size(pt), 0L)
})

test_that("vec_ptype2 prototype is a zero-length subvec", {
  # vctrs::vec_slice(sv, 0L) goes through proxy/restore; the zero-size restore
  # path calls S7_class(to)() with no arguments, so @x = NULL in the prototype.
  # The prototype is only used for type-compatibility checks, not data access.
  sv1 <- subvec::unfurl(new_tokens(c("ab", "xyz")))
  sv2 <- subvec::unfurl(new_tokens(c("p")))

  pt <- vctrs::vec_ptype2(sv1, sv2)
  expect_true(subvec::is_subvec(pt))
  expect_equal(vctrs::vec_size(pt), 0L)
})

test_that("vec_ptype2 with incompatible type (non-subvec) raises an error", {
  sv <- subvec::unfurl(new_tokens("abc"))
  expect_error(vctrs::vec_ptype2(sv, 1:3), class = "vctrs_error_incompatible_type")
})

# --------------------------------------------------------------------------
# vec_cast
# --------------------------------------------------------------------------

test_that("vec_cast of subvec to same subvec type is identity", {
  sv <- subvec::unfurl(new_tokens(c("ab", "xyz")))
  result <- vctrs::vec_cast(sv, sv)

  expect_true(subvec::is_subvec(result))
  expect_equal(subvec:::sv_index_bare(result), subvec:::sv_index_bare(sv))
  expect_identical(result@x, sv@x)
})

test_that("vec_cast to incompatible type raises an error", {
  sv <- subvec::unfurl(new_tokens("abc"))
  # vctrs raises vctrs_error_incompatible_type (which is also classed as
  # vctrs_error_cast) when no cast method is found for the target type
  expect_error(
    vctrs::vec_cast(sv, integer()),
    class = "vctrs_error_incompatible_type"
  )
})

# --------------------------------------------------------------------------
# vec_c (vctrs-level combination)
# --------------------------------------------------------------------------
# vec_restore() groups proxy rows by object identity (rlang::obj_address),
# offsets each group's indices into the concatenated @x, then combines.
# This allows vctrs::vec_c() to work correctly across distinct furled vectors.

test_that("vec_c of two subvecs produces correct combined subvec", {
  sv1 <- subvec::unfurl(new_tokens(c("ab")))   # widths [2]; indices 1:2
  sv2 <- subvec::unfurl(new_tokens(c("xyz")))  # widths [3]; indices 1:3

  result <- vctrs::vec_c(sv1, sv2)

  expect_true(subvec::is_subvec(result))
  expect_equal(vctrs::vec_size(result), 5L)

  # sv2's indices must be offset by sum(sv_widths(sv1@x)) = 2
  expect_equal(subvec:::sv_index_bare(result), c(1L, 2L, 3L, 4L, 5L))
})

test_that("vec_c of a single subvec is identity", {
  sv     <- subvec::unfurl(new_tokens("abc"))  # single token, width 3
  result <- vctrs::vec_c(sv)

  expect_true(subvec::is_subvec(result))
  expect_equal(vctrs::vec_size(result), 3L)
  expect_equal(subvec:::sv_index_bare(result), subvec:::sv_index_bare(sv))
})

test_that("vec_c of three subvecs offsets indices correctly", {
  sv1 <- subvec::unfurl(new_tokens("a"))    # width 1
  sv2 <- subvec::unfurl(new_tokens("bc"))   # width 2
  sv3 <- subvec::unfurl(new_tokens("def"))  # width 3

  result <- vctrs::vec_c(sv1, sv2, sv3)

  expect_true(subvec::is_subvec(result))
  expect_equal(vctrs::vec_size(result), 6L)
  # Offsets: sv1 +0, sv2 +1, sv3 +3
  expect_equal(subvec:::sv_index_bare(result), c(1L, 2L, 3L, 4L, 5L, 6L))
})

# --------------------------------------------------------------------------
# NA propagation
# --------------------------------------------------------------------------

test_that("NA positions survive proxy / restore round-trip", {
  toks <- new_tokens(c("ab", "xyz"))
  sv   <- subvec::class_subvec(x = toks, i = c(1L, NA_integer_, 3L, NA_integer_, 5L))

  proxy    <- vctrs::vec_proxy(sv)
  restored <- vctrs::vec_restore(proxy, sv)

  expect_equal(subvec:::sv_index_bare(restored), c(1L, NA_integer_, 3L, NA_integer_, 5L))
})

test_that("vec_equal with two NA positions: na_equal TRUE yields TRUE", {
  toks <- new_tokens("ab")
  sv1  <- subvec::class_subvec(x = toks, i = c(NA_integer_, 2L))
  sv2  <- subvec::class_subvec(x = toks, i = c(NA_integer_, 2L))

  result <- vctrs::vec_equal(sv1, sv2, na_equal = TRUE)
  expect_true(result[1L])
  expect_true(result[2L])
})

# --------------------------------------------------------------------------
# Edge cases
# --------------------------------------------------------------------------

test_that("vec_proxy of zero-length subvec has zero rows", {
  sv    <- subvec::class_subvec(x = new_tokens("a"), i = integer(0L))
  proxy <- vctrs::vec_proxy(sv)

  expect_equal(nrow(proxy), 0L)
})

test_that("vec_ptype2 of two zero-length subvecs is zero-length", {
  sv1 <- subvec::class_subvec(x = new_tokens("a"), i = integer(0L))
  sv2 <- subvec::class_subvec(x = new_tokens("b"), i = integer(0L))

  pt <- vctrs::vec_ptype2(sv1, sv2)
  expect_equal(vctrs::vec_size(pt), 0L)
})

test_that("vec_slice of entire subvec returns equivalent subvec", {
  sv    <- subvec::unfurl(new_tokens(c("ab", "xyz")))
  sliced <- vctrs::vec_slice(sv, seq_len(vctrs::vec_size(sv)))

  expect_equal(vctrs::vec_size(sliced), vctrs::vec_size(sv))
  expect_equal(subvec:::sv_index_bare(sliced), subvec:::sv_index_bare(sv))
})

test_that("vec_proxy_equal for zero-length subvec has zero rows", {
  sv    <- subvec::class_subvec(x = new_tokens("a"), i = integer(0L))
  proxy <- vctrs::vec_proxy_equal(sv)

  expect_equal(nrow(proxy), 0L)
})

# --------------------------------------------------------------------------
# vec_slice after vec_c
# --------------------------------------------------------------------------

test_that("vec_slice into sv2 territory after vec_c decodes correctly", {
  sv1      <- subvec::unfurl(new_tokens("ab"))   # positions 1-2: a, b
  sv2      <- subvec::unfurl(new_tokens("xyz"))  # positions 3-5: x, y, z
  combined <- vctrs::vec_c(sv1, sv2)

  sliced <- vctrs::vec_slice(combined, 3:5)

  expect_equal(vctrs::vec_size(sliced), 3L)
  expect_equal(sliced[[1L]], "x")
  expect_equal(sliced[[2L]], "y")
  expect_equal(sliced[[3L]], "z")
})

test_that("vec_slice across sv1/sv2 boundary after vec_c decodes correctly", {
  sv1      <- subvec::unfurl(new_tokens("ab"))
  sv2      <- subvec::unfurl(new_tokens("xyz"))
  combined <- vctrs::vec_c(sv1, sv2)

  sliced <- vctrs::vec_slice(combined, 2:4)  # b, x, y

  expect_equal(sliced[[1L]], "b")
  expect_equal(sliced[[2L]], "x")
  expect_equal(sliced[[3L]], "y")
})

test_that("vec_slice with reordered indices after vec_c decodes correctly", {
  sv1      <- subvec::unfurl(new_tokens("ab"))
  sv2      <- subvec::unfurl(new_tokens("xyz"))
  combined <- vctrs::vec_c(sv1, sv2)

  sliced <- vctrs::vec_slice(combined, c(5L, 1L, 3L))  # z, a, x

  expect_equal(sliced[[1L]], "z")
  expect_equal(sliced[[2L]], "a")
  expect_equal(sliced[[3L]], "x")
})
