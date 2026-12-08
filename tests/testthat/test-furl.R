test_that("furl() reconstructs the sliced furled vector", {
  toks <- new_tokens(c("ab", "xyz"))
  sv   <- subvec::unfurl(toks)
  out  <- subvec::furl(sv)
  expect_equal(out, toks)
})

test_that("furl() groups interleaved references by furled element", {
  toks <- new_tokens(c("ab", "xyz"))
  sv   <- subvec::unfurl(toks)
  # ab[1], xyz[1], ab[2]: ab is split by xyz
  expect_equal(subvec::furl(sv[c(1, 3, 2)]), new_tokens(c("ab", "x")))
  expect_equal(subvec::furl(sv[c(3, 1, 4, 2)]), new_tokens(c("xy", "ab")))
})

test_that("furl() of interleaved MVN variates gives one MVN per furled element", {
  sv <- unfurl(c(mvn_2(), mvn_3()))
  out <- furl(sv[c(1, 3, 2, 5)])
  expect_length(out, 2L)
  expect_equal(vctrs::field(out, "mu"), list(c(1, 2), c(10, 30)))
  expect_equal(vctrs::field(out, "sigma")[[1]], mvn_2() |> vctrs::field("sigma") |> _[[1]])
  expect_equal(vctrs::field(out, "sigma")[[2]], diag(c(1, 9)))
})

test_that("furl() reordering within an element permutes sigma", {
  sv <- unfurl(c(mvn_2(), mvn_3()))
  out <- furl(sv[c(2, 1, 3)])
  expect_equal(vctrs::field(out, "mu"), list(c(2, 1), 10))
  expect_equal(vctrs::field(out, "sigma")[[1]], matrix(c(4, .5, .5, 1), 2))
})

test_that("furl() errors when a sub-element is repeated", {
  sv <- unfurl(mvn_2())
  expect_error(furl(vctrs::vec_rep(sv, 2)), "more than once")
  expect_error(furl(sv[c(1, 1)]), "more than once")
  # the same sub-element of different furled elements isn't a repeat
  expect_no_error(furl(c(sv, sv)))
  # removing repeats makes it furlable
  expect_equal(furl(vctrs::vec_unique(vctrs::vec_rep(sv, 2))), mvn_2())
})

test_that("furl() errors on missing positions", {
  sv <- unfurl(new_tokens("ab"))
  expect_error(furl(sv[c(1, NA)]), "missing")
})

test_that("furl() on a zero-length subvec returns zero-length furled vector", {
  toks     <- new_tokens(c("ab", "xyz"))
  sv_empty <- subvec::unfurl(toks)[integer(0L)]
  out      <- subvec::furl(sv_empty)
  expect_equal(length(out), 0L)
  expect_true(S7::S7_inherits(out, class_tokens))
})

test_that("furl() passes positions in order, with NA, to sv_subslice()", {
  seen <- NULL
  class_spy <- S7::new_S3_class("spy_list")
  method(sv_subslice, class_spy) <- function(x, i, j, ...) {
    seen <<- list(i = i, j = j)
    "sliced"
  }
  sv <- unfurl(structure(list(1:2, 3:5), class = c("spy_list", "list")))
  expect_equal(furl(sv[c(4, NA, 1, 4)]), "sliced")
  expect_equal(seen, list(i = c(2L, NA, 1L, 2L), j = c(2L, NA, 1L, 2L)))
})

test_that("each sv_subslice() method decides repeats and NA", {
  # Lists keep repeats, and error on NA
  sv <- unfurl(list(1:3, letters[1:2]))
  expect_equal(furl(sv[c(2, 2, 4)]), list(c(2L, 2L), "a"))
  expect_equal(furl(rep(sv[1:2], 2)), list(c(1:2, 1:2)))
  expect_error(furl(sv[c(1, NA)]), "missing")
  # Tokens keep repeats
  toks <- unfurl(new_tokens(c("ab", "xyz")))
  expect_equal(furl(toks[c(1, 1, 3)]), new_tokens(c("aa", "x")))
  # Wordbags drop NA
  bag <- unfurl(new_wordbag(c("ab", "xyz")))
  expect_equal(furl(bag[c(NA, 3, 1, NA)]), new_wordbag(c("x", "a")))
})

test_that("furl() of a subvec with no furled vector", {
  sv <- vctrs::vec_init(class_subvec(), 2)
  expect_null(furl(sv[0]))
  expect_error(furl(sv), "missing")
})

test_that("sv_subslice_groups() groups by first appearance with checks", {
  g <- sv_subslice_groups(c(2L, 1L, 2L), c(1L, 3L, 2L))
  expect_equal(g, list(i = c(2L, 1L), j = list(c(1L, 2L), 3L)))
  expect_equal(
    sv_subslice_groups(integer(), integer()),
    list(i = integer(), j = list())
  )
  expect_error(sv_subslice_groups(c(1L, NA), c(1L, NA)), "missing")
  expect_equal(
    sv_subslice_groups(c(1L, NA, 1L), c(2L, NA, 1L), na = "drop"),
    list(i = 1L, j = list(2:1))
  )
  expect_error(sv_subslice_groups(c(1L, 1L), c(2L, 2L)), "more than once")
  expect_equal(
    sv_subslice_groups(c(1L, 1L), c(2L, 2L), repeats = "allow"),
    list(i = 1L, j = list(c(2L, 2L)))
  )
  expect_error(sv_subslice_groups(1L, 1L, na = "keep"), "must be one of")
  expect_error(sv_subslice_groups(1L, 1:2), "same length")
})
