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
