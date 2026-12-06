test_that("furl() reconstructs the sliced furled vector", {
  toks <- new_tokens(c("ab", "xyz"))
  sv   <- subvec::unfurl(toks)
  out  <- subvec::furl(sv)
  expect_equal(out, toks)
})

test_that("furl() errors on non-contiguous references", {
  toks <- new_tokens(c("ab", "xyz"))
  sv   <- subvec::unfurl(toks)
  # interleave: position 1 (ab[1]), 3 (xyz[1]), 2 (ab[2]) — ab is split
  non_contig <- sv[c(1, 3, 2)]
  expect_error(subvec::furl(non_contig), "contiguous")
})

test_that("furl() on a zero-length subvec returns zero-length furled vector", {
  toks     <- new_tokens(c("ab", "xyz"))
  sv_empty <- subvec::unfurl(toks)[integer(0L)]
  out      <- subvec::furl(sv_empty)
  expect_equal(length(out), 0L)
  expect_s3_class(out, "tokens")
})
