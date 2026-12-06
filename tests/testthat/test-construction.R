test_that("class_subvec constructs a prototype", {
  sv <- subvec::class_subvec()
  expect_true(subvec::is_subvec(sv))
  expect_equal(length(sv), 0L)
})

test_that("unfurl() builds a subvec from a tokens vector", {
  toks <- new_tokens(c("ab", "xyz"))
  sv <- subvec::unfurl(toks)
  expect_true(subvec::is_subvec(sv))
  expect_equal(length(sv), 5L)
})
