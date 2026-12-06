# --------------------------------------------------------------------------
# [ single-bracket subsetting
# --------------------------------------------------------------------------

test_that("[ subsetting preserves class and compacts objects", {
  toks <- new_tokens(c("ab", "xyz"))
  sv   <- subvec::unfurl(toks)
  sub  <- sv[c(1, 3, 5)]
  expect_true(subvec::is_subvec(sub))
  expect_equal(length(sub), 3L)
  # furl() should give back "a" from "ab" and "xz" from "xyz"
  expect_equal(subvec::furl(sub), new_tokens(c("a", "xz")))
})

test_that("[ supports negative integer subsetting", {
  sv  <- subvec::unfurl(new_tokens(c("ab", "xyz")))
  sub <- sv[-1L]  # drop the first position
  expect_true(subvec::is_subvec(sub))
  expect_equal(length(sub), 4L)
  expect_equal(format(sub), c("ab[2]", "xyz[1]", "xyz[2]", "xyz[3]"))
})

test_that("[ supports logical subsetting", {
  sv   <- subvec::unfurl(new_tokens(c("ab", "xyz")))
  mask <- c(TRUE, FALSE, TRUE, FALSE, TRUE)
  sub  <- sv[mask]
  expect_true(subvec::is_subvec(sub))
  expect_equal(length(sub), 3L)
  # positions 1, 3, 5 → a, x, z
  expect_equal(sv[[1L]], "a")
  expect_equal(sub[[2L]], "x")
  expect_equal(sub[[3L]], "z")
})

# --------------------------------------------------------------------------
# [[ double-bracket extraction
# --------------------------------------------------------------------------

test_that("[[ extracts the correct scalar sub-element", {
  toks <- new_tokens(c("ab", "xyz"))
  sv   <- subvec::unfurl(toks)
  expect_equal(sv[[1L]], "a")
  expect_equal(sv[[3L]], "x")
  expect_equal(sv[[5L]], "z")
})

test_that("[[ errors when given a non-scalar index", {
  sv <- subvec::unfurl(new_tokens(c("ab", "xyz")))
  expect_error(sv[[c(1L, 2L)]], "scalar")
})

test_that("[[ returns NA for an NA index", {
  sv <- subvec::unfurl(new_tokens(c("ab", "xyz")))
  expect_true(is.na(sv[[NA_integer_]]))
})
