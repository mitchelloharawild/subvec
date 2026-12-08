# --------------------------------------------------------------------------
# [ compaction
# --------------------------------------------------------------------------

test_that("[ drops furled elements no longer referenced", {
  sv <- subvec::unfurl(new_tokens(c("ab", "xyz", "pq")))
  sub <- sv[c(1, 6)]
  expect_equal(sub@x, new_tokens(c("ab", "pq")))
  expect_equal(format(sub), c("ab[1]", "pq[1]"))
  expect_equal(subvec:::sv_index_bare(sub), c(1L, 3L))
  expect_equal(subvec:::sv_breaks(sub), c(0L, 2L, 4L))
})

test_that("[ keeps whole elements and missing indices", {
  sv <- subvec::unfurl(new_tokens(c("ab", "xyz")))
  sub <- sv[c(NA, 4)]
  expect_equal(sub@x, new_tokens("xyz"))
  expect_equal(subvec:::sv_index_bare(sub), c(NA, 2L))
  expect_equal(sub[[2L]], "y")
})

test_that("[ keeps the furled type when nothing is referenced", {
  sv <- subvec::unfurl(new_tokens(c("ab", "xyz")))
  sub <- sv[0]
  expect_equal(sub@x, new_tokens(character()))
  expect_equal(length(sub), 0L)
})

test_that("[ compacts furled MVNs", {
  sv <- c(subvec::unfurl(mvn_2()), subvec::unfurl(mvn_3()))
  sub <- sv[4:5]
  expect_equal(vctrs::vec_size(sub@x), 1L)
  expect_equal(format(sub), c("MVN[3][2]", "MVN[3][3]"))
})

test_that("vec_slice() also drops furled elements no longer referenced", {
  sv <- subvec::unfurl(new_tokens(c("ab", "xyz")))
  sub <- vctrs::vec_slice(sv, 3:4)
  expect_equal(sub@x, new_tokens("xyz"))
  expect_equal(format(sub), c("xyz[1]", "xyz[2]"))
})

# --------------------------------------------------------------------------
# length<-
# --------------------------------------------------------------------------

test_that("length<- shortens and extends with NA", {
  sv <- subvec::unfurl(new_tokens(c("ab", "xyz")))
  short <- sv
  length(short) <- 2L
  expect_equal(format(short), c("ab[1]", "ab[2]"))
  expect_equal(short@x, new_tokens("ab"))

  long <- sv[1:2]
  length(long) <- 4L
  expect_equal(length(long), 4L)
  expect_equal(is.na(long), c(FALSE, FALSE, TRUE, TRUE))
})

# --------------------------------------------------------------------------
# [<- and [[<-
# --------------------------------------------------------------------------

test_that("[<- assigns subvec values", {
  sv <- subvec::unfurl(new_tokens(c("ab", "xyz")))
  sv[3:5] <- subvec::unfurl(new_tokens("pqr"))
  expect_equal(format(sv), c("ab[1]", "ab[2]", "pqr[1]", "pqr[2]", "pqr[3]"))
  # "xyz" is no longer referenced
  expect_equal(sv@x, new_tokens(c("ab", "pqr")))
})

test_that("[<- recycles a single value", {
  sv <- subvec::unfurl(new_tokens(c("ab", "xyz")))
  sv[3:5] <- subvec::unfurl(new_tokens("Q"))
  expect_equal(format(sv), c("ab[1]", "ab[2]", "Q", "Q", "Q"))
  expect_equal(sv@x, new_tokens(c("ab", "Q")))
})

test_that("[<- past the end extends with NA", {
  sv <- subvec::unfurl(new_tokens("ab"))
  sv[4] <- subvec::unfurl(new_tokens("Q"))
  expect_equal(length(sv), 4L)
  expect_equal(is.na(sv), c(FALSE, FALSE, TRUE, FALSE))
  expect_equal(sv[[4L]], "Q")
})

test_that("[<- assigns missing values", {
  sv <- subvec::unfurl(new_tokens(c("ab", "xyz")))
  sv[c(1, 2)] <- NA
  expect_equal(is.na(sv), c(TRUE, TRUE, FALSE, FALSE, FALSE))
  expect_equal(sv@x, new_tokens("xyz"))
})

test_that("[<- into an empty subvec", {
  sv <- subvec::class_subvec()
  sv[2] <- subvec::unfurl(new_tokens("ab"))[2]
  expect_equal(format(sv), c(NA, "ab[2]"))
  expect_equal(sv@x, new_tokens("ab"))
})

test_that("[<- keeps the joint structure of furled MVNs", {
  sv <- subvec::unfurl(mvn_2())
  sv[3:5] <- subvec::unfurl(mvn_3())
  expect_equal(subvec::furl(sv[3:5]), mvn_3())
  expect_equal(subvec::furl(sv[1:2]), mvn_2())
})

test_that("[<- errors for values that aren't subvecs", {
  sv <- subvec::unfurl(new_tokens("ab"))
  expect_error(sv[1] <- "a", "Can't assign")
  expect_error(sv[1:2] <- subvec::unfurl(new_tokens("abc")), class = "vctrs_error_incompatible_size")
})

test_that("[[<- assigns a single subvec value", {
  sv <- subvec::unfurl(new_tokens(c("ab", "xyz")))
  sv[[1]] <- subvec::unfurl(new_tokens("Z"))
  expect_equal(sv[[1L]], "Z")
  expect_equal(sv[[2L]], "b")
  expect_error(sv[[1:2]] <- subvec::unfurl(new_tokens("Z")), "more than one")
})

# --------------------------------------------------------------------------
# Missing values, coercion and repetition
# --------------------------------------------------------------------------

test_that("is.na() and anyNA() check the index", {
  sv <- subvec::class_subvec(new_tokens("ab"), i = c(1L, NA, 2L))
  expect_equal(is.na(sv), c(FALSE, TRUE, FALSE))
  expect_true(anyNA(sv))
  expect_false(anyNA(sv[c(1, 3)]))
})

test_that("as.character() formats", {
  sv <- subvec::class_subvec(new_tokens(c("ab", "xyz")), i = c(1L, NA, 5L))
  expect_identical(as.character(sv), c("ab[1]", NA, "xyz[3]"))
})

test_that("rep() repeats positions sharing the furled vector", {
  sv <- subvec::unfurl(new_tokens(c("ab", "xyz")))
  r <- rep(sv[1:2], 3)
  expect_equal(length(r), 6L)
  expect_identical(r@x, new_tokens("ab"))
  expect_equal(format(r), rep(c("ab[1]", "ab[2]"), 3))
  expect_equal(format(rep(sv[1:2], each = 2)), c("ab[1]", "ab[1]", "ab[2]", "ab[2]"))
})

# --------------------------------------------------------------------------
# Arithmetic, maths and summaries
# --------------------------------------------------------------------------

test_that("arithmetic errors rather than acting on the index", {
  sv <- subvec::unfurl(mvn_2())
  expect_error(sv + 1, "sv_apply")
  expect_error(1 + sv, "sv_apply")
  expect_error(-sv, "sv_apply")
  expect_error(sv < sv, "sv_apply")
  expect_error(sv * sv, "mock_mvn")
})

test_that("maths and summaries error", {
  sv <- subvec::unfurl(mvn_2())
  expect_error(exp(sv), "sv_apply")
  expect_error(cumsum(sv), "sv_apply")
  expect_error(sum(sv), "sum")
  expect_error(max(sv), "max")
  expect_error(range(sv), "range")
  expect_error(mean(sv), "mean")
  expect_error(stats::median(sv), "median")
  expect_error(sv + unfurl(list(1, 2)), "mock_mvn")
  expect_error(unfurl(list(1, 2)) + sv, "mock_mvn")
  expect_error(sum(sv, 1), "subclass")
})

test_that("maths and arithmetic on list subvecs apply per element and re-wrap", {
  sv <- unfurl(list(1:3, c(10, 20)))
  for (out in list(sv + 1, 1 + sv, sv * sv, -sv, exp(sv), round(sv / 3, 1))) {
    expect_true(is_subvec(out))
    expect_length(out, 5L)
  }
  expect_equal(subvalues(sv + 1), c(2, 3, 4, 11, 21))
  expect_equal(subvalues(1 - sv), c(0, -1, -2, -9, -19))
  expect_equal(subvalues(-sv), -c(1, 2, 3, 10, 20))
  expect_equal(subvalues(exp(sv)), exp(c(1, 2, 3, 10, 20)))
  expect_equal(subvalues(round(sv / 3, 1)), round(c(1, 2, 3, 10, 20) / 3, 1))
  # Scalar operations keep the index (and the elements)
  expect_identical(sv_index(sv * 2), sv_index(sv))

  # Binary operations on positions
  expect_equal(subvalues(sv * sv), c(1, 4, 9, 100, 400))
  expect_equal(subvalues(sv[c(1, 4)] + sv[c(5, 2)]), c(21, 12))
  expect_equal(subvalues(sv + 1:5), c(2, 4, 6, 14, 25))
  expect_equal(is.na(sv[c(1, NA)] + sv[c(NA, 2)]), c(TRUE, TRUE))
  expect_equal(sv < 5, c(TRUE, TRUE, TRUE, FALSE, FALSE))
  expect_equal(sv[c(5, 1)] >= sv[c(4, 1)], c(TRUE, TRUE))
  expect_error(cumsum(sv), "subvalues")
})

test_that("summaries of list subvecs act on subvalues()", {
  sv <- unfurl(list(1:3, c(10, 20)))
  expect_equal(sum(sv), 36)
  expect_equal(sum(sv, 4), 40)
  expect_equal(range(sv[c(2, NA, 4)], na.rm = TRUE), c(2, 10))
  expect_equal(mean(sv), 7.2)
  expect_equal(stats::median(sv), 3)
  expect_equal(stats::median(sv[c(1, NA)], na.rm = TRUE), 1)
})

test_that("list subvecs compute as vecvec does", {
  skip_if_not_installed("vecvec")
  vals <- list(1:3, c(10, 20))
  sv <- unfurl(vals)
  vv <- vecvec::vecvec(!!!vals)
  same <- function(s, v) expect_equal(subvalues(s), vecvec::unvecvec(v))
  same(sv + 1, vv + 1)
  same(sv * sv, vv * vv)
  same(exp(sv), exp(vv))
  same(-sv, -vv)
  expect_equal(sv > 2, vv > 2)
  expect_equal(sum(sv), sum(vv))
  expect_equal(mean(sv), mean(vv))
})

test_that("== and != compare positions with vctrs", {
  sv <- subvec::unfurl(new_tokens(c("ab", "ba")))
  expect_equal(sv == sv, rep(TRUE, 4))
  # Sub-elements with equal values in different furled elements are different
  expect_equal(sv[1:2] == sv[c(4, 3)], c(FALSE, FALSE))
  expect_equal(sv[1:2] == unfurl(new_tokens("ab")), c(TRUE, TRUE))
  expect_equal(sv[1:2] != sv[3:4], c(TRUE, TRUE))
  expect_equal(sv[c(1, NA)] == sv[c(1, 1)], c(TRUE, NA))
  expect_error(sv == 1, class = "vctrs_error_incompatible_type")
})
