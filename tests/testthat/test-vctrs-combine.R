# Proxy/restore, prototypes, casting and combining

test_that("vec_init() gives an all-missing subvec of the furled type", {
  sv <- unfurl(c(mvn_2(), mvn_3()))
  init <- vctrs::vec_init(sv, 3)
  expect_true(is_subvec(init))
  expect_equal(is.na(init), rep(TRUE, 3))
  expect_s3_class(init@x, "mock_mvn")
  expect_length(init@x, 0L)
  expect_equal(format(init), rep(NA_character_, 3))
})

test_that("vec_c() combines subvecs over different furled vectors and NA rows", {
  a <- unfurl(mvn_2())
  b <- unfurl(mvn_3())
  out <- vctrs::vec_c(a, vctrs::vec_init(a, 1), b[2:3], NA)
  expect_length(out, 6L)
  expect_equal(is.na(out), c(FALSE, FALSE, TRUE, FALSE, FALSE, TRUE))
  expect_equal(format(out)[c(1, 2, 4, 5)], c("MVN[2][1]", "MVN[2][2]", "MVN[3][2]", "MVN[3][3]"))
  expect_equal(furl(out[4:5]), furl(b[2:3]))
  expect_equal(subvec:::sv_breaks(out), c(0L, 2L, 5L))
})

test_that("vec_c() keeps the identity of positions", {
  a <- unfurl(mvn_2())
  out <- vctrs::vec_c(a, unfurl(mvn_3()), a)
  expect_equal(vctrs::vec_equal(out[6:7], a), c(TRUE, TRUE))
  expect_length(unique(out), 5L)
})

test_that("restoring and combining compute widths once per furled vector", {
  calls <- 0L
  counted <- S7::new_class("counted_tokens", parent = class_tokens)
  method(sv_widths, counted) <- function(x, ...) {
    calls <<- calls + 1L
    nchar(S7::S7_data(x))
  }
  method(`[`, counted) <- function(x, i, ...) counted(S7::S7_data(x)[i])
  method(c, counted) <- function(..., recursive = FALSE) {
    counted(do.call(base::c, lapply(list(...), S7::S7_data)))
  }
  a <- unfurl(counted(c("ab", "xyz")))
  b <- unfurl(counted("pq"))
  calls <- 0L
  out <- vctrs::vec_c(a, b)
  expect_equal(calls, 2L)
  calls <- 0L
  out <- vctrs::vec_slice(out, c(5, 1, NA))
  expect_equal(calls, 1L)
  calls <- 0L
  out2 <- c(a, b)
  expect_equal(calls, 2L)
  # Slicing a subvec of one furled vector repeated many times (as in a data
  # frame) computes its widths once.
  calls <- 0L
  vctrs::vec_c(a, a, a)
  expect_equal(calls, 1L)
  expect_equal(format(out), c("xyz[3]", "ab[1]", NA))
  expect_equal(format(out2)[6:7], c("pq[1]", "pq[2]"))
})

test_that("the prototype holds the prototype of the furled vector", {
  sv <- unfurl(c(mvn_2(), mvn_3()))
  pt <- vctrs::vec_ptype(sv)
  expect_length(pt, 0L)
  expect_s3_class(pt@x, "mock_mvn")
  expect_length(pt@x, 0L)
  expect_equal(vctrs::vec_ptype_abbr(pt), "sv<mvn>")

  pt2 <- vctrs::vec_ptype2(sv, unfurl(mvn_3()))
  expect_s3_class(pt2@x, "mock_mvn")
  expect_length(pt2@x, 0L)

  # A subvec with no furled vector is compatible with any
  none <- class_subvec(NULL, i = NA_integer_)
  expect_s3_class(vctrs::vec_ptype2(none, sv)@x, "mock_mvn")
  expect_null(vctrs::vec_ptype2(none, none)@x)
})

test_that("subvecs of incompatible furled types don't combine", {
  m <- unfurl(mvn_2())
  t <- unfurl(new_tokens("ab"))
  expect_error(vctrs::vec_ptype2(m, t), class = "vctrs_error_incompatible_type")
  expect_error(vctrs::vec_ptype2(m, t), "furled vectors")
  expect_error(vctrs::vec_c(m, t), class = "vctrs_error_incompatible_type")
  expect_error(c(m, t), class = "vctrs_error_incompatible_type")
  expect_error(m[1] <- t[1], class = "vctrs_error_incompatible_type")
  expect_error(vctrs::vec_cast(t, m), class = "vctrs_error_incompatible_type")
})

test_that("furled vectors are cast to their common type", {
  a <- unfurl(list(1:2))
  b <- unfurl(list(c(1.5, 2.5)))
  expect_equal(c(a, b)[[3L]], 1.5)
  # vec_c() of lists keeps the elements
  out <- vctrs::vec_c(a, b)
  expect_equal(out@x, list(1:2, c(1.5, 2.5)))
  expect_equal(vctrs::vec_equal(out, c(a, b)), rep(TRUE, 4))
})

test_that("types without vctrs methods need their own registration", {
  # sv_register() covers the types vctrs exports methods for (see test-cast.R)
  sv <- unfurl(mvn_2())
  expect_error(vctrs::vec_cast(sv, mock_norm()), class = "vctrs_error_incompatible_type")
  expect_error(vctrs::vec_cast(mock_norm(1, 1), sv), class = "vctrs_error_incompatible_type")
  expect_error(vctrs::vec_c(sv, mock_norm(1, 1)), class = "vctrs_error_incompatible_type")
})

test_that("subvalues() materialises the sub-elements explicitly", {
  sv <- class_subvec(c(mvn_2(), mvn_3()), i = c(2L, NA, 5L))
  v <- subvalues(sv)
  expect_s3_class(v, "mock_norm")
  expect_equal(vctrs::field(v, "mu"), c(2, NA, 30))
  expect_equal(subvalues(unfurl(new_tokens("ab"))), c("a", "b"))
  expect_equal(subvalues(unfurl(list(1:2)), ptype = double()), c(1, 2))
  expect_equal(subvalues(class_subvec(NULL, i = NA_integer_)), NA)
  expect_error(subvalues(1), "subvec")
})
