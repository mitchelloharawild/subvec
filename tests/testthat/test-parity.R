# Subvecs of lists behave as the vecvec package does (D13): maths, summaries,
# statistics, predicates, coercion, diff() and all.equal(). Compared with
# vecvec where it is installed, and with base R on the values otherwise.

vals <- list(c(1, NA, Inf), c(-2, NaN, 5, 2.5))
flat <- c(1, NA, Inf, -2, NaN, 5, 2.5)
sv_vals <- function() unfurl(vals)[c(1:7, 6, 1)]
flat_rep <- flat[c(1:7, 6, 1)]
vv_vals <- function() {
  vv <- vecvec::vecvec(vals[[1]], vals[[2]])
  vv[c(1:7, 6, 1)]
}
num <- list(c(2, 4, 4), c(4, 5, 5, 7, 9))
sv_num <- function() unfurl(num)
vv_num <- function() vecvec::vecvec(num[[1]], num[[2]])

expect_parity <- function(f, sv, vv, base) {
  expect_equal(f(sv), f(base))
  if (requireNamespace("vecvec", quietly = TRUE)) {
    expect_equal(f(sv), f(vv()))
  }
}

test_that("predicates match base R and vecvec", {
  for (f in list(is.finite, is.infinite, is.nan, is.na, anyNA)) {
    expect_parity(f, sv_vals(), vv_vals, flat_rep)
  }
  expect_false(anyNA(sv_num()))
})

test_that("predicates are FALSE (is.na TRUE) at missing positions and keep the layout", {
  sv <- unfurl(list(c(1, Inf)))[c(1, NA, 2)]
  expect_identical(is.finite(sv), c(TRUE, FALSE, FALSE))
  expect_identical(is.infinite(sv), c(FALSE, FALSE, TRUE))
  expect_identical(is.nan(sv), c(FALSE, FALSE, FALSE))
  expect_identical(is.na(sv), c(FALSE, TRUE, FALSE))

  m <- unfurl(list(c(1, NA, Inf, 4)))
  dim(m) <- c(2, 2)
  dimnames(m) <- list(c("a", "b"), NULL)
  expected <- array(c(TRUE, FALSE, FALSE, TRUE), c(2, 2), list(c("a", "b"), NULL))
  expect_identical(is.finite(m), expected)
  expect_identical(is.na(m), array(c(FALSE, TRUE, FALSE, FALSE), c(2, 2), list(c("a", "b"), NULL)))
  n <- stats::setNames(unfurl(list(c(1, NaN))), c("x", "y"))
  expect_identical(is.nan(n), c(x = FALSE, y = TRUE))
})

test_that("predicates of lists of several types", {
  sv <- unfurl(list(c(1, Inf), c("a", NA)))
  expect_identical(is.finite(sv), c(TRUE, FALSE, FALSE, FALSE))
  expect_identical(is.na(sv), c(FALSE, FALSE, FALSE, TRUE))
})

test_that("na.omit() and na.fail() use the missing values", {
  sv <- sv_vals()
  expect_equal(subvalues(na.omit(sv)), stats::na.omit(flat_rep), ignore_attr = TRUE)
  expect_error(na.fail(sv), "Missing values")
  expect_identical(na.fail(sv_num()), sv_num())
})

test_that("coercion converts the values, not the index", {
  for (f in list(as.double, as.numeric, as.complex, as.logical)) {
    expect_parity(f, sv_vals(), vv_vals, flat_rep)
  }
  expect_parity(as.integer, sv_num(), vv_num, unlist(num))
  expect_parity(as.character, sv_num(), vv_num, unlist(num))
  expect_identical(as.character(unfurl(list(1:2, "a"))), c("1", "2", "a"))
  expect_identical(as.raw(unfurl(list(1:2))), as.raw(1:2))
  expect_identical(
    as.Date(unfurl(list(as.Date("2020-01-01") + 0:1))),
    as.Date("2020-01-01") + 0:1
  )
  expect_identical(as.double(unfurl(list(c(a = 1, b = 2)))), c(1, 2))

  df <- as.data.frame(sv_num())
  expect_identical(names(df), "sv_num()")
  expect_identical(df[[1]], sv_num())
})

test_that("summaries and statistics match base R and vecvec", {
  fs <- list(
    sum, prod, min, max, range, mean, stats::median, stats::quantile, summary,
    stats::sd, function(x) stats::quantile(x, c(0.1, 0.9), names = FALSE),
    function(x) stats::weighted.mean(x, seq_along(flat_rep)[seq_along(x)])
  )
  for (f in fs) expect_parity(f, sv_num(), vv_num, unlist(num))

  for (f in list(sum, range, mean, function(x) stats::quantile(x, na.rm = TRUE))) {
    expect_parity(f, sv_vals(), vv_vals, flat_rep)
  }
  expect_parity(function(x) range(x, na.rm = TRUE), sv_vals(), vv_vals, flat_rep)
})

test_that("var(), cov() and cor() mask stats and use the values", {
  x <- unlist(num)
  y <- c(2, 1, 4, 3, 6, 5, 8, 7)
  expect_equal(subvec::var(sv_num()), stats::var(x))
  expect_equal(subvec::cov(sv_num(), y), stats::cov(x, y))
  expect_equal(subvec::cor(sv_num(), unfurl(list(y))), stats::cor(x, y))
  expect_equal(subvec::cor(sv_num(), y, method = "spearman"), stats::cor(x, y, method = "spearman"))
  # Other objects use stats
  expect_equal(subvec::var(1:4), stats::var(1:4))
  expect_equal(subvec::cor(cbind(1:3, c(1, 3, 2))), stats::cor(cbind(1:3, c(1, 3, 2))))
  skip_if_not_installed("vecvec")
  expect_equal(subvec::var(sv_num()), vecvec::var(vv_num()))
  expect_equal(subvec::cov(sv_num(), y), vecvec::cov(vv_num(), y))
})

test_that("statistics of other furled types error", {
  sv <- unfurl(mvn_2())
  expect_error(stats::quantile(sv), "Define a `quantile\\(\\)` method")
  expect_error(subvec::var(sv), "subclass")
  expect_error(summary(sv), "subclass")
  expect_error(stats::weighted.mean(sv, 1:2), "subclass")
  expect_error(is.finite(sv), "subclass")
  expect_error(Re(sv), "subclass")
  # is.na() only looks at the index for other types
  expect_identical(is.na(sv[c(1, NA)]), c(FALSE, TRUE))
})

test_that("maths and the Complex group match base R and vecvec", {
  for (f in list(abs, sqrt, exp, round, function(x) -x, function(x) x * 2, function(x) x - x)) {
    expect_parity(function(x) as.double(f(x)), sv_num(), vv_num, unlist(num))
  }
  z <- list(complex(real = 1:2, imaginary = c(-1, 3)), 3 + 0i)
  sv <- unfurl(z)
  for (f in list(Re, Im, Mod, Arg, Conj)) {
    expect_equal(f(sv), f(unlist(z)))
    if (requireNamespace("vecvec", quietly = TRUE)) {
      expect_equal(f(sv), f(vecvec::vecvec(z[[1]], z[[2]])))
    }
  }
})

test_that("diff() matches base R and vecvec", {
  for (f in list(diff, function(x) diff(x, lag = 2), function(x) diff(x, differences = 2))) {
    expect_parity(function(x) as.double(f(x)), sv_num(), vv_num, unlist(num))
  }
  expect_s3_class(diff(sv_num()), "subvec::subvec")
  expect_length(diff(sv_num(), lag = 10), 0L)
  m <- unfurl(list(c(1, 4, 9, 16, 25, 36)))
  dim(m) <- c(3, 2)
  expect_equal(as.double(diff(m)), as.double(diff(matrix(c(1, 4, 9, 16, 25, 36), 3))))
  expect_identical(dim(diff(m)), c(2L, 2L))
  expect_error(diff(sv_num(), lag = 0), "must be integers")
})

test_that("all.equal() compares values, as vecvec", {
  sv <- sv_vals()
  expect_true(all.equal(sv, sv))
  # Other internal representations of the same values
  expect_true(all.equal(sv_num(), unfurl(list(unlist(num)))))
  expect_true(all.equal(sv_num(), unlist(num)))
  expect_match(all.equal(sv_num(), sv_num()[1:3]), "Lengths \\(8, 3\\) differ")
  changed <- unfurl(list(c(2, 4, 4), c(4, 5, 5, 7, 10)))
  expect_match(all.equal(sv_num(), changed), "Mean relative difference")
  expect_true(all.equal(sv_num(), changed, tolerance = 0.2))
  expect_match(
    all.equal(sv_num()[c(1, NA)], sv_num()[c(1, 2)]),
    "1 out of 2 elements are missing in only one object"
  )
  expect_true(all.equal(sv_num()[0], sv_num()[0]))
  skip_if_not_installed("vecvec")
  expect_identical(
    all.equal(sv_num(), changed),
    all.equal(vv_num(), vecvec::vecvec(c(2, 4, 4), c(4, 5, 5, 7, 10)))
  )
})

test_that("all.equal() of other furled types compares furled objects", {
  sv <- unfurl(mvn_2())
  expect_true(all.equal(sv, unfurl(mvn_2())))
  expect_match(all.equal(sv, rev(sv)), "different sub-elements")
  other <- unfurl(mock_mvn(list(c(1, 3)), list(matrix(c(1, .5, .5, 4), 2))))
  expect_false(isTRUE(all.equal(sv, other)))
})

test_that("equality distinguishes NA from NaN values, as vctrs does", {
  sv <- unfurl(list(c(NA, NaN, NA, NaN)))
  expect_identical(duplicated(sv), c(FALSE, FALSE, TRUE, TRUE))
  expect_identical(vctrs::vec_unique_count(sv), 2L)
})

test_that("Ops keep dim, dimnames and names as base R does", {
  m <- unfurl(list(c(1, NA, 3, 4, 5, 6)))
  dim(m) <- c(2, 3)
  dimnames(m) <- list(c("a", "b"), NULL)
  base_m <- array(c(1, NA, 3, 4, 5, 6), c(2, 3), list(c("a", "b"), NULL))

  expect_identical(m == m, base_m == base_m)
  expect_identical(m != m, base_m != base_m)
  expect_identical(m > m, base_m > base_m)
  expect_identical(m <= 3, base_m <= 3)
  expect_identical(dim(m + 1), c(2L, 3L))
  expect_identical(dimnames(m * m), dimnames(base_m))
  expect_identical(dimnames(-m), dimnames(base_m))
  expect_equal(as.double(m + m), as.double(base_m + base_m))
  expect_error(m + t(m), "non-conformable")

  n <- stats::setNames(unfurl(list(1:3)), c("a", "b", "c"))
  expect_identical(n == n, c(a = TRUE, b = TRUE, c = TRUE))
  expect_identical(names(n + 1:3), c("a", "b", "c"))
  expect_identical(names(1:3 < n), c("a", "b", "c"))
  expect_identical(names(stats::setNames(1:3, c("x", "y", "z")) < n), c("x", "y", "z"))
  expect_identical(names(n[1] + n), c("a", "b", "c"))

  # Other furled types too
  mv <- unfurl(mvn_2())
  names(mv) <- c("a", "b")
  expect_identical(mv == mv, c(a = TRUE, b = TRUE))
})
