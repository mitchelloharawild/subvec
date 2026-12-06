# Correlated bivariate normal: unit variances, correlation `rho`.
mvn_rho <- function(rho = 0.9, mu = c(0, 0)) {
  mock_mvn(list(mu), list(matrix(c(1, rho, rho, 1), 2)))
}

test_that("sv_apply() gives the part of a matrix result for each position", {
  sv <- unfurl(c(mvn_2(), mvn_3()))
  expect_equal(sv_apply(sv, mock_mean), c(1, 2, 10, 20, 30))
  # Reordered and subset
  expect_equal(sv_apply(sv[c(5, 1, 4, 2)], mock_mean), c(30, 1, 20, 2))
  expect_equal(sv_apply(rev(sv), mock_mean), c(30, 20, 10, 2, 1))
})

test_that("sv_apply() follows c() of subvecs of different furled objects", {
  a <- unfurl(mvn_2())
  b <- unfurl(mvn_3())
  expect_equal(sv_apply(c(b[3:2], a[2], b[1]), mock_mean), c(30, 20, 2, 10))
  expect_equal(sv_apply(vctrs::vec_c(a, b)[c(4, 1)], mock_mean), c(20, 1))
})

test_that("sv_apply() gives missing values at missing positions", {
  sv <- unfurl(c(mvn_2(), mvn_3()))
  expect_identical(sv_apply(sv[c(2, NA, 3)], mock_mean), c(2, NA, 10))
  expect_identical(sv_apply(sv[c(NA_integer_, NA_integer_)], mock_mean), c(NA_real_, NA_real_))

  draws <- sv_apply(sv[c(NA, 1)], mock_generate, times = 3)
  expect_null(draws[[1L]])
  expect_length(draws[[2L]], 3L)
})

test_that("sv_apply() calls .f once, on the referenced furled elements only", {
  x <- mock_mvn(
    list(1:2, 3:5, 6:7, 8),
    list(diag(2), diag(3), diag(2), diag(1))
  )
  sv <- unfurl(x)
  calls <- list()
  f <- function(x) {
    calls[[length(calls) + 1L]] <<- vctrs::field(x, "mu")
    mock_mean(x)
  }
  # Variates of the 3rd and 1st elements, the 3rd twice
  out <- sv_apply(sv[c(7, 6, 2, NA, 7)], f)
  expect_equal(out, c(7, 6, 2, NA, 7))
  expect_length(calls, 1L)
  expect_equal(calls[[1L]], list(c(1, 2), c(6, 7)))

  calls <- list()
  sv_apply(sv, f)
  expect_length(calls, 1L)
  expect_length(calls[[1L]], 4L)
})

test_that("draws from sv_apply() keep the joint structure of each furled object", {
  set.seed(2026)
  sv <- unfurl(c(mvn_rho(0.9, c(5, -5)), mvn_3()))
  draws <- sv_apply(sv[c(2, 3, 1)], mock_generate, times = 5000)
  expect_type(draws, "list")
  expect_length(draws, 3L)
  expect_equal(lengths(draws), rep(5000L, 3L))
  # Positions are in the order of the subvec
  expect_equal(mean(draws[[3L]]), 5, tolerance = 0.1)
  expect_equal(mean(draws[[1L]]), -5, tolerance = 0.1)
  expect_equal(mean(draws[[2L]]), 10, tolerance = 0.1)
  # The two variates of the correlated MVN were drawn jointly
  expect_equal(cor(draws[[1L]], draws[[3L]]), 0.9, tolerance = 0.02)
  expect_lt(abs(cor(draws[[1L]], draws[[2L]])), 0.1)
})

test_that("sv_apply() errors if .f doesn't return one element per furled element", {
  sv <- unfurl(c(mvn_2(), mvn_3()))
  expect_error(sv_apply(sv, function(x) 1), "one element per furled element")
  expect_error(sv_apply(sv, function(x) c(1, 2)), "sub-elements beyond the first")
  expect_error(sv_apply("a", identity), "subvec")
})

test_that("sv_apply() accepts function names and formulas", {
  sv <- unfurl(list(c(1, 2), c(10, 20, 30)))
  expect_equal(sv_apply(sv, ~ lapply(.x, cumsum)), c(1, 3, 10, 30, 60))
  expect_equal(
    sv_apply(sv, "lapply", FUN = rev),
    c(2, 1, 30, 20, 10)
  )
})

test_that("sv_subresult() picks parts of common result shapes", {
  i <- c(2L, 1L, 2L)
  j <- c(1L, 2L, 3L)
  m <- matrix(c(1, 10, 2, 20, NA, 30), nrow = 2)
  expect_equal(sv_subresult(m, i, j), c(10, 2, 30))
  expect_error(sv_subresult(m, 1L, 4L), "column")

  df <- data.frame(a = c("p", "q"), b = c("r", "s"), c = c("t", "u"))
  expect_equal(sv_subresult(df, i, j), c("q", "r", "u"))

  mats <- list(matrix(1:4, 2), matrix(1:6, 2))
  expect_equal(sv_subresult(mats, i, j), list(1:2, 3:4, 5:6))

  # Other lists: sub-element j of element i (as sv_subindex())
  expect_equal(sv_subresult(list(1:2, 3:5), i, j), c(3L, 2L, 5L))

  # One value per furled element: only for sub-element 1
  expect_equal(sv_subresult(c("a", "b"), c(2L, 1L), c(1L, 1L)), c("b", "a"))

  # Objects with an sv_subindex() method
  marg <- sv_subresult(mvn_3(), c(1L, 1L), c(3L, 1L))
  expect_s3_class(marg, "mock_norm")
  expect_equal(vctrs::field(marg, "mu"), c(30, 10))
})

test_that("sv_apply_fn() wraps a function with its arguments", {
  f <- sv_apply_fn(function(x, scale = 1, ...) lapply(x, function(v) cumsum(v) * scale))
  expect_named(formals(f), c("x", "scale", "..."))
  sv <- unfurl(list(1:3, 4:5))
  expect_equal(f(sv, scale = 10), c(10, 30, 60, 40, 90))
  expect_equal(f(sv[c(5, 1)]), c(9, 1))

  mean_of <- sv_apply_fn(mock_mean)
  expect_equal(mean_of(unfurl(mvn_3())[3:2]), c(30, 20))

  expect_error(sv_apply_fn(sum), "first argument")
  expect_error(sv_apply_fn("mean"), "function")
})

# A furled class that opts in to mean(), median() and Math via sv_compute()
mock_mvn_opt <- function(x) {
  class(x) <- c("mock_mvn_opt", class(x))
  x
}
mean.mock_mvn_opt <- function(x, ...) mock_mean(x)
registerS3method("mean", "mock_mvn_opt", mean.mock_mvn_opt)
method(sv_compute, S7::new_S3_class("mock_mvn_opt")) <- function(x, generic, args, ...) {
  if (generic == "mean") return(do.call(sv_apply_fn(mean), args))
  if (generic %in% c("exp", "round")) {
    # Maths on the means, as an example
    return(sv_apply(args[[1L]], function(x) do.call(generic, c(list(mock_mean(x)), args[-1L]))))
  }
  S7::method(sv_compute, S7::class_any)(x, generic, args, ...)
}

test_that("a furled class can support computations with sv_compute()", {
  sv <- unfurl(mock_mvn_opt(c(mvn_2(), mvn_3())))
  expect_equal(mean(sv[c(4, NA, 1)]), c(20, NA, 1))
  expect_equal(exp(sv[2]), exp(2))
  expect_equal(round(sv[c(2, 5)], digits = -1), c(0, 30))
  # Unsupported computations still error
  expect_error(sv + 1, "sv_compute")
  expect_error(sum(sv), "sum")
  expect_error(stats::median(sv), "median")
})

test_that("computations error by default, pointing at sv_apply() and sv_compute()", {
  sv <- unfurl(mvn_2())
  expect_snapshot(error = TRUE, {
    mean(sv)
    sv + 1
  })
})
