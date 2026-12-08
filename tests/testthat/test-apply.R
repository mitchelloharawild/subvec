# Correlated bivariate normal: unit variances, correlation `rho`.
mvn_rho <- function(rho = 0.9, mu = c(0, 0)) {
  mock_mvn(list(mu), list(matrix(c(1, rho, rho, 1), 2)))
}

test_that("sv_apply() gives the part of a matrix result for each position", {
  sv <- unfurl(c(mvn_2(), mvn_3()))
  expect_equal(sv_apply(sv, mock_mean, .part = sv_part_matrix), c(1, 2, 10, 20, 30))
  # Reordered and subset
  expect_equal(sv_apply(sv[c(5, 1, 4, 2)], mock_mean, .part = sv_part_matrix), c(30, 1, 20, 2))
  expect_equal(sv_apply(rev(sv), mock_mean, .part = sv_part_matrix), c(30, 20, 10, 2, 1))
})

test_that("sv_apply() follows c() of subvecs of different furled objects", {
  a <- unfurl(mvn_2())
  b <- unfurl(mvn_3())
  expect_equal(sv_apply(c(b[3:2], a[2], b[1]), mock_mean, .part = sv_part_matrix), c(30, 20, 2, 10))
  expect_equal(sv_apply(vctrs::vec_c(a, b)[c(4, 1)], mock_mean, .part = sv_part_matrix), c(20, 1))
})

test_that("sv_apply() gives missing values at missing positions", {
  sv <- unfurl(c(mvn_2(), mvn_3()))
  expect_identical(sv_apply(sv[c(2, NA, 3)], mock_mean, .part = sv_part_matrix), c(2, NA, 10))
  expect_identical(sv_apply(sv[c(NA_integer_, NA_integer_)], mock_mean, .part = sv_part_matrix), c(NA, NA))

  draws <- sv_apply(sv[c(NA, 1)], mock_generate, times = 3, .part = sv_part_cols)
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
  out <- sv_apply(sv[c(7, 6, 2, NA, 7)], f, .part = sv_part_matrix)
  expect_equal(out, c(7, 6, 2, NA, 7))
  expect_length(calls, 1L)
  expect_equal(calls[[1L]], list(c(1, 2), c(6, 7)))

  calls <- list()
  sv_apply(sv, f, .part = sv_part_matrix)
  expect_length(calls, 1L)
  expect_length(calls[[1L]], 4L)
})

test_that("draws from sv_apply() keep the joint structure of each furled object", {
  set.seed(2026)
  sv <- unfurl(c(mvn_rho(0.9, c(5, -5)), mvn_3()))
  draws <- sv_apply(sv[c(2, 3, 1)], mock_generate, times = 5000, .part = sv_part_cols)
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

test_that("sv_apply() checks the results of .f and .part", {
  sv <- unfurl(c(mvn_2(), mvn_3()))
  expect_error(sv_apply(sv, function(x) 1), "furled vector")
  expect_error(sv_apply(sv, function(x) mvn_3()), "same widths")
  expect_error(sv_apply(sv, mock_mean, .part = function(x, i, j) 1), "value for each position")
  expect_error(sv_apply(sv, function(x) 1, .part = sv_part_matrix), "matrix")
  expect_error(sv_apply("a", identity), "subvec")
})

test_that("sv_apply() re-wraps a furled vector of the same widths", {
  x <- list(c(1, 2), c(10, 20, 30))
  sv <- unfurl(x)
  out <- sv_apply(sv[c(5, NA, 1)], function(x) lapply(x, function(v) v / sum(v)))
  expect_true(is_subvec(out))
  expect_equal(out@x, list(c(1, 2) / 3, c(10, 20, 30) / 60))
  expect_equal(subvalues(out), c(0.5, NA, 1 / 3))
  # Names and the class of x are kept
  named <- stats::setNames(sv[1:2], c("a", "b"))
  expect_named(sv_apply(named, identity), c("a", "b"))
})

test_that("sv_apply() doesn't call .f when nothing is referenced", {
  sv <- unfurl(c(mvn_2(), mvn_3()))
  f <- function(x) stop("called")
  expect_identical(sv_apply(sv[0], f, .part = sv_part_matrix), logical())
  expect_identical(sv_apply(sv[c(NA_integer_, NA_integer_)], f, .part = sv_part_matrix), c(NA, NA))
  empty <- sv_apply(sv[0], f)
  expect_true(is_subvec(empty))
  expect_length(empty, 0L)
  na <- sv_apply(sv[c(NA_integer_, NA_integer_)], f)
  expect_null(na@x)
  expect_equal(is.na(na), c(TRUE, TRUE))
  expect_identical(sv_apply(vctrs::vec_init(class_subvec(), 2), f, .part = sv_part_index), c(NA, NA))
})

test_that("sv_apply() accepts function names and formulas", {
  sv <- unfurl(list(c(1, 2), c(10, 20, 30)))
  expect_equal(subvalues(sv_apply(sv, ~ lapply(.x, cumsum))), c(1, 3, 10, 30, 60))
  expect_equal(
    sv_apply(sv, "lapply", FUN = rev, .part = sv_part_index),
    c(2, 1, 30, 20, 10)
  )
})

test_that("sv_part_*() pick parts of results", {
  i <- c(2L, 1L, 2L)
  j <- c(1L, 2L, 3L)
  m <- matrix(c(1, 10, 2, 20, NA, 30), nrow = 2)
  expect_equal(sv_part_matrix(m, i, j), c(10, 2, 30))
  expect_error(sv_part_matrix(m, 1L, 4L), "column")
  expect_error(sv_part_matrix(m, 3L, 1L), "row")
  expect_error(sv_part_matrix(1:3, 1L, 1L), "matrix")

  df <- data.frame(a = c("p", "q"), b = c("r", "s"), c = c("t", "u"))
  expect_equal(sv_part_matrix(df, i, j), c("q", "r", "u"))

  mats <- list(matrix(1:4, 2), matrix(1:6, 2))
  expect_equal(sv_part_cols(mats, i, j), list(1:2, 3:4, 5:6))
  expect_error(sv_part_cols(mats, 1L, 3L), "column")
  expect_error(sv_part_cols(list(1:2), 1L, 1L), "matrices")
  expect_error(sv_part_cols(1:2, 1L, 1L), "list")

  expect_equal(sv_part_index(list(1:2, 3:5), i, j), c(3L, 2L, 5L))
  marg <- sv_part_index(mvn_3(), c(1L, 1L), c(3L, 1L))
  expect_s3_class(marg, "mock_norm")
  expect_equal(vctrs::field(marg, "mu"), c(30, 10))
})

test_that("sv_apply_fn() wraps a function with its arguments", {
  f <- sv_apply_fn(
    function(x, scale = 1, ...) lapply(x, function(v) cumsum(v) * scale),
    .part = sv_part_index
  )
  expect_named(formals(f), c("x", "scale", "..."))
  sv <- unfurl(list(1:3, 4:5))
  expect_equal(f(sv, scale = 10), c(10, 30, 60, 40, 90))
  expect_equal(f(sv[c(5, 1)]), c(9, 1))

  g <- sv_apply_fn(function(x) lapply(x, rev))
  expect_equal(subvalues(g(sv)), c(3L, 2L, 1L, 5L, 4L))

  mean_of <- sv_apply_fn(mock_mean, .part = sv_part_matrix)
  expect_equal(mean_of(unfurl(mvn_3())[3:2]), c(30, 20))

  expect_error(sv_apply_fn(sum), "first argument")
  expect_error(sv_apply_fn("mean"), "function")
  expect_error(sv_apply_fn(mean, .part = 1), ".part")
})

test_that("computations error for non-list furled vectors, pointing to subclasses", {
  sv <- unfurl(mvn_2())
  expect_snapshot(error = TRUE, {
    mean(sv)
    sv + 1
  })
})

# --------------------------------------------------------------------------
# sv_mapply()
# --------------------------------------------------------------------------

test_that("sv_mapply() calls .f once per combination of furled objects", {
  a <- unfurl(list(1:3, c(10, 20)))
  b <- unfurl(list(c(100, 200), 1000))
  calls <- 0L
  out <- sv_mapply(list(a, b[c(1, 2, 3, 1, 2)]), function(x, i, j) {
    calls <<- calls + 1L
    list(x[[1]][[1]][j[[1]]] + x[[2]][[1]][j[[2]]])
  })
  expect_true(is_subvec(out))
  expect_equal(subvalues(out), c(101, 202, 1003, 110, 220))
  # (a1, b1) at positions 1 and 2, (a1, b2) at 3, (a2, b1) at 4 and 5
  expect_equal(calls, 3L)
})

test_that("sv_mapply() tells .f which subvecs share a furled object", {
  a <- unfurl(list(1:3, c(10, 20)))
  shared <- sv_mapply(list(a, a[c(2, 1, 4, 3, 5)]), function(x, i, j) {
    rep(i[[1]] == i[[2]], length(j[[1]]))
  }, .simplify = TRUE)
  expect_equal(shared, c(TRUE, TRUE, FALSE, FALSE, TRUE))

  # Furled objects are identified by value, wherever they're stored
  expect_true(sv_mapply(list(a[1], a[1:2][2]), function(x, i, j) i[[1]] == i[[2]], .simplify = TRUE))
})

test_that("sv_mapply() recycles, and skips missing positions", {
  a <- unfurl(list(1:3))
  out <- sv_mapply(list(a[c(1, NA, 3)], 10), function(x, i, j) {
    list(x[[1]][[1]][j[[1]]] * x[[2]][[1]][j[[2]]])
  })
  expect_equal(subvalues(out), c(10, NA, 30))

  calls <- 0L
  f <- function(x, i, j) {
    calls <<- calls + 1L
    j[[1]]
  }
  expect_identical(sv_mapply(list(a[c(NA_integer_, NA_integer_)]), f, .simplify = TRUE), c(NA, NA))
  empty <- sv_mapply(list(a[0], a[0]), f)
  expect_true(is_subvec(empty))
  expect_length(empty, 0L)
  expect_equal(calls, 0L)
  expect_error(sv_mapply(list(a[1:2], a), f), "recycle|size")
})

test_that("sv_mapply() checks its arguments and results", {
  a <- unfurl(list(1:3))
  expect_error(sv_mapply(list(), identity), "at least one")
  expect_error(sv_mapply(list(a), function(x, i, j) 1:2, .simplify = TRUE), "value for each position")
  expect_error(sv_mapply(list(a), function(x, i, j) list(1:2)), "same widths")
})
