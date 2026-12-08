# An extension as a downstream package would write it: a subclass of
# class_subvec for the variates of (mock) multivariate normal distributions,
# an unfurl() method for the furled class returning it, S3 and S7 methods on
# the subclass, and sv_register().
#
# The furled class is a subclass of the mock MVN ("joint" MVN), so the other
# tests keep the default behaviour for mock_mvn.

mock_jmvn <- function(mu = list(), sigma = list()) {
  x <- mock_mvn(mu, sigma)
  class(x) <- c("mock_jmvn", class(x))
  x
}
class_mock_jmvn <- S7::new_S3_class("mock_jmvn")

class_variates <- S7::new_class("variates", parent = class_subvec, package = "testpkg")
method(unfurl, class_mock_jmvn) <- function(x, ...) class_variates(x = x)
sv_register(class_variates)

# Variances: a matrix with a row per distribution and a column per variate.
mock_var <- function(x, ...) {
  sigma <- vctrs::field(x, "sigma")
  d <- max(c(0L, vapply(sigma, nrow, integer(1L))))
  out <- matrix(NA_real_, nrow = length(sigma), ncol = d)
  for (r in seq_along(sigma)) out[r, seq_len(nrow(sigma[[r]]))] <- diag(sigma[[r]])
  out
}

# An S3 method, and an S7 method on a new generic
`mean.testpkg::variates` <- sv_apply_fn(function(x, ...) mock_mean(x), .part = sv_part_matrix)
registerS3method("mean", "testpkg::variates", `mean.testpkg::variates`)

variance <- S7::new_generic("variance", "x")
method(variance, class_variates) <- sv_apply_fn(mock_var, .part = sv_part_matrix)

# Arithmetic: a linear transformation of each distribution keeps it joint; a
# sum of variates is computed once per pair of distributions, using their
# covariance when they are variates of the same distribution.
`Ops.testpkg::variates` <- function(e1, e2) {
  op <- .Generic
  if (!op %in% c("+", "*")) {
    cli::cli_abort("Only {.code +} and {.code *} are supported.")
  }
  if (!is_subvec(e1) || !is_subvec(e2)) {
    sv <- if (is_subvec(e1)) e1 else e2
    k <- if (is_subvec(e1)) e2 else e1
    stopifnot(is.numeric(k), length(k) == 1L)
    return(sv_apply(sv, function(x) {
      mu <- vctrs::field(x, "mu")
      sigma <- vctrs::field(x, "sigma")
      if (op == "*") {
        mock_jmvn(lapply(mu, `*`, k), lapply(sigma, `*`, k^2))
      } else {
        mock_jmvn(lapply(mu, `+`, k), sigma)
      }
    }))
  }
  if (op != "+") cli::cli_abort("Only sums of variates are supported.")
  sv_mapply(list(e1, e2), function(x, i, j) {
    a <- j[[1L]]
    b <- j[[2L]]
    mu1 <- vctrs::field(x[[1L]], "mu")[[1L]]
    mu2 <- vctrs::field(x[[2L]], "mu")[[1L]]
    s1 <- vctrs::field(x[[1L]], "sigma")[[1L]]
    s2 <- vctrs::field(x[[2L]], "sigma")[[1L]]
    sigma <- s1[a, a, drop = FALSE] + s2[b, b, drop = FALSE]
    # Variates of the same distribution: Cov(X_a + X_b) has the cross terms
    if (i[[1L]] == i[[2L]]) {
      sigma <- sigma + s1[a, b, drop = FALSE] + s1[b, a, drop = FALSE]
    }
    mock_jmvn(list(mu1[a] + mu2[b]), list(sigma))
  })
}
registerS3method("Ops", "testpkg::variates", `Ops.testpkg::variates`)

test_that("unfurl() returns the subclass, which works as a subvec", {
  v <- unfurl(mock_jmvn(list(c(1, 2), c(10, 20, 30)), list(matrix(c(1, .5, .5, 4), 2), diag(3))))
  expect_true(S7::S7_inherits(v, class_variates))
  expect_length(v, 5L)
  expect_equal(format(v[2]), "MVN[2][2]")
  expect_true(S7::S7_inherits(v[c(5, 1)], class_variates))
  expect_true(S7::S7_inherits(vctrs::vec_c(v[1], class_subvec(mock_jmvn(list(1), list(diag(1))))), class_variates))
  expect_s3_class(furl(v[c(2, 1)]), "mock_mvn")
})

test_that("S3 and S7 methods on the subclass compute on the furled objects", {
  v <- unfurl(mock_jmvn(list(c(1, 2), c(10, 20, 30)), list(matrix(c(1, .5, .5, 4), 2), diag(c(1, 4, 9)))))
  expect_equal(mean(v[c(5, NA, 1)]), c(30, NA, 1))
  expect_equal(variance(v), c(1, 4, 1, 4, 9))
  # Methods the subclass doesn't define fall back to the defaults, which error
  expect_error(sum(v), "subclass")
  expect_error(exp(v), "subclass")
})

test_that("linear transformations with sv_apply() keep the joint structure", {
  v <- unfurl(mock_jmvn(list(c(1, 2)), list(matrix(c(1, .5, .5, 4), 2))))
  w <- 2 * v + 1
  expect_true(S7::S7_inherits(w, class_variates))
  expect_equal(mean(w), c(3, 5))
  expect_equal(variance(w), c(4, 16))
  expect_equal(vctrs::field(w@x, "sigma")[[1L]], matrix(c(4, 2, 2, 16), 2))
})

test_that("sums of variates of the same distribution use their covariance", {
  v <- unfurl(mock_jmvn(list(c(1, 2)), list(matrix(c(1, .5, .5, 4), 2))))
  w <- unfurl(mock_jmvn(list(c(10, 20, 30)), list(diag(c(1, 4, 9)))))

  # Var(X1 + X2) = S11 + S22 + 2 S12
  s <- v[1] + v[2]
  expect_true(S7::S7_inherits(s, class_variates))
  expect_equal(mean(s), 3)
  expect_equal(variance(s), 1 + 4 + 2 * 0.5)

  # Variates of different distributions are independent
  expect_equal(variance(v[1] + w[1]), 1 + 1)
  expect_equal(variance(v[2] + w[3]), 4 + 9)

  # Several positions at once, from one combination of distributions: the sums
  # are jointly distributed
  both <- v + v[c(2, 1)]
  expect_equal(variance(both), c(6, 6))
  expect_equal(vctrs::field(both@x, "sigma")[[1L]], matrix(6, 2, 2))

  # Mixed: each pair of distributions separately
  mixed <- c(v[1], w[1]) + c(v[2], v[2])
  expect_equal(mean(mixed), c(3, 12))
  expect_equal(variance(mixed), c(6, 5))
  expect_equal(variance(v[c(1, NA)] + v[c(2, 2)]), c(6, NA))
})

# The furled class wraps numbers (as degenerate distributions) and univariate
# normals in its own type, so the subclass combines with them as variates.
method(sv_wrap, class_mock_jmvn) <- function(x, value, ...) {
  if (is.numeric(value)) {
    return(mock_jmvn(as.list(as.double(value)), rep(list(matrix(0)), length(value))))
  }
  if (inherits(value, "mock_norm")) {
    mu <- vctrs::field(value, "mu")
    sigma <- vctrs::field(value, "sigma")
    return(mock_jmvn(as.list(mu), lapply(sigma^2, as.matrix)))
  }
  NULL
}

test_that("an extension decides what it wraps with sv_wrap()", {
  v <- unfurl(mock_jmvn(list(c(1, 2)), list(matrix(c(1, .5, .5, 4), 2))))
  for (out in list(vctrs::vec_c(v, 5), c(v, 5))) {
    expect_true(S7::S7_inherits(out, class_variates))
    expect_equal(mean(out), c(1, 2, 5))
    expect_equal(variance(out), c(1, 4, 0))
  }
  out <- vctrs::vec_c(5, v)
  expect_true(S7::S7_inherits(out, class_variates))
  expect_equal(mean(out), c(5, 1, 2))
  expect_equal(is.na(vctrs::vec_c(v, NA_real_)), c(FALSE, FALSE, TRUE))

  df <- vctrs::vec_rbind(data.frame(x = 5), data.frame(x = v))
  expect_true(S7::S7_inherits(df$x, class_variates))
  expect_equal(mean(df$x), c(5, 1, 2))

  # Types vctrs has no methods for are wrapped by [<-
  v[2] <- mock_norm(7, 3)
  expect_equal(mean(v), c(1, 7))
  expect_equal(variance(v), c(1, 9))
  expect_error(v[1] <- "a", "Can't assign")
  expect_error(vctrs::vec_c(v, "a"), class = "vctrs_error_incompatible_type")
})
