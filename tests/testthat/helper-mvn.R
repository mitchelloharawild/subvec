# Helper: a minimal multivariate-normal vector class for testing, with no
# dependency on distributional.
#
# mock_mvn:  vctrs rcrd with fields `mu` (list of numeric vectors) and `sigma`
#            (list of covariance matrices). Sub-elements are the variates.
# mock_norm: univariate normal rcrd with fields `mu` and `sigma` (std dev),
#            used for marginals.

library(S7)

mock_mvn <- function(mu = list(), sigma = list()) {
  mu <- lapply(mu, as.numeric)
  sigma <- lapply(sigma, as.matrix)
  vctrs::new_rcrd(list(mu = mu, sigma = sigma), class = "mock_mvn")
}

mock_norm <- function(mu = double(), sigma = double()) {
  vctrs::new_rcrd(
    list(mu = as.double(mu), sigma = as.double(sigma)),
    class = "mock_norm"
  )
}

format.mock_mvn <- function(x, ...) {
  if (length(x) == 0L) return(character())
  sprintf("MVN[%d]", lengths(vctrs::field(x, "mu")))
}

format.mock_norm <- function(x, ...) {
  if (length(x) == 0L) return(character())
  sprintf("N(%s, %s)", format(vctrs::field(x, "mu")),
          format(vctrs::field(x, "sigma")^2))
}

vec_ptype_abbr.mock_mvn <- function(x, ...) "mvn"
vec_ptype_abbr.mock_norm <- function(x, ...) "norm"

# Helpers are not part of a package namespace, so register S3 methods here.
registerS3method("format", "mock_mvn", format.mock_mvn)
registerS3method("format", "mock_norm", format.mock_norm)
registerS3method("vec_ptype_abbr", "mock_mvn", vec_ptype_abbr.mock_mvn,
                 envir = asNamespace("vctrs"))
registerS3method("vec_ptype_abbr", "mock_norm", vec_ptype_abbr.mock_norm,
                 envir = asNamespace("vctrs"))

class_mock_mvn <- S7::new_S3_class("mock_mvn")

method(sv_widths, class_mock_mvn) <- function(x, ...) {
  lengths(vctrs::field(x, "mu"))
}

method(sv_subindex, class_mock_mvn) <- function(x, i, j, ...) {
  mu <- vctrs::field(x, "mu")
  sigma <- vctrs::field(x, "sigma")
  mock_norm(
    mu = mapply(function(ii, jj) mu[[ii]][jj], i, j),
    sigma = mapply(function(ii, jj) sqrt(sigma[[ii]][jj, jj]), i, j)
  )
}

method(sv_subslice, class_mock_mvn) <- function(x, i, j, ...) {
  mu <- vctrs::field(x, "mu")
  sigma <- vctrs::field(x, "sigma")
  # A variate can't appear twice in a distribution, and NA isn't a variate.
  g <- sv_subslice_groups(i, j)
  mock_mvn(
    mu = .mapply(function(i, j) mu[[i]][j], list(g$i, g$j), NULL),
    sigma = .mapply(function(i, j) sigma[[i]][j, j, drop = FALSE], list(g$i, g$j), NULL)
  )
}

method(sv_subformat, class_mock_mvn) <- function(x, i, j, ...) {
  sprintf("MVN[%d][%d]", lengths(vctrs::field(x, "mu"))[i], j)
}

# n x d matrix of means: rows are elements, NA-padded to the widest element.
mock_mean <- function(x) {
  mu <- vctrs::field(x, "mu")
  d <- max(c(0L, lengths(mu)))
  out <- matrix(NA_real_, nrow = length(mu), ncol = d)
  for (r in seq_along(mu)) out[r, seq_along(mu[[r]])] <- mu[[r]]
  out
}

# Draw `times` samples from each element: a list of times x d matrices.
mock_generate <- function(x, times) {
  mu <- vctrs::field(x, "mu")
  sigma <- vctrs::field(x, "sigma")
  .mapply(function(m, s) {
    z <- matrix(stats::rnorm(times * length(m)), nrow = times)
    sweep(z %*% chol(s), 2, m, "+")
  }, list(mu, sigma), NULL)
}

# Convenient fixtures
mvn_2 <- function() mock_mvn(list(c(1, 2)), list(matrix(c(1, .5, .5, 4), 2)))
mvn_3 <- function() mock_mvn(list(c(10, 20, 30)), list(diag(c(1, 4, 9))))
