test_that("mock_mvn fixture formats and widths", {
  x <- c(mvn_2(), mvn_3())
  expect_equal(format(x), c("MVN[2]", "MVN[3]"))
  expect_equal(sv_widths(x), c(2L, 3L))
})

test_that("unfurl of MVN vectors has one position per variate", {
  sv <- unfurl(c(mvn_2(), mvn_3()))
  expect_length(sv, 5L)
  expect_equal(
    format(sv),
    c("MVN[2][1]", "MVN[2][2]", "MVN[3][1]", "MVN[3][2]", "MVN[3][3]")
  )
})

test_that("[[ gives the marginal", {
  sv <- unfurl(c(mvn_2(), mvn_3()))
  m <- sv[[2L]]
  expect_s3_class(m, "mock_norm")
  expect_equal(vctrs::field(m, "mu"), 2)
  expect_equal(vctrs::field(m, "sigma"), 2)
  expect_equal(vctrs::field(sv[[5L]], "sigma"), 3)
})

test_that("furl round trips and permutes sigma on reordering", {
  x <- c(mvn_2(), mvn_3())
  sv <- unfurl(x)
  expect_equal(furl(sv), x)

  sub <- furl(sv[2:3])
  expect_length(sub, 2L)
  expect_equal(vctrs::field(sub, "mu"), list(2, 10))
  expect_equal(vctrs::field(sub, "sigma")[[1]], matrix(4))

  rev <- furl(sv[2:1])
  expect_equal(vctrs::field(rev, "mu"), list(c(2, 1)))
  expect_equal(vctrs::field(rev, "sigma")[[1]], matrix(c(4, .5, .5, 1), 2))
})

test_that("vec_c and vec_slice work on subvec of MVN", {
  a <- unfurl(mvn_2())
  b <- unfurl(mvn_3())
  v <- vctrs::vec_c(a, b)
  expect_length(v, 5L)
  expect_equal(format(v)[3:5], format(b))
  expect_equal(format(vctrs::vec_slice(v, 2:3)), c("MVN[2][2]", "MVN[3][1]"))
})

test_that("subvec of MVN can be a data frame column", {
  df <- data.frame(id = 1:5)
  df$v <- unfurl(c(mvn_2(), mvn_3()))
  expect_equal(nrow(df), 5L)
  expect_true(is_subvec(df$v))
  expect_equal(nrow(df[2:3, ]), 2L)
})

test_that("mock helpers", {
  x <- c(mvn_2(), mvn_3())
  m <- mock_mean(x)
  expect_equal(dim(m), c(2L, 3L))
  expect_true(is.na(m[1, 3]))
  g <- mock_generate(x, 4)
  expect_equal(dim(g[[2]]), c(4L, 3L))
})
