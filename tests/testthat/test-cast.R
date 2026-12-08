# Combining, casting and comparing subvecs with other types (sv_wrap()).

# A subclass of list subvecs that drops to the values of its sub-elements
# instead of wrapping other values (overriding the direction).
class_droplist <- S7::new_class("droplist", parent = class_subvec, package = "testpkg")
drop_ptype2 <- function(x, y, ...) {
  if (is_subvec(x)) x <- subvalues(x)
  if (is_subvec(y)) y <- subvalues(y)
  vctrs::vec_ptype2(x, y, ...)
}
drop_cast_to <- function(x, to, ...) vctrs::stop_incompatible_cast(x, to, ...)
sv_register(class_droplist, f_ptype2 = drop_ptype2, f_cast_to = drop_cast_to)

test_that("sv_wrap() wraps values in a list, and nothing by default", {
  expect_equal(sv_wrap(list(), 1:3), list(1:3))
  expect_null(sv_wrap(letters, "a"))
  expect_null(sv_wrap(mvn_2(), 1))
})

test_that("list subvecs combine with other types as subvecs", {
  l <- unfurl(list(c(1, 2), c(5, 6)))
  for (out in list(vctrs::vec_c(l, 3:4), c(l, 3:4))) {
    expect_true(is_subvec(out))
    expect_equal(subvalues(out), c(1, 2, 5, 6, 3, 4))
  }
  out <- vctrs::vec_c(3:4, l)
  expect_true(is_subvec(out))
  expect_equal(subvalues(out), c(3, 4, 1, 2, 5, 6))
  expect_equal(subvalues(vctrs::vec_c(l, "a")), list(1, 2, 5, 6, "a"))
  expect_equal(subvalues(vctrs::vec_c(l, list(9))), list(1, 2, 5, 6, list(9)))
  expect_equal(vctrs::vec_ptype2(l, 1)@x, list())
  expect_equal(vctrs::vec_ptype2(1, l)@x, list())
})

test_that("missing values become missing positions", {
  l <- unfurl(list(c(1, 2)))
  out <- vctrs::vec_c(l, NA, c(3, NA))
  expect_equal(is.na(out), c(FALSE, FALSE, TRUE, FALSE, TRUE))
  expect_equal(subvalues(out), c(1, 2, NA, 3, NA))
  expect_equal(is.na(vctrs::vec_c(NA, l)), c(TRUE, FALSE, FALSE))

  t <- unfurl(new_tokens("ab"))
  out <- vctrs::vec_c(t, NA)
  expect_true(is_subvec(out))
  expect_equal(is.na(out), c(FALSE, FALSE, TRUE))
})

test_that("other subvecs drop to the common type of their values", {
  t <- unfurl(new_tokens("ab"))
  expect_equal(vctrs::vec_c(t, "z"), c("a", "b", "z"))
  expect_equal(vctrs::vec_c("z", t), c("z", "a", "b"))
  expect_equal(c(t, "z"), c("a", "b", "z"))
  expect_equal(vctrs::vec_ptype2(t, "z"), character())
  expect_equal(vctrs::vec_cast(t, character()), c("a", "b"))
  expect_equal(vctrs::vec_c(t[c(1, NA)], "z"), c("a", NA, "z"))
  expect_error(vctrs::vec_cast("z", t), class = "vctrs_error_incompatible_type")

  # No common type
  expect_error(vctrs::vec_c(t, 1), class = "vctrs_error_incompatible_type")
  expect_error(vctrs::vec_c(1, t), class = "vctrs_error_incompatible_type")
  expect_error(vctrs::vec_c(t, 1), "sv_wrap")
  m <- unfurl(mvn_2())
  expect_error(vctrs::vec_c(m, 1), class = "vctrs_error_incompatible_type")
  expect_error(c(m, 1), class = "vctrs_error_incompatible_type")

  # Furled vectors vctrs treats as scalars
  w <- unfurl(new_wordbag("ab"))
  expect_equal(vctrs::vec_c(w, "z"), c("a", "b", "z"))

  # A subvec of missing positions only has values of no particular type
  expect_equal(vctrs::vec_c(class_subvec(NULL, i = NA_integer_), "a"), c(NA, "a"))
})

test_that("subvec to subvec combining is unchanged", {
  l <- unfurl(list(1:2))
  t <- unfurl(new_tokens("ab"))
  expect_error(vctrs::vec_c(l, t), class = "vctrs_error_incompatible_type")
  expect_true(is_subvec(vctrs::vec_c(t, t)))
})

test_that("bind_rows() and vec_rbind() combine in both orders", {
  l <- unfurl(list(c(1, 2)))
  t <- unfurl(new_tokens("ab"))
  binds <- list(vctrs::vec_rbind)
  if (requireNamespace("dplyr", quietly = TRUE)) binds <- c(binds, dplyr::bind_rows)
  for (bind in binds) {
    out <- bind(data.frame(v = l), data.frame(v = 3))
    expect_true(is_subvec(out$v))
    expect_equal(subvalues(out$v), c(1, 2, 3))
    out <- bind(data.frame(v = 3), data.frame(v = l))
    expect_true(is_subvec(out$v))
    expect_equal(subvalues(out$v), c(3, 1, 2))

    expect_equal(bind(data.frame(v = t), data.frame(v = "z"))$v, c("a", "b", "z"))
    expect_equal(bind(data.frame(v = "z"), data.frame(v = t))$v, c("z", "a", "b"))
    expect_error(bind(data.frame(v = t), data.frame(v = 1)), class = "vctrs_error_incompatible_type")

    # Missing columns are missing positions
    m <- unfurl(mvn_2())
    out <- bind(data.frame(v = m, a = 1:2), data.frame(a = 3L))
    expect_true(is_subvec(out$v))
    expect_equal(is.na(out$v), c(FALSE, FALSE, TRUE))
    out <- bind(data.frame(a = 3L), data.frame(v = m, a = 1:2))
    expect_true(is_subvec(out$v))
    expect_equal(is.na(out$v), c(TRUE, FALSE, FALSE))
  }
})

test_that("bind_rows() works with dplyr", {
  skip_if_not_installed("dplyr")
  l <- unfurl(list(c(1, 2)))
  out <- dplyr::bind_rows(data.frame(v = l), data.frame(v = NA))
  expect_true(is_subvec(out$v))
  expect_equal(is.na(out$v), c(FALSE, FALSE, TRUE))
})

test_that("[<- and [[<- accept values sv_wrap() wraps", {
  l <- unfurl(list(c(1, 2), c(5, 6)))
  l[2] <- 10
  expect_equal(subvalues(l), c(1, 10, 5, 6))
  l[[3]] <- 20
  expect_equal(subvalues(l), c(1, 10, 20, 6))
  l[5:6] <- c(7, NA)
  expect_equal(is.na(l), c(FALSE, FALSE, FALSE, FALSE, FALSE, TRUE))

  t <- unfurl(new_tokens("ab"))
  expect_error(t[1] <- "z", "Can't assign")
  expect_error(t[[1]] <- "z", "Can't assign")
})

test_that("comparisons cast as combining does", {
  l <- unfurl(list(c(1, 2), c(5, 6)))
  expect_equal(l == 1, c(TRUE, FALSE, FALSE, FALSE))
  expect_equal(5 == l, c(FALSE, FALSE, TRUE, FALSE))
  expect_equal(l != 1, c(FALSE, TRUE, TRUE, TRUE))
  expect_equal(l > 1, c(FALSE, TRUE, TRUE, TRUE))

  t <- unfurl(new_tokens("ab"))
  expect_equal(t == "a", c(TRUE, FALSE))
  expect_equal("b" == t, c(FALSE, TRUE))
  expect_equal(t[c(1, NA)] == "a", c(TRUE, NA))
  expect_equal(t < "b", c(TRUE, FALSE))
  expect_equal("a" >= t, c(TRUE, FALSE))
  expect_error(t == 1, class = "vctrs_error_incompatible_type")
  expect_error(t < 1, class = "vctrs_error_incompatible_type")
})

test_that("a subclass can override the direction", {
  d <- class_droplist(list(c(1, 2)))
  expect_equal(vctrs::vec_c(d, 3), c(1, 2, 3))
  expect_equal(vctrs::vec_c(3, d), c(3, 1, 2))
  expect_equal(c(d, 3), c(1, 2, 3))
  expect_equal(vctrs::vec_rbind(data.frame(v = d), data.frame(v = 3))$v, c(1, 2, 3))
  expect_error(vctrs::vec_cast(3, d), class = "vctrs_error_incompatible_type")
  # Between subvecs as before
  out <- vctrs::vec_c(d, unfurl(list(4)))
  expect_true(S7::S7_inherits(out, class_droplist))
  expect_equal(subvalues(out), c(1, 2, 4))
})

test_that("sv_register() checks its functions", {
  expect_error(sv_register(class_droplist, f_ptype2 = 1), "functions")
})

test_that("sv_wrap() methods must return a sub-element per value", {
  class_badwrap <- S7::new_S3_class("badwrap")
  method(sv_widths, class_badwrap) <- function(x, ...) nchar(unclass(x))
  method(sv_wrap, class_badwrap) <- function(x, value, ...) structure("xyz", class = "badwrap")
  sv <- unfurl(structure("ab", class = "badwrap"))
  expect_error(vctrs::vec_c(sv, "a"), "sub-element per value")
})
