# Identity of positions: (furled element, position within it)

test_that("variates of one MVN are not equal", {
  sv <- unfurl(mock_mvn(list(c(0, 0)), list(diag(2))))
  expect_false(vctrs::vec_equal(sv[1], sv[2]))
  expect_length(vctrs::vec_unique(sv), 2L)
  expect_length(unique(sv), 2L)
  expect_equal(duplicated(sv), c(FALSE, FALSE))
})

test_that("a variate of independent and correlated MVNs are not equal", {
  indep <- unfurl(mock_mvn(list(c(0, 0)), list(diag(2))))
  corr <- unfurl(mock_mvn(list(c(0, 0)), list(matrix(c(1, .5, .5, 1), 2))))
  expect_false(vctrs::vec_equal(indep[1], corr[1]))
  expect_false(indep[1] == corr[1])
})

test_that("the same variate of identical MVNs is equal", {
  a <- unfurl(mvn_2())
  b <- unfurl(mvn_2())
  expect_equal(vctrs::vec_equal(a, b), c(TRUE, TRUE))
  expect_equal(vctrs::vec_equal(a, b[2:1]), c(FALSE, FALSE))
  expect_equal(a == b, c(TRUE, TRUE))
})

test_that("vec_match, vec_in and duplicated work across subvecs", {
  a <- unfurl(c(mvn_2(), mvn_3()))
  b <- unfurl(mvn_3())
  expect_equal(vctrs::vec_match(b, a), 3:5)
  expect_equal(vctrs::vec_match(a, b), c(NA, NA, 1:3))
  expect_equal(vctrs::vec_in(a, b), c(FALSE, FALSE, TRUE, TRUE, TRUE))

  # Combining keeps two copies of the furled element; positions still match
  ab <- c(a, b)
  expect_equal(duplicated(ab), rep(c(FALSE, TRUE), c(5, 3)))
  expect_equal(duplicated(ab, fromLast = TRUE), rep(c(FALSE, TRUE, FALSE), c(2, 3, 3)))
  expect_equal(anyDuplicated(ab), 6L)
  expect_equal(anyDuplicated(a), 0L)
  expect_equal(format(unique(ab)), format(a))
  expect_equal(vctrs::vec_unique_count(ab), 5L)
})

test_that("missing positions are detected and equal to each other", {
  sv <- class_subvec(mvn_2(), i = c(1L, NA, 2L, NA))
  expect_equal(vctrs::vec_detect_missing(sv), c(FALSE, TRUE, FALSE, TRUE))
  expect_equal(vctrs::vec_duplicate_detect(sv), c(FALSE, TRUE, FALSE, TRUE))
  expect_true(vctrs::vec_equal(sv[2], unfurl(mvn_3())[NA_integer_], na_equal = TRUE))
  all_na <- class_subvec(NULL, i = c(NA_integer_, NA_integer_))
  expect_equal(vctrs::vec_detect_missing(all_na), c(TRUE, TRUE))
})

# Ordering

test_that("positions sort by furled element, then position within it", {
  sv <- unfurl(new_tokens(c("ba", "ab")))
  expect_equal(format(sort(sv)), c("ab[1]", "ab[2]", "ba[1]", "ba[2]"))
  expect_equal(order(sv), c(3L, 4L, 1L, 2L))
  expect_equal(vctrs::vec_order(sv), c(3L, 4L, 1L, 2L))
  expect_equal(xtfrm(sv), c(3L, 4L, 1L, 2L))
  expect_equal(format(sort(sv, decreasing = TRUE)), c("ba[2]", "ba[1]", "ab[2]", "ab[1]"))
})

test_that("missing positions sort last", {
  sv <- class_subvec(new_tokens(c("ba", "ab")), i = c(1L, NA, 3L))
  expect_equal(order(sv), c(3L, 1L, 2L))
  expect_equal(format(sort(sv, na.last = TRUE)), c("ab[1]", "ba[1]", NA))
})

test_that("furled classes vctrs can't compare sort by first appearance", {
  x <- c(mvn_3(), mvn_2())
  sv <- unfurl(x)[c(4, 1, 5, 2)]
  expect_equal(format(sort(sv)), c("MVN[3][1]", "MVN[3][2]", "MVN[2][1]", "MVN[2][2]"))
  expect_error(vctrs::vec_compare(sv, sv), "Can't compare")
})

test_that("a list sorts by the values of its sub-elements", {
  sv <- unfurl(list(c(3, 1), c(2, 0)))
  expect_equal(order(sv), c(4L, 2L, 3L, 1L))

  # No common type: by type, then by value
  sv <- unfurl(list(c(2L, 1L), c("b", "a")))
  expect_equal(order(sv), c(2L, 1L, 4L, 3L))
  sv <- class_subvec(list(c(2L, 1L), c("b", "a")), i = c(3L, NA, 1L, 2L))
  # Character comes first: it appears first
  expect_equal(order(sv), c(1L, 4L, 3L, 2L))
})

test_that("positions of a list are equal when their values are equal", {
  sv <- unfurl(list(1:2, c(1L, 5L)))
  expect_equal(sv == sv[c(3, 3, 3, 3)], c(TRUE, FALSE, TRUE, FALSE))
  expect_equal(vctrs::vec_duplicate_detect(sv), c(TRUE, FALSE, TRUE, FALSE))
  expect_equal(vctrs::vec_unique_loc(sv), c(1L, 2L, 4L))
  expect_equal(duplicated(sv), c(FALSE, FALSE, TRUE, FALSE))
  expect_equal(vctrs::vec_match(sv, sv[c(4, 3)]), c(2L, NA, 2L, 1L))
  expect_length(unique(sv), 3L)

  skip_if_not_installed("vecvec")
  vv <- vecvec::vecvec(1:2, c(1L, 5L))
  expect_equal(duplicated(sv), duplicated(vv))
})

test_that("list values of different types are different", {
  sv <- unfurl(list(1L, 1, "1", NA, NA_character_, as.Date("1970-01-02")))
  expect_equal(vctrs::vec_unique_count(sv), 5L)
  expect_equal(vctrs::vec_unique_loc(sv), c(1L, 2L, 3L, 4L, 6L))
})

test_that("list values compare across subvecs", {
  a <- unfurl(list(1:2, letters[1:2]))
  b <- unfurl(list(c(2L, 9L), c("b", "z"), 1L))
  expect_equal(vctrs::vec_equal(a[c(2, 4)], b[c(1, 3)]), c(TRUE, TRUE))
  expect_equal(vctrs::vec_in(a, b), c(TRUE, TRUE, FALSE, TRUE))
  # positions of a list aren't identified by their furled element
  expect_equal(vctrs::vec_equal(unfurl(list(1:2))[1], unfurl(list(2:3, 1L))[3]), TRUE)
  expect_equal(vctrs::vec_equal(unfurl(list(1:2))[1], unfurl(list(1:2, 7L))[1]), TRUE)
})

test_that("list data frame values compare by value", {
  sv <- unfurl(list(data.frame(a = 1:2), data.frame(a = c(2L, 1L))))
  expect_equal(vctrs::vec_duplicate_detect(sv), rep(TRUE, 4))
})

test_that("MVN positions keep identity semantics", {
  a <- unfurl(mock_mvn(list(c(0, 0)), list(diag(2))))
  expect_equal(vctrs::vec_unique_count(a), 2L)
  expect_equal(vctrs::vec_unique_count(c(a, a)), 2L)
  expect_true("j" %in% names(vctrs::vec_proxy_equal(a)))
  expect_false("type" %in% names(vctrs::vec_proxy_equal(a)))
})
