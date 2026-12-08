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

# Ordering comparisons (`<`, `<=`, `>`, `>=`) agree with sort()

# Expect the comparisons of `x` and `y` to agree with the ranks of their
# positions when sorted combined.
expect_compare_as_sorted <- function(x, y) {
  both <- vctrs::vec_c(x, y)
  n <- length(x)
  r <- xtfrm(both)
  rx <- r[seq_len(n)]
  ry <- r[n + seq_len(n)]
  expect_equal(x < y, rx < ry)
  expect_equal(x <= y, rx <= ry)
  expect_equal(x > y, rx > ry)
  expect_equal(x >= y, rx >= ry)
  # Sorted positions never decrease
  s <- sort(both)
  if (length(s) > 1L) expect_true(all(s[-length(s)] <= s[-1L]))
}

test_that("comparisons of subvecs agree with sort()", {
  t <- unfurl(new_tokens(c("ba", "ab")))
  expect_compare_as_sorted(t, rev(t))
  expect_equal(t < rev(t), c(FALSE, FALSE, TRUE, TRUE))
  expect_compare_as_sorted(t, unfurl(new_tokens(c("ab", "zz"))))

  l <- unfurl(list(c(3, 1), c(2, 0)))
  expect_compare_as_sorted(l, rev(l))
  expect_equal(l < rev(l), c(FALSE, TRUE, FALSE, TRUE))
  expect_compare_as_sorted(unfurl(list(2:1, c("b", "a"))), unfurl(list(c("a", "z"), 1:2)))

  m <- unfurl(c(mvn_3(), mvn_2()))[c(4, 1, 5, 2)]
  expect_compare_as_sorted(m, rev(m))
  # By first appearance in `@x`, as sort() orders them
  expect_equal(m < rev(m), c(FALSE, TRUE, FALSE, TRUE))
  expect_equal(format(sort(m)), c("MVN[3][1]", "MVN[3][2]", "MVN[2][1]", "MVN[2][2]"))
})

test_that("comparisons of different subvecs rank them combined", {
  a <- unfurl(mvn_2())
  b <- unfurl(mvn_3())[1:2]
  # Neither sorts first on its own, so the left one comes first, as it does
  # in sort(vec_c(a, b))
  expect_equal(a < b, c(TRUE, TRUE))
  expect_equal(b < a, c(TRUE, TRUE))
  expect_equal(a <= a, c(TRUE, TRUE))
  expect_equal(a[1] < a, c(FALSE, TRUE))
  expect_compare_as_sorted(a, b)
})

test_that("comparisons with missing positions are missing", {
  t <- class_subvec(new_tokens("ab"), i = c(1L, NA, 2L))
  expect_equal(t < t[c(3, 3, NA)], c(TRUE, NA, NA))
  expect_equal(t >= t, c(TRUE, NA, TRUE))
})

test_that("comparing with plain values agrees with sorting them combined", {
  t <- unfurl(new_tokens("ba"))
  r <- xtfrm(vctrs::vec_c(t, "b"))
  expect_equal(t < "b", r[1:2] < r[3])
  l <- unfurl(list(c(1, 5)))
  r <- xtfrm(vctrs::vec_c(l, 2))
  expect_equal(l < 2, r[1:2] < r[3])
  expect_equal(2 >= l, c(TRUE, FALSE))
})

test_that("equal furled objects at different positions of `@x` tie", {
  sv <- unfurl(c(mvn_2(), mvn_3(), mvn_2()))
  expect_equal(sv[1:2] == sv[6:7], c(TRUE, TRUE))
  expect_equal(xtfrm(sv)[1:2], xtfrm(sv)[6:7])
  expect_equal(sv[1:2] < sv[6:7], c(FALSE, FALSE))
  expect_equal(sv[1:2] <= sv[6:7], c(TRUE, TRUE))
  expect_equal(sv[6:7] > sv[1:2], c(FALSE, FALSE))

  # An order proxy that separates them (by position in `@x`) still ties them
  bag <- unfurl(new_wordbag(c("ab", "xy", "ab"), class = "positional_wordbag"))
  expect_equal(bag[1:2] == bag[5:6], c(TRUE, TRUE))
  expect_equal(xtfrm(bag), c(1L, 3L, 5L, 6L, 1L, 3L))
  expect_equal(order(bag), c(1L, 5L, 2L, 6L, 3L, 4L))
  expect_equal(vctrs::vec_order(bag), c(1L, 5L, 2L, 6L, 3L, 4L))
  expect_equal(format(sort(bag)), c("ab:a", "ab:a", "ab:b", "ab:b", "xy:x", "xy:y"))
  expect_equal(bag[5] < bag[1], FALSE)
  expect_equal(bag[5] <= bag[1], TRUE)
  expect_equal(bag[1] < bag[5], FALSE)
  expect_equal(bag[5] < bag[2], TRUE)
  expect_compare_as_sorted(bag, rev(bag))
})

test_that("vec_compare() agrees with `<` where vctrs can compare", {
  sign <- function(x, y) as.integer(x > y) - as.integer(x < y)
  t <- unfurl(new_tokens(c("ba", "ab")))
  u <- unfurl(new_tokens(c("ab", "ca")))
  expect_equal(vctrs::vec_compare(t, u), sign(t, u))
  expect_equal(vctrs::vec_compare(t, rev(t)), sign(t, rev(t)))

  l <- unfurl(list(c(3, 1), c(2, 0)))
  expect_equal(vctrs::vec_compare(l, rev(l)), sign(l, rev(l)))
  # Integers and doubles compare as numbers
  li <- unfurl(list(c(1L, 5L)))
  ld <- unfurl(list(c(2, 5)))
  expect_equal(vctrs::vec_compare(li, ld), c(-1L, 0L))
  expect_equal(vctrs::vec_compare(li, ld), sign(li, ld))
  expect_equal(vctrs::vec_compare(l[c(1, NA)], l[1:2]), c(0L, NA))

  bag <- unfurl(new_wordbag(c("ba", "ab"), class = "sorted_wordbag"))
  expect_equal(vctrs::vec_compare(bag, rev(bag)), sign(bag, rev(bag)))
})

test_that("vec_compare() errors for positions that only sort within a subvec", {
  m <- unfurl(mvn_2())
  expect_error(vctrs::vec_compare(m, m), "sv_subcompare")
  mixed <- unfurl(list(1L, "a"))
  expect_error(vctrs::vec_compare(mixed, mixed), "no common type")
  nested <- unfurl(list(list(1, 2)))
  expect_error(vctrs::vec_compare(nested, nested), "Can't compare")
  # They still sort
  expect_equal(order(mixed), 1:2)
  expect_equal(m < rev(m), c(TRUE, FALSE))
})

# match() and %in%

test_that("match() and %in% compare positions as vctrs does", {
  a <- unfurl(c(mvn_2(), mvn_3()))
  b <- unfurl(mvn_3())
  expect_equal(match(b, a), vctrs::vec_match(b, a))
  expect_equal(match(a, b), c(NA, NA, 1:3))
  expect_equal(a %in% b, c(FALSE, FALSE, TRUE, TRUE, TRUE))

  # Different MVNs that format the same don't match
  indep <- unfurl(mock_mvn(list(c(0, 0)), list(diag(2))))
  corr <- unfurl(mock_mvn(list(c(0, 0)), list(matrix(c(1, .5, .5, 1), 2))))
  expect_equal(format(indep), format(corr))
  expect_equal(match(indep, corr), c(NA_integer_, NA_integer_))

  # Values that format the same, and values of different types
  l <- unfurl(list(c(0.1 + 0.2, 0.3), 1L, 1, -0, 0))
  expect_equal(match(l, l), vctrs::vec_match(l, l))
  expect_equal(match(l, l), c(1L, 2L, 3L, 4L, 5L, 5L))

  t <- unfurl(new_tokens(c("ab", "b\u001fa")))
  expect_equal(match(t, t), vctrs::vec_match(t, t))
})

test_that("missing positions match each other", {
  sv <- class_subvec(mvn_2(), i = c(1L, NA))
  expect_equal(match(sv, sv[c(NA, 1)]), c(2L, 1L))
  expect_equal(match(class_subvec(NULL, i = NA_integer_), sv), 2L)
})

# as.list()

test_that("as.list() gives the value of each position", {
  sv <- unfurl(list(1:2, "a"))
  expect_equal(as.list(sv), list(1L, 2L, "a"))
  names(sv) <- c("x", "y", "z")
  expect_equal(as.list(sv), list(x = 1L, y = 2L, z = "a"))

  m <- unfurl(mvn_2())
  out <- as.list(m)
  expect_length(out, 2L)
  expect_equal(out[[2]], m[[2]])

  t <- class_subvec(new_tokens("ab"), i = c(2L, NA))
  expect_equal(as.list(t), list("b", NA_character_))
  expect_equal(as.list(class_subvec(NULL, i = NA_integer_)), list(NA))
  expect_equal(as.list(unfurl(list())), list())
})

test_that("rank() of orderable furled classes agrees with xtfrm()", {
  t <- unfurl(new_tokens(c("ba", "ab", "ba")))
  expect_equal(rank(t, ties.method = "min"), xtfrm(t))
  m <- unfurl(c(mvn_2(), mvn_3(), mvn_2()))
  expect_equal(vctrs::vec_rank(m), c(1L, 3L, 5L, 6L, 7L, 1L, 3L))
})
