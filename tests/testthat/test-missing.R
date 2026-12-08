# Subvecs whose positions are all missing, with no furled vector (`@x` is NULL)

na_subvec <- function(n = 2L) class_subvec(NULL, i = rep(NA_integer_, n))

test_that("an all-missing subvec may have no furled vector", {
  sv <- na_subvec()
  expect_true(is_subvec(sv))
  expect_null(sv@x)
  expect_equal(is.na(sv), c(TRUE, TRUE))
  expect_equal(subvec:::sv_breaks(sv), 0L)
})

test_that("[ works on an all-missing subvec", {
  sv <- na_subvec(3L)
  expect_null(sv[2]@x)
  expect_length(sv[c(3, NA, 1)], 3L)
  expect_length(sv[0], 0L)
  expect_equal(is.na(sv[5]), TRUE)
  expect_equal(format(sv[1:2]), c(NA_character_, NA_character_))
  expect_equal(vctrs::vec_size(vctrs::vec_slice(sv, c(1, 1, 2, 2))), 4L)
})

test_that("c() combines all-missing subvecs with others", {
  sv <- na_subvec()
  out <- c(sv, sv)
  expect_length(out, 4L)
  expect_null(out@x)

  tok <- unfurl(new_tokens("ab"))
  out <- c(sv, tok)
  expect_equal(out@x, new_tokens("ab"))
  expect_equal(format(out), c(NA, NA, "ab[1]", "ab[2]"))
  out <- c(tok, sv)
  expect_equal(format(out), c("ab[1]", "ab[2]", NA, NA))
})

test_that("vec_c() combines all-missing subvecs with others", {
  sv <- na_subvec()
  out <- vctrs::vec_c(sv, sv)
  expect_length(out, 4L)
  expect_null(out@x)

  mvn <- unfurl(mvn_2())
  out <- vctrs::vec_c(sv, mvn, sv[1])
  expect_s3_class(out@x, "mock_mvn")
  expect_equal(format(out), c(NA, NA, "MVN[2][1]", "MVN[2][2]", NA))
  expect_equal(vctrs::vec_ptype(vctrs::vec_c(sv, sv))@x, NULL)
})

test_that("vec_init() of an all-missing subvec", {
  init <- vctrs::vec_init(na_subvec(), 3L)
  expect_length(init, 3L)
  expect_null(init@x)
  expect_equal(is.na(init), rep(TRUE, 3))
  expect_length(vctrs::vec_init(na_subvec(0L), 0L), 0L)
})

test_that("format() and print() of an all-missing subvec", {
  sv <- na_subvec()
  expect_equal(format(sv), c(NA_character_, NA_character_))
  expect_equal(as.character(sv), c(NA_character_, NA_character_))
  expect_output(print(sv), "subvec<\\?>\\[2\\]")
})

test_that("missing positions match each other in joins", {
  sv <- na_subvec()
  tok <- unfurl(new_tokens("ab"))
  haystack <- c(tok, sv[1])

  expect_equal(vctrs::vec_match(sv, sv), c(1L, 1L))
  expect_equal(vctrs::vec_match(sv, haystack), c(3L, 3L))
  expect_equal(vctrs::vec_match(sv, haystack, na_equal = FALSE), c(NA_integer_, NA_integer_))
  expect_equal(vctrs::vec_in(c(tok[2], sv[1]), haystack), c(TRUE, TRUE))
  expect_length(unique(sv), 1L)

  # A join on a data frame key column, as dplyr does
  x <- vctrs::data_frame(key = c(tok, sv[1]), a = 1:3)
  y <- vctrs::data_frame(key = c(sv[1], tok[1]), b = c("na", "a"))
  m <- vctrs::vec_locate_matches(x["key"], y["key"])
  expect_equal(m$needles, c(1L, 2L, 3L))
  expect_equal(m$haystack, c(2L, NA, 1L))
  key_only <- vctrs::vec_locate_matches(x["key"], y["key"], incomplete = NA)
  expect_equal(key_only$haystack, c(2L, NA, NA))
})

test_that("[<- assigns missing positions", {
  tok <- unfurl(new_tokens(c("ab", "xyz")))
  tok[1:2] <- na_subvec(1L)
  expect_equal(format(tok), c(NA, NA, "xyz[1]", "xyz[2]", "xyz[3]"))
  expect_equal(tok@x, new_tokens("xyz"))
  tok[3:5] <- NA
  expect_equal(is.na(tok), rep(TRUE, 5))
  expect_equal(subvec:::sv_breaks(tok), 0L)
})
