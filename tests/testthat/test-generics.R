# Tests for the extension generics (sv_widths, sv_subindex) and their
# built-in defaults for class_list.

test_that("sv_widths returns correct integer widths", {
  toks <- new_tokens(c("ab", "xyz"))
  expect_equal(subvec::sv_widths(toks), c(2L, 3L))
})

# --------------------------------------------------------------------------
# class_list defaults
# --------------------------------------------------------------------------

test_that("sv_widths for class_list uses lengths()", {
  lst <- list(c(1, 2), c(3, 4, 5), c(6))
  expect_equal(subvec::sv_widths(lst), c(2L, 3L, 1L))
})

test_that("sv_subindex for class_list extracts the correct sub-elements", {
  lst <- list(c(10L, 20L), c(30L, 40L, 50L))
  sv  <- subvec::unfurl(lst)

  # sv has global indices 1:5 over 2 list elements of widths 2 and 3
  expect_equal(sv[[1L]], 10L)
  expect_equal(sv[[2L]], 20L)
  expect_equal(sv[[3L]], 30L)
  expect_equal(sv[[5L]], 50L)
})

test_that("class_list defaults use vctrs semantics", {
  # data frame element has width nrow
  df <- data.frame(a = 1:3, b = letters[1:3])
  lst <- list(df, 1:2)
  expect_equal(sv_widths(lst), c(3L, 2L))

  # Dates keep their class
  d <- list(as.Date("2020-01-01") + 0:1, as.Date("2021-05-05"))
  sv <- unfurl(d)
  expect_s3_class(sv[[2L]], "Date")
  expect_equal(sv[[2L]], as.Date("2020-01-02"))
  expect_equal(sv_subindex(d, c(1L, 2L), c(2L, 1L)),
               as.Date(c("2020-01-02", "2021-05-05")))
  expect_equal(format(sv)[3], "2021-05-05")

  # factors
  f <- list(factor(c("x", "y")), factor("x"))
  expect_equal(sv_subindex(f, c(1L, 1L), c(1L, 2L)), factor(c("x", "y")))

  # data frame rows
  rows <- sv_subindex(lst[1], c(1L, 1L), c(3L, 1L))
  expect_equal(rows, data.frame(a = c(3L, 1L), b = c("c", "a")))

  # rcrd
  r <- list(mock_norm(c(1, 2), c(1, 1)), mock_norm(5, 2))
  expect_equal(vctrs::field(sv_subindex(r, c(2L, 1L), c(1L, 2L)), "mu"), c(5, 2))
})

test_that("class_list defaults handle NA indices", {
  lst <- list(1:2, 3L)
  expect_equal(sv_subindex(lst, c(1L, NA, 1L), c(NA, 1L, 2L)), c(NA, NA, 2L))
  expect_equal(sv_subformat(lst, c(1L, NA), c(NA, 1L)), c(NA_character_, NA))
  d <- list(as.Date("2020-01-01"))
  expect_equal(sv_subindex(d, NA_integer_, 1L), as.Date(NA))
})

test_that("class_list sv_subslice groups by first appearance", {
  lst <- list(letters[1:3], 1:2)
  expect_equal(sv_subslice(lst, c(1L, 1L, 2L), c(3L, 1L, 2L)),
               list(c("c", "a"), 2L))
  expect_equal(sv_subslice(lst, c(2L, 1L, 2L, 1L), c(2L, 3L, 1L, 3L)),
               list(2:1, c("c", "c")))
  expect_error(sv_subslice(lst, c(1L, NA), c(1L, NA)), "missing")
  expect_equal(sv_subslice(lst, integer(), integer()), list())
  sv <- unfurl(lst)
  expect_equal(furl(sv[c(2:3, 4)]), list(letters[2:3], 1L))
})

test_that("unfurl(list) behaves like vecvec", {
  skip_if_not_installed("vecvec")
  lst <- list(1:2, letters[1:2])
  sv <- unfurl(lst)
  vv <- vecvec::vecvec(1:2, letters[1:2])
  expect_length(sv, length(vv))
  expect_equal(format(sv), format(vv))
  expect_equal(sv[[3L]], "a")
  expect_equal(sv[[1L]], 1L)
})
