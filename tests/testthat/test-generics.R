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
