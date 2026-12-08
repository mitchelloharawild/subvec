test_that("class() doesn't contain integer and a subvec isn't numeric", {
  sv <- subvec::unfurl(new_tokens(c("ab", "xyz")))
  expect_false("integer" %in% class(sv))
  expect_false(inherits(sv, "integer"))
  expect_false(is.numeric(sv))
  expect_identical(typeof(sv), "integer")
})

test_that("class_subvec() takes the index as `i`", {
  sv <- subvec::class_subvec(new_tokens(c("ab", "xyz")), i = c(5L, 1L))
  expect_equal(format(sv), c("xyz[3]", "ab[1]"))
})

test_that("the validator rejects indices outside the furled sub-elements", {
  toks <- new_tokens(c("ab", "xyz"))
  expect_error(subvec::class_subvec(toks, i = 6L), "1:5")
  expect_error(subvec::class_subvec(toks, i = 0L), "1:5")
  expect_error(subvec::class_subvec(toks, i = c(NA, -1L)), "1:5")
  expect_no_error(subvec::class_subvec(toks, i = c(NA, 5L)))
})

test_that("the validator rejects non-missing indices with no furled vector", {
  expect_error(subvec::class_subvec(NULL, i = 1L), "no sub-elements")
  expect_error(subvec::class_subvec(new_tokens(character()), i = 1L), "no sub-elements")
  # Missing positions (as from vctrs::vec_init()) need no furled values
  sv <- subvec::class_subvec(NULL, i = c(NA_integer_, NA_integer_))
  expect_equal(length(sv), 2L)
})

test_that("setting @x keeps the global indices", {
  sv <- subvec::unfurl(new_tokens(c("ab", "xyz")))[c(1, 5)]
  sv@x <- new_tokens(c("pqrst"))
  expect_equal(format(sv), c("pqrst[1]", "pqrst[5]"))
  expect_equal(subvec:::sv_breaks(sv), c(0L, 5L))
})

test_that("setting @x errors if it has too few sub-elements", {
  sv <- subvec::unfurl(new_tokens(c("ab", "xyz")))
  expect_error(sv@x <- new_tokens("ab"), "sub-element 5")
  # Unreferenced trailing sub-elements may be dropped
  sv <- sv[1:2]
  sv@x <- new_tokens("cd")
  expect_equal(format(sv), c("cd[1]", "cd[2]"))
})

test_that("widths aren't stored, only the furled vector and layout", {
  toks <- new_tokens(c("ab", "xyz"))
  sv <- subvec::unfurl(toks)
  at <- names(attributes(sv))
  expect_setequal(at[!startsWith(at, "_S7")], c("x", "class"))
  expect_equal(subvec:::sv_breaks(sv), c(0L, 2L, 5L))

  both <- c(sv, subvec::unfurl(new_tokens("pq")))
  expect_equal(subvec:::sv_breaks(both), c(0L, 2L, 5L, 7L))

  sliced <- vctrs::vec_slice(both, c(7L, 1L))
  expect_null(attr(sliced, "subvec_breaks"))
  expect_equal(subvec:::sv_breaks(sliced), c(0L, 2L, 4L))
})

test_that("decoding follows changes to the attributes of @x", {
  sv <- subvec::unfurl(new_tokens(c("ab", "xyz")))
  # Bypassing the property (as C code copying attributes might) can't leave
  # stale widths behind.
  attr(sv, "x") <- new_tokens(c("xyz", "ab"))
  expect_equal(format(sv), c("xyz[1]", "xyz[2]", "xyz[3]", "ab[1]", "ab[2]"))
})

test_that("unfurl() doesn't compute the widths itself", {
  calls <- 0L
  counted <- S7::new_class("counted_tokens2", parent = class_tokens)
  method(sv_widths, counted) <- function(x, ...) {
    calls <<- calls + 1L
    nchar(S7::S7_data(x))
  }
  sv <- subvec::unfurl(counted(c("ab", "xyz")))
  # Once for the default index of the constructor, once in the validator.
  expect_equal(calls, 2L)
  expect_length(sv, 5L)
})

test_that("modelling errors rather than fitting on the index", {
  sv <- subvec::unfurl(new_tokens(c("ab", "xyz")))
  df <- data.frame(y = c(1, 3, 2, 5, 4))
  df$s <- sv
  expect_error(stats::model.frame(~ s, df), "Can't use `s` in a model")
  expect_error(stats::lm(y ~ s, df), "subvec")
})

test_that("only R/layout.R reads the data or attributes of a subvec directly", {
  # The sources are only available when testing from the package directory.
  src <- test_path("..", "..", "R")
  skip_if_not(dir.exists(src))
  files <- setdiff(list.files(src, pattern = "[.]R$", full.names = TRUE), file.path(src, "layout.R"))
  code <- unlist(lapply(files, function(f) {
    lines <- readLines(f)
    lines <- lines[!grepl("^\\s*#", lines)]
    paste0(basename(f), ": ", lines)
  }))
  # Reading the data, or the furled vector attribute, of an object
  expect_identical(grep("S7_data\\(|attr\\([^,]+, \"x\"|sv_x_attr|@x\\b", code, value = TRUE), character())
  # attributes() of subvecs (x, sv, e1, target, ...) rather than of plain values
  expect_identical(
    grep("attributes\\((x|sv|e1|e2|target|current|object|z)\\)", code, value = TRUE),
    character()
  )
})
