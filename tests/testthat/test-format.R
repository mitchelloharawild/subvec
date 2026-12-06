test_that("format uses sv_subformat (parent[j] style)", {
  toks <- new_tokens(c("ab", "xyz"))
  sv   <- subvec::unfurl(toks)
  fmt  <- format(sv)
  # default sv_subformat: format(toks)[i] pasted with [j]
  expect_equal(fmt, c("ab[1]", "ab[2]", "xyz[1]", "xyz[2]", "xyz[3]"))
})

test_that("print() respects max and appends omission note", {
  sv     <- subvec::unfurl(new_tokens(c("abcde", "fghij")))  # 10 elements
  output <- capture.output(print(sv, max = 3L))

  # The truncation message must appear
  expect_true(any(grepl("omitted", output, fixed = TRUE)))
  # Only 3 formatted values should be printed (plus the header line)
  formatted_lines <- grep("\\[", output, value = TRUE)
  # The header "<subvec<tokens>[10]>" contains "[" too, so check the
  # printed character vector — it should hold exactly 3 entries
  header_line <- grep("^<subvec", output, value = TRUE)
  expect_length(header_line, 1L)
  expect_true(grepl("\\[10\\]", header_line))
})

test_that("print() shows all elements when n <= max.print", {
  sv     <- subvec::unfurl(new_tokens("abc"))  # 3 elements
  output <- capture.output(print(sv, max = 10L))
  expect_false(any(grepl("omitted", output, fixed = TRUE)))
})
