test_that("c() combines two subvecs, preserving class and remapping indices", {
  sv1 <- subvec::unfurl(new_tokens(c("ab", "xyz")))  # indices 1:5
  sv2 <- subvec::unfurl(new_tokens(c("p", "qr")))    # indices 1:3

  combined <- c(sv1, sv2)

  expect_true(subvec::is_subvec(combined))
  expect_equal(length(combined), 8L)  # 5 + 3

  # Inner furled vector should be all four tokens concatenated
  expect_equal(combined@x, new_tokens(c("ab", "xyz", "p", "qr")))

  # Materialised values should be the individual characters in order
  expect_equal(format(combined),
               c("ab[1]", "ab[2]", "xyz[1]", "xyz[2]", "xyz[3]",
                 "p", "qr[1]", "qr[2]"))
})

test_that("c() correctly offsets global indices for the second subvec", {
  sv1 <- subvec::unfurl(new_tokens(c("ab", "xyz")))  # total width 5
  sv2 <- subvec::unfurl(new_tokens(c("p", "qr")))    # total width 3

  combined <- c(sv1, sv2)

  # Raw global indices: sv1 contributes 1:5; sv2 should be shifted by 5
  raw_idx <- subvec:::sv_index_bare(combined)
  expect_equal(raw_idx[1:5], 1:5)
  expect_equal(raw_idx[6:8], 6:8)  # 1, 2, 3 shifted by 5

  # [[ extraction should resolve correctly after offset
  expect_equal(combined[[6L]], "p")
  expect_equal(combined[[7L]], "q")
  expect_equal(combined[[8L]], "r")
})

test_that("c() on three subvecs applies cumulative offsets", {
  sv1 <- subvec::unfurl(new_tokens("ab"))    # width 2
  sv2 <- subvec::unfurl(new_tokens("xyz"))   # width 3
  sv3 <- subvec::unfurl(new_tokens("d"))     # width 1

  combined <- c(sv1, sv2, sv3)
  expect_equal(length(combined), 6L)
  expect_equal(combined[[6L]], "d")
})
