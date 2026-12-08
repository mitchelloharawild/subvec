# Furled vectors that vctrs treats as scalars (only `[` and `length()`)

test_that("the wordbag fixture is a scalar to vctrs", {
  expect_false(vctrs::obj_is_vector(new_wordbag(c("ab", "xyz"))))
})

test_that("unfurl() and format() work with a scalar furled vector", {
  sv <- unfurl(new_wordbag(c("ab", "xyz")))
  expect_length(sv, 5L)
  expect_equal(format(sv), c("ab:a", "ab:b", "xyz:x", "xyz:y", "xyz:z"))
  expect_equal(sv[[4L]], "y")
  expect_equal(subvalues(sv), c("a", "b", "x", "y", "z"))
  expect_output(print(sv), "subvec<wordbag>\\[5\\]")
})

test_that("[ slices a scalar furled vector with `[`", {
  sv <- unfurl(new_wordbag(c("ab", "xyz", "pq")))
  sub <- sv[c(6, NA, 1)]
  expect_equal(sub@x, new_wordbag(c("ab", "pq")))
  expect_equal(format(sub), c("pq:p", NA, "ab:a"))

  sub <- vctrs::vec_slice(sv, 4:5)
  expect_equal(sub@x, new_wordbag("xyz"))
  expect_equal(format(sub), c("xyz:y", "xyz:z"))

  expect_equal(sv[0]@x, new_wordbag(character()))
})

test_that("c() and vec_c() combine scalar furled vectors with their c()", {
  a <- unfurl(new_wordbag(c("ab", "xyz")))
  b <- unfurl(new_wordbag("pq"))
  out <- c(a[2], b)
  expect_equal(out@x, new_wordbag(c("ab", "pq")))
  expect_equal(format(out), c("ab:b", "pq:p", "pq:q"))

  out <- vctrs::vec_c(a[5], NA, b[2])
  expect_equal(out@x, new_wordbag(c("xyz", "pq")))
  expect_equal(format(out), c("xyz:z", NA, "pq:q"))

  init <- vctrs::vec_init(a, 2)
  expect_equal(init@x, new_wordbag(character()))
  expect_equal(format(init), c(NA_character_, NA_character_))
  expect_equal(vctrs::vec_ptype(a)@x, new_wordbag(character()))
})

test_that("[<- and length<- work with scalar furled vectors", {
  sv <- unfurl(new_wordbag(c("ab", "xyz")))
  sv[1:2] <- unfurl(new_wordbag("pq"))
  expect_equal(format(sv), c("pq:p", "pq:q", "xyz:x", "xyz:y", "xyz:z"))
  expect_equal(sv@x, new_wordbag(c("xyz", "pq")))
  length(sv) <- 6L
  expect_true(is.na(sv[6]))
})

test_that("furl() works with scalar furled vectors", {
  sv <- unfurl(new_wordbag(c("ab", "xyz")))
  expect_equal(furl(sv), new_wordbag(c("ab", "xyz")))
  expect_equal(furl(sv[c(5, 4, 1)]), new_wordbag(c("zy", "a")))
})

test_that("sv_apply() slices scalar furled vectors with `[`", {
  sv <- unfurl(new_wordbag(c("ab", "xyz", "pq")))
  seen <- NULL
  chars <- function(b) {
    seen <<- b
    lapply(wordbag_words(b), function(w) strsplit(w, "")[[1L]])
  }
  out <- sv_apply(sv[c(6, 1, NA)], chars, .part = sv_part_index)
  expect_equal(seen, new_wordbag(c("ab", "pq")))
  expect_equal(out, c("p", "a", NA))
})

test_that("comparing positions of a scalar furled vector points to the generics", {
  sv <- unfurl(new_wordbag(c("ab", "xyz")))
  expect_error(sv == sv, "sv_subequal")
  expect_error(unique(sv), "treats <wordbag> as a scalar")
  expect_error(vctrs::vec_order(sv), "sv_suborder")
  expect_error(vctrs::vec_compare(sv, sv), "Can't compare positions")
  expect_snapshot(error = TRUE, vctrs::vec_equal(sv, sv))
})

test_that("sv_subequal() and sv_suborder() methods compare scalar furled vectors", {
  sv <- unfurl(new_wordbag(c("ba", "ab"), class = "sorted_wordbag"))
  both <- c(sv, sv[3:4])
  expect_equal(both == c(sv, sv[1:2]), c(rep(TRUE, 4), FALSE, FALSE))
  expect_length(unique(both), 4L)
  expect_equal(format(sort(sv)), c("ab:a", "ab:b", "ba:b", "ba:a"))
})
