# Merging furled elements (sv_merge(), sv_normalise()) and a subclass that is
# always canonical (sv_canonical()), as vecvec would be on subvec.

class_flatlist <- S7::new_class("flatlist", parent = class_subvec, package = "testpkg")
method(sv_canonical, class_flatlist) <- function(x, ...) sv_normalise(x)
sv_register(class_flatlist)
flatlist <- function(...) sv_normalise(class_flatlist(x = list(...)))

# The furled elements and index of a subvec.
elements <- function(x) unclass(S7::prop(x, "x"))
index_of <- function(x) {
  i <- as.integer(unclass(x))
  attributes(i) <- NULL
  i
}

test_that("sv_merge() leaves other furled types alone", {
  expect_null(sv_merge(letters, rep(TRUE, 26)))
  expect_null(sv_merge(mock_mvn(list(1:2), list(diag(2))), c(TRUE, FALSE)))
})

test_that("sv_merge() on a list merges by type, drops unused values and maps positions", {
  m <- sv_merge(list(1:2, "a", 3:4), c(TRUE, TRUE, TRUE, FALSE, TRUE))
  expect_identical(m$x, list(c(1L, 2L, 4L), "a"))
  expect_identical(m$map, c(1L, 2L, 4L, NA, 3L))
  # Nothing to do
  expect_null(sv_merge(list(1:2, "a"), rep(TRUE, 3)))
  expect_null(sv_merge(list(), logical()))
})

test_that("sv_merge() keeps types apart and ignores names", {
  x <- list(1:2, c(a = 3L), 1.5, factor("a"), factor("b"), factor("a"))
  m <- sv_merge(x, rep(TRUE, 7))
  expect_length(m$x, 4L)
  expect_identical(m$x[[1L]], c(1L, 2L, a = 3L))
  expect_identical(m$x[[3L]], factor(c("a", "a")))
  expect_identical(m$map, c(1L, 2L, 3L, 4L, 5L, 7L, 6L))
})

test_that("sv_merge() turns untyped NA elements into missing positions", {
  m <- sv_merge(list(1:2, NA, 3L), rep(TRUE, 4))
  expect_identical(m$x, list(1:3))
  expect_identical(m$map, c(1L, 2L, NA, 3L))
  # ... unless they're all there is
  expect_identical(sv_merge(list(NA, NA), c(TRUE, TRUE))$x, list(c(NA, NA)))
})

test_that("sv_normalise() keeps values, layout and class", {
  x <- unfurl(list(1:2, letters[1:2], 3:4, NA))
  names(x) <- paste0("p", 1:7)
  n <- sv_normalise(x)
  expect_s3_class(n, class(x), exact = TRUE)
  expect_identical(names(n), names(x))
  expect_identical(elements(n), list(1:4, c("a", "b")))
  expect_identical(index_of(n), c(1L, 2L, 5L, 6L, 3L, 4L, NA))
  expect_identical(unname(n[1:6] == x[1:6]), rep(TRUE, 6))

  m <- unfurl(list(1:2, 3:4))
  dim(m) <- c(2L, 2L)
  expect_identical(dim(sv_normalise(m)), c(2L, 2L))

  # Already canonical, all missing, prototypes
  y <- unfurl(list(1:3))
  expect_identical(sv_normalise(y), y)
  expect_identical(sv_normalise(class_subvec()), class_subvec())
  expect_length(elements(sv_normalise(y[c(NA, NA)])), 0L)
  expect_error(sv_normalise(1:3), "must be a <subvec>")
})

test_that("sv_normalise() drops unused sub-elements of lists only", {
  x <- unfurl(list(1:10))[c(2, 9)]
  expect_identical(elements(x), list(1:10))
  expect_identical(elements(sv_normalise(x)), list(c(2L, 9L)))

  v <- unfurl(mock_mvn(list(1:2, 3:4), list(diag(2), diag(2))))[c(1, 4)]
  expect_identical(sv_normalise(v), v)
})

test_that("sv_normalise() checks the map from sv_merge()", {
  bad <- new_wordbag(c("a", "b"), class = "bad_wordbag")
  method(sv_merge, S7::new_S3_class(c("bad_wordbag", "wordbag"))) <-
    function(x, used, ...) list(x = x, map = 99L)
  expect_error(sv_normalise(unfurl(bad)), "must return a `map`")
})

test_that("plain list subvecs keep their elements", {
  x <- unfurl(list(1:2, 3:4))
  expect_identical(furl(x[c(1, 3)]), list(1L, 3L))
  expect_identical(furl(unfurl(list(1:2, 3:4, 5L))), list(1:2, 3:4, 5L))
})

test_that("a canonical subclass stays canonical through operations", {
  x <- flatlist(1:3, "a", 4:5, NA)
  expect_identical(elements(x), list(1:5, "a"))

  # Subsetting drops unused values
  expect_identical(elements(x[c(5, 2)]), list(c(2L, 4L)))
  expect_identical(elements(x[4]), list("a"))
  expect_identical(elements(vctrs::vec_slice(x, c(1, 1))), list(1L))

  # Combining merges
  y <- vctrs::vec_c(x, flatlist(6L, "b"))
  expect_s3_class(y, class(x), exact = TRUE)
  expect_identical(elements(y), list(c(1:5, 6L), c("a", "b")))
  expect_identical(elements(c(x, x)), list(c(1:5, 1:5), c("a", "a")))

  # With other types (wrapped as list elements), and replacement
  z <- vctrs::vec_c(x, 7L, "c")
  expect_identical(elements(z), list(c(1:5, 7L), c("a", "c")))
  x2 <- x
  x2[1] <- 10L
  expect_identical(elements(x2), list(c(2:5, 10L), "a"))
  expect_identical(subvalues(x2[1:3]), c(10L, 2L, 3L))

  # Arithmetic results are re-merged
  w <- flatlist(1:2, 3.5)
  expect_identical(elements(w + 1), list(c(2, 3, 4.5)))
  expect_identical(subvalues(w * w), c(1, 4, 12.25))

  # Missing positions, arrays, rep
  expect_identical(elements(vctrs::vec_init(x, 2)), list())
  expect_identical(elements(rep(x[c(1, 4)], 3)), list(1L, "a"))
  m <- x[1:4]
  dim(m) <- c(2L, 2L)
  expect_identical(elements(t(m)), list(1:3, "a"))
  expect_identical(furl(x[!is.na(x)]), list(1:5, "a"))
})

test_that("merging gives the speed of a single element", {
  skip_on_cran()
  v <- as.double(seq_len(2e4))
  x <- unfurl(unname(split(v, rep(seq_len(2e3), each = 10))))
  n <- sv_normalise(x)
  expect_length(elements(n), 1L)
  expect_identical(subvalues(n + n), subvalues(x + x))
  expect_identical(sort(n[rev(seq_along(n))]) == n, rep(TRUE, length(n)))
})
