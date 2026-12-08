sv_list <- function() unfurl(list(1:3, letters[1:3]))
sv_toks <- function() unfurl(new_tokens("ab", "xyz"))

# dim<- / dimnames<- / array() -------------------------------------------------

test_that("dim<- and dimnames<- set the layout of a subvec", {
  x <- sv_list()
  dim(x) <- c(2L, 3L)
  expect_true(is_subvec(x))
  expect_identical(dim(x), c(2L, 3L))
  expect_identical(length(x), 6L)
  dimnames(x) <- list(c("a", "b"), NULL)
  expect_identical(dimnames(x), list(c("a", "b"), NULL))
  expect_identical(x[[3L]], 3L)

  dim(x) <- NULL
  expect_null(dim(x))
  expect_null(dimnames(x))
  expect_identical(format(x), format(sv_list()))
})

test_that("array() and as.matrix() keep the subvec (via as.vector())", {
  m <- array(sv_list(), dim = c(2L, 3L), dimnames = list(c("a", "b"), NULL))
  expect_true(is_subvec(m))
  expect_identical(dim(m), c(2L, 3L))
  expect_identical(dimnames(m), list(c("a", "b"), NULL))
  expect_identical(m[[4L]], "a")

  # Recycled
  a <- array(sv_list()[1:2], dim = c(2L, 2L, 2L))
  expect_identical(dim(a), c(2L, 2L, 2L))
  expect_identical(as.character(a), rep(c("1", "2"), 4L))

  cm <- as.matrix(sv_toks())
  expect_true(is_subvec(cm))
  expect_identical(dim(cm), c(5L, 1L))
})

test_that("as.vector() drops the layout, or converts to other modes", {
  m <- array(sv_list(), dim = c(2L, 3L))
  v <- as.vector(m)
  expect_true(is_subvec(v))
  expect_null(dim(v))
  expect_identical(format(v), format(sv_list()))
  expect_identical(as.vector(m, "list"), as.list(sv_list()))
  expect_identical(as.vector(m, "character"), c("1", "2", "3", "a", "b", "c"))
  expect_identical(as.vector(sv_toks(), "character"), as.character(sv_toks()))
})

# Matrix subsetting and replacement ---------------------------------------------

test_that("matrix subsetting keeps dims and values", {
  m <- array(sv_list(), dim = c(2L, 3L), dimnames = list(c("r1", "r2"), c("x", "y", "z")))
  row <- m[1, ]
  expect_true(is_subvec(row))
  expect_null(dim(row))
  expect_identical(names(row), c("x", "y", "z"))
  expect_identical(as.character(row), c("1", "3", "b"))

  col <- m[, 2, drop = FALSE]
  expect_identical(dim(col), c(2L, 1L))
  expect_identical(dimnames(col), list(c("r1", "r2"), "y"))
  expect_identical(as.character(col), c("3", "a"))
  # Unreferenced furled elements are dropped
  expect_length(col@x, 2L)

  expect_identical(m["r2", "z"][[1L]], "c")
})

test_that("matrix replacement keeps dims and dimnames", {
  m <- array(sv_list(), dim = c(2L, 3L), dimnames = list(c("r1", "r2"), NULL))
  m[1, 2] <- 99
  expect_identical(dim(m), c(2L, 3L))
  expect_identical(dimnames(m), list(c("r1", "r2"), NULL))
  expect_identical(m[[3L]], 99)
  expect_identical(m[[4L]], "a")

  m[, 3] <- sv_list()[1:2]
  expect_identical(as.character(m[, 3]), c("1", "2"))

  a <- array(sv_list(), dim = c(1L, 2L, 3L))
  a[1, 2, 3] <- "q"
  expect_identical(a[[6L]], "q")
  expect_identical(dim(a), c(1L, 2L, 3L))
})

test_that("is.na() keeps the dims", {
  m <- array(sv_list(), dim = c(2L, 3L))
  m[2, 2] <- NA
  expect_identical(is.na(m), matrix(c(FALSE, FALSE, FALSE, TRUE, FALSE, FALSE), 2L))
})

# format / print ----------------------------------------------------------------

test_that("format() keeps dim, dimnames and names", {
  m <- array(sv_list(), dim = c(2L, 3L), dimnames = list(c("a", "b"), NULL))
  f <- format(m)
  expect_identical(dim(f), c(2L, 3L))
  expect_identical(dimnames(f), list(c("a", "b"), NULL))
  expect_identical(unname(f[2, 3]), "c")

  x <- sv_list()
  names(x) <- letters[1:6]
  expect_identical(names(format(x)), letters[1:6])
  expect_null(names(as.character(x)))
})

test_that("a subvec matrix prints as a matrix", {
  m <- array(sv_list(), dim = c(2L, 3L), dimnames = list(c("a", "b"), NULL))
  expect_snapshot({
    print(m)
    print(m, max = 3L)
    print(array(sv_list(), dim = c(1L, 3L, 2L)))
  })
})

# t() / aperm() -------------------------------------------------------------------

test_that("t() transposes the index", {
  m <- array(sv_list(), dim = c(2L, 3L), dimnames = list(c("a", "b"), NULL))
  tm <- t(m)
  expect_true(is_subvec(tm))
  expect_identical(dim(tm), c(3L, 2L))
  expect_identical(dimnames(tm), list(NULL, c("a", "b")))
  expect_identical(format(tm), t(format(m)))
  expect_identical(t(t(m)), m)

  # A vector becomes a row
  expect_identical(dim(t(sv_list())), c(1L, 6L))
})

test_that("aperm() permutes the index", {
  a <- array(sv_list(), dim = c(1L, 2L, 3L))
  p <- aperm(a, c(3L, 1L, 2L))
  expect_identical(dim(p), c(3L, 1L, 2L))
  expect_identical(format(p), aperm(format(a), c(3L, 1L, 2L)))
  expect_identical(format(aperm(a)), aperm(format(a)))
})

# cbind() / rbind() / sv_abind() ----------------------------------------------

test_that("cbind() and rbind() bind subvecs as base R binds vectors", {
  x <- sv_list()
  r <- cbind(x[1:3], x[4:6])
  expect_true(is_subvec(r))
  expect_identical(dim(r), c(3L, 2L))
  expect_identical(format(r), unname(cbind(format(x[1:3]), format(x[4:6]))))

  r <- rbind(x[1:3], x[4:6])
  expect_identical(dim(r), c(2L, 3L))
  expect_identical(format(r), unname(rbind(format(x[1:3]), format(x[4:6]))))
})

test_that("binding combines the furled vectors as c() does", {
  x <- sv_list()
  y <- unfurl(list(c(TRUE, FALSE)))
  r <- cbind(x[1:2], y)
  expect_identical(r@x, c(x[1:2], y)@x)
  expect_identical(dim(r), c(2L, 2L))
  expect_identical(as.list(r), base::c(as.list(x[1:2]), as.list(y)))

  toks <- sv_toks()
  r <- rbind(toks[1:2], toks[3:4])
  expect_identical(r@x, new_tokens("ab", "xyz"))
  expect_identical(format(r), unname(rbind(format(toks[1:2]), format(toks[3:4]))))
})

test_that("binding names rows and columns", {
  x <- sv_list()
  expect_identical(dimnames(cbind(a = x[1:3], b = x[4:6])), list(NULL, c("a", "b")))
  expect_identical(dimnames(rbind(a = x[1:3], b = x[4:6])), list(c("a", "b"), NULL))

  m1 <- array(x[1:3], dim = c(3L, 1L), dimnames = list(c("r1", "r2", "r3"), "c1"))
  m2 <- array(x[4:6], dim = c(3L, 1L), dimnames = list(c("r1", "r2", "r3"), "c2"))
  expect_identical(dimnames(cbind(m1, m2)), list(c("r1", "r2", "r3"), c("c1", "c2")))

  # The names of a vector name the other dimension
  v <- x[1:3]
  names(v) <- c("p", "q", "r")
  expect_identical(dimnames(cbind(v, x[4:6])), list(c("p", "q", "r"), NULL))
  # Named arguments spanning several positions are suffixed
  expect_identical(dimnames(cbind(m = cbind(x[1:3], x[4:6]), x[1:3]))[[2L]], c("m1", "m2", ""))
})

test_that("binding mismatched dimensions errors", {
  x <- sv_list()
  expect_snapshot(cbind(x[1:3], x[1:4]), error = TRUE)
  expect_error(sv_abind(x[1:2], x[1:3], along = 1L), "matching dimensions")
  expect_error(sv_abind(x, along = 0L), "positive integer")
})

test_that("sv_abind() binds along any dimension", {
  x <- sv_list()
  expect_identical(sv_abind(x[1:3], x[4:6], along = 2L), cbind(x[1:3], x[4:6]))
  expect_identical(sv_abind(x[1:3], x[4:6]), rbind(x[1:3], x[4:6]))

  m1 <- array(x, dim = c(2L, 3L), dimnames = list(c("a", "b"), NULL))
  m2 <- t(t(m1))
  r <- sv_abind(m1, m2, along = 3L)
  expect_identical(dim(r), c(2L, 3L, 2L))
  expect_identical(dimnames(r), list(c("a", "b"), NULL, NULL))
  expect_identical(as.character(r), rep(as.character(x), 2L))

  # A single argument is reshaped
  r <- sv_abind(x[1:3], along = 2L)
  expect_identical(dim(r), c(3L, 1L))
  expect_identical(as.character(r), c("1", "2", "3"))

  expect_identical(sv_abind(), class_subvec())
  expect_identical(sv_abind(NULL, x[1:2], NULL), rbind(x[1:2]))
})

test_that("binding with other values follows sv_wrap()", {
  x <- sv_list()
  # A list subvec wraps other values (as vec_c())
  r <- cbind(x[1:3], 7:9)
  expect_true(is_subvec(r))
  expect_identical(dim(r), c(3L, 2L))
  expect_identical(r[[5L]], 8L)
  expect_identical(cbind(7:9, x[1:3])[[2L]], 8L)

  # Other furled types drop to the common type of their values
  toks <- sv_toks()
  r <- rbind(toks[1:2], c("p", "q"))
  expect_false(is_subvec(r))
  expect_identical(r, rbind(c("a", "b"), c("p", "q")))
  expect_identical(cbind(c("p", "q"), toks[1:2]), cbind(c("p", "q"), c("a", "b")))

  # ... and error when there is none
  expect_error(rbind(toks[1:2], 1:2), class = "vctrs_error_incompatible_type")
})

# Subclasses that can't be arrays -------------------------------------------------

test_that("a subclass can opt out of arrays by overriding dim<- and binding", {
  class_flat <- S7::new_class("flatsv", parent = class_subvec, package = "testpkg")
  no_array <- function(...) cli::cli_abort("A {.cls flatsv} can't be an array.")
  registerS3method("dim<-", "testpkg::flatsv", function(x, value) no_array())
  registerS3method("cbind", "testpkg::flatsv", function(..., deparse.level = 1) no_array())
  registerS3method("rbind", "testpkg::flatsv", function(..., deparse.level = 1) no_array())

  x <- class_flat(list(1:3, letters[1:3]))
  expect_error(dim(x) <- c(2L, 3L), "can't be an array")
  expect_error(array(x, c(2L, 3L)), "can't be an array")
  expect_error(cbind(x, x), "can't be an array")
  expect_error(rbind(x, 1:6), "can't be an array")
  expect_error(sv_abind(x, x, along = 3L), "can't be an array")
  expect_error(t(x), "can't be an array")

  # Everything else still works
  expect_identical(as.character(x[2:4]), c("2", "3", "a"))
})
