# Sorting and grouping follow the methods of the furled and unfurled forms
# (D6): sv_suborder() / sv_subequal() for the furled class, and S3/S7 methods
# on a subclass of class_subvec for the unfurled one. subvec only dispatches.

# A furled list whose values are equal modulo 10 and sort in decreasing order.
class_mod_list <- S7::new_S3_class("mod_list")
mod_list <- function(...) structure(list(...), class = c("mod_list", "list"))

method(sv_subequal, class_mod_list) <- function(x, i, j, ...) {
  v <- sv_subindex(unclass(x), i, j)
  v %% 10
}
method(sv_suborder, class_mod_list) <- function(x, i, j, ...) {
  -sv_subindex(unclass(x), i, j)
}

test_that("sorting and grouping reach the furled class's methods", {
  sv <- unfurl(mod_list(c(1, 5, 11)))
  # Decreasing by value, but 1 == 11 so they tie at the rank of 11
  expect_equal(subvalues(sort(sv)), c(1, 11, 5))
  expect_equal(order(sv), c(1L, 3L, 2L))
  expect_equal(subvalues(vctrs::vec_sort(sv)), c(1, 11, 5))
  expect_equal(subvalues(unique(sv)), c(1, 5))
  expect_equal(duplicated(sv), c(FALSE, FALSE, TRUE))
  expect_equal(as.integer(vctrs::vec_group_id(sv)), c(1L, 2L, 1L))
  expect_equal(sv == sv[c(3, 1, 1)], c(TRUE, FALSE, TRUE))
  expect_equal(sv[2] < sv[1], TRUE)
})

# Subclasses of class_subvec that sort or group positions their own way.
class_revsv <- S7::new_class("revsv", parent = class_subvec, package = "testpkg")
class_xtsv <- S7::new_class("xtsv", parent = class_subvec, package = "testpkg")
class_firstsv <- S7::new_class("firstsv", parent = class_subvec, package = "testpkg")
sv_register(class_revsv)
sv_register(class_xtsv)
sv_register(class_firstsv)

# Reverse order of the values
`vec_proxy_order.testpkg::revsv` <- function(x, ...) -subvalues(x)
registerS3method("vec_proxy_order", "testpkg::revsv", `vec_proxy_order.testpkg::revsv`,
                 envir = asNamespace("vctrs"))
# Order by the number of characters
`xtfrm.testpkg::xtsv` <- function(x) nchar(subvalues(x))
registerS3method("xtfrm", "testpkg::xtsv", `xtfrm.testpkg::xtsv`)
# Equal by first character
`vec_proxy_equal.testpkg::firstsv` <- function(x, ...) substr(subvalues(x), 1, 1)
registerS3method("vec_proxy_equal", "testpkg::firstsv", `vec_proxy_equal.testpkg::firstsv`,
                 envir = asNamespace("vctrs"))

test_that("sorting reaches a subclass's vec_proxy_order() method", {
  sv <- class_revsv(x = list(c(2, 3, 1)))
  expect_equal(subvalues(sort(sv)), c(3, 2, 1))
  expect_equal(order(sv), c(2L, 1L, 3L))
  expect_equal(subvalues(vctrs::vec_sort(sv)), c(3, 2, 1))
  expect_true(S7::S7_inherits(sort(sv), class_revsv))
})

test_that("sorting reaches a subclass's xtfrm() method", {
  sv <- class_xtsv(x = list(c("ccc", "a", "bb")))
  expect_equal(subvalues(sort(sv)), c("a", "bb", "ccc"))
  expect_equal(order(sv), c(2L, 3L, 1L))
})

test_that("grouping reaches a subclass's vec_proxy_equal() method", {
  sv <- class_firstsv(x = list(c("ab", "ax", "b")))
  expect_equal(subvalues(unique(sv)), c("ab", "b"))
  expect_equal(vctrs::vec_unique_count(sv), 2L)
  expect_equal(as.integer(vctrs::vec_group_id(sv)), c(1L, 1L, 2L))
})
