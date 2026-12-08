# A subclass of class_subvec, as a downstream package would define it.
class_testsub <- S7::new_class(
  "testsub",
  parent = class_subvec,
  package = "testpkg"
)
class_othersub <- S7::new_class(
  "othersub",
  parent = class_subvec,
  package = "testpkg"
)
sv_register(class_testsub)
sv_register(class_othersub)

test_that("sv_register() checks its argument", {
  expect_error(sv_register(S7::class_integer), "extending")
  expect_error(sv_register(class_tokens), "extending")
  expect_null(sv_register(class_subvec))
})

test_that("ptype2 between a subclass and itself and subvec", {
  a <- class_testsub(mvn_2())
  b <- unfurl(mvn_3())
  for (pt in list(vctrs::vec_ptype2(a, a), vctrs::vec_ptype2(a, b), vctrs::vec_ptype2(b, a))) {
    expect_true(S7::S7_inherits(pt, class_testsub))
    expect_length(pt, 0L)
    expect_s3_class(pt@x, "mock_mvn")
  }
  expect_error(
    vctrs::vec_ptype2(a, unfurl(new_tokens("ab"))),
    class = "vctrs_error_incompatible_type"
  )
})

test_that("casts between a subclass and subvec", {
  a <- class_testsub(mvn_2())
  b <- unfurl(mvn_3())

  up <- vctrs::vec_cast(b, a)
  expect_true(S7::S7_inherits(up, class_testsub))
  expect_equal(format(up), format(b))
  expect_identical(up@x, b@x)

  down <- vctrs::vec_cast(a, b)
  expect_false(S7::S7_inherits(down, class_testsub))
  expect_true(is_subvec(down))
  expect_equal(format(down), format(a))

  same <- vctrs::vec_cast(a, class_testsub(mvn_3()))
  expect_true(S7::S7_inherits(same, class_testsub))
  expect_identical(same@x, a@x)
})

test_that("vec_c() and c() combine a subclass with itself and subvec", {
  a <- class_testsub(mvn_2())
  b <- unfurl(mvn_3())
  for (out in list(vctrs::vec_c(a, b), vctrs::vec_c(b, a), c(a, b), c(b, a))) {
    expect_true(S7::S7_inherits(out, class_testsub))
    expect_length(out, 5L)
  }
  expect_true(S7::S7_inherits(c(a, a), class_testsub))
  expect_equal(format(vctrs::vec_c(b, a)), c(format(b), format(a)))
  expect_equal(format(c(b, a)), c(format(b), format(a)))

  df <- vctrs::vec_rbind(data.frame(v = b), data.frame(v = a))
  expect_true(S7::S7_inherits(df$v, class_testsub))
  expect_equal(nrow(df), 5L)
})

test_that("unrelated subclasses don't combine", {
  a <- class_testsub(mvn_2())
  o <- class_othersub(mvn_2())
  expect_error(vctrs::vec_ptype2(a, o), class = "vctrs_error_incompatible_type")
  expect_error(vctrs::vec_c(a, o), class = "vctrs_error_incompatible_type")
  expect_error(c(a, o), class = "vctrs_error_incompatible_type")
  expect_error(vctrs::vec_cast(a, o), class = "vctrs_error_incompatible_type")
})

test_that("subclasses compare and slice", {
  a <- class_testsub(c(mvn_2(), mvn_3()))
  s <- vctrs::vec_slice(a, c(4, 1))
  expect_true(S7::S7_inherits(s, class_testsub))
  expect_equal(vctrs::vec_match(s, a), c(4L, 1L))
  expect_equal(vctrs::vec_equal(a[1:2], unfurl(mvn_2())), c(TRUE, TRUE))
  init <- vctrs::vec_init(a, 2)
  expect_true(S7::S7_inherits(init, class_testsub))
  expect_equal(is.na(init), c(TRUE, TRUE))
})

test_that("sv_register() errors for a class built on an outdated copy of class_subvec", {
  # class_subvec as it was before the stable entry points
  old_subvec <- new_class(
    "subvec",
    package = "subvec",
    parent = class_integer,
    properties = list(x = class_any),
    constructor = function(x = NULL, idx = seq_len(sum(sv_widths(x)))) {
      new_object(as.integer(idx), x = x)
    }
  )
  # S7 can't extend it outside subvec, so swap the parent of a current subclass
  old_sub <- new_class("oldsub", package = "oldpkg", parent = class_subvec)
  attr(old_sub, "parent") <- old_subvec
  expect_error(sv_register(old_sub), class = "subvec_error_outdated_class")
  expect_snapshot(
    sv_register(old_sub),
    error = TRUE,
    transform = function(x) gsub("subvec [0-9.]+[.]", "subvec <version>.", x)
  )

  # A copy of the current class is fine
  expect_false(subvec:::sv_class_is_outdated(new_class("newsub", package = "newpkg", parent = class_subvec)))
})

test_that("the outdated-class error names the packages of the classes being built", {
  cls <- new_class(
    "stale", package = "stalepkg",
    constructor = function() {
      subvec:::sv_abort_outdated_class()
      new_object(S7_object())
    }
  )
  expect_error(cls(), "stalepkg.*older version of subvec", class = "subvec_error_outdated_class")
  expect_error(subvec:::sv_abort_outdated_class(), "A package extending")
})
