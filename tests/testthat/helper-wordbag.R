# Helper: a furled S3 class that vctrs treats as a scalar.
#
# A wordbag is a list (without the "list" class) holding a character vector of
# words; each word is an element and its characters are the sub-elements. It
# only has `[`, `length()` and `c()` methods (no vctrs methods), so
# vctrs::obj_is_vector() is FALSE and subvec must slice and size it with `[`
# and `length()`.

new_wordbag <- function(words = character(), class = character()) {
  structure(list(words = as.character(words)), class = c(class, "wordbag"))
}

wordbag_words <- function(x) unclass(x)$words

length.wordbag <- function(x) length(wordbag_words(x))

`[.wordbag` <- function(x, i) {
  new_wordbag(wordbag_words(x)[i], class = setdiff(class(x), "wordbag"))
}

c.wordbag <- function(...) {
  dots <- list(...)
  words <- unlist(lapply(dots, wordbag_words), use.names = FALSE)
  new_wordbag(words, class = setdiff(class(dots[[1L]]), "wordbag"))
}

registerS3method("length", "wordbag", length.wordbag)
registerS3method("[", "wordbag", `[.wordbag`)
registerS3method("c", "wordbag", c.wordbag)

class_wordbag <- S7::new_S3_class("wordbag")

method(sv_widths, class_wordbag) <- function(x, ...) {
  nchar(wordbag_words(x))
}

method(sv_subindex, class_wordbag) <- function(x, i, j, ...) {
  substring(wordbag_words(x)[i], j, j)
}

method(sv_subformat, class_wordbag) <- function(x, i, j, ...) {
  paste0(wordbag_words(x)[i], ":", substring(wordbag_words(x)[i], j, j))
}

method(sv_subslice, class_wordbag) <- function(x, i, j, ...) {
  # Missing positions are left out; a word can repeat a character.
  g <- sv_subslice_groups(i, j, na = "drop", repeats = "allow")
  words <- wordbag_words(x)
  parts <- vapply(seq_along(g$i), function(k) {
    paste(substring(words[[g$i[[k]]]], g$j[[k]], g$j[[k]]), collapse = "")
  }, character(1L))
  new_wordbag(parts, class = setdiff(class(x), "wordbag"))
}

# A wordbag that says how to compare and order its positions, as the errors
# for a plain wordbag suggest.
class_sorted_wordbag <- S7::new_S3_class(c("sorted_wordbag", "wordbag"))

method(sv_subequal, class_sorted_wordbag) <- function(x, i, j, ...) {
  vctrs::data_frame(word = wordbag_words(x)[i], j = j)
}

method(sv_suborder, class_sorted_wordbag) <- function(x, i, j, ...) {
  vctrs::data_frame(word = wordbag_words(x)[i], j = j)
}

method(sv_subcompare, class_sorted_wordbag) <- function(x, i, j, ...) {
  vctrs::data_frame(word = wordbag_words(x)[i], j = j)
}

# A wordbag whose positions sort by first appearance in `@x` (as the default
# does for furled classes vctrs can't compare), so equal words at different
# positions of `@x` are separated by the order proxy.
class_positional_wordbag <- S7::new_S3_class(c("positional_wordbag", "wordbag"))

method(sv_subequal, class_positional_wordbag) <- function(x, i, j, ...) {
  vctrs::data_frame(word = wordbag_words(x)[i], j = j)
}

method(sv_suborder, class_positional_wordbag) <- function(x, i, j, ...) {
  vctrs::data_frame(i = i, j = j)
}
