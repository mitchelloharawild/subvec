# Helper: a minimal "tokens" S7 class for testing.
# A tokens object is a character vector; each element is a string and the
# sub-elements are its individual characters.
# sv_widths(x)      -> nchar() per element (integer vector)
# sv_subslice(x, i, j) -> new tokens with each run of i sliced to positions j

library(S7)

class_tokens <- new_class("tokens", parent = class_character)

new_tokens <- function(...) class_tokens(c(...))

method(sv_widths, class_tokens) <- function(x, ...) {
  nchar(S7_data(x))
}

method(sv_subindex, class_tokens) <- function(x, i, j, ...) {
  substring(S7_data(x)[i], j, j)
}

method(sv_subslice, class_tokens) <- function(x, i, j, ...) {
  chars <- substring(S7_data(x)[i], j, j)
  parts <- tapply(chars, factor(i, levels = unique(i)), paste, collapse = "")
  class_tokens(as.character(parts))
}

method(c, class_tokens) <- function(..., recursive = FALSE) {
  class_tokens(do.call(base::c, lapply(list(...), S7_data)))
}


# Furled vectors must be sliceable with vctrs::vec_slice() (subvec drops
# furled elements no longer referenced).
method(`[`, class_tokens) <- function(x, i, ...) {
  class_tokens(S7_data(x)[i])
}
