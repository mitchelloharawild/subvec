# Helper: a minimal "tokens" S7 class for testing.
# A tokens object is a character vector; each element is a string and the
# sub-elements are its individual characters.
# sv_widths(x)      -> nchar() per element (integer vector)
# sv_subslice(x, i, j) -> new tokens, one per element of i (first appearance)
#                         sliced to positions j (repeats allowed)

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
  # A string can repeat a character.
  g <- sv_subslice_groups(i, j, repeats = "allow")
  words <- S7_data(x)
  parts <- vapply(seq_along(g$i), function(k) {
    paste(substring(words[[g$i[[k]]]], g$j[[k]], g$j[[k]]), collapse = "")
  }, character(1L))
  class_tokens(parts)
}

method(c, class_tokens) <- function(..., recursive = FALSE) {
  class_tokens(do.call(base::c, lapply(list(...), S7_data)))
}


# Furled vectors must be sliceable with vctrs::vec_slice() (subvec drops
# furled elements no longer referenced).
method(`[`, class_tokens) <- function(x, i, ...) {
  class_tokens(S7_data(x)[i])
}
