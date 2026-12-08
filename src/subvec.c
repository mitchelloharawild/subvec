#include <R.h>
#include <Rinternals.h>

// Group the elements of a list by identity (the same R object, not equal
// values), numbering groups from 1 in order of first appearance.
//
// vctrs restores a subvec from a data frame proxy whose rows each hold the
// (shared) furled vector of the subvec they came from. Grouping rows by that
// object tells which rows index into the same furled vector. Comparing
// pointers is constant time, where comparing (or hashing) values grows with
// the size of the furled vector, and an R loop over rows (e.g. with
// rlang::obj_address()) costs about a microsecond per row. Rows from one
// subvec are usually contiguous, so each element is first compared with the
// one before it, and only then with the groups found so far.
//
// Ported from vecvec (vecvec_group_identity()). The 1-based position of the
// first element of each group is returned in the "first" attribute.
SEXP subvec_group_identity(SEXP x) {
  if (TYPEOF(x) != VECSXP) Rf_error("`x` must be a list.");
  R_xlen_t n = XLENGTH(x);
  SEXP out = PROTECT(Rf_allocVector(INTSXP, n));
  int *grp = INTEGER(out);

  // Representative object and first position of each group found so far
  SEXP uniq = PROTECT(Rf_allocVector(VECSXP, n));
  SEXP first = PROTECT(Rf_allocVector(INTSXP, n));
  int *p_first = INTEGER(first);
  R_xlen_t n_uniq = 0;

  for (R_xlen_t i = 0; i < n; i++) {
    SEXP el = VECTOR_ELT(x, i);
    if (i > 0 && el == VECTOR_ELT(x, i - 1)) {
      grp[i] = grp[i - 1];
      continue;
    }
    R_xlen_t g = 0;
    while (g < n_uniq && VECTOR_ELT(uniq, g) != el) g++;
    if (g == n_uniq) {
      SET_VECTOR_ELT(uniq, n_uniq, el);
      p_first[n_uniq++] = (int) i + 1;
    }
    grp[i] = (int) g + 1;
  }

  first = PROTECT(Rf_xlengthgets(first, n_uniq));
  Rf_setAttrib(out, Rf_install("first"), first);
  UNPROTECT(4);
  return out;
}
