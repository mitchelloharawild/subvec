#include <R.h>
#include <Rinternals.h>
#include <R_ext/Rdynload.h>
#include <stdlib.h> // for NULL

/* .Call calls */
extern SEXP subvec_group_identity(SEXP x);

static const R_CallMethodDef CallEntries[] = {
  {"subvec_group_identity", (DL_FUNC) &subvec_group_identity, 1},
  {NULL, NULL, 0}
};

void R_init_subvec(DllInfo *dll) {
  R_registerRoutines(dll, NULL, CallEntries, NULL, NULL);
  R_useDynamicSymbols(dll, FALSE);
}
