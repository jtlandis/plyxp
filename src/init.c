#include <R.h>
#include <Rinternals.h>
#include <R_ext/Rdynload.h>

#include "plyxp.h"

/* Names keep the trailing underscore used by the R wrappers in R/native.R */
static const R_CallMethodDef CallEntries[] = {
  {"init_plyxp_internals_", (DL_FUNC) &plyxp_init, 0},
  {"plyxp_eval_manager_", (DL_FUNC) &plyxp_eval_manager, 6},
  {NULL, NULL, 0}
};

void R_init_plyxp(DllInfo *dll) {
  R_registerRoutines(dll, NULL, CallEntries, NULL, NULL);
  R_useDynamicSymbols(dll, FALSE);
}
