#define R_NO_REMAP
#include <R.h>
#include <Rinternals.h>
#include <R_ext/Rdynload.h>

#include "plyxp.h"

/*
 * C callables exported by rlang. These are resolved once in
 * `plyxp_init()`, which is called from `.onLoad()`. rlang is an import of
 * plyxp, so its DLL is guaranteed to be loaded by then.
 */
static SEXP (*rlang_new_data_mask)(SEXP bottom, SEXP top) = NULL;
static SEXP (*rlang_eval_tidy)(SEXP expr, SEXP data, SEXP env) = NULL;

/* Symbols are never garbage collected, so no need to preserve them. */
static SEXP sym_ctx_env = NULL;
static SEXP sym_group_id = NULL;

SEXP plyxp_init(void) {
  sym_ctx_env = Rf_install(".ctx_env");
  sym_group_id = Rf_install("plyxp:::ctx:::group_id");

  rlang_new_data_mask = (SEXP (*)(SEXP, SEXP))
    R_GetCCallable("rlang", "rlang_new_data_mask_3.0.0");
  rlang_eval_tidy = (SEXP (*)(SEXP, SEXP, SEXP))
    R_GetCCallable("rlang", "rlang_eval_tidy");

  return R_NilValue;
}

/*
 * C translation of:
 *
 * plyxp_manager_eval <- function(quo, env, n_groups, mask, private) {
 *   chop_out <- vector("list", n_groups)
 *   ctx_env <- private$.ctx_env
 *   for (i in seq_len(n_groups)) {
 *     ctx_env[["plyxp:::ctx:::group_id"]] <- i
 *     data <- new_data_mask(bottom, top)
 *     result <- eval_tidy(quo, data = data, env = env)
 *     if (!is.null(result)) chop_out[[i]] <- result
 *   }
 *   chop_out
 * }
 *
 * `quo` is assumed to already have any "plyxp:::transform" applied.
 */
SEXP plyxp_eval_manager(SEXP quo, SEXP env, SEXP n_groups_, SEXP priv,
                        SEXP top, SEXP bottom) {
  if (rlang_eval_tidy == NULL || rlang_new_data_mask == NULL) {
    plyxp_init();
  }

  int n_groups = Rf_asInteger(n_groups_);
  if (n_groups == NA_INTEGER || n_groups < 0) {
    Rf_error("`n_groups` must be a single non-negative integer.");
  }

  SEXP out = PROTECT(Rf_allocVector(VECSXP, n_groups));

  SEXP ctx_env = R_getVar(sym_ctx_env, priv, FALSE);
  if (TYPEOF(ctx_env) != ENVSXP) {
    Rf_error("`.ctx_env` must be an environment.");
  }

  SEXP group_id = R_getVar(sym_group_id, ctx_env, FALSE);
  if (TYPEOF(group_id) != INTSXP || XLENGTH(group_id) < 1) {
    Rf_error("plyxp:::ctx:::group_id should be an integer");
  }

  for (int i = 0; i < n_groups; ++i) {
    /*
     * Update the group id in place to avoid allocating per group. If the
     * current value has been captured elsewhere (e.g. by user code that
     * stored `cur_group_id()`), give the binding a fresh vector instead so
     * the captured value is not mutated out from under them.
     */
    if (MAYBE_SHARED(group_id)) {
      group_id = Rf_ScalarInteger(i + 1);
      Rf_defineVar(sym_group_id, group_id, ctx_env);
    } else {
      INTEGER(group_id)[0] = i + 1;
    }

    SEXP data_mask = PROTECT(rlang_new_data_mask(bottom, top));
    SEXP result = PROTECT(rlang_eval_tidy(quo, data_mask, env));
    if (result != R_NilValue) {
      SET_VECTOR_ELT(out, i, result);
    }
    UNPROTECT(2);
  }

  UNPROTECT(1);
  return out;
}
