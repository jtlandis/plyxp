#ifndef PLYXP_H
#define PLYXP_H

#include <Rinternals.h>

SEXP plyxp_init(void);
SEXP plyxp_eval_manager(SEXP quo, SEXP env, SEXP n_groups, SEXP priv,
                        SEXP top, SEXP bottom);

#endif
