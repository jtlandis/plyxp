init_plyxp_internals <- function() {
  message("initing internals")
  .Call(init_plyxp_internals_, PACKAGE = "plyxp")
}

plyxp_eval_manager <- function(quo, env, n_groups, priv, top, bottom) {
  .Call(plyxp_eval_manager_, quo, env, n_groups, priv, top, bottom)
}
