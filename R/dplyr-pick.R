#' @export
pick_xp <- function(..., .asis = TRUE) {
  quos <- plyxp:::plyxp_enquos(..., .ctx = c("assays", "rows", "cols"))
  ctx <- plyxp:::plyxp_quos_ctxs(quos)
  biocmanager <- plyxp:::peek_ctx("plyxp:::manager")
  env <- plyxp:::peek_ctx("plyxp:::caller_env")
  if (is.null(env) || is.null(biocmanager)) {
    rlang::abort("ctx() must be called within a data mask context")
  }
  ctx_quos <- split(quos, ctx)
  ans <- Map(
    function(quos, .ctx) {
      lapply(quos, \(q) {
        expr <- rlang::quo_get_expr(q)
        eval_ctx(
          !!expr,
          .ctx = .ctx,
          .asis = .asis,
          env = env,
          manager = biocmanager
        )
      })
    },
    quos = ctx_quos,
    .ctx = names(ctx_quos)
  )
  out <- SummarizedExperiment::SummarizedExperiment(
    assays = ans$assays,
    rowData = ans$rows,
    colData = ans$cols
  )
  new_plyxp(out)
}
