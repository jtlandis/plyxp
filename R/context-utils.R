#' @title plyxp contexts
#' @name plyxp-context
#' @description
#' Contextual user-facing helper function for dplyr verbs with SummarizedExperiment
#' objects. These functions are intended to be used as the top level call to
#' any dplyr verbs `...` argument, similar to that of `across()`/`if_any()`/`if_all()`.
#'
#' @param x,... expressions to evaluate within its associated context
#' @param asis asis = FALSE (the default) will indicate using active bindings
#' that attempt to coerce the underlying data into a format that is appropriate
#' for the current context. Indicating TRUE will instead bind the underlying data
#' as is.
#' @return function called for its side-effects
#' @examples
#'
#' # cols
#' mutate(se_simple,
#'   cols(is_drug = condition == "drug"),
#'   # bind a different context
#'   effect = col_ctx(counts + (is_drug * rbinom(n(), 20, .3)))
#' )
#'
NULL

#' @rdname plyxp-context
#' @description
#' Specifies that the following expressions should be evaluated within the
#' colData context.
#' @export
cols <- function(...) {
  rlang::abort(
    "`cols()` is a sentinal function for SummarizedExperiment dplyr verbs"
  )
}

#' @rdname plyxp-context
#' @description
#' Specifies that the following expressions should be evaluated within the
#' rowData context.
#' @export
rows <- function(...) {
  rlang::abort(
    "`rows()` is a sentinal function for SummarizedExperiment dplyr verbs"
  )
}


eval_ctx <- function(expr, .ctx, .asis = FALSE, env = NULL, manager = NULL) {
  env <- env %||% plyxp:::peek_ctx("plyxp:::caller_env")
  biocmanager <- manager %||% plyxp:::peek_ctx("plyxp:::manager")
  if (is.null(env) || is.null(biocmanager)) {
    rlang::abort("must have an `env` and a `manager`")
  }
  curr_ctx <- biocmanager$ctx
  mask <- biocmanager$ctx_mask
  expr <- rlang::enexpr(expr)
  if (curr_ctx == .ctx) {
    return(mask$eval(expr, env = env))
  }
  ctx_view <- biocmanager$views[[.ctx]]
  if (is.null(ctx_view)) {
    rlang::abort(sprintf(
      "context `%s` does not viewable from `%s`",
      .ctx,
      curr_ctx
    ))
  }
  bot_env <- if (.asis) {
    ctx_view$asis_access
  } else {
    ctx_view$reshape_access
  }
  mask <- rlang::new_data_mask(bot_env, ctx_view$top_env)
  rlang::eval_tidy(expr, data = mask, env = env)
}

ctx <- function(expr, .ctx, asis = FALSE) {
  env <- plyxp:::peek_ctx("plyxp:::caller_env")
  biocmanager <- plyxp:::peek_ctx("plyxp:::manager")
  if (is.null(env) || is.null(biocmanager)) {
    rlang::abort("ctx() must be called within a data mask context")
  }
  eval_ctx(
    !!rlang::enquo(expr),
    .ctx = .ctx,
    .asis = asis,
    env = env,
    manager = biocmanager
  )
}

#' @rdname plyxp-context
#' @description
#' Specify a single expression to evaluate in another context
#'
#' @export
col_ctx <- function(x, asis = FALSE) {
  ctx(!!enquo(x), .ctx = "cols", asis = asis)
}


#' @rdname plyxp-context
#' @description
#' Specify a single expression to evaluate in another context
#'
#' @export
row_ctx <- function(x, asis = FALSE) {
  ctx(!!enquo(x), .ctx = "rows", asis = asis)
}

#' @rdname plyxp-context
#' @description
#' Specify a single expression to evaluate in another context
#'
#' @export
assay_ctx <- function(x, asis = FALSE) {
  ctx(!!enquo(x), .ctx = "assays", asis = asis)
}


#' @name dot-pronouns
#' @title contextual plyxp pronouns
#' @description
#' `plyxp` utilizes its own version of `rlang::.data` pronouns. These may be
#' used to gain access to other evaluation contexts for a managed set of
#' data-masks.
#'
#' Similar to `rlang::.data`, `plyxp::.assays` and other exported pronouns
#' are exported to pass R CMD Checks. When using a `plyxp` within your package,
#' import the associated pronoun from `plyxp` but only use the fully unqualified
#' name, `.assays`, `.assays_asis`, etc.
#' @return access to specific values behind the rlang pronoun
#' @examples
#' mutate(
#'   se_simple,
#'   # access via pronoun
#'   rows(sum = rowSums(.assays_asis$counts)),
#'   cols(sum = vapply(.assays$counts, sum, numeric(1)))
#' )
#'
NULL

#' @rdname dot-pronouns
#' @export
.assays <- NULL

#' @rdname dot-pronouns
#' @export
.assays_asis <- NULL


#' @rdname dot-pronouns
#' @export
.rows <- NULL

#' @rdname dot-pronouns
#' @export
.rows_asis <- NULL

#' @rdname dot-pronouns
#' @export
.cols <- NULL

#' @rdname dot-pronouns
#' @export
.cols_asis <- NULL

# rows = function(...) {
#   #
#   mask_manager <- peek_ctx("SE:::mask_manager")
#   fn <- peek_ctx("SE:::dplyr_function")
#   env <- peek_ctx("SE:::caller_env")
#   eval_fun <- switch(fn,
#                      mutate = mask_manager$eval_mutate_rows,
#                      group_by = mask_manager$eval_mutate_rows,
#                      stop(sprintf("`%s` is not yet implemented", fn)))
#   quos <- enquos(..., .named = TRUE)
#   nms <- names(quos)
#   for (i in seq_along(quos)) {
#     quo <- quo_set_env(quos[[i]], env)
#     name <- nms[i]
#     eval_fun(quo, name)
#   }
#   skip()
# },
# cols = function(...) {
#   mask_manager <- peek_ctx("SE:::mask_manager")
#   fn <- peek_ctx("SE:::dplyr_function")
#   env <- peek_ctx("SE:::caller_env")
#   eval_fun <- switch(fn,
#                      mutate = mask_manager$eval_mutate_cols,
#                      group_by = mask_manager$eval_mutate_cols,
#                      stop(sprintf("`%s` is not yet implemented", fn)))
#   quos <- enquos(..., .named = TRUE)
#   nms <- names(quos)
#   for (i in seq_along(quos)) {
#     quo <- quo_set_env(quos[[i]], env)
#     name <- nms[i]
#     eval_fun(quo, name)
#   }
#   skip()
# }
