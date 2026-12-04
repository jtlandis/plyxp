abort_invalid_quo <- function() {
  rlang::abort(
    "`plyxp_manager$eval()` requires quosure from `plyxp_quosures()`",
    class = "plyxp_invalid_quo"
  )
}

# [`new_plyxp_manager()`][plyxp::new_plyxp_manager]

#' @title `plyxp` Data Mask Manager
#' @name PlyxpMaskManager
#' @description
#' This object organizes serveral plyxps, allowing
#' expressions to be evaluated in different contexts. This object is the return
#' value of `new_plyxp_manager()`s
#'
#' The "connectedness" of each mask managed by this object is dependent on the
#' developer. The plyxps passed to `.mask` argument may stem from the same
#' shared environment, or may have cyclical relationships.
#' @return An R6 object inheriting `plyxp_manager`
#'
#' @noRd
plyxp_manager <- R6::R6Class(
  "plyxp_manager",
  public = list(
    #' @param .data Original data
    #' @param .masks list of named plyxp objects
    #' @param .ctx_env shared context environment
    #' @param .extended_env other extended environments
    initialize = function(
      .data,
      .masks,
      .ctx_env = NULL,
      .extended_env = NULL
    ) {
      private$.data <- .data
      private$.masks <- .masks
      self$ctx <- names(.masks)[1L]
      # private$.ctx_env <- .ctx_env
      # private$.ctx_env[["plyxp:::ctx"]] <-
      private$.extended_env <- .extended_env
    },
    #' @description
    #' provides a sequence for iterate over the groups
    along_ctx = function() {
      seq_len(self$n_groups)
    },
    #' @description
    #'   installs a link between two contexts via a
    #'   view_spec object. Currently experimental and not working!
    #' @param view_spec view specification made view [new_view_spec()]
    #' @param pronoun_name name of the pronoun to be created. defaults to
    #'   `sprintf(".%s", view_spec$ctx)`
    #' @return self
    link_ctx = function(view_spec, pronoun_name = NULL) {
      pronoun_name <- pronoun_name %||% view_spec$ctx
      masks <- self$masks
      from_mask <- masks[[view_spec$from]]
      from_envs <- from_mask$environments
      # data <- from_mask$new_data_mask(from_envs@env_mask_bind)
      # view <- eval_tidy(quote(link_view(self, view_spec)), data = data)
      view <- link_view(self, view_spec)
      # add pronouns
      from_envs@env_foreign_data |>
        env_bind(
          ".{pronoun_name}" := as_data_pronoun(view$reshape_access),
          ".{pronoun_name}_asis" := as_data_pronoun(view$asis_access)
        )
      # make everything available now.
      ctx_mask <- masks[[view_spec$ctx]]
      lapply(ctx_mask$names, view$bind_new)
      ctx_mask$on_bind(view$bind)
      extended_ctxs <- private$.extended_env
      ctxs <- extended_ctxs[[view_spec$ctx]]
      ctxs[[view_spec$from]] <- view
      extended_ctxs[[view_spec$ctx]] <- ctxs
      private$.extended_env <- extended_ctxs
      invisible(self)
    },
    #' @description
    #' eval an expression in the current context
    #' @param quo a quosure or quoted expression
    #' @param env an environment
    #' @return returns evaluated `quo` in the form of a chop
    eval = function(quo, env = caller_env()) {
      mask <- private$.masks[[private$.ctx_env[["plyxp:::ctx"]]]]
      # expand across into more plyxp_quos
      quos <- expand_across(quo, mask = self, error_call = caller_call())
      for (k in seq_along(quos)) {
        quo <- quos[[k]]
        quo_data <- attr(quo, "plyxp:::data") %||% abort_invalid_quo()
        chop_out <- plyxp_manager_eval(
          quo = quo,
          env = env,
          n_groups = self$n_groups,
          mask = mask,
          private = private
        )
        name <- if (quo_data$is_named) {
          quo_data$name
        } else {
          as_label(quo_get_expr(quo))
        }
        mask$bind(name = name, value = chop_out)
      }
      invisible(self)
    },
    #' @description
    #' collections the envaluated result of a given name
    result = function(name) {
      self$apply(function(m, name) m$unchop(name), name = name)
    },
    #' @description
    #' collects the evaluated results with plyxps
    #' @param .from_masks index vector from which masks to collect results.
    #' a missing argument will collect all results.
    #' @return named list for each mask containing named list of evaluated
    #' expressions.

    results = function(.from_masks) {
      self$apply(function(m) m$results(), .on_masks = .from_masks)
    },
    #' @description
    #' apply a function to each mask this object manages
    #' @param .f a function to apply to the managed masks
    #' @param ... additional arguments to pass to `.f`
    #' @param .on_masks index vector indicating which masks to apply `.f` to.
    #' a missing argument will collect all results.
    #' @return named list containing the results of each function
    apply = function(.f, ..., .on_masks) {
      lapply(private$.masks[.on_masks], .f, ...)
    }
  ),
  active = list(
    #' @field ctx get and set the current context
    ctx = function(ctx) {
      if (!missing(ctx)) {
        new_ctx <- match.arg(
          ctx,
          names(private$.masks)
        )
        mask <- private$.masks[[new_ctx]]
        private$.ctx_env <- mask$environments@env_current_group_info
        private$.ctx_env[["plyxp:::ctx"]] <- new_ctx
      }
      private$.ctx_env[["plyxp:::ctx"]]
    },
    #' @field ctx_mask get the current context plyxp
    ctx_mask = function(value) {
      if (!missing(value)) {
        stop("`$ctx_mask` is read only")
      }
      private$.masks[[self$ctx]]
    },
    #' @field n_groups get the current context plyxp group size
    n_groups = function(value) {
      if (!missing(value)) {
        stop("`$n_groups` is read only")
      }
      private$.ctx_env[["plyxp:::ctx:::n_groups"]]
    },
    #' @field group_id get and set the current context plyxp group id
    group_id = function(id) {
      if (!missing(id)) {
        private$.ctx_env[["plyxp:::ctx:::group_id"]] <- id
      }
      rlang::duplicate(private$.ctx_env[["plyxp:::ctx:::group_id"]])
    },
    #' @field masks get the private list of masks
    masks = function(value) {
      if (!missing(value)) {
        stop("`$masks` is read only")
      }
      private$.masks
    },
    #' @field extended shows what other contexts the current context is
    #' extended by.
    extended = function(value) {
      if (!missing(value)) {
        stop("`$extended` is read only")
      }
      private$.extended_env[[private$.ctx_env[["plyxp:::ctx"]]]]
    },
    #' @filed views shows what other contexts this current context can view.
    views = function(value) {
      if (!missing(value)) {
        stop("`$views` is read only")
      }
      lapply(private$.extended_env, `[[`, private$.ctx_env[["plyxp:::ctx"]])
    }
  ),
  private = list(
    .data = NULL,
    .masks = list(),
    .ctx_env = NULL,
    .extended_env = list()
  )
)

# Created this scoped function so that on.exit could be called
# in case of an error. Need to write test
# mutate(se, counts = stop("check rlang::env_parents()"))
plyxp_manager_eval <- function(quo, env, n_groups, mask, private) {
  #
  if (!is.null(quo_get_expr(quo))) {
    # weird bug with eval_tidy?
    # parent structure gets changed
    # on.exit(env_poke_parent(top_env, baseenv()), add = TRUE)
    # ctx_env <- private$.ctx_env
    envs <- mask$environments
    # new_data_mask <- mask$new_data_mask
    trans <- attr(quo, "plyxp:::transform")
    if (!is.null(trans)) {
      exp <- quo_get_expr(quo)
      quo <- quo_set_expr(
        quo,
        expr((!!exp) |> (!!trans)())
      )
      if (identical(emptyenv(), quo_get_env(quo))) {
        quo <- quo_set_env(quo, env)
      }
    }

    # data <- new_data_mask(env_mask_bind)
    # for (i in seq_len(n_groups)) {
    #   ctx_env[["plyxp:::ctx:::group_id"]] <- i
    #   result <- eval_tidy(quo, data = data, env = env)
    #   if (!is.null(result)) {
    #     chop_out[[i]] <- result
    #   }
    # }
    top <- envs[[length(envs)]]
    bottom <- envs@env_mask_bind
    chop_out <- plyxp_eval_manager(
      quo = quo,
      env = env,
      n_groups = n_groups,
      priv = private,
      top = top,
      bottom = bottom
    )
  } else {
    chop_out <- vector("list", n_groups)
  }
  chop_out
}

## created for a hypothetical usage of passing a `plyxp_manager`
## as the data argument to `plyxp_eval_select()`.
## This use case is not used within the package, so we should not
## write documentation for something that isn't used until we actual
## use it...
# setOldClass("plyxp_manager")
#
# setMethod("assays", signature = "plyxp_manager",
#           definition = function(x, withDimnames = TRUE, ...) {
#             x$masks[["assays"]]$ptype
#           })
#
# setMethod("rowData", signature = "plyxp_manager",
#           definition = function(x, withDimnames = TRUE, ...) {
#             x$masks[["rows"]]$ptype
#           })
#
# setMethod("colData", signature = "plyxp_manager",
#           definition = function(x, withDimnames = TRUE, ...) {
#             x$masks[["cols"]]$ptype
#           })
