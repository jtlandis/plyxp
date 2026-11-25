# @seealso [plyxp::PlyxpMaskManager]

#' @include utils.R

#' @title New Plyxp mask
#' @name new_plyxp_manager
#' @description
#' Create a plyxp for an object
#' @param obj Dispatch Object
#' @param ... Not used
#' @return a plyxp_manager R6 class object
#' @keywords internal
#' @noRd
#' @examples
#'
#' manager <- new_plyxp_manager(se(se_simple))
#' manager$ctx
#' q <- plyxp_quos(
#'   counts_1 = counts + 1,
#'   cols(is_drug = condition == "drug"),
#'   .ctx = c("assays", "rows", "cols")
#' )
#' manager$eval(q[[1]])
#' manager$results()
#' # evaluating second quo without switching contexts will error
#' manager$eval(q[[2]]) |> try()
#' manager$ctx <- "cols"
#' manager$ctx
#' manager$eval(q[[2]])
#' manager$results()
#'
new_plyxp_manager <- function(obj, ...) {
  UseMethod("new_plyxp_manager")
}

#' @export
new_plyxp_manager.PlySummarizedExperiment <- function(obj, ...) {
  new_plyxp_manager(se(obj), ...)
}

group_details2 <- function(se) {
  group_data <- group_data_se_impl(se)

  grouped_rows <- !is.null(.rows <- group_data$row_groups)
  grouped_cols <- !is.null(.cols <- group_data$col_groups)

  if (grouped_rows && grouped_cols) {
    out <- S4Vectors::DataFrame(
      rows = S4Vectors::I(Replicated(.rows, length(.cols))),
      cols = S4Vectors::I(Replicated(.cols, length(.rows), each = TRUE))
    )
    return(out)
  }
  if (grouped_rows) {
    return(S4Vectors::DataFrame(rows = S4Vectors::I(.rows)))
  }
  if (grouped_cols) {
    return(S4Vectors::DataFrame(cols = S4Vectors::I(.cols)))
  }
  NULL
}

#' @export
new_plyxp_manager.SummarizedExperiment <- function(obj, ...) {

  group_detail <- group_details2(obj)

  .rows <- unreplicate(group_detail$rows)
  .cols <- unreplicate(group_detail$cols)
  mask_assay <- plyxp_assay$new(
    assays_(obj),
    .indices = group_detail,
    .nrow = nrow(obj),
    .ncol = ncol(obj),
    .env_bot = new_top_env()
  )

  mask_rows <- plyxp_mask$new(
    prepend_rownames(rowData(obj), column = ".features"),
    if (is.null(.rows)) NULL else as.list(.rows),
    .env_bot = new_top_env()
  )

  mask_cols <- plyxp_mask$new(
    prepend_rownames(colData(obj), column = ".samples"),
    if (is.null(.cols)) NULL else as.list(.cols),
    .env_bot = new_top_env()
  )

  mm <- plyxp_manager$new(
    .data = obj,
    .masks = list(
      assays = mask_assay,
      rows = mask_rows,
      cols = mask_cols
    )
  )

  mm$link_ctx(row_from_assay)
  mm$link_ctx(assay_from_row)
  mm$link_ctx(col_from_assay)
  mm$link_ctx(assay_from_col)
  mm$link_ctx(rows_from_cols)
  mm$link_ctx(cols_from_rows)
  mm
}

plyxp_evaluate <- function(mask, quos, ctxs = NULL, env = caller_env()) {
  # .call <- caller_call()
  ctxs <- ctxs %||% plyxp_quos_ctxs(quos)
  n_quo <- length(quos)
  curr_quo <- NULL
  try_fetch(
    {
      for (i in seq_len(n_quo)) {
        curr_quo <- quos[[i]]
        # nm <- nams[i]
        mask$ctx <- ctxs[[i]]
        mask$eval(curr_quo, env = env)
      }
    },
    error = function(cnd) {
      current_ctx <- mask$ctx
      current_gid <- mask$group_id
      message <- if (mask$n_groups > 1) {
        "error in expression {i} occured in group {current_gid} of the `{current_ctx}` context"
      } else {
        "error in expression {i} occured in the `{current_ctx}` context"
      }
      cli::cli_abort(
        message = message,
        parent = cnd,
        call = curr_quo,
        class = "plyxp_dplyr_eval_error"
      )
    }
  )
  invisible(mask)
}
