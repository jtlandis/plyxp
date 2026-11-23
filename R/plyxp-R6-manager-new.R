
row_from_assay <- new_view_spec(
    "rows", "assays",
    # installs from `from`
    .nrow_groups = .ctx[["plyxp:::ctx:::n_groups"]],
    .ncols = `plyxp:::group:::ncol`,
    # required args
    mapper = ~ ((.x - 1L) %% .nrow_groups) + 1L,
    # should only expect a single chop in this context
    # default is fine
    asis = ~ .subset2(.x, 1L),
    reshape = ~ vec_rep(.x, times = .ncols[.i])
  )

assay_from_row <- new_view_spec(
  "assays", "rows",
  # installs from `from`
  .__is_grouped_rows__. = .ctx[[".is_grouped_rows"]],
  .__is_grouped_cols__. = .ctx[[".is_grouped_cols"]],
  .__ordered_cols__. = order(list_unchop(as.list(unreplicate(.ctx$.indices$cols)))),
  .ncol_groups = vec_size(unreplicate(.ctx$.indices$cols)),
  .nrow_groups = if (.__is_grouped_rows__.) vec_size(unreplicate(.ctx$.indices$rows)) else 1L,
  .col_shift = (seq_len(.ncol_groups) - 1L) * .nrow_groups,
  .ncols = if (.__is_grouped_cols__.) {
    cols <- .ctx$.indices$cols
    ucols <- unreplicate(cols, TRUE)
    unreplicate(cols) <- lengths(ucols)
    as.vector(cols)
  } else {
    n <- .__from_n_groups__.
    if (n == 0L) {
      n <- 1L
    }
    vec_rep(.ncol, n)
  },
  .nrows = if (.__is_grouped_rows__.) {
    rows <- .ctx$.indices$rows
    urows <- unreplicate(rows, TRUE)
    unreplicate(rows) <- lengths(urows)
    as.vector(rows)
  } else {
    n <- .__from_n_groups__.
    if (n == 0L) {
      n <- 1L
    }
    vec_rep(.nrow, n)
  },
  mapper = ~ {if (.__is_grouped_cols__.) {
    .col_shift + .x
  } else {.x}},
  asis = ~{
    if (!.__is_grouped_cols__.) {
      .subset2(.x, 1L)
    } else {
      do.call(cbind, .x)[,.__ordered_cols__., drop = FALSE]
    }
  },
  reshape = ~ vec_chop(.x, indices = as.list(seq_len(nrow(.x))))
)

new_manager <- function(obj) {

  obj <- group_by(se_simple, rows(direction), cols(condition))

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
    .data = se(obj),
    .masks = list(
      assays = mask_assay,
      rows = mask_rows,
      cols = mask_cols
    )
  )

  mm$link_ctx(row_from_assay)
  mm$link_ctx(assay_from_row)

 mm$ctx <- "assays"
  mm$eval(plyxp_quo(.rows$length, ctx = "assays", is_named = TRUE, name = "foo"))

  mm$ctx <- "rows"
  mm$eval(plyxp_quo(.assays$counts, ctx = "rows", is_named = FALSE))

  mm$results()
  mm$apply(\(m) lapply(m$names, m$unchop))

  mm$apply(\(m) lapply(m$added, m$get_chop))

}
