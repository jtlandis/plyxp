## connection between rows and assays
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
   #  .ncol_groups  is only forced if .__is_goruped_cols__. is TRUE
   # from the mapper argument
  .ncol_groups = vec_size(unreplicate(.ctx$.indices$cols)),
  .nrow_groups = `plyxp:::ctx:::n_groups`,
  .col_shift = (seq_len(.ncol_groups) - 1L) * .nrow_groups,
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

## connection between cols and assays

col_from_assay <- new_view_spec(
    "cols", "assays",
    # installs from `from`
    .ncol_groups = .ctx[["plyxp:::ctx:::n_groups"]],
    .nrow_groups = `plyxp:::ctx:::n_groups` %/% .ncol_groups,
    .nrows = `plyxp:::group:::nrow`,
    # required args
    mapper = ~ ((.x - 1L) %/% .nrow_groups) + 1L,
    # should only expect a single chop in this context
    # default is fine
    asis = ~ .subset2(.x, 1L),
    reshape = ~ vec_rep_each(.x, times = .nrows[.i])
  )

  assay_from_col <- new_view_spec(
    "assays", "cols",
    # installs from `from`
    .__is_grouped_rows__. = .ctx[[".is_grouped_rows"]],
    .__is_grouped_cols__. = .ctx[[".is_grouped_cols"]],
    .__ordered_rows__. = order(list_unchop(as.list(unreplicate(.ctx$.indices$rows)))),
    .ncol_groups = `plyxp:::ctx:::n_groups`,
    # argument is only forced from mapper if .__is_grouped_rows__. is TRUE
    # thus we do not need to check if .indices is null
    .nrow_groups = vec_size(unreplicate(.ctx$.indices$rows)),
    .row_shift = seq_len(.nrow_groups),
    mapper = ~ {if (.__is_grouped_rows__.) {
      .row_shift + ((.x - 1L) * .nrow_groups)
    } else {.x}},
    asis = ~{
      if (!.__is_grouped_rows__.) {
        .subset2(.x, 1L)
      } else {
        do.call(rbind, .x)[.__ordered_rows__.,, drop = FALSE]
      }
    },
    reshape = ~ lapply(seq_len(ncol(.x)), \(i) .x[,i, drop = FALSE])
  )

## connection between rows and cols

rows_from_cols <- new_view_spec(
  "rows", "cols",
  .ncol_groups = `plyxp:::ctx:::n_groups`,
  .__is_grouped_cols__. = .is_grouped,
  .seq = seq_len(.ncol_groups),
  mapper = ~ .seq,
  asis = ~ if (.__is_grouped_cols__.) {
    list_unchop(.x, indices = .indices)
  } else {
    .subset2(.x, 1L)
  },
  reshape = ~ vec_rep(list(.x), .from[["plyxp:::group:::size"]][.i])
)

cols_from_rows <- new_view_spec(
  "cols", "rows",
  .nrow_groups = `plyxp:::ctx:::n_groups`,
  .__is_grouped_rows__. = .is_grouped,
  .seq = seq_len(.nrow_groups),
  mapper = ~ .seq,
  asis = ~ if (.__is_grouped_rows__.) {
    list_unchop(.x, indices = .indices)
  } else {
    .subset2(.x, 1L)
  },
  reshape = ~ vec_rep(list(.x), .from[["plyxp:::group:::size"]][.i])
)
