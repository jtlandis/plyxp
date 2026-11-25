

new_manager <- function(obj) {

  obj <- group_by(se_simple, rows(direction), cols(condition))



 mm$ctx <- "assays"
  mm$eval(plyxp_quo(enforce_2d_size(.rows$length, `plyxp:::ctx:::nrow`, `plyxp:::ctx:::ncol`), ctx = "assays", is_named = TRUE, name = "foo"))
  mm$eval(plyxp_quo(enforce_2d_size(.cols$condition, `plyxp:::ctx:::nrow`, `plyxp:::ctx:::ncol`), ctx = "assays", is_named = TRUE, name = "bar"))

  mm$ctx <- "rows"
  mm$eval(plyxp_quo(.assays$foo, ctx = "rows", is_named = FALSE))


  mm$eval(plyxp_quo(.cols$sample, ctx = "rows", is_named = FALSE))

  mm$ctx <- "cols"
  mm$eval(plyxp_quo(.assays$foo, ctx = "cols", is_named = FALSE))
  mm$eval(plyxp_quo(.assays$counts, ctx = "cols", is_named = FALSE))

  mm$results()
  mm$apply(\(m) lapply(m$names, m$unchop))

  mm$apply(\(m) lapply(m$added, m$get_chop))

}
