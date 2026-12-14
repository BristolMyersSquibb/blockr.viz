.onLoad <- function(libname, pkgname) {
  # nocov start

  shiny::addResourcePath(
    "blockr-viz-js",
    system.file("js", package = pkgname)
  )
  shiny::addResourcePath(
    "blockr-viz-css",
    system.file("css", package = pkgname)
  )

  viz_input_handlers(lapply(names(VIZ_BLOCK_SPECS), viz_block_spec))
  # js-state: blocks are listed in ._BLOCKR_MODULES_, not registered.
  ._BLOCKR_MODULES_$blocks <- blockr.core::read_blocks_yml(pkgname)
  # blockr.assistant's view_block takes pictures of charts through it.
  ._BLOCKR_MODULES_$modules <- list(assistant = "jsstate/viz-assistant.js")
  try(viz_register_exporters(), silent = TRUE)

  invisible(NULL)
} # nocov end
