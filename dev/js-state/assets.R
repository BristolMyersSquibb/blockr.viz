# Fills inst/jsstate/ for the js-state spike: the chart module's flat folder,
# since blockr.core serves only the files beside a module. Copies viz's
# bundles, ECharts, the old blockr.ui widgets (from the blockr.dplyr
# js-state-poc worktree) and writes the state's schema. Run from the
# package root, after tools/bundle.js, with the js-state library (run.sh),
# so the schema follows the installed branch.
out <- "inst/jsstate"
dir.create(out, showWarnings = FALSE)
cp <- function(from, to) stopifnot(file.copy(from, file.path(out, to), overwrite = TRUE))
cp("inst/js/dist/core.js", "viz-core.js")
cp("inst/js/dist/chart.js", "viz-chart.js")
cp("inst/js/dist/table.js", "viz-table.js")
cp("inst/css/dist/core.css", "viz-core.css")
cp("inst/css/dist/table.css", "viz-table.css")
cp("inst/css/chart.css", "viz-chart.css")
cp("inst/css/tooltip.css", "viz-tooltip.css")
cp(system.file("htmlwidgets/lib/echarts-6.0.0/echarts.min.js", package = "echarts4r"),
   "echarts.min.js")
legacy <- "../js-state-dplyr/inst/js"
cp(file.path(legacy, "legacy-ui.js"), "legacy-ui.js")
cp(file.path(legacy, "legacy-ui.css"), "legacy-ui.css")

# Any value for every state arg: the spike checks values in R (viz_check()).
for (view in c("chart", "table")) {
  args <- names(blockr.viz:::viz_js_formals(view))
  schema <- list(
    `$schema` = "http://json-schema.org/draft-07/schema#",
    type = "object",
    properties = stats::setNames(rep(list(structure(list(), names = character())),
                                     length(args)), args),
    additionalProperties = FALSE
  )
  writeLines(jsonlite::toJSON(schema, auto_unbox = TRUE, pretty = TRUE),
             file.path(out, paste0(view, "-block.schema.json")))
}
