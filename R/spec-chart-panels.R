# The chart spec's facet panel arguments and its click and download
# arguments. Split out of spec-chart.R for length; chart_spec() assembles
# them.

chart_spec_facets <- function() {
  list(
    facet_scales = chart_arg(
      type = "enum", default = "fixed",
      values = c("fixed", "free_x", "free_y", "free", "free_grid"),
      applies = except("pie", "treemap"),
      gear = gear("Look", "select", "Panel scales",
                  labels = c("Shared across panels", "Free x", "Free y",
                             "Free x and y", "Free per row and column"),
                  help = paste("Shared keeps panels comparable. A free axis fits",
                               "each panel's own data; free categories list only",
                               "the panel's own.")),
      example = "fixed",
      describe = paste(
        "Which axes, as drawn, each panel fits to its own data: \"fixed\"",
        "shares both across panels, \"free_x\" frees x, \"free_y\" frees y,",
        "\"free\" both. A free category axis (x on a vertical bar, y on a",
        "horizontal bar and a gantt) lists only the panel's own categories,",
        "in a wrap and in a grid: a waterfall of subjects faceted by arm takes",
        "\"free_x\". In a grid (`facet_row`) \"free\" gives each panel its own",
        "axes; \"free_x\" shares a numeric x within a column and \"free_y\" a",
        "numeric y within a row. \"free_grid\" follows ggplot2's facet_grid():",
        "x is shared within a column and y within a row, and a category axis",
        "lists the categories of its column or row, so a box plot by visit in",
        "a treatment by parameter grid lines up each treatment's visits on one",
        "value range per parameter row. Outside a grid it is \"free\"."
      )
    ),

    facet_cols = chart_arg(
      type = "integer", default = opt("blockr.viz.facet_cols"),
      bounds = bounds(1), null = "fit the width",
      gear = gear("Look", "select", "Panel columns", when = "facet"),
      describe = "Panels per row. NULL fits as many as the card is wide."
    )
  )
}

chart_spec_interact <- function() {
  list(
    drill = chart_arg(
      type = "column", also = "auto",
      null = "a click does nothing",
      gear = gear("Drill-down", "toggle", "On click",
                  labels = c("Filter on", "Off")),
      example = "Species",
      describe = paste(
        "Column a click filters downstream on, or \"auto\" for the type's",
        "natural target (the clicked group, bin or lane)."
      )
    ),

    download = viz_download_arg(ctrl = FALSE)
  )
}
