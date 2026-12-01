# The chart block's arguments: one entry per public argument of
# new_chart_block(), grouped as in the gear and assembled in formal order by
# chart_spec() at the end. viz_arg() is in R/spec.R, the shared entries in
# R/spec-base.R, old names in R/legacy.R.

# viz_arg() with `slot = TRUE` as the default: most chart arguments are slots.
chart_arg <- function(..., slot = TRUE) viz_arg(..., slot = slot)

SPEC_CHART_TYPES <- c("bar", "histogram", "waterfall", "pie", "treemap",
                      "boxplot", "pointrange", "scatter", "line", "area",
                      "band", "gantt")
# The type tiles' words, in SPEC_CHART_TYPES order.
SPEC_CHART_TYPE_LABELS <- c("Bar", "Histogram", "Waterfall", "Pie", "Treemap",
                            "Boxplot", "Pointrange", "Scatter", "Line", "Area",
                            "Band", "Gantt")
SPEC_CHART_AGGREGATED <- c("bar", "waterfall", "pie", "treemap",
                           "boxplot", "pointrange")
SPEC_CHART_INDIVIDUAL <- c("scatter", "line", "area", "band")
SPEC_CHART_NUMBER_TYPES <- c(SPEC_CHART_AGGREGATED, "scatter", "line",
                             "area", "histogram")

# The help line under what a subtitle word opens, shared by the settings that
# read the same way.
SPEC_LINES_HELP <- paste("Separate lines with ;. Name a line with Name: value,",
                         "e.g. Target: 4; Max: 6.")
SPEC_TICKS_HELP <- paste("Auto picks the ticks. Every sets a step, at lists the",
                         "ticks, e.g. 0, 25, 50.")

# viz: long the spec declares one argument per entry
chart_spec_mapping <- function() {
  list(
    type = chart_arg(
      type = "enum", default = "bar", values = SPEC_CHART_TYPES,
      gear = gear("Chart type", "tiles", "Chart type",
                  labels = SPEC_CHART_TYPE_LABELS),
      example = "scatter",
      describe = paste(
        "Chart type. Aggregated: bar, waterfall, pie, treemap, boxplot,",
        "pointrange. One mark per row: scatter, line, area, band.",
        "Also histogram and gantt (intervals on lanes)."
      )
    ),

    category = chart_arg(
      type = "column", null = "unset",
      applies = SPEC_CHART_AGGREGATED,
      gear = gear("Mapping", "column", "Category"),
      example = "Species",
      describe = paste(
        "Column whose values become the bars, slices, tiles, boxes or",
        "points: one mark per value. The same whichever way a bar lies."
      )
    ),

    value = chart_arg(
      type = "column", null = "unset",
      applies = SPEC_CHART_AGGREGATED,
      gear = gear("Mapping", "column", "Value"),
      example = "Sepal.Length",
      describe = paste(
        "Column `func` aggregates per category; unused by",
        "`func = \"count\"`. Boxplot and pointrange: the column whose",
        "spread each box or point range shows."
      )
    ),

    func = chart_arg(
      type = "enum", default = "count",
      values = c("count", "count_distinct", "pct_distinct", "mean", "median",
                 "sum", "min", "max", "identity"),
      applies = c("bar", "waterfall", "pie", "treemap"),
      gear = gear("Mapping", "select", "Aggregate",
                  labels = c("Count", "Count distinct", "% of panel", "Mean",
                             "Median", "Sum", "Min", "Max", "None (as is)")),
      example = "count",
      describe = paste(
        "Aggregation of `value` per category. \"identity\" draws",
        "the value as is; \"pct_distinct\" is the share of the panel's",
        "distinct values (see `percent_of`)."
      )
    ),

    x = chart_arg(
      type = "column", null = "unset",
      applies = c(SPEC_CHART_INDIVIDUAL, "histogram", "gantt"),
      gear = gear("Mapping", "column", "X"),
      example = "Sepal.Length",
      describe = paste(
        "Column on the horizontal axis of a scatter, line, area or band.",
        "Histogram: the column that is binned. Gantt: the interval start."
      )
    ),

    y = chart_arg(
      type = "column", null = "unset",
      applies = c(SPEC_CHART_INDIVIDUAL, "gantt"),
      gear = gear("Mapping", "column", "Y"),
      example = "Sepal.Width",
      describe = "Column on the vertical axis. Gantt: the lane."
    ),

    color = chart_arg(
      type = "column", null = "no color",
      applies = except("waterfall", "pie", "treemap"),
      gear = gear("Add mapping", "column", "Color"),
      example = "Species",
      describe = "Column mapped to color, at most 15 levels."
    ),

    facet = chart_arg(
      type = "column", null = "one panel",
      gear = gear("Add mapping", "column", "Facet"),
      describe = "Column to facet by, one small panel per level."
    ),

    facet_row = chart_arg(
      type = "column", null = "panels wrap",
      gear = gear("Add mapping", "column", "Facet rows"),
      describe = paste(
        "Column whose levels make the rows of a panel grid, `facet` making",
        "its columns. Each row gets its own numeric y scale when `facet_scales`",
        "is \"free_y\" or \"free\"; each column its own numeric x scale when",
        "it is \"free_x\" or \"free\"."
      )
    ),

    series = chart_arg(
      type = "column", null = "no series",
      applies = c(SPEC_CHART_INDIVIDUAL, "gantt"),
      gear = gear("Add mapping", "column", "Series"),
      describe = paste(
        "Column whose values split rows into separate series: one line or",
        "point group per value, the bar label on a gantt."
      )
    ),

    xend = chart_arg(
      type = "column", null = "dots at x",
      applies = "gantt",
      gear = gear("Mapping", "column", "X end"),
      describe = "Interval end. A row without an end is drawn as a dot at `x`."
    ),

    open = chart_arg(
      type = "column", null = "no arrow",
      applies = "gantt",
      gear = gear("Add mapping", "column", "Open end"),
      describe = paste(
        "Logical column. TRUE draws an arrowhead after the bar's end (still",
        "ongoing); a TRUE row without an end runs to the last x drawn."
      )
    ),

    label = chart_arg(
      type = "column", null = "no labels",
      applies = c("bar", "pie", "treemap", "scatter", "line", "area", "gantt"),
      gear = gear("Add mapping", "column", "Label"),
      describe = paste(
        "Column written on the marks. A bar, slice or tile shows it only when",
        "its rows agree on one value."
      )
    ),

    linetype = chart_arg(
      type = "column", null = "all solid",
      applies = c("line", "area"),
      gear = gear("Add mapping", "column", "Dash by"),
      describe = paste(
        "Column whose values set a line's dash: the first value is solid,",
        "the others dashed."
      )
    ),

    shape = chart_arg(
      type = "column", null = "all circles",
      applies = c("scatter", "line"),
      gear = gear("Add mapping", "column", "Shape by"),
      describe = paste(
        "Column whose values set each point's marker: circle, triangle,",
        "diamond, square, rounded square, pin, arrow, then again. Levels in",
        "factor order, else sorted; a missing value is a circle. A line",
        "chart shows its points when it is set."
      )
    ),

    highlight = chart_arg(
      type = type_named(type_values(), max = 1L),
      null = "no highlight",
      applies = c("bar", "scatter", "line", "area"),
      gear = gear("Add mapping", "column", "Highlight"),
      slot = FALSE,
      describe = paste(
        "One column and some of its values, as `list(country = \"Switzerland\")`.",
        "Matching marks keep their color; every other mark is gray."
      ),
      example = list(country = "Switzerland")
    ),

    tooltip = chart_arg(
      type = "columns", null = "no extra columns",
      applies = c("bar", SPEC_CHART_INDIVIDUAL, "gantt"),
      gear = gear("Add mapping", "columns", "Tooltip fields"),
      slot = FALSE,
      describe = "Extra columns shown in each mark's tooltip."
    ),

    ymin = chart_arg(
      type = "columns", null = "no interval",
      applies = c("scatter", "line", "area"),
      gear = gear("Marks", "column", "Interval low"),
      slot = FALSE,
      describe = paste(
        "Columns holding the lower end of an interval per row, the first the",
        "outermost. A line draws shaded bands, a scatter error bars."
      )
    ),

    ymax = chart_arg(
      type = "columns", null = "no interval",
      applies = c("scatter", "line", "area"),
      gear = gear("Marks", "column", "Interval high"),
      slot = FALSE,
      describe = "Columns holding the upper end of an interval, as `ymin`."
    )
  )
}

# viz: long the spec declares one argument per entry
chart_spec_look <- function() {
  list(
    orientation = chart_arg(
      type = "enum", values = c("horizontal", "vertical"),
      null = "horizontal for bar, vertical for boxplot and pointrange",
      applies = c("bar", "boxplot", "pointrange"),
      gear = gear("Look", "segmented", "Orientation",
                  labels = c("Horizontal", "Vertical"), icons = TRUE),
      describe = paste(
        "Which way a bar, boxplot or pointrange lies. It changes no mapping:",
        "`category` stays the category either way."
      )
    ),

    position = chart_arg(
      type = "enum", default = "stack", values = c("stack", "dodge", "fill"),
      applies = c("bar", "area", "histogram"),
      gear = gear("Look", "segmented", "Stacking",
                  labels = c("Stacked", "Side by side", "100%"), when = "color",
                  icons = TRUE),
      example = "stack",
      describe = "Layout of a color split: stacked, side by side, or to 100%."
    ),

    legend = chart_arg(
      type = "enum", default = "bottom",
      values = c("bottom", "top", "marks", "none"),
      gear = gear("Look", "segmented", "Legend",
                  labels = c("Below", "Above", "On the marks", "None"),
                  when = "color", icons = TRUE),
      example = "marks",
      describe = paste(
        "Where the color legend goes. \"marks\" writes the names on the marks",
        "where the type has room, and keeps the legend elsewhere."
      )
    ),

    y_transform = chart_arg(
      type = "enum", default = "identity", values = c("identity", "log10"),
      applies = c("scatter", "line", "band"),
      gear = gear("Look", "segmented", "Y scale", labels = c("Linear", "Log"),
                  icons = TRUE),
      example = "log10",
      describe = paste(
        "\"log10\" draws a base-10 y axis. Values at or below zero are not",
        "drawn; a note under the chart counts them."
      )
    ),

    x_transform = chart_arg(
      type = "enum", default = "identity", values = c("identity", "log10"),
      applies = "scatter",
      gear = gear("Look", "segmented", "X scale", labels = c("Linear", "Log"),
                  icons = TRUE),
      example = "log10",
      describe = "As `y_transform`, for the x axis of a scatter."
    ),

    x_limits = chart_arg(
      type = "limits", null = "auto",
      applies = c("scatter", "line", "area", "band", "gantt"),
      gear = gear("Look", "range", "X limits"),
      example = c(NA, 100),
      describe = paste(
        "The x axis from and to, as `c(0, 100)`; `NA` at either end is",
        "auto. Dates as \"2024-01-01\". Marks outside are cut off, not",
        "dropped from the data. Drag zoom works inside the limits, and",
        "a reset returns to them. A subtitle template names them as",
        "`{@x_limits}`, printed as \"2024-01-01 to auto\"."
      )
    ),

    y_limits = chart_arg(
      type = "limits", null = "auto",
      applies = c("scatter", "line", "area", "band", "bar", "histogram",
                  "waterfall", "boxplot", "pointrange"),
      gear = gear("Look", "range", "Y limits"),
      example = c(0, NA),
      describe = paste(
        "As `x_limits`, for the value axis: y on a scatter, line, area or",
        "band, `value`'s axis on the aggregated types, whichever way they",
        "lie."
      )
    ),

    x_ticks = chart_arg(
      type = "ticks", null = "auto",
      applies = c("scatter", "line", "area", "band", "gantt"),
      gear = gear("Look", "ticks", "X ticks", help = SPEC_TICKS_HELP),
      example = "7 days",
      describe = paste(
        "Where the x axis puts its ticks. One number is a step: `10` ticks",
        "every 10, at its multiples. On a date axis the step takes a unit,",
        "\"7 days\", \"2 weeks\", \"month\", \"quarter\" or \"year\"; days and",
        "weeks count from the axis start. Two values or more are the ticks",
        "themselves, `c(0, 25, 50, 100)`, dates as \"2024-01-01\". A log axis",
        "takes a list only. A list keeps the axis range; a step rounds an auto",
        "end out to the next tick. A subtitle template names it as",
        "`{@x_ticks}`, printed \"every 7 days\" or \"at 0, 25, 50, 100\"."
      )
    ),

    y_ticks = chart_arg(
      type = "ticks", null = "auto",
      applies = c("scatter", "line", "area", "band", "bar", "histogram",
                  "waterfall", "boxplot", "pointrange"),
      gear = gear("Look", "ticks", "Y ticks", help = SPEC_TICKS_HELP),
      example = 25,
      describe = paste(
        "As `x_ticks`, for the value axis: y on a scatter, line, area or",
        "band, `value`'s axis on the aggregated types, whichever way they",
        "lie."
      )
    ),

    x_ranges = chart_arg(
      type = type_named(type_values()), null = "no ranges",
      applies = c("bar", "scatter", "line", "area"),
      gear = gear("Reference lines", "text", "Shaded", parse = "ranges"),
      slot = FALSE,
      describe = paste(
        "Named stretches of x shaded behind the marks, as",
        "`list(Recession = c(\"2008-01-01\", \"2009-06-30\"))`. Text form:",
        "\"Recession: 2008-01-01 to 2009-06-30; ...\"."
      ),
      example = list(Recession = c("2008-01-01", "2009-06-30"))
    ),

    waterfall_totals = chart_arg(
      type = type_values(of = "category"), null = "no totals",
      applies = "waterfall",
      gear = gear("Look", "values", "Totals"),
      slot = FALSE,
      describe = "Steps of a waterfall drawn as totals, from zero."
    )
  )
}

chart_spec_sorting <- function() {
  list(
    sort_by = chart_arg(
      type = "string", null = "by type",
      applies = c(SPEC_CHART_AGGREGATED, "gantt"),
      gear = gear("Order", "select", "Sort"),
      example = "value",
      describe = paste(
        "Category order: \"value\", \"data\", \"alpha\", or a column (its",
        "per-category minimum). Gantt: \"onset\", \"alpha\" or a column.",
        "NULL: \"data\" for date, numeric and factor categories, else \"value\"."
      )
    ),

    sort_dir = chart_arg(
      type = "enum", values = c("asc", "desc"),
      null = "desc for sort_by = \"value\", else asc",
      applies = c(SPEC_CHART_AGGREGATED, "gantt"),
      gear = gear("Order", "segmented", "Direction",
                  labels = c("Ascending", "Descending"), icons = TRUE),
      example = "desc",
      describe = "Sort direction."
    )
  )
}

chart_spec_numbers <- function() {
  list(
    value_labels = chart_arg(
      type = "bool", default = FALSE,
      applies = c("bar", "waterfall", "histogram"),
      gear = gear("Numbers", "segmented", "Value labels",
                  labels = c("Show", "Off")),
      example = TRUE,
      describe = paste(
        "TRUE writes each bar's value at its end: a stack its total, a",
        "filled bar each share."
      )
    ),

    format = viz_format_arg(SPEC_CHART_NUMBER_TYPES, example = "compact"),
    unit = viz_unit_arg(SPEC_CHART_NUMBER_TYPES),

    percent_of = chart_arg(
      type = "enum", default = "facet",
      values = c("facet", "category", "color", "total"),
      applies = "bar",
      gear = gear("Numbers", "select", "Percent of",
                  labels = c("Facet", "Category", "Color", "Whole chart"),
                  help = paste("What 100% is: each facet, each category, each color,",
                               "or the whole chart.")),
      example = "facet",
      describe = paste(
        "The role whose levels a `pct_distinct` denominator is taken",
        "within, or \"total\" for the whole chart."
      )
    ),

    missing = viz_missing_arg(applies = "bar"),

    show_n = chart_arg(
      type = "enum", default = "none",
      values = c("none", "axis", "facet", "both"),
      gear = gear("Numbers", "select", "Group counts",
                  labels = c("Off", "On category axis", "On facet labels",
                             "On axis + facets")),
      example = "none",
      describe = "Observation counts in labels, e.g. \"Female (12)\"."
    ),

    id = chart_arg(
      type = "column", null = "count rows",
      gear = gear("Numbers", "column", "Individual id",
                  help = paste("Group counts count each individual once, however",
                               "many rows they have.")),
      example = "customer_id",
      describe = paste(
        "Column that identifies an individual, counted distinct by the band",
        "and by `show_n`."
      )
    )
  )
}

chart_spec_lines <- function() {
  list(
    value_lines = chart_arg(
      type = "numbers", null = "no lines",
      applies = c("bar", "waterfall", "boxplot", "pointrange", "scatter", "line",
                  "area", "histogram"),
      gear = gear("Reference lines", "text", "Horizontal", parse = "lines",
                  help = SPEC_LINES_HELP),
      describe = paste(
        "Positions of dashed reference lines across the value axis: `value`'s",
        "axis, y on a scatter, line, area or histogram. Names are labels.",
        "Text form: \"Target: 4; 6\"."
      )
    ),

    x_lines = chart_arg(
      type = type_values(of = "x"), null = "no lines",
      applies = c("bar", "scatter", "line", "area"),
      gear = gear("Reference lines", "text", "Vertical", parse = "lines",
                  help = SPEC_LINES_HELP),
      describe = paste(
        "Positions of dashed reference lines across x, or across a bar's",
        "category axis: numbers, dates or category values. Names are labels."
      )
    ),

    identity_line = chart_arg(
      type = "bool", default = FALSE,
      applies = "scatter",
      gear = gear("Reference lines", "segmented", "Identity line",
                  labels = c("Show y = x", "Off")),
      example = FALSE,
      describe = "TRUE draws a dashed y = x line."
    ),

    ref_min = chart_arg(
      type = "column", null = "no lower limit",
      applies = "band",
      gear = gear("Reference lines", "column", "Reference low"),
      describe = paste(
        "Column holding a lower reference limit per row, drawn as a dashed",
        "line at its median and labelled with its spread."
      )
    ),

    ref_max = chart_arg(
      type = "column", null = "no upper limit",
      applies = "band",
      gear = gear("Reference lines", "column", "Reference high"),
      describe = "Column holding an upper reference limit per row, as `ref_min`."
    ),

    ref_lines = chart_arg(
      type = "columns", null = "no lines",
      applies = c("scatter", "line", "area"),
      gear = gear("Reference lines", "columns", "From columns"),
      slot = FALSE,
      describe = paste(
        "Columns holding reference limits (a normal range, grade",
        "thresholds). Per panel, each column with a value in the panel's rows",
        "draws a dashed horizontal line at the mean of those values,",
        "labelled with the column's label, else its name."
      )
    ),

    ref_line_colors = chart_arg(
      type = type_named("string"), null = "the reference line color",
      applies = c("scatter", "line", "area"),
      slot = FALSE,
      describe = paste(
        "Colors of the `ref_lines`, by column, as",
        "`list(LLN = \"#4DAF4A\", ULN = \"#4DAF4A\")`. A column without one",
        "takes the reference line color."
      ),
      example = list(LLN = "#4DAF4A", ULN = "#4DAF4A")
    )
  )
}

chart_spec_facets <- function() {
  list(
    facet_scales = chart_arg(
      type = "enum", default = "fixed",
      values = c("fixed", "free_x", "free_y", "free"),
      applies = except("pie", "treemap"),
      gear = gear("Look", "select", "Panel scales",
                  labels = c("Shared across panels", "Free x", "Free y",
                             "Free x and y"),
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
        "\"free_x\". In a grid (`facet_row`) a free numeric x is shared within",
        "a column and a free numeric y within a row."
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

# The chart spec, in the formal order of new_chart_block(). `...` comes
# second, after `type`. Called by viz_block_spec("chart").
chart_spec <- function() {
  shared <- viz_shared_args()
  order <- c(
    "type", "category", "value", "func", "x", "xend", "open", "y", "color", "facet",
    "facet_row", "series", "label",
    "orientation", "position", "sort_by", "sort_dir", "value_labels",
    "format", "unit", "y_transform", "x_transform", "x_limits", "y_limits", "x_ticks", "y_ticks",
    "tooltip", "drill",
    "line_width", "point_size", "connect", "value_lines", "x_lines", "ymin",
    "ymax", "linetype", "shape", "x_ranges", "legend", "highlight", "smoother",
    "identity_line", "box_points", "summary", "whiskers", "connect_centers",
    "band_window", "band_size", "band_min_n", "id", "ref_min", "ref_max",
    "ref_lines", "ref_line_colors",
    "waterfall_totals", "bins", "show_n", "missing", "percent_of",
    "facet_scales", "facet_cols", "download", names(shared)
  )
  args <- c(chart_spec_mapping(), chart_spec_look(), chart_spec_sorting(),
            chart_spec_numbers(), chart_spec_lines(), chart_spec_marks(),
            chart_spec_facets(), chart_spec_interact(), shared)
  viz_spec("chart", args[order])
}
