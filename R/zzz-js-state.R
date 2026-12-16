# js-state spike: the chart and table blocks as block classes of blockr.core's js-state
# branch. The kit's reactives run as they are, outside Shiny: each request
# builds a kit from the state and the input, and reads the payload under
# shiny::isolate(). Nothing is kept between requests, so every request
# computes from scratch.

#' @export
._BLOCKR_MODULES_ <- new.env(parent = emptyenv())

# The views the spike serves, each with its old constructor, whose formals
# are the state args, and its rules between arguments.
VIZ_JS_VIEWS <- list(
  chart = list(ctor = function() new_chart_block,
               normalize = function(v) chart_normalize(v)),
  table = list(ctor = function() new_table_block,
               normalize = function(v) table_normalize(v))
)

# A view's state args and their defaults: the formals of the old
# constructor, without `...`.
viz_js_formals <- function(view) {
  f <- formals(VIZ_JS_VIEWS[[view]]$ctor())
  f[names(f) != "..."]
}

# The values the kit holds, from the state args as R decoded them: checked
# against the spec and normalized, as the old constructor does.
viz_js_values <- function(view, args) {
  spec <- viz_block_spec(view)
  args <- args[intersect(names(args), names(spec$args))]
  args <- Filter(Negate(is.null), args)
  VIZ_JS_VIEWS[[view]]$normalize(viz_check(spec, args))
}

# What viz_block_server() hands a block's setup(), without a session.
viz_js_kit <- function(view, args, data) {
  values <- viz_js_values(view, args)
  spec <- viz_block_spec(view)
  state <- viz_state(values)
  list(
    spec = spec, state = state, revs = new_viz_revs(values),
    view = view, el = view, values = viz_values_but(state),
    data = shiny::reactive(data), session = NULL,
    claim = shiny::reactiveVal(NULL), transient = function() FALSE,
    capture = shiny::reactiveVal(NULL)
  )
}

# The parts of a view that requests and the block expression read: the
# payload, the frame the gear's counts describe, and the filter expression.
# They are the ones the view's server sets up, without the observers.
viz_js_parts <- function(kit) {
  if (identical(kit$view, "chart")) {
    src <- chart_sources(kit$data, kit$state)
    return(list(
      payload = chart_view(kit, src)$payload,
      frame = src$plain,
      expr = chart_expr(kit$data, kit$state, src),
      claims = chart_claims(kit, src)
    ))
  }
  src <- table_sources(kit$data, kit$state, kit$session)
  parts <- list(
    records = table_records_part(kit, src),
    groups = table_groups_part(kit, src),
    variables = table_variables_part(kit, src)
  )
  part <- function() parts[[kit$state$layout()]]
  titles <- table_titles(kit, src, part)
  list(
    payload = table_payload(kit, src, part, titles),
    frame = src$rows,
    expr = table_expr(kit, part),
    claims = table_claims(kit, part)
  )
}

viz_js_payload <- function(view, data, args) {
  p <- shiny::isolate(viz_js_parts(viz_js_kit(view, args, data))$payload())
  p$derived$capture_ratio <- canvas_capture_ratio()
  # One JSON string, encoded as Shiny encodes the payload message, so the
  # parts the kit already wrote as JSON go in verbatim.
  out <- as.character(shiny:::toJSON(p))
  if (nchar(out) > 1e6 && isTRUE(getOption("blockr.viz.log_payload", FALSE))) {
    message(sprintf("viz payload: %s, %s rows in, %.1f MB, data %.1f MB",
                    view, NROW(data), nchar(out) / 1e6,
                    nchar(p$data %||% "") / 1e6))
  }
  out
}

viz_js_counts <- function(view, data, args) {
  frame <- shiny::isolate(viz_js_parts(viz_js_kit(view, args, data))$frame())
  viz_column_counts(frame)
}

#' The rows a viz block passes on
#'
#' Its input, filtered by the selection, as the view's filter expression
#' says, and the source of what the block draws: the input and the state, in
#' the attribute `blockr_viz`, which the output family reads
#' (viz_output()). The block expression calls this, since the filter depends
#' on the data (group definitions, histogram bins, the table's rows).
#'
#' @param data The block's input.
#' @param args The view's state args that differ from their defaults.
#' @param view `"chart"` or `"table"`.
#' @export
viz_block_rows <- function(data, args = list(), view = "chart") {
  out <- data
  if (!is.null(args$selection) || !is.null(args$script)) {
    ex <- shiny::isolate(viz_js_parts(viz_js_kit(view, args, data))$expr())
    out <- eval(viz_fill_data(ex), list(data = data), environment())
  }
  attr(out, "blockr_viz") <- list(view = view, args = args, data = data)
  out
}

# `.(data)` in a kit expression becomes the symbol `data`.
viz_fill_data <- function(x) {
  if (is.call(x)) {
    if (identical(x[[1L]], as.name(".")) && length(x) == 2L &&
          identical(x[[2L]], as.name("data"))) {
      return(as.name("data"))
    }
    for (i in seq_along(x)) {
      if (!is.null(x[[i]])) x[[i]] <- viz_fill_data(x[[i]])
    }
  }
  x
}

# The block expression: viz_block_rows() with the state args that differ
# from their defaults. Every state arg is in the expression, since the
# output is made from the result, which then changes with every setting.
viz_js_expr <- function(view) {
  f <- function() {
    args <- mget(names(viz_js_formals(VIEW)), envir = environment())
    defaults <- lapply(viz_js_formals(VIEW), eval)
    keep <- args[!mapply(identical, args, defaults[names(args)])]
    blockr.core::bbquote(blockr.viz::viz_block_rows(.(data), .(keep), .(view)),
                         list(keep = keep, view = VIEW))
  }
  body(f) <- do.call(substitute, list(body(f), list(VIEW = view)))
  formals(f) <- viz_js_formals(view)
  f
}

# The source a result carries (viz_block_rows()), or NULL.
viz_source <- function(result) attr(result, "blockr_viz", exact = TRUE)

#' Viz outputs (js-state spike)
#'
#' The output family of the chart and table blocks: the payload the view
#' draws, as one JSON string, made from the source the result carries. Its
#' renderer mounts viz's views and edits the block's state through core's
#' `change_block` command.
#'
#' @param result A block's result.
#' @param ... Passed on.
#' @export
viz_output <- blockr.core::new_output_family(
  function(result, options = list(), info = list(), params = list(), ...) {
    src <- viz_source(result)
    own <- !is.null(src)
    # Any other data frame, such as a composed table, shows as a records
    # table with the defaults, which the reader cannot change.
    if (!own && is.data.frame(result)) {
      src <- list(view = "table", args = list(), data = result)
    }
    if (is.null(src)) {
      return(blockr.core::new_block_output(
        list(view = "", payload = "", own = FALSE), "viz_output"
      ))
    }
    blockr.core::new_block_output(
      list(view = src$view,
           payload = viz_js_payload(src$view, src$data, src$args),
           own = own),
      "viz_output"
    )
  },
  "viz_output",
  renderer = blockr.core::new_renderer(
    "viz_output", blockr.core::js_module("jsstate/viz-renderer.js")
  )
)

#' @export
output_schema.viz_output <- function(x, ...) {
  list(
    type = "object",
    properties = list(view = list(type = "string"),
                      payload = list(type = "string"),
                      own = list(type = "boolean")),
    required = list("view", "payload")
  )
}

#' @export
output_requests.viz_output <- function(x, ...) {
  list(claim = viz_js_claim_request, counts = function(result) {
    src <- viz_source(result)
    if (is.null(src) && is.data.frame(result)) {
      src <- list(view = "table", args = list(), data = result)
    }
    if (is.null(src)) return(list())
    viz_js_counts(src$view, src$data, src$args)
  })
}

viz_js_class <- function(view) {
  blockr.core::new_block_class(
    paste0("viz_", view, "_block"),
    inputs = "data",
    expr = viz_js_expr(view),
    ui = blockr.core::js_module(paste0("jsstate/", view, "-block.js")),
    output = viz_output
  )
}

#' Chart and table blocks (js-state spike)
#'
#' @name viz-js-blocks
#' @format NULL
#' @export
viz_chart_block <- viz_js_class("chart")

#' @rdname viz-js-blocks
#' @format NULL
#' @export
viz_table_block <- viz_js_class("table")

#' @rdname viz-js-blocks
#' @export
new_viz_chart_block <- blockr.core::block_constructor(viz_chart_block)

#' @rdname viz-js-blocks
#' @export
new_viz_table_block <- blockr.core::block_constructor(viz_table_block)

# js-state has no board options in a Shiny session. The spike reads none:
# every board option is unset, so viz uses its defaults.
viz_option_or_null <- function(...) NULL
viz_option_or_default <- function(opt, opts = NULL, ...) {
  if (is.list(opts) && !is.null(opts[[opt]])) opts[[opt]] else NULL
}

# Copied from blockr.ui main (R/table-preview.R), which the js-state
# blockr.ui no longer has.
ui_column_widths_px <- function(col_names,
                             col_labels = character(length(col_names)),
                             col_types = character(length(col_names)),
                             formatted = rep(list(character(0)),
                                             length(col_names)),
                             col_na = lapply(formatted, is.na),
                             wrap_names = FALSE) {
  n <- length(col_names)
  content_chars <- vapply(seq_len(n), function(j) {
    vals <- formatted[[j]][!col_na[[j]]]
    w <- max(nchar(vals, type = "width"), 0L, na.rm = TRUE)
    max(w, if (any(col_na[[j]])) 2L else 0L)
  }, numeric(1))
  # A wrapping header only needs room for its longest word; without wrap it
  # must fit end to end on one line.
  name_chars <- if (isTRUE(wrap_names)) {
    vapply(strsplit(col_names, "[[:space:]]+"), function(w) {
      if (!length(w)) return(0)
      max(nchar(w, type = "width"))
    }, numeric(1))
  } else {
    nchar(col_names, type = "width")
  }
  name_px <- name_chars * 8
  # Labels render at 11px under a 120px CSS cap, truncated to 18 chars +
  # ellipsis; type tags at 11px next to the sort-icon slot.
  label_px <- pmin(nchar(col_labels, type = "width"), 19L) * 6
  type_px <- nchar(col_types, type = "width") * 6 + 16
  content_px <- content_chars * 8
  # 32 = the two 16px cell paddings; clamp to the old 60px floor and a cap
  # a bit above the old 250px header bound.
  round(pmin(pmax(pmax(name_px, label_px, type_px, content_px) + 32, 60), 320))
}
