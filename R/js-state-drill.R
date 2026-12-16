# js-state spike: the drill. A click in a chart or a table with a drill
# target writes the click's claim into the target, a drill filter
# (blockr.dm's drill_filter_block) or a value filter. On
# main the claim goes over the control channel (ctrl-sender.R); here the
# renderer asks R for it with the output request `claim` and writes it into
# the drill filter's state with core's change_block command
# (inst/jsstate/viz-drill.js).

# The output request `claim`: the conditions that the selection given claims,
# from the input the output was made from, as one JSON string. "null" holds
# (the drill filter keeps what it has), "[]" clears.
viz_js_claim_request <- function(result, selection = NULL) {
  src <- viz_source(result)
  if (is.null(src)) {
    return("null")
  }
  claims <- viz_js_claims(src$view, src$data, src$args, selection)
  viz_js_claims_json(claims, src$data)
}

# A click on a block with a drill target is an event, the kit's `claim`, as
# on main, so the view's claims() reads it as main's sender does: a range
# holds, a table's clear holds, a chart's clear clears.
viz_js_claims <- function(view, data, args, selection) {
  kit <- viz_js_kit(view, args, data)
  kit$transient <- function() TRUE
  kit$claim <- shiny::reactiveVal(list(selection = selection))
  tryCatch(
    shiny::isolate(viz_js_parts(kit)$claims()),
    error = function(e) NULL
  )
}

# The claims in the shape of a drill filter's `columns`: values stay arrays,
# and each entry carries the type of its column, by which the drill filter
# casts the values.
viz_js_claims_json <- function(claims, data) {
  if (is.null(claims)) {
    return("null")
  }
  entries <- lapply(claims, function(e) {
    out <- list(
      name = as.character(e$name),
      mode = as.character(e$mode %||% "multi"),
      values = I(as.character(unlist(e$values))),
      type = viz_js_claim_type(data, as.character(e$name))
    )
    if (nzchar(e$table %||% "")) out$table <- as.character(e$table)
    if (length(e$label)) out$label <- as.character(e$label)
    out
  })
  as.character(jsonlite::toJSON(entries, auto_unbox = TRUE))
}

viz_js_claim_type <- function(data, col) {
  x <- if (is.data.frame(data) && col %in% names(data)) data[[col]]
  if (is.logical(x)) return("logical")
  if (is.integer(x) && !is.factor(x)) return("integer")
  if (is.numeric(x)) return("numeric")
  ""
}
