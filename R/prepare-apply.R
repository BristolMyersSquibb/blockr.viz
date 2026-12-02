#' Running a block's prepare script
#'
#' Between the parse layer (R/prepare-parse.R, R/prepare-expr.R) and the
#' block's reactives (viz_script_sources(), R/kit-script.R): run the compiled
#' script on the frame the block draws, and splice it into the block's
#' expression. Its controls as the browser and the titles see them are in
#' R/prepare-controls.R.
#'
#' @name prepare-apply
#' @keywords internal
NULL


#' Run a prepare script on a data frame
#'
#' The script is compiled as for the block's expression (values substituted in
#' as literals, with `slot = FALSE` so the body carries a bare `data` symbol),
#' then evaluated with `data` bound to the frame.
#'
#' A script that throws returns the error message, which the caller ships to
#' the browser. Falling back to the untransformed frame would draw the wrong
#' data without a word.
#'
#' @param data A data frame (or `NULL` before the upstream arrives).
#' @param parsed The result of [cb_parse()].
#' @param specs Input specs from [cb_specs()].
#' @param values Named list of current control values.
#' @param once The block's prep_once() (R/prepare-once.R), which keeps the
#'   frame for the block's expression, or NULL to just run the script.
#' @return A list with `data` (the prepared frame, or `NULL` on failure) and
#'   `error` (`NULL`, or the message).
#' @noRd
dd_prepare_run <- function(data, parsed, specs, values = list(),
                           once = NULL) {

  if (is.null(data)) {
    return(list(data = NULL, error = NULL))
  }
  # Check the parse first: cb_parse() reports a failure with an empty
  # statement list.
  if (is.null(parsed)) {
    return(list(data = data, error = NULL))
  }
  if (!parsed$ok) {
    return(list(data = NULL, error = parsed$error))
  }
  if (!length(parsed$stmts)) {
    return(list(data = data, error = NULL))
  }

  body <- cb_expr(parsed, specs, values, slot = FALSE)

  # All declarations and no body is a half-written script, not an error.
  if (is.null(body)) {
    return(list(data = data, error = NULL))
  }

  run <- function() eval(body, blockr.core::eval_env(list(data = data)))
  out <- tryCatch(
    if (is.null(once)) run() else once(body, data, run),
    error = function(e) e
  )

  if (inherits(out, "error")) {
    return(list(data = NULL, error = conditionMessage(out)))
  }
  if (!is.data.frame(out)) {
    return(list(
      data = NULL,
      error = paste0("the script returned ", paste(class(out), collapse = "/"),
                     ", not a data frame")
    ))
  }

  # What the board put on the input still describes the output. A failure
  # here must not cost the reader the script's result.
  out <- tryCatch(prepare_keep_attrs(out, data), error = function(e) out)

  list(data = out, error = NULL)
}

# Puts back the labels and `blockr_*` attributes a script lost: an aggregate
# or a merge drops the table's (the filter trail and provenance that captions
# and download names read), base `[` the columns' own (a label, the group
# definition). An attribute the script set is its own, so a script removes one
# by setting it empty, `attr(data$Group, "blockr_groups") <- list()`.
prepare_keep_attrs <- function(out, data) {
  lost <- function(new, old, also = character()) {
    nms <- as.character(names(attributes(old)))
    setdiff(nms[startsWith(nms, "blockr_") | nms %in% also],
            names(attributes(new)))
  }

  keep <- lost(out, data)
  # The marks decide what the menus offer, which would hide a column the
  # script made.
  if (!all(names(out) %in% names(data))) keep <- setdiff(keep, "blockr_kinds")
  for (a in keep) attr(out, a) <- attr(data, a, exact = TRUE)

  for (nm in intersect(names(out), names(data))) {
    new <- out[[nm]]
    old <- data[[nm]]
    keep <- lost(new, old, also = "label")
    # A definition names the column's values: not on one the script refilled.
    defs <- intersect(keep, c("blockr_groups", "blockr_groups_expanded"))
    if (length(defs)) {
      vals <- unique(as.character(new[!is.na(new)]))
      if (!length(vals) || !all(vals %in% as.character(old))) {
        keep <- setdiff(keep, defs)
      }
    }
    if (!length(keep)) next
    for (a in keep) attr(new, a) <- attr(old, a, exact = TRUE)
    out[[nm]] <- new
  }
  out
}


#' Which click-filter conditions run after the prepare script
#'
#' A click filter wraps into the script's `.(data)` slot, so it filters the
#' source rows. A condition on a column only the script makes cannot run there
#' and goes after the script. With `out_cols`, so does a condition on columns
#' the script's output still has: the script then runs on the same rows as
#' the chart it draws, and the filter picks the clicked mark's rows from its
#' output. A script that reads its whole input (a choice list, a pool, a
#' default built from `data`) would otherwise see only the clicked rows.
#'
#' @param cols A list, per condition the column names it reads.
#' @param src_cols The upstream's column names; NULL (not seen yet) keeps
#'   every condition before the script.
#' @param out_cols The script output's column names, or NULL.
#' @return A logical vector, TRUE for a condition to filter after the script.
#' @noRd
dd_drill_post <- function(cols, src_cols = NULL, out_cols = NULL) {
  if (is.null(src_cols)) {
    return(rep(FALSE, length(cols)))
  }
  vapply(cols, function(cc) {
    !all(cc %in% src_cols) || (length(out_cols) > 0L && all(cc %in% out_cols))
  }, logical(1L))
}


#' Splice an expression into every `.(data)` slot of another
#'
#' A block's expression is built from pieces that each read `.(data)`: the
#' compiled prepare script, the click filter, the code that builds a table.
#' Nesting one into another replaces the outer piece's marker with the inner
#' piece, which carries the one remaining marker.
#'
#' The chart puts the click filter after the script when the script's output
#' has the clicked columns, and inside it, on the source rows, only for a
#' column the script drops (dd_drill_post()). The table puts the script
#' inside its filter, and the variables layout its build call.
#'
#' @param e The outer expression.
#' @param repl The expression to splice in.
#' @noRd
dd_splice_slot <- function(e, repl) {

  if (is.call(e) && length(e) == 2L && identical(e[[1L]], quote(`.`)) &&
      identical(e[[2L]], quote(data))) {
    return(repl)
  }
  if (!is.call(e)) {
    return(e)
  }
  cb_map_args(e, function(a) dd_splice_slot(a, repl))
}
