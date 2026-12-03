# The prepare script every block runs on its input before it draws: the
# `script` argument, with its declared controls in `script_values`. The parse
# layer is R/prepare-parse.R and R/prepare-expr.R; running it and describing
# its controls is R/prepare-apply.R.

#' The prepare script's reactives
#'
#' One set per block, built by its setup() and handed back to the kit as
#' `script`, which puts `derived()` into the payload. The block decides what
#' the script reads (`raw`): the chart drops a finished table's annotation
#' columns, the table keeps them.
#'
#' Without a script nothing reads the data to declare controls or run, and
#' the prepared frame is `raw()` itself. The payload's `script` entry then
#' never reads the input, so a block without input still sends its empty
#' state.
#'
#' @param raw A reactive: the data frame the script reads, or NULL.
#' @param state The block's state; reads `script` and `script_values`.
#' @return A list:
#'   - `specs()`: the controls the script declares (cb_specs()). They keep
#'     their last value while the data is gone, or a hidden panel would flip
#'     the compiled script and the block's expression;
#'   - `run()`: `list(data, error)` from dd_prepare_run(); both NULL
#'     without a script;
#'   - `prepared()`: the frame the block draws. A failed script gives an
#'     empty frame with the input's columns, so the payload still goes out
#'     and carries the error;
#'   - `compiled()`: the script as code with a `.(data)` slot for the block's
#'     expression (dd_splice_slot()), or NULL;
#'   - `derived()`: the payload's `script` entry, the controls and values in
#'     the gear's vocabulary and the error.
#' @noRd
viz_script_sources <- function(raw, state) {
  has_script <- function() viz_has_script(state)
  parsed <- shiny::reactive(cb_parse(state$script()))
  with_settings <- function(v = state$script_values() %||% list()) {
    viz_script_with_settings(state, parsed(), v)
  }
  values <- shiny::reactive(with_settings())
  # The frame is kept for the block's expression (R/prepare-once.R).
  once <- prep_once()
  last <- new.env(parent = emptyenv())
  last$specs <- list()
  eval_specs <- viz_specs_cache()
  specs <- shiny::reactive({
    p <- parsed()
    d <- if (has_script()) tryCatch(raw(), error = function(e) NULL)
    if (is.null(d) && length(last$specs)) {
      return(last$specs)
    }
    # The current values feed the declarations, so a choice list can depend
    # on another control.
    out <- eval_specs(p, d, values())
    if (!identical(out, last$specs)) last$specs <- out
    last$specs
  })
  # Script values about to be set, without the multi-select picks their
  # pool no longer offers once they are (viz_script_drop_unoffered()).
  settle <- function(v) {
    shiny::isolate({
      d <- if (has_script()) tryCatch(raw(), error = function(e) NULL)
      if (is.null(d) || !is.list(v)) return(v)
      viz_script_drop_unoffered(eval_specs(parsed(), d, with_settings(v)), v)
    })
  }
  run <- shiny::reactive({
    if (!has_script()) {
      return(list(data = NULL, error = NULL))
    }
    dd_prepare_run(raw(), parsed(), specs(), values(), once$run)
  })
  prepared <- shiny::reactive({
    if (!has_script()) {
      return(raw())
    }
    r <- run()
    if (is.null(r$error)) {
      return(r$data)
    }
    d <- tryCatch(raw(), error = function(e) NULL)
    if (is.data.frame(d)) d[0, , drop = FALSE]
  })
  list(
    specs = specs,
    settle = settle,
    run = run,
    prepared = prepared,
    compiled = function() {
      if (!has_script()) {
        return(NULL)
      }
      if (!is.null(once)) {
        once$expect(cb_expr(parsed(), specs(), values(), slot = FALSE))
      }
      cb_expr(parsed(), specs(), values(), slot = TRUE)
    },
    derived = function() {
      c(
        list(inputs = script_control_records(specs()),
             values = script_control_values(specs(), state$script_values()),
             error = run()$error),
        # The gear shows the script without an editor.
        if (!viz_browser_script()) list(readonly = TRUE)
      )
    }
  )
}

# Whether the block has a script that is more than blank lines.
viz_has_script <- function(state) {
  s <- state$script()
  !is.null(s) && nzchar(trimws(paste(s, collapse = "\n")))
}

# The script's control values, and for each `#| setting` line the block's
# own setting of that name: the script reads the block's current grouping
# (`by <- c("AEBODSYS", "AEDECOD")  #| setting`), and the block's code
# carries it as a literal. `parsed` is cb_parse()'s result, `v` the script
# values.
viz_script_with_settings <- function(state, parsed, v) {
  for (nm in cb_setting_names(parsed)) {
    rv <- state[[nm]]
    if (is.function(rv)) {
      v[nm] <- list(rv())
    } else if (is.function(state$summaries)) {
      # A field of the first summary (`facet`, `fill`, `col`), as the
      # groups table's words of those names read it.
      s1 <- state$summaries()
      s1 <- if (is.list(s1) && length(s1) && is.list(s1[[1L]])) s1[[1L]]
      f <- if (identical(nm, "value")) "col" else nm
      if (!is.null(s1[[f]])) v[nm] <- list(s1[[f]])
    }
  }
  v
}

# A function(p, d, v): the declarations evaluated with the values `v`, kept
# for the next call with the same script, data and values. settle()
# evaluates them for the values it sets, which specs() then reads back.
viz_specs_cache <- function() {
  last <- new.env(parent = emptyenv())
  function(p, d, v) {
    key <- list(p, d, v)
    if (!identical(key, last$key)) {
      last$out <- cb_specs(p, d, v)
      last$key <- key
    }
    last$out
  }
}

# The values `v` without the multi-select picks their control `sp` no longer
# offers: a pool that follows another control (the terms of the level
# picked) drops the picks of the old one.
viz_script_drop_unoffered <- function(sp, v) {
  for (s in sp) {
    if (!script_spec_ok(s) || isTRUE(s$off) || script_is_setting(s) ||
          is.null(v[[s$name]])) {
      next
    }
    x <- v[[s$name]]
    if (is.list(x)) x <- unlist(x, use.names = FALSE)
    v[s$name] <- list(cb_offered(x, s))
  }
  v
}

#' Take the script controls' values from the browser
#'
#' `script_values` is a map of plain values, so the gear may set it, but each
#' value is checked against the controls the script declares now: a name the
#' script does not declare is dropped, and so is a value its control could
#' not have sent (a number outside its range, a choice it does not offer).
#' A dropped value keeps the current one. The script text itself is code and
#' stays behind the `blockr.viz.browser_script` option (viz_gate_set()).
#'
#' @param incoming The message's `script_values`, a named list.
#' @param specs The script's current controls (cb_specs()).
#' @param current The block's current `script_values`.
#' @return The values to set: `current` with the accepted values replaced.
#' @noRd
viz_script_values <- function(incoming, specs, current = list()) {
  out <- as.list(current %||% list())
  if (!is.list(incoming) || !length(incoming)) {
    return(out)
  }
  for (s in specs) {
    if (!script_spec_ok(s) || isTRUE(s$off) || script_is_setting(s) ||
          !s$name %in% names(incoming)) {
      next
    }
    v <- script_value_read(incoming[[s$name]], s)
    if (!is.null(v)) out[s$name] <- list(v)
  }
  out
}

# One control's value as the script reads it, or NULL when its control could
# not have sent it.
script_value_read <- function(x, s) {
  if (is.list(x)) x <- unlist(x, use.names = FALSE)
  switch(
    s$kind,
    number = {
      # Cleared: no number, for a control that starts without one ("last").
      empty <- !length(x) || (length(x) == 1L && (is.na(x) || identical(x, "")))
      if (empty && length(s$default) == 1L && is.na(s$default)) {
        return(NA_real_)
      }
      if (!is.numeric(x) || length(x) != 1L || !is.finite(x)) {
        return(NULL)
      }
      lo <- s$min %||% -Inf
      hi <- s$max %||% Inf
      if (x < lo || x > hi) NULL else as.numeric(x)
    },
    flag = {
      if (is.character(x) && length(x) == 1L && x %in% c("on", "off")) {
        return(identical(x, "on"))
      }
      if (is.logical(x) && length(x) == 1L && !is.na(x)) x
    },
    select = {
      if (is.null(x)) x <- character()
      if (!is.atomic(x) || (!isTRUE(s$multiple) && length(x) != 1L)) {
        return(NULL)
      }
      if (!all(as.character(x) %in% as.character(s$choices))) {
        return(NULL)
      }
      cb_coerce(as.character(x), s) %||% character()
    },
    date = {
      if (!is.character(x) || length(x) != 1L) {
        return(NULL)
      }
      # Cleared: no date, which a script may read as "automatic".
      if (!nzchar(trimws(x))) return(as.Date(NA))
      d <- tryCatch(as.Date(x), error = function(e) NA)
      if (is.na(d)) NULL else d
    },
    text = if (is.character(x) && length(x) == 1L) x,
    NULL
  )
}
