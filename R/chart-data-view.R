# The chart's data view, after Power BI's "Show as a table": a table under
# the chart with two tabs.
#
#   Summary  one row per mark: the keys (facet, category or bin, colour) and
#            the numbers the chart draws ("Count of rows", "Mean of AVAL"; a
#            box's N, whiskers, Q1, median, Q3). chart_summary(). A chart
#            that draws rows (scatter, line, ...) has none.
#   Rows     the input rows behind the selection: the block's output.
#
# The download menu's Data section writes the same two tables
# (R/data-download.R).
#
# The view is the browser's: `<view>_data` says whether it is open and which
# tab shows (viz_read_data_view()). While it is open the kit adds
# `derived$data_view` to the payload (viz_with_shared()): the tab counts and
# the table view's payload for the tab that shows.
#
# Rows is blockr.ui's table preview, the one behind a block's eye icon
# (blockr.ui::html_table_render()): a Shiny output in the view
# (`<view>-data_rows`), paged and sorted on the server, with columns sized to
# their content and a tooltip on a cut-off cell.
#
# The Summary table is an annotated frame, so the table view draws it and a
# row click claims the row's keys: the outer keys as row groups
# (`.group<k>`), the innermost as the row (`.variable`). A row click selects
# that mark on the chart; a selected mark lights its row.

#' The numbers a chart draws, one row per mark
#'
#' @param data The rows the chart draws (`src$plain()`).
#' @param v The chart's values (viz_values()).
#' @param display The display maps of the key columns
#'   (chart_display_labels()), or NULL. A row's stub prints its key's display
#'   text; the claim keeps the value.
#' @return An annotated data frame, or NULL when the chart draws rows.
#' @noRd
chart_summary <- function(data, v, display = NULL) {
  if (!is.data.frame(data) || !nrow(data)) {
    return(NULL)
  }
  # Split by what the chart draws: an absent or all-NA colour or facet is
  # unset. In a panel grid the rows' facet comes first, then the columns'.
  v$color <- chart_split_in(data, v$color)
  v$facet <- chart_facets(v, data)
  type <- v$type %||% "bar"
  if (type %in% CHART_DISTRIBUTION_TYPES) {
    return(chart_summary_dist(data, v, display))
  }
  if (identical(type, "histogram")) {
    return(chart_summary_hist(data, v))
  }
  value <- chart_value_col(v)
  cat <- chart_category(v)
  d <- chart_xlsx_frame(
    data, chart_type = type, group = cat, color = v$color, facet = v$facet,
    func = v$func, value = value, na_group = v$missing
  )
  if (identical(d, data)) {
    return(NULL)
  }
  keys <- intersect(unique(c(v$facet, cat, v$color)), names(d))
  vals <- setdiff(names(d), keys)
  stats <- d[vals]
  for (j in seq_along(stats)) attr(stats[[j]], "label") <- NULL
  names(stats) <- vapply(vals, chart_summary_value_name, character(1L),
                         func = v$func %||% "count", value = value)
  chart_summary_annotate(d[keys], stats, display)
}

# Whether chart_summary() gives a table, without building it: the download
# menu lists a Summary entry from this (chart_data_view()'s `shape`).
chart_has_summary <- function(data, v) {
  if (!is.data.frame(data) || !nrow(data)) {
    return(FALSE)
  }
  type <- v$type %||% "bar"
  if (type %in% CHART_DISTRIBUTION_TYPES) {
    val <- chart_value_col(v)
    return(length(val) > 0L && val %in% names(data))
  }
  if (identical(type, "histogram")) {
    bin <- chart_bin_col(v$x)
    return(length(bin) > 0L && bin %in% names(data))
  }
  isTRUE(type %in% c("bar", "waterfall", "pie", "treemap")) &&
    length(intersect(chart_category(v), names(data))) > 0L
}

# "Count of rows", "Mean of AVAL": the aggregate named as the gear names it.
chart_summary_value_name <- function(col, func, value) {
  if (identical(func, "count") || !length(value)) {
    return("Count of rows")
  }
  word <- c(count_distinct = "Distinct count", pct_distinct = "% distinct",
            mean = "Mean", median = "Median", sum = "Sum", min = "Min",
            max = "Max", identity = "Value")[func]
  if (is.na(word)) word <- func
  paste(word, "of", value)
}

# One row per bin (and colour, and facet): the rows it counts.
chart_summary_hist <- function(data, v) {
  bin <- chart_bin_col(v$x)
  if (!length(bin) || !bin %in% names(data)) {
    return(NULL)
  }
  keys <- intersect(unique(c(v$facet, bin, v$color)), names(data))
  d <- table_aggregate(data, keys, list(), na_group = v$missing %||% "level")
  d <- d$data
  names(d)[names(d) == bin] <- v$x
  keys[keys == bin] <- v$x
  stats <- data.frame(`Count of rows` = as.integer(d[[ncol(d)]]),
                      check.names = FALSE)
  chart_summary_annotate(d[keys], stats)
}

# One row per box or point range: N and the numbers it draws.
chart_summary_dist <- function(data, v, display = NULL) {
  # A category NA in every row is unset: one row for the one box.
  cat <- chart_split_in(data, chart_category(v))
  val <- chart_value_col(v)
  if (!length(val) || !val %in% names(data)) {
    return(NULL)
  }
  keys <- unique(intersect(c(v$facet, cat, v$color), names(data)))
  box <- identical(v$type, "boxplot")
  inner <- v$summary %||% if (box) "median_q1_q3" else "mean_se"
  outer <- if (box) v$whiskers %||% "tukey"
  words <- CHART_SUMMARY_STAT_WORDS[[inner]] %||% c("Centre", "Low", "High")

  groups <- chart_summary_groups(data[unique(c(keys, val))], keys)
  rows <- lapply(groups, function(g) {
    k <- lapply(stats::setNames(keys, keys), function(k) {
      as.character(g[[k]][[1L]])
    })
    c(k, chart_dist_stats(g[[val]], inner, outer))
  })
  # Column by column: binding one-row frames is quadratic in the groups.
  ids <- names(rows[[1L]])
  wide <- as.data.frame(
    lapply(stats::setNames(ids, ids), function(nm) {
      unlist(lapply(rows, `[[`, nm), use.names = FALSE)
    }),
    stringsAsFactors = FALSE, check.names = FALSE
  )
  header <- c(n = "N", wlo = "Whisker low", lo = words[[2L]],
              center = words[[1L]], hi = words[[3L]], whi = "Whisker high")
  ids <- intersect(names(header), names(wide))
  stats <- wide[ids]
  stats$n <- as.integer(stats$n)
  names(stats) <- header[ids]
  chart_summary_annotate(wide[keys], stats, display)
}

CHART_SUMMARY_STAT_WORDS <- list(
  median_q1_q3 = c("Median", "Q1", "Q3"),
  mean_sd = c("Mean", "Mean - SD", "Mean + SD"),
  mean_2sd = c("Mean", "Mean - 2 SD", "Mean + 2 SD"),
  mean_se = c("Mean", "Mean - SE", "Mean + SE"),
  mean_ci95 = c("Mean", "95% CI low", "95% CI high"),
  p5_p95 = c("Median", "P5", "P95"),
  p10_p90 = c("Median", "P10", "P90"),
  min_max = c("Median", "Min", "Max"),
  # Only the centre: chart_dist_stats() gives no low and high.
  none = c("Mean", "", "")
)

# The groups of `data` by `keys`, in factor level order, else first
# appearance; the outer key first.
chart_summary_groups <- function(data, keys) {
  if (!length(keys)) {
    return(list(data))
  }
  codes <- lapply(keys, function(k) {
    x <- data[[k]]
    as.integer(if (is.factor(x)) addNA(x) else factor(x, levels = unique(x)))
  })
  id <- do.call(paste, c(codes, sep = "\r"))
  first <- !duplicated(id)
  ord <- do.call(order, lapply(codes, `[`, first))
  # One pass over the rows, whatever the number of groups.
  rows <- split(seq_len(nrow(data)), match(id, id[first][ord]))
  lapply(unname(rows), function(i) data[i, , drop = FALSE])
}

# A key column's values as the axis prints them, from its display map
# (R/display-labels.R); NULL without a map.
chart_summary_shown <- function(x, map) {
  if (!length(map)) {
    return(NULL)
  }
  x <- as.character(x)
  shown <- unlist(map, use.names = TRUE)[x]
  ifelse(is.na(shown), x, unname(shown))
}

# The table view's format: the outer keys as row groups, the innermost as
# the row, then the statistics. The key columns are annotation columns, so
# a row click claims them (chart_claim_to_selection()). A key whose column
# has a display map (R/display-labels.R) prints its display text: the stub
# in `.label`, a group header in `.group<k>_label`. The `_level` columns
# keep the values, so clicks and filters stay on them.
chart_summary_annotate <- function(keys, stats, display = NULL) {
  out <- data.frame(row.names = seq_len(nrow(stats)))
  k <- names(keys)
  if (length(k)) {
    last <- k[[length(k)]]
    out$.label <- chart_summary_shown(keys[[last]], display[[last]]) %||%
      as.character(keys[[last]])
    attr(out$.label, "label") <- last
    for (i in seq_along(k[-length(k)])) {
      out[[paste0(".group", i)]] <- k[[i]]
      out[[paste0(".group", i, "_level")]] <- as.character(keys[[k[[i]]]])
      shown <- chart_summary_shown(keys[[k[[i]]]], display[[k[[i]]]])
      if (!is.null(shown)) out[[paste0(".group", i, "_label")]] <- shown
    }
    out$.variable <- last
    out$.variable_level <- as.character(keys[[last]])
  } else {
    out$.label <- "All"
  }
  rownames(stats) <- NULL
  cbind(out, stats)
}

# A row click on Summary as the chart's selection, the one a click on that
# mark makes: the claim's `.group<k>_level` and `.variable_level` back under
# their column names, only the drill column's when `drill` names one of
# them. A histogram's bin goes back to its bin column.
chart_claim_to_selection <- function(sel, summ, v) {
  f <- if (is.list(sel)) sel$filters
  if (!length(f) || !is.data.frame(summ)) {
    return(NULL)
  }
  out <- list()
  for (nm in names(f)) {
    col <- if (identical(nm, ".variable_level")) {
      summ$.variable[[1L]]
    } else if (grepl("^\\.group[0-9]+_level$", nm)) {
      summ[[sub("_level$", "", nm)]][[1L]]
    }
    if (!length(col) || is.na(col)) next
    if (identical(v$type, "histogram") && identical(col, v$x)) {
      col <- chart_bin_col(v$x)
    }
    out[[col]] <- as.character(unlist(f[[nm]]))
  }
  drill <- v$drill
  if (is.character(drill) && length(drill) == 1L && drill %in% names(out)) {
    out <- out[drill]
  }
  if (length(out)) list(type = "categorical", filters = out, columns = list())
}

# The chart's selection as a claim on Summary, to light the row; NULL
# unless it names exactly the table's keys.
chart_selection_to_claim <- function(sel, summ, v) {
  f <- chart_selection_filters(sel)
  if (!length(f) || !is.data.frame(summ) || !".variable" %in% names(summ)) {
    return(NULL)
  }
  if (identical(v$type, "histogram") && length(v$x)) {
    names(f)[names(f) == chart_bin_col(v$x)] <- v$x
  }
  gcols <- grep("^\\.group[0-9]+$", names(summ), value = TRUE)
  gcols <- gcols[order(as.integer(sub("^\\.group", "", gcols)))]
  keys <- c(stats::setNames(vapply(gcols, function(g) summ[[g]][[1L]], ""),
                            sprintf("%s_level", gcols)),
            .variable_level = summ$.variable[[1L]])
  if (setequal(unname(keys), names(f))) {
    claim <- lapply(keys, function(col) as.list(f[[col]]))
    claim$.variable <- list(summ$.variable[[1L]])
    return(list(type = "categorical", filters = claim))
  }
  # The outer keys alone (drill = "ARM" on a bar coloured by SEX): the
  # section headers of those groups light.
  outer <- keys[seq_len(max(0L, length(keys) - 1L))]
  for (k in rev(seq_along(outer))) {
    if (setequal(unname(outer[seq_len(k)]), names(f))) {
      claim <- lapply(outer[seq_len(k)], function(col) as.list(f[[col]]))
      return(list(type = "categorical", filters = claim))
    }
  }
  NULL
}

# The rows behind the selection: an expression of the block's kind (its own,
# or the data view's, chart_view_selection()) evaluated on its input, as
# blockr.core evaluates it, with the `.(data)` slot bound.
chart_output_rows <- function(data, expr) {
  if (is.null(data) || is.null(expr)) {
    return(if (is.data.frame(data)) data)
  }
  out <- tryCatch(
    eval(dd_splice_slot(expr, quote(data)),
         blockr.core::eval_env(list(data = data))),
    error = function(e) NULL
  )
  if (is.data.frame(out)) out
}

#' The chart's data view
#'
#' Its frames are reactives, so nothing is computed until the view opens or
#' a download asks. Registers the observer that takes a row click on
#' Summary into the chart's selection.
#'
#' The view follows what the chart shows as selected (`shown`), with or
#' without a drill target: Rows narrows to it, Summary keeps every mark and
#' lights the selected ones.
#'
#' @param kit The chart's kit.
#' @param src The chart's sources (chart_sources()).
#' @param expr The filter of the shown selection, a reactive
#'   (chart_expr() with `held = shown`).
#' @param shown What the chart shows as selected, a reactive
#'   (chart_view_selection()).
#' @return A list: `summary()` and `rows()`, reactives; `tables()`, both
#'   with the Rows total and, under a selection, all rows, for the data
#'   downloads (viz_data_downloads()); `shape()`, which of those tables
#'   there are, without building one; `derived(msg)`, the payload's
#'   `data_view` entry for the reader's `<view>_data` message.
#' @noRd
chart_data_view <- function(kit, src, expr, shown) {
  summary <- shiny::reactive({
    d <- tryCatch(src$plain(), error = function(e) NULL)
    v <- src$values()
    raw <- tryCatch(src$raw(), error = function(e) NULL)
    chart_summary(d, v, chart_display_labels(v, d, raw))
  })
  rows <- shiny::reactive({
    chart_output_rows(tryCatch(kit$data(), error = function(e) NULL),
                      tryCatch(expr(), error = function(e) NULL))
  })
  # Rows with nothing selected: the prepare script's output.
  total <- shiny::reactive({
    d <- tryCatch(src$prep$prepared(), error = function(e) NULL)
    if (is.data.frame(d)) nrow(d)
  })
  table <- viz_data_view_table()

  chart_data_select_observer(kit, src, summary)

  data_tab <- function(msg, s) {
    if (is.null(s)) "rows" else msg$tab %||% "summary"
  }
  chart_data_rows_output(kit, rows, function() {
    msg <- kit$input[[paste0(kit$view, "_data")]]
    isTRUE(msg$on) && identical(data_tab(msg, summary()), "rows")
  })

  derived <- function(msg) {
    s <- summary()
    r <- rows()
    tab <- data_tab(msg, s)
    v <- src$values()
    list(
      tab = tab,
      summary = if (is.data.frame(s)) nrow(s),
      rows = if (is.data.frame(r)) nrow(r),
      total = total(),
      # Rows draws through its own output (chart_data_rows_output()).
      # Summary rows click as the marks do: not at all without a drill.
      table = if (identical(tab, "summary")) {
        table(s, drill = nzchar(v$drill %||% ""),
              selection = chart_selection_to_claim(shown(), s, v),
              req = msg$n)
      }
    )
  }
  tables <- function() {
    sel <- !is.null(shown())
    list(summary = summary(), rows = rows(), total = total(),
         all = if (sel) tryCatch(src$prep$prepared(), error = function(e) NULL))
  }
  shape <- function() {
    d <- tryCatch(src$plain(), error = function(e) NULL)
    input <- tryCatch(kit$data(), error = function(e) NULL)
    all <- !is.null(shown()) &&
      is.data.frame(tryCatch(src$prep$prepared(), error = function(e) NULL))
    list(
      tables = c(if (chart_has_summary(d, src$values())) "summary",
                 if (!is.null(input)) "rows", if (all) "all"),
      selected = all
    )
  }
  list(summary = summary, rows = rows, tables = tables, shape = shape,
       derived = derived)
}

#' A row click on Summary selects its mark
#'
#' As a click on the mark does: with a drill target it is the claim the
#' target receives, otherwise the selection. With a target, the same row
#' clicked again releases the mark. The claim's nonce counts down from -1,
#' apart from the browser's positive ones, so the sender sends each row click
#' once.
#'
#' @param kit The chart's kit.
#' @param src The chart's sources (chart_sources()).
#' @param summary The Summary frame, a reactive.
#' @noRd
chart_data_select_observer <- function(kit, src, summary) {
  select <- paste0(kit$view, "-data_select")
  rows_clicked <- new.env(parent = emptyenv())
  rows_clicked$n <- 0
  shiny::observeEvent(kit$input[[select]], {
    msg <- kit$input[[select]]
    v <- shiny::isolate(src$values())
    sel <- chart_claim_to_selection(
      msg$selection, shiny::isolate(summary()), v
    )
    if (isTRUE(shiny::isolate(kit$transient()))) {
      held <- shiny::isolate(kit$claim())$selection
      if (!is.null(sel) && identical(sel$filters, held$filters)) sel <- NULL
      rows_clicked$n <- rows_clicked$n + 1
      kit$claim(list(selection = sel, nonce = -rows_clicked$n))
      return()
    }
    viz_apply(kit$state, list(selection = sel), kit$revs)
  })
}

#' The Rows tab: blockr.ui's table preview of the rows
#'
#' Assigns `<view>-data_rows` blockr.ui::html_table_render() of the rows,
#' anew whenever they change, as blockr.core does for a block's own preview:
#' each assignment pages and sorts its own rows. Nothing runs while the tab
#' is not showing (`showing()`), and the browser binds the output only on
#' the tab. Page size is the board's `page_size` option.
#'
#' @param kit The chart's kit.
#' @param rows The rows behind the selection, a reactive.
#' @param showing A function: whether the reader has the Rows tab open.
#' @noRd
chart_data_rows_output <- function(kit, rows, showing) {
  id <- paste0(kit$view, "-data_rows")
  last <- new.env(parent = emptyenv())
  shiny::observe({
    if (!showing()) {
      return()
    }
    r <- rows()
    page_size <- tryCatch(
      blockr.core::get_board_option_or_default("page_size",
                                               session = kit$session),
      error = function(e) 5L
    )
    now <- list(r, page_size)
    if (identical(now, last$now)) {
      return()
    }
    last$now <- now
    kit$output[[id]] <- blockr.ui::html_table_render(r, kit$session,
                                                     page_size = page_size)
  })
}

#' The table view's payload for a data view tab
#'
#' interactive_table_payload() of the frame, with revisions that move only
#' when the payload does: the data revision when the table differs, so the
#' view keeps its sort and scroll over a click; the state revision when
#' anything differs. The table's rows go out once per data revision, as the
#' chart's do (viz_payload_output()); the browser keeps them. A browser that
#' lacks them (a re-mounted view) sends a new request count `req`, and the
#' next payload carries them again.
#'
#' @param search Whether the table has a search box.
#' @return A function `(x, drill, selection, req)`.
#' @noRd
viz_data_view_table <- function(search = FALSE) {
  last <- new.env(parent = emptyenv())
  last$state <- 0L
  last$data <- 0L
  function(x, drill, selection, req = 0) {
    p <- interactive_table_payload(
      x, drill = drill, drill_target = NULL, sortable = TRUE,
      collapsible = TRUE, search = search, selection = selection
    )
    if (!identical(p$data, last$model)) {
      last$data <- last$data + 1L
      last$model <- p$data
    }
    if (!identical(p, last$p)) {
      last$state <- last$state + 1L
      last$p <- p
    }
    p$state_rev <- last$state
    p$data_rev <- last$data
    sent <- list(last$data, req)
    if (identical(sent, last$sent)) {
      p$data <- NULL
    } else {
      last$sent <- sent
    }
    p
  }
}
