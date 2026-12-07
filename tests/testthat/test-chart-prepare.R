# The chart block's `script`: an ordinary R script run on the incoming data
# before the chart sees it, whose plain-value declarations become controls on
# the block's face. The parse layer itself (cb_parse / cb_specs / cb_expr) is a
# copy of blockr.extra's and is covered there; what is tested here is the
# chart block's side of it.

script_of <- function(...) paste(c(...), collapse = "\n")

parsed_of <- function(txt, data = datasets::iris) {
  p <- cb_parse(txt)
  list(parsed = p, specs = cb_specs(p, data))
}


test_that("no script leaves the data exactly as it arrived", {
  # The case nineteen chart blocks in twenty are in: the prepare step must be
  # invisible, not merely harmless.
  for (txt in list(NULL, "", "   ")) {
    p <- cb_parse(txt)
    out <- dd_prepare_run(datasets::iris, p, list(), list())
    expect_identical(out$data, datasets::iris)
    expect_null(out$error)
  }
})


test_that("a script transforms the frame and its declarations drive it", {
  txt <- script_of(
    "n <- 6",
    "sp <- factor(\"setosa\", levels = unique(data$Species))",
    "utils::head(dplyr::filter(data, Species %in% sp), n)"
  )
  ps <- parsed_of(txt)

  # Untouched controls run at the values the script itself declares.
  out <- dd_prepare_run(datasets::iris, ps$parsed, ps$specs, list())
  expect_null(out$error)
  expect_equal(nrow(out$data), 6L)
  expect_equal(as.character(unique(out$data$Species)), "setosa")

  # And a knob turned on the band reaches the same code path.
  out <- dd_prepare_run(datasets::iris, ps$parsed, ps$specs,
                        list(n = 3, sp = "versicolor"))
  expect_equal(nrow(out$data), 3L)
  expect_equal(as.character(unique(out$data$Species)), "versicolor")
})


test_that("every way a script can fail is reported rather than swallowed", {
  # A SYNTAX error is the one that got away first: cb_parse() reports a failure
  # with an empty statement list, so a "nothing to do here" check placed ahead
  # of the ok flag turns every unfinished script into a silent pass-through.
  out <- dd_prepare_run(datasets::iris, cb_parse("data |> "), list(), list())
  expect_null(out$data)
  expect_match(out$error, "unexpected end of input")

  # A runtime error.
  ps <- parsed_of("dplyr::filter(data, NOPE == 1)")
  out <- dd_prepare_run(datasets::iris, ps$parsed, ps$specs, list())
  expect_null(out$data)
  expect_match(out$error, "NOPE")

  # A script that returns something that is not a frame. The chart cannot draw
  # it and nor can the block's downstream, so it is an error and not a coercion.
  ps <- parsed_of("nrow(data)")
  out <- dd_prepare_run(datasets::iris, ps$parsed, ps$specs, list())
  expect_null(out$data)
  expect_match(out$error, "not a data frame")

  # Declarations and no body yet is a half-written script, not a failure: the
  # knobs are already on the band and the pipeline comes next.
  ps <- parsed_of("n <- 5")
  out <- dd_prepare_run(datasets::iris, ps$parsed, ps$specs, list())
  expect_identical(out$data, datasets::iris)
  expect_null(out$error)
})


test_that("the script wraps the click filter, so drilling stays on source rows", {
  # Order is the whole contract: a click identifies a mark by an UPSTREAM
  # column, which the script is free not to keep. The filter therefore has to
  # be innermost, with the script around it.
  ps <- parsed_of("dplyr::mutate(data, ratio = Sepal.Length / Sepal.Width)")
  sx <- cb_expr(ps$parsed, ps$specs, list(), slot = TRUE)
  filt <- blockr.core::bbquote(
    dplyr::filter(.(data), .data[["Species"]] == "setosa")
  )
  out <- dd_splice_slot(sx, filt)

  txt <- paste(deparse(out), collapse = " ")
  expect_match(txt, "dplyr::mutate\\(dplyr::filter\\(")
  # Exactly one `.(data)` marker survives, in the innermost position.
  expect_equal(lengths(regmatches(txt, gregexpr(".(data)", txt, fixed = TRUE))),
               1L)
})


test_that("declared kinds reach the browser in the engine's vocabulary", {
  txt <- script_of(
    "num <- 10",
    "flag <- TRUE",
    "txt <- \"hello\"",
    "one <- factor(\"a\", levels = c(\"a\", \"b\"))",
    "many <- factor(c(\"a\", \"b\"), levels = c(\"a\", \"b\", \"c\"))",
    "when <- as.Date(\"2026-01-01\")",
    "data"
  )
  ps <- parsed_of(txt)
  roles <- script_control_records(ps$specs)
  names(roles) <- vapply(roles, `[[`, character(1L), "name")

  expect_equal(roles$num$kind, "number")
  # A flag becomes the engine's boolean segmented, which it already draws as a
  # checkbox -- no new control kind for something the gear can do.
  expect_equal(roles$flag$kind, "segmented")
  expect_equal(roles$txt$kind, "text")
  expect_equal(roles$one$kind, "select")
  expect_equal(roles$many$kind, "multi")
  expect_equal(roles$when$kind, "date")

  # Keys are prefixed, so a script variable called `color` cannot write the
  # chart's colour mapping.
  expect_equal(roles$num$key, "sv_num")
  # A factor's levels are the choice list, in declaration order. Bare strings,
  # since a level is its own label and a labelled option renders as
  # "value (label)".
  expect_equal(unlist(roles$many$options), c("a", "b", "c"))
})


test_that("a declaration that cannot become a control says why", {
  # The usual cause is a mistyped column name, which leaves the factor with no
  # levels. Carried through with its message rather than dropped: a knob that
  # quietly fails to appear is the hardest kind to debug.
  ps <- parsed_of("site <- factor(character(), levels = unique(data$NOPE))\ndata")
  roles <- script_control_records(ps$specs)
  expect_length(roles, 1L)
  expect_equal(roles[[1L]]$kind, "error")
  expect_true(nzchar(roles[[1L]]$error))
})


test_that("a control the user has not touched shows what the script says", {
  ps <- parsed_of(script_of("n <- 7", "flag <- FALSE", "data"))
  cfg <- script_control_values(ps$specs, list())
  expect_equal(cfg$sv_n, 7)
  expect_equal(cfg$sv_flag, "off")

  cfg <- script_control_values(ps$specs, list(n = 2, flag = TRUE))
  expect_equal(cfg$sv_n, 2)
  expect_equal(cfg$sv_flag, "on")
})


test_that("script and values round-trip through block state", {
  blk <- new_chart_block(
    category = "Species",
    func = "count",
    script = "n <- 5\nutils::head(data, n)",
    script_values = list(n = 3)
  )
  payload <- blockr.core::blockr_ser(blk)[["payload"]]
  expect_equal(payload$script, "n <- 5\nutils::head(data, n)")
  expect_equal(payload$script_values$n, 3)

  # A script handed over as lines (a hand-edited board, or an MCP write)
  # collapses on the way in rather than at every read site.
  blk <- new_chart_block(script = c("n <- 5", "utils::head(data, n)"))
  expect_equal(blockr.core::blockr_ser(blk)[["payload"]]$script,
               "n <- 5\nutils::head(data, n)")
})


test_that("script is externally controllable but may be empty", {
  blk <- new_chart_block(category = "Species", func = "count")
  for (nm in c("script", "script_values")) {
    expect_true(nm %in% blockr.core::external_ctrl_vars(blk))
    # No script is the default, and a state field that is empty and NOT in
    # allow_empty_state wedges the block for good
    # (reference_blockr_allow_empty_state_wedge).
    expect_true(nm %in% attr(blk, "allow_empty_state"))
  }
})


test_that("`script` is deliberately absent from the AI surface", {
  # Signed off as a non-AI-exposed argument: a general escape hatch on a block
  # that appears twenty times in a board invites the assistant to write a
  # script where a mapping would have done the job.
  args <- viz_registry_args(viz_block_spec("chart"))
  expect_false("script" %in% names(args))
  expect_false("script_values" %in% names(args))
})


test_that("the gear's textarea writes the script, and the band writes its knobs", {
  # The browser may send a script only where the option allows it.
  withr::local_options(blockr.viz.browser_script = TRUE)
  blk <- new_chart_block(
    category = "Species",
    func = "count",
    script = "n <- 6\nutils::head(data, n)"
  )
  shiny::testServer(
    blockr.core:::get_s3_method("block_server", blk),
    {
      expr_scope <- session$makeScope("expr")
      session$flushReact()
      expect_equal(session$returned$state$script(), "n <- 6\nutils::head(data, n)")

      # A knob turned on the band.
      chart_input_set(expr_scope, script_values = list(n = 2))
      session$flushReact()
      expect_equal(session$returned$state$script_values()$n, 2)

      # The script rewritten in the gear.
      chart_input_set(expr_scope, script = "keep <- 4\nutils::head(data, keep)")
      session$flushReact()
      expect_equal(session$returned$state$script(),
                   "keep <- 4\nutils::head(data, keep)")

      # Clearing it (the gear's section checkbox) is a real write, not an
      # absent key.
      chart_input_set(expr_scope, script = "")
      session$flushReact()
      expect_equal(session$returned$state$script(), "")
    },
    args = list(x = blk, data = list(data = function() datasets::iris))
  )
})


test_that("the block's expression carries the script and the filter together", {
  blk <- new_chart_block(
    category = "Species",
    func = "count",
    drill = "Species",
    script = "dplyr::mutate(data, ratio = Sepal.Length / Sepal.Width)"
  )
  shiny::testServer(
    blockr.core:::get_s3_method("block_server", blk),
    {
      expr_scope <- session$makeScope("expr")
      chart_input_click(expr_scope, Species = "setosa")
      session$flushReact()
      txt <- paste(deparse(session$returned$expr()), collapse = " ")
      expect_match(txt, "dplyr::mutate")
      expect_match(txt, "Species")
    },
    args = list(x = blk, data = list(data = function() datasets::iris))
  )
})

test_that("an assignment whose right side folds away binds NULL", {

  # Same bug and fix as blockr.extra's cb_prune(); the prepare-script rewriter
  # is a twin of it. `x <- if (FALSE) 1` must stay a three-element call, or
  # the block dies with `incorrect number of arguments to "<-"` on a script
  # that is valid R.
  out <- cb_fold(quote(x <- if (FALSE) 1))

  expect_length(out, 3L)
  expect_null(eval(out))
  expect_equal(cb_fold(quote(p + if (FALSE) g())), quote(p))
})


test_that("the filter trail survives a script that regroups", {
  d <- data.frame(USUBJID = c("1", "1", "2"), AETOXGR = c(1, 3, 2))
  attr(d, "blockr_filters") <- c(global = "SEX = F")
  # group_by() + slice_max() + ungroup() returns a fresh tibble without the
  # input's attributes; this is composer::keep_worst()'s shape.
  txt <- script_of(
    "data |>",
    "  dplyr::group_by(USUBJID) |>",
    "  dplyr::slice_max(AETOXGR, n = 1L, with_ties = FALSE) |>",
    "  dplyr::ungroup()"
  )
  ps <- parsed_of(txt, d)
  out <- dd_prepare_run(d, ps$parsed, ps$specs, list())
  expect_null(out$error)
  expect_equal(nrow(out$data), 2L)
  expect_identical(attr(out$data, "blockr_filters"), c(global = "SEX = F"))
  expect_identical(resolve_title_token("filters", out$data)$text, "SEX = F")

  # A script that sets its own trail keeps it.
  own <- script_of(
    "out <- data",
    "attr(out, \"blockr_filters\") <- c(mine = \"AGE > 65\")",
    "out"
  )
  ps <- parsed_of(own, d)
  out <- dd_prepare_run(d, ps$parsed, ps$specs, list())
  expect_identical(attr(out$data, "blockr_filters"), c(mine = "AGE > 65"))
})


test_that("the provenance survives a script that aggregates or merges", {
  d <- data.frame(USUBJID = c("1", "1", "2"), AETOXGR = c(1, 3, 2))
  attr(d, "blockr_filters") <- c(global = "SEX = F")
  attr(d, "blockr_provenance") <- list(dataset = "adae", note = "cut 1")
  run <- function(...) {
    ps <- parsed_of(script_of(...), d)
    out <- dd_prepare_run(d, ps$parsed, ps$specs, list())
    expect_null(out$error)
    out$data
  }

  sm <- run(
    "data |>",
    "  dplyr::group_by(USUBJID) |>",
    "  dplyr::summarise(worst = max(AETOXGR))"
  )
  expect_identical(attr(sm, "blockr_provenance"),
                   list(dataset = "adae", note = "cut 1"))
  expect_identical(dl_dataset(sm), "adae")

  mg <- run("merge(data, data.frame(USUBJID = c(\"1\", \"2\"), ARM = c(\"A\", \"B\")))")
  expect_identical(attr(mg, "blockr_provenance"),
                   list(dataset = "adae", note = "cut 1"))
  expect_identical(attr(mg, "blockr_filters"), c(global = "SEX = F"))

  # A script that sets its own provenance keeps it.
  own <- run(
    "out <- dplyr::summarise(data, n = dplyr::n())",
    "attr(out, \"blockr_provenance\") <- list(dataset = \"mine\")",
    "out"
  )
  expect_identical(attr(own, "blockr_provenance"), list(dataset = "mine"))
})


test_that("column labels survive a script that filters with base `[`", {
  d <- data.frame(AVISIT = c("WEEK 1", "UNSCHEDULED"), AVAL = c(1, 2))
  attr(d$AVISIT, "label") <- "Analysis Visit"
  attr(d$AVAL, "label") <- "Analysis Value"
  txt <- script_of(
    ".keep <- !grepl(\"UNSCH\", data$AVISIT)",
    "out <- data[.keep, , drop = FALSE]",
    "attr(out$AVAL, \"label\") <- \"Result\"",
    "out"
  )
  ps <- parsed_of(txt, d)
  out <- dd_prepare_run(d, ps$parsed, ps$specs, list())
  expect_null(out$error)
  expect_equal(nrow(out$data), 1L)
  expect_identical(attr(out$data$AVISIT, "label"), "Analysis Visit")
  # A label the script sets is its own.
  expect_identical(attr(out$data$AVAL, "label"), "Result")
})


test_that("a click on a column the script makes filters after the script", {
  d <- data.frame(USUBJID = c("1", "2", "3", "4"), AGE = c(30, 50, 70, 40),
                  SEX = c("F", "F", "M", "M"))
  # A restored click on the script's AGEGR and the upstream SEX: AGEGR used
  # to be filtered on the source rows, which have no AGEGR.
  blk <- new_chart_block(
    chart_type = "bar", group = "AGEGR", color = "SEX",
    script = 'dplyr::mutate(data, AGEGR = ifelse(AGE < 45, "young", "old"))',
    filters = list(AGEGR = "young", SEX = "M"), filter_type = "categorical"
  )
  shiny::testServer(
    blockr.core:::get_s3_method("block_server", blk),
    {
      session$flushReact()
      ex <- do.call(bquote, list(session$returned$expr(),
                                 list(data = quote(d))))
      out <- eval(ex, list(d = d))
      expect_identical(out$USUBJID, "4")
      # SEX, which the script keeps, filters after it too.
      expect_match(paste(deparse(ex), collapse = ""),
                   "mutate(dplyr::filter(d, TRUE)", fixed = TRUE)
    },
    args = list(x = blk, data = list(data = function() d))
  )
})

test_that("dd_drill_post sends only script-made columns after the script", {
  cols <- list("SEX", "AGEGR", c("AGE", "AGEGR"))
  expect_identical(dd_drill_post(cols, c("USUBJID", "AGE", "SEX")),
                   c(FALSE, TRUE, TRUE))
  expect_identical(dd_drill_post(cols, NULL), c(FALSE, FALSE, FALSE))
  expect_identical(dd_drill_post(list(), c("SEX")), logical())
})

test_that("a script's values are title slots, at the script's default until set", {
  ps <- parsed_of(script_of("n <- 6", "utils::head(data, n)"))
  roles <- list(by = "Species")
  args <- script_title_args(roles, ps$specs, list())
  expect_equal(args$n, 6)
  expect_identical(args$by, "Species")
  args <- script_title_args(roles, ps$specs, list(n = 3))
  expect_equal(args$n, 3)
  expect_identical(
    resolve_block_title("Top {@n} by {@by}", datasets::iris, args = args),
    "Top 3 by Species"
  )
  # A value the script does not declare is no word.
  expect_identical(script_title_args(roles, ps$specs, list(by = "x"))$by,
                   "Species")
})

test_that("a declared script value takes the word of a setting with its name", {
  ps <- parsed_of(script_of("top_n <- 25", "color <- \"red\"", "data"))
  # The table's own top_n is unset; a list keeps the NULL under its name.
  roles <- list(top_n = NULL, color = "SEX", by = "Species")
  args <- script_title_args(roles, ps$specs, list())
  expect_equal(args$top_n, 25)
  expect_identical(args$color, "red")
  expect_identical(args$by, "Species")
  expect_identical(
    resolve_block_title("Top {@top_n} by {@by}", datasets::iris, args = args),
    "Top 25 by Species"
  )
  # A declaration that failed leaves the setting's word alone.
  bad <- parsed_of(script_of("color <- factor(\"a\", levels = nope)", "data"))
  expect_identical(script_title_args(roles, bad$specs, list())$color, "SEX")
})

test_that("annotations bound a control, helpers feed a declaration lazily", {
  ps <- parsed_of(script_of(
    "n <- 6 #| number(min = 1, max = 50, label = 'Rows')",
    "k <- 2 #| min = 0, max = 5",
    "lv <- unique(as.character(data$Species))",
    "sp <- factor(\"setosa\", levels = lv)",
    "on <- TRUE",
    "d0 <- as.Date(\"2026-01-01\")",
    "w <- \"x\"",
    "w <- toupper(w)",
    "pick <- factor(c(\"a\", \"b\"), levels = c(\"a\", \"b\", \"c\"))",
    "utils::head(dplyr::filter(data, Species %in% sp), n)"
  ))
  by_name <- stats::setNames(ps$specs,
                             vapply(ps$specs, `[[`, "", "name"))
  expect_named(by_name, c("n", "k", "sp", "on", "d0", "pick"))
  expect_equal(by_name$n[c("min", "max", "label")],
               list(min = 1, max = 50, label = "Rows"))
  expect_equal(by_name$k[c("min", "max")], list(min = 0, max = 5))
  expect_identical(by_name$sp$default, "setosa")
  role <- script_control_records(ps$specs)[[1L]]
  expect_identical(role$label, "Rows")

  # Values arrive from the browser as text and lists, and are read by kind.
  out <- dd_prepare_run(datasets::iris, ps$parsed, ps$specs, list(
    n = "3", on = list("false"), d0 = "2026-02-01", pick = list(),
    sp = list("versicolor")
  ))
  expect_null(out$error)
  expect_identical(nrow(out$data), 3L)
  expect_identical(unique(as.character(out$data$Species)), "versicolor")
  expect_identical(cb_coerce(list(), by_name$pick), character())
  expect_false(cb_coerce(list("false"), by_name$on))
  expect_identical(cb_coerce("2026-02-01", by_name$d0), as.Date("2026-02-01"))
  expect_null(cb_coerce("abc", by_name$n))
})


test_that("a choice list can follow another control's current value", {
  d <- data.frame(
    AVISIT = c("SCREENING", "CYCLE 1", "UNSCHEDULED 1.1", "END OF TREATMENT")
  )
  txt <- script_of(
    "unsched <- FALSE #| label = \"Include unscheduled\"",
    ".pool <- unique(data$AVISIT)",
    ".pool <- .pool[isTRUE(unsched) | !grepl(\"UNSCH\", .pool)]",
    "visits <- factor(.pool, levels = .pool) #| label = \"Select Visit\"",
    "data[data$AVISIT %in% visits, , drop = FALSE]"
  )
  p <- cb_parse(txt)
  pick <- function(specs, nm) Filter(function(s) identical(s$name, nm), specs)[[1L]]

  # Declared default: unscheduled visits are not offered.
  off <- pick(cb_specs(p, d), "visits")
  expect_equal(off$choices, c("SCREENING", "CYCLE 1", "END OF TREATMENT"))
  expect_true(off$multiple)

  # The flag switched on in the block's values: the pool follows.
  on <- pick(cb_specs(p, d, list(unsched = TRUE)), "visits")
  expect_equal(
    on$choices,
    c("SCREENING", "CYCLE 1", "UNSCHEDULED 1.1", "END OF TREATMENT")
  )
  # The spec's default stays the declared value.
  expect_false(pick(cb_specs(p, d, list(unsched = TRUE)), "unsched")$default)

  # A stored value the control could not hold falls back to the declaration.
  expect_equal(
    pick(cb_specs(p, d, list(unsched = "maybe")), "visits")$choices,
    off$choices
  )
})

test_that("a multi-select shows only picks its pool still offers", {
  d <- data.frame(AVISIT = c("SCREENING", "CYCLE 1", "UNSCHEDULED 1.1"))
  ps <- parsed_of(
    script_of(
      ".pool <- unique(data$AVISIT[!grepl(\"UNSCH\", data$AVISIT)])",
      "visits <- factor(.pool, levels = .pool)",
      "data"
    ),
    d
  )
  cfg <- script_control_values(
    ps$specs, list(visits = c("CYCLE 1", "UNSCHEDULED 1.1"))
  )
  expect_equal(cfg$sv_visits, list("CYCLE 1"))
})

test_that("a multi-select's title word ignores picks its pool dropped", {
  d <- data.frame(AVISIT = c("SCREENING", "C1", "C2", "C3", "C4"))
  ps <- parsed_of(
    script_of(
      ".pool <- unique(data$AVISIT)",
      "visits <- factor(.pool, levels = .pool) #| label = \"Select Visit\"",
      "data"
    ),
    d
  )
  word <- function(values) {
    script_title_args(list(), ps$specs, values)$visits
  }
  expect_equal(word(list()), "all")
  expect_equal(word(list(visits = c("C1", "C2"))), "C1, C2")
  # A pick the pool no longer offers is not counted.
  expect_equal(word(list(visits = c("C1", "GONE"))), "C1")
  expect_equal(
    word(list(visits = c("SCREENING", "C1", "C2", "C3", "C4", "GONE"))),
    "all"
  )
  expect_equal(
    resolve_title_template(
      "[Visits: {@visits}]", d, script_title_args(list(), ps$specs, list())
    ),
    "Visits: all"
  )
})

test_that("a flag's `label_off`, and a `when` control off with its flag", {
  d <- data.frame(x = 1:3)
  txt <- script_of(
    "thr <- TRUE #| label = \"Remove thresholds\", label_off = \"Add thresholds\"",
    ".pool <- c(\"LLN\", \"ULN\")",
    "pick <- factor(.pool, levels = .pool) #| label = \"Pick\", when = \"thr\"",
    "data"
  )
  p <- cb_parse(txt)
  tpl <- "[Thresholds: {@pick}; ][{@thr}]"
  band <- function(values) {
    specs <- cb_specs(p, d, values)
    args <- script_title_args(list(), specs, values)
    list(
      controls = vapply(script_control_records(specs), `[[`, "", "name"),
      records = script_control_records(specs),
      sv = names(script_control_values(specs, values)),
      sub = viz_titles(list(subtitle = tpl), d, list(), args)$subtitle
    )
  }

  on <- band(list())
  expect_identical(on$controls, c("thr", "pick"))
  # The flag's control is named by its label; its chip by `label_off`.
  expect_identical(on$records[[1L]]$label, "Remove thresholds")
  expect_identical(on$records[[1L]]$label_off, "Add thresholds")
  expect_null(on$records[[2L]]$label_off)
  expect_identical(on$sub$text, "Thresholds: all; Remove thresholds")
  expect_length(on$sub$offers, 0L)

  off <- band(list(thr = FALSE))
  # The flag is offered under its label; the switched-off control is not.
  expect_identical(off$controls, "thr")
  expect_false("sv_pick" %in% off$sv)
  expect_identical(off$sub$offers, list("thr"))
  expect_false(grepl("Thresholds", off$sub$text %||% ""))

  # A value sent for a switched-off control is not taken.
  specs_off <- cb_specs(p, d, list(thr = FALSE))
  expect_identical(
    viz_script_values(list(pick = "ULN"), specs_off, list(thr = FALSE)),
    list(thr = FALSE)
  )
})

test_that("the older `on =` reads as `label`, its label as `label_off`", {
  d <- data.frame(x = 1:3)
  rlang::reset_message_verbosity("blockr.viz-annotation-on")
  expect_message(
    ann <- cb_annotation(
      "thr <- TRUE #| label = \"Add thresholds\", on = \"Remove thresholds\""
    ),
    "deprecated"
  )
  expect_identical(ann, list(label = "Remove thresholds",
                             label_off = "Add thresholds"))
  # Once per session.
  expect_no_message(cb_annotation("x <- TRUE #| label = \"A\", on = \"B\""))
  # A `label_off` written beside `on` wins over the label.
  expect_identical(
    cb_annotation("x <- TRUE #| label = \"A\", on = \"B\", label_off = \"C\""),
    list(label = "B", label_off = "C")
  )

  p <- cb_parse(script_of(
    "thr <- TRUE #| label = \"Add thresholds\", on = \"Remove thresholds\"",
    "data"
  ))
  specs <- cb_specs(p, d, list())
  args <- script_title_args(list(), specs, list())
  expect_identical(resolve_title_template("[{@thr}]", d, args),
                   "Remove thresholds")
  expect_identical(script_control_records(specs)[[1L]]$label_off,
                   "Add thresholds")
})

test_that("#| select(multiple = TRUE) makes a one-value factor a multi-select", {
  d <- data.frame(x = 1)
  script <- paste(
    'a <- factor("OVR", levels = c("OVR", "OVRBICR"))  #| select(multiple = TRUE)',
    'b <- factor("OVR", levels = c("OVR", "OVRBICR"))',
    "data", sep = "\n"
  )
  p <- cb_parse(script)
  sp <- cb_specs(p, d)
  pick <- function(nm) Filter(function(x) x$name == nm, sp)[[1L]]
  expect_true(pick("a")$multiple)
  expect_false(pick("b")$multiple)
  expect_identical(pick("a")$default, "OVR")
  expect_identical(script_control_records(sp)[[1L]]$kind, "multi")
})

test_that("a click filters after a script that reads its whole input", {
  # The script builds a choice from all of its input (a row count here, a
  # pool or a label elsewhere) and checks the frozen control against it.
  # Filtered first, the script would see the clicked rows only, the check
  # would fail, and the block would give no rows.
  d <- data.frame(id = c("a", "a", "b"), val = c(1, 2, 3))
  blk <- new_chart_block(
    type = "bar", category = "id", value = "val", func = "max",
    drill = "id",
    script = paste(
      ".label <- paste0(\"Value (n=\", nrow(data), \")\")",
      "y_axis <- factor(.label, levels = .label)",
      "data[rep(as.character(y_axis) == .label, nrow(data)), , drop = FALSE]",
      sep = "\n"
    )
  )
  shiny::testServer(
    blockr.core:::get_s3_method("block_server", blk),
    {
      expr_scope <- session$makeScope("expr")
      session$flushReact()
      chart_input_click(expr_scope, id = "a")
      session$flushReact()
      ex <- session$returned$expr()
      out <- chart_output_rows(d, ex)
      expect_identical(out$id, c("a", "a"))
      # The filter wraps the script, not its input.
      expect_identical(ex[[1L]], quote(dplyr::filter))
    },
    args = list(x = blk, data = list(data = function() d))
  )
})

test_that("dd_drill_post sends columns the script keeps after it", {
  cols <- list("USUBJID", ".made", "AGE")
  expect_identical(
    dd_drill_post(cols, c("USUBJID", "AGE"), c("USUBJID", ".made")),
    c(TRUE, TRUE, FALSE)
  )
})

test_that("a drill = 'auto' click on keys the script relabels keeps its rows", {
  # The browser sends the mark's keys as the chart draws them, from the
  # script's output. Checked against the script's input, a relabelled key
  # matched nothing.
  d <- data.frame(USUBJID = c("S1", "S1", "S2"), Group = "Arm A",
                  PARAM = c("ANC", "ANC", "ANC"), AVAL = c(1, 2, 3))
  script <- paste(
    "out <- data",
    "out$Group <- paste0(out$Group, \" (N = \", length(unique(out$USUBJID)) - 1L, \")\")",
    "out$PARAM <- paste0(out$PARAM, \" (N = \", sum(out$USUBJID == \"S1\"), \")\")",
    "out",
    sep = "\n"
  )
  rows_of <- function(blk, keys) {
    out <- NULL
    shiny::testServer(
      blockr.core:::get_s3_method("block_server", blk),
      {
        expr_scope <- session$makeScope("expr")
        session$flushReact()
        do.call(chart_input_click, c(list(expr_scope), keys))
        session$flushReact()
        out <- chart_output_rows(d, session$returned$expr())
        assign("got", out, envir = box)
      },
      args = list(x = blk, data = list(data = function() d))
    )
  }
  box <- new.env()
  auto <- list(USUBJID = "S1", Group = "Arm A (N = 1)")
  for (role in c("facet", "color")) {
    blk <- if (role == "facet") {
      new_chart_block(type = "bar", category = "USUBJID", value = "AVAL",
                      func = "max", color = "Group", facet = "PARAM",
                      drill = "auto", script = script)
    } else {
      new_chart_block(type = "bar", category = "USUBJID", value = "AVAL",
                      func = "max", color = "PARAM", drill = "auto",
                      script = script)
    }
    keys <- if (role == "facet") {
      c(auto, list(PARAM = "ANC (N = 2)"))
    } else {
      list(USUBJID = "S1", PARAM = "ANC (N = 2)")
    }
    rows_of(blk, keys)
    expect_identical(box$got$USUBJID, c("S1", "S1"), info = role)
  }
  explicit <- new_chart_block(type = "bar", category = "USUBJID",
                              value = "AVAL", func = "max", color = "Group",
                              drill = "USUBJID", script = script)
  rows_of(explicit, list(USUBJID = "S1"))
  expect_identical(box$got$USUBJID, c("S1", "S1"))
})
