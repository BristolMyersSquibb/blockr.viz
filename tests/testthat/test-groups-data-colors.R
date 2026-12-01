# Summary tables take the level colours a table carries in its provenance
# (blockr_provenance$colors), as charts and cards do.

skip_if_not_installed("blockr.theme")
skip_if_not(
  "data_colors" %in% names(formals(blockr.theme::resolve_scales_col)),
  "blockr.theme without data_colors"
)

graded <- function() {
  d <- data.frame(term = c("a", "a", "b"), grade = c("1", "2", "1"))
  attr(d, "blockr_provenance") <- list(
    colors = list(grade = c(`1` = "#1B9E77", `2` = "#D95F02"))
  )
  d
}

test_that("a summary table coloured by grade uses the data's colours", {
  d <- graded()
  cells <- sum_model(d, by = "term", summaries = list(
    list(type = "simple", func = "count", show = "bar", color = "grade")
  ))$cells
  expect_identical(unname(unlist(cells$cols[[1]]$fills)),
                   c("#1B9E77", "#D95F02"))
})

test_that("level colours come from the data without a scale map", {
  d <- graded()
  expect_identical(
    groups_level_colors(NULL, "grade", c("1", "2"), d$grade, d),
    c(`1` = "#1B9E77", `2` = "#D95F02")
  )
  expect_identical(
    groups_tile_colors(NULL, "grade", c("1", "2"), d$grade, d),
    c(`1` = "#1B9E77", `2` = "#D95F02")
  )
  expect_equal(dd_resolve_scales(NULL, "grade", d$grade, d)$color[["2"]],
               "#D95F02")
  # Neither a map nor data colours: the palette, as before.
  expect_null(dd_resolve_scales(NULL, "term", d$term, d))
})

test_that("a map's fixed colour still wins over the data's", {
  d <- graded()
  map <- list(grade = list(color = c(`1` = "#000000")))
  expect_identical(
    groups_level_colors(map, "grade", c("1", "2"), d$grade, d),
    c(`1` = "#000000", `2` = "#D95F02")
  )
})

test_that("a keyed level takes the data's colour for its variable", {
  d <- graded()
  col <- c("Grade 1", "Grade 2")
  attr(col, "blockr_scale_keys") <- data.frame(
    level = c("Grade 1", "Grade 2"), var = "grade", key = c("1", "2")
  )
  own <- c(`Grade 1` = "#eeeeee", `Grade 2` = "#dddddd")
  out <- groups_theme_keyed(own, NULL, col, d)
  expect_identical(out, c(`Grade 1` = "#1B9E77", `Grade 2` = "#D95F02"))
  # Without data colours, the block's own colours stay.
  expect_identical(groups_theme_keyed(own, NULL, col, NULL), own)
})

test_that("charts get data colours on a board without a map", {
  d <- graded()
  cfg <- dd_scales_config(NULL, "bar", "grade", NULL, d)
  expect_equal(cfg$color[["1"]], "#1B9E77")
})
