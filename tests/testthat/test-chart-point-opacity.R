test_that("point_opacity is a number from 0 to 1, 0.8 by default", {
  state <- function(...) {
    b <- new_chart_block(type = "scatter", x = "t", y = "v", ...)
    blockr.core:::initial_block_state(b)$point_opacity
  }
  expect_equal(state(), 0.8)
  expect_equal(state(point_opacity = 0), 0)
  expect_equal(state(point_opacity = 0.4), 0.4)
  expect_error(state(point_opacity = 1.5), "point_opacity")
  expect_error(state(point_opacity = -0.1), "point_opacity")
})

test_that("only a scatter has point_opacity in its gear", {
  arg <- viz_block_spec("chart")$args$point_opacity
  expect_identical(arg$applies, "scatter")
  expect_identical(arg$gear$control, "slider")
})
