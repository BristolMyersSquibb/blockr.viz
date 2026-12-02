# A level unticked in the population filter: its rows stay in the data, NA in
# the group column, and the column's definition names the levels that are
# left. Charts and tables drop the rows; none of them shows a "(Missing)".

ut_df <- function(overlap = FALSE) {
  d <- data.frame(
    id = 1:12, sex = rep(c("F", "M"), 6),
    Group = rep(c("B", "A", NA), each = 4), stringsAsFactors = FALSE
  )
  def <- list(groups = list(B = "B", A = "A"), overlap = FALSE)
  if (overlap) {
    d$Group[is.na(d$Group)] <- "C"
    def <- list(groups = list(All = c("A", "B"), A = "A"), overlap = TRUE)
  }
  attr(d$Group, "blockr_groups") <- def
  attr(d$Group, "blockr_source") <- "ARM"
  attr(d$Group, "label") <- "Arm"
  d
}

ut_run <- function(script, data = ut_df()) {
  p <- cb_parse(script)
  out <- dd_prepare_run(data, p, cb_specs(p, data))
  expect_null(out$error)
  out$data
}

ut_facets <- function(d, missing = "level") {
  p <- groups_prepare(
    d, by = "sex", missing = missing,
    summaries = list(list(type = "simple", func = "count", name = "N",
                          facet = "Group"))
  )
  expect_null(p$err)
  unlist(lapply(p$plan, `[[`, "flevel"))
}

ut_chart <- function(d) unique(as.character(expand_role_groups(d, "Group")$Group))

test_that("a groups table has no column for an unticked level", {
  for (m in c("level", "drop")) expect_identical(ut_facets(ut_df(), m), c("B", "A"))
  # A missing value without a definition is still one.
  d <- ut_df()
  attr(d$Group, "blockr_groups") <- NULL
  expect_true("(Missing)" %in% ut_facets(d))
})

test_that("a variables table drops the rows of an unticked level", {
  for (m in c("level", "drop")) {
    s <- summary_table(ut_df(), vars = "sex", by = "Group", missing = m,
                       add_overall = TRUE)
    expect_false("(Missing)" %in% names(s))
    expect_true(all(c("A", "B", "Total") %in% names(s)))
    expect_identical(nrow(attr(s, "source_data")), 8L)
  }
})

test_that("nested records drop the rows of an unticked level", {
  n <- table_nest(ut_df(), by = "Group", rowname = "id", missing = "level")
  expect_identical(nrow(n), 8L)
  expect_identical(unique(as.character(n$.group1_level)), c("B", "A"))
})

test_that("a script that loses the column attributes keeps the groups", {
  scripts <- c(
    "data[data$id != 1, , drop = FALSE]",
    "subset(data, id != 1)",
    "merge(data[c('id', 'sex')], data[c('id', 'Group')])",
    "rbind(data[1:6, ], data[7:12, ])",
    "data$Group <- as.character(data$Group)\ndata"
  )
  for (s in scripts) {
    out <- ut_run(s)
    expect_setequal(ut_chart(out), c("A", "B"))
    expect_identical(ut_facets(out), c("B", "A"))
    expect_identical(attr(out$Group, "blockr_source"), "ARM")
    expect_identical(attr(out$Group, "label"), "Arm")
  }
  over <- ut_run("data[data$id != 1, , drop = FALSE]", ut_df(overlap = TRUE))
  expect_identical(ut_chart(over), c("All", "A"))
  # A missing value the script adds is no new group.
  over <- ut_run("data[c(1:12, NA), , drop = FALSE]", ut_df(overlap = TRUE))
  expect_identical(ut_chart(over), c("All", "A"))
})

test_that("what a script sets or refills is its own", {
  set <- "data <- data[1:12, ]\nattr(data$Group, 'blockr_groups') <- %s\ndata"
  own <- ut_run(sprintf(set, "list(groups = list(A = 'A'), overlap = FALSE)"))
  expect_identical(ut_chart(own), "A")
  # An empty definition removes the groups.
  expect_true(anyNA(ut_chart(ut_run(sprintf(set, "list()")))))
  # Renamed groups and a blanked column do not take the old definition.
  ren <- ut_run("data$Group <- ifelse(data$Group %in% 'A', 'Arm A', 'Other')\ndata")
  expect_setequal(ut_chart(ren), c("Arm A", "Other"))
  blank <- ut_run("data$Group <- NA_character_\ndata")
  expect_identical(nrow(expand_role_groups(blank, "Group")), 12L)
})

test_that("the column marks come back unless the script made a column", {
  d <- mark_column_kinds(ut_df(), group = "Group")
  keep <- ut_run("data.frame(id = data$id, Group = data$Group)", d)
  expect_identical(column_kinds(keep), c(Group = "group"))
  made <- ut_run("data.frame(id = data$id, Group = data$Group, z = 1)", d)
  expect_length(column_kinds(made), 0L)
})

test_that("a failure to restore leaves the script's result", {
  local_mocked_bindings(prepare_keep_attrs = function(...) stop("no"))
  expect_identical(ut_run("data.frame(a = 1)"), data.frame(a = 1))
})
