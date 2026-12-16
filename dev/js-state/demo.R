# viz's chart and table blocks on js-state blockr, one block of each kind
# on its own input. Run with the js-state library:
#   _worktrees/js-state-run/run.sh dev/js-state/demo.R
library(blockr.core)
options(shiny.port = as.integer(Sys.getenv("PORT", "4102")),
        shiny.launch.browser = FALSE, shiny.host = "127.0.0.1")
board <- new_board(
  blocks = c(
    a = new_dataset_block("iris"),
    bar = blockr.viz::new_viz_chart_block(type = "bar", category = "Species"),
    scatter = blockr.viz::new_viz_chart_block(
      type = "scatter", x = "Sepal.Length", y = "Petal.Length",
      color = "Species"
    ),
    records = blockr.viz::new_viz_table_block(),
    groups = blockr.viz::new_viz_table_block(layout = "groups", by = "Species")
  ),
  links = c(
    new_link("a", "bar", "data"),
    new_link("a", "scatter", "data"),
    new_link("a", "records", "data"),
    new_link("a", "groups", "data")
  ),
  id = "viz-demo"
)
shiny::runApp(serve(board))
