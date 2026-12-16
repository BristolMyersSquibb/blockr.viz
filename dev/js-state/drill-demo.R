# The drill on js-state blockr: a click in a chart or a table writes its claim
# into the drill filter, which narrows the dm for the blocks below it.
# Run with the drill library first (blockr.dm and blockr.viz of the
# js-state-drill branches):
#   R_LIBS=_scratch/js-state-lib-drill:_scratch/js-state-lib \
#     Rscript dev/js-state/drill-demo.R
library(blockr.core)
options(shiny.port = as.integer(Sys.getenv("PORT", "4140")),
        shiny.launch.browser = FALSE, shiny.host = "127.0.0.1")
board <- new_board(
  blocks = c(
    a = blockr.dm::new_dm_example_block("bi_star_schema"),
    flat = blockr.dm::new_dm_flatten_block(start_table = "orders",
                                           include_tables = "customers",
                                           recursive = FALSE),
    bar = blockr.viz::new_viz_chart_block(type = "bar", category = "segment",
                                          drill = "auto", drill_target = "auto"),
    drill = blockr.dm::new_drill_filter_block(),
    customers = blockr.dm::new_dm_pull_block(table = "customers"),
    list = blockr.viz::new_viz_table_block(),
    orders = blockr.viz::new_viz_table_block(drill = "customer_id", drill_target = "auto")
  ),
  links = c(
    new_link("a", "flat", "data"),
    new_link("flat", "bar", "data"),
    new_link("a", "drill", "data"),
    new_link("drill", "customers", "data"),
    new_link("customers", "list", "data"),
    new_link("flat", "orders", "data")
  ),
  id = "drill-demo"
)
shiny::runApp(serve(board))
