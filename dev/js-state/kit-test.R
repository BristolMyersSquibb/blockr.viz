pkgload::load_all("/Users/christophsax/git/blockr/_worktrees/js-state-viz", quiet = TRUE, export_all = TRUE)
spec <- viz_block_spec("chart")
init <- chart_normalize(viz_check(spec, list(type = "bar", category = "Species")))
str(names(init))
kit <- list(spec = spec, state = viz_state(init), revs = new_viz_revs(init), view = "chart", el = "x",
            data = shiny::reactive(iris), session = NULL,
            claim = shiny::reactiveVal(NULL), transient = function() FALSE,
            capture = shiny::reactiveVal(NULL))
kit$values <- viz_values_but(kit$state)
t0 <- Sys.time()
p <- shiny::isolate({
  src <- chart_sources(kit$data, kit$state)
  view <- chart_view(kit, src)
  view$payload()
})
print(Sys.time() - t0)
str(p, max.level = 1)
e <- shiny::isolate(chart_expr(kit$data, kit$state, chart_sources(kit$data, kit$state))())
print(e)
