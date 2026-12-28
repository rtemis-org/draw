# test-argument_defaults.R
# ::rtemis.draw::
# 2026- EDG rtemis.org

# The declaration of a config class holds the default of each member, which the
# builders of @rtemis/draw read. The arguments of the setup and the draw
# functions state the same defaults, so that a function's usage tells them.

# The default of each argument of `fn`. A default may refer to other arguments.
argument_defaults <- function(fn) {
  arguments <- formals(fn)
  given <- vapply(arguments, Negate(identical), logical(1L), quote(expr = ))
  arguments <- arguments[given]
  values <- new.env(parent = environment(fn))
  for (name in names(arguments)) {
    local({
      default <- arguments[[name]]
      delayedAssign(name, eval(default, values), assign.env = values)
    })
  }
  mget(names(arguments), envir = values)
}

# The members of `cls` for which `fn` has an argument with another default.
other_defaults <- function(fn, cls) {
  members <- cls()
  defaults <- argument_defaults(fn)
  defaults <- defaults[intersect(names(defaults), names(cls@properties))]
  differs <- vapply(
    names(defaults),
    function(name) {
      default <- defaults[[name]]
      member <- S7::prop(members, name)
      # The first of the choices of an argument is its default.
      if (is.character(member) && length(member) == 1L) {
        default <- default[1L]
      }
      !isTRUE(all.equal(default, member))
    },
    logical(1L)
  )
  names(defaults)[differs]
}

test_that("other_defaults() finds an argument whose default differs", {
  fn <- function(x, order = "increasing", stack = FALSE, zoom = stack) NULL
  expect_identical(other_defaults(fn, BarConfig), "order")
  expect_named(argument_defaults(fn), c("order", "stack", "zoom"))
})

test_that("the setup functions state the defaults of their classes", {
  for (chart in chart_registry()) {
    fn <- get(chart[["setup"]], envir = asNamespace("rtemis.draw"))
    arguments <- names(formals(fn))
    members <- setdiff(
      names(chart[["cls"]]@properties),
      c("type", PROVENANCE_PROPS)
    )
    expect_setequal(intersect(arguments, members), members)
    expect_identical(
      other_defaults(fn, chart[["cls"]]),
      character(),
      label = chart[["setup"]]
    )
  }
})

test_that("the draw functions state the defaults of their classes", {
  functions <- c(
    scatter3d = "draw_scatter3d",
    timeseries = "draw_ts",
    survival = "draw_survival",
    calibration = "draw_calibration",
    roc = "draw_roc",
    pr = "draw_pr",
    scatter = "draw_scatter",
    confusion = "draw_confusion",
    significance = "draw_volcano",
    significance = "draw_manhattan",
    bar = "draw_bar",
    density = "draw_density",
    histogram = "draw_histogram",
    line = "draw_line",
    pairs = "draw_pairs",
    pie = "draw_pie",
    funnel = "draw_funnel",
    radar = "draw_radar",
    treemap = "draw_treemap",
    sunburst = "draw_sunburst",
    boxplot = "draw_boxplot",
    sankey = "draw_sankey",
    gantt = "draw_gantt",
    network = "draw_network",
    choropleth = "draw_choropleth",
    mermaid = "draw_mermaid",
    heatmap = "draw_heatmap",
    spectrogram = "draw_spectrogram",
    a3 = "draw_a3"
  )
  registry <- chart_registry()
  expect_setequal(names(functions), names(registry))
  differ <- unlist(lapply(seq_along(functions), function(i) {
    fn <- get(functions[[i]], envir = asNamespace("rtemis.draw"))
    members <- other_defaults(fn, registry[[names(functions)[i]]][["cls"]])
    if (length(members) > 0L) paste0(functions[[i]], ": ", members)
  }))
  # `draw_ts()` draws the rolling mean, and a config without `roll_fn` none.
  expect_identical(differ, "draw_ts: roll_fn")
})
