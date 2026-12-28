# test-gridlines.R
# ::rtemis.draw::

test_that("gridline properties follow the type of the axis unless set", {
  expect_named(gridline_properties(), c("show_x_grid", "show_y_grid"))
  expect_named(gridline_properties("z"), "show_z_grid")
  config <- setup_LineConfig(x = "x", y = "y")
  expect_null(config@show_x_grid)
  expect_error(setup_LineConfig(show_x_grid = "yes"))
  expect_true(setup_Scatter3DConfig(show_z_grid = TRUE)@show_z_grid)
})

test_that("every chart with two axes takes the gridline members", {
  classes <- list(
    LineConfig,
    BarConfig,
    ScatterConfig,
    BoxplotConfig,
    DensityConfig,
    HistogramConfig,
    TimeSeriesConfig,
    GanttConfig,
    ROCConfig,
    PRConfig,
    CalibrationConfig,
    SurvivalConfig,
    SignificanceConfig,
    PairsConfig
  )
  for (Class in classes) {
    config <- get(paste0("setup_", Class@name))(show_y_grid = FALSE)
    expect_false(config@show_y_grid)
    expect_identical(config@origin[["show_y_grid"]], "user")
  }
})

test_that("draw functions pass the gridline arguments to the chart", {
  charts <- list(
    draw_line(1:3, 3:1, show_x_grid = FALSE, show_y_grid = FALSE),
    draw_bar(c(a = 1, b = 2), show_x_grid = FALSE, show_y_grid = FALSE),
    draw_scatter(1:3, 3:1, show_x_grid = FALSE, show_y_grid = FALSE),
    draw_boxplot(iris[1:2], show_x_grid = FALSE, show_y_grid = FALSE),
    draw_density(iris[[1]], show_x_grid = FALSE, show_y_grid = FALSE),
    draw_histogram(iris[[1]], show_x_grid = FALSE, show_y_grid = FALSE),
    draw_ts(1:9, 9:1, show_x_grid = FALSE, show_y_grid = FALSE)
  )
  for (chart in charts) {
    option <- raw_option(chart)
    for (axis in c("xAxis", "yAxis")) {
      expect_false(option[[axis]][["splitLine"]][["show"]])
    }
  }
})
