# test-limits.R
# ::rtemis.draw::

range_of <- function(chart, axis) {
  axis <- raw_option(chart)[[axis]]
  as.numeric(c(axis[["min"]], axis[["max"]]))
}

test_that("axis limits hold two increasing numbers", {
  setups <- list(
    setup_DensityConfig,
    setup_HistogramConfig,
    setup_TimeSeriesConfig,
    setup_Scatter3DConfig
  )
  for (setup in setups) {
    expect_null(setup()@xlim)
    expect_identical(setup(xlim = c(0, 2))@xlim, c(0, 2))
    expect_error(setup(xlim = c(2, 1)), "xlim")
    expect_error(setup(ylim = 1))
    expect_error(setup(ylim = c(1, 2, 3)), "at most 2")
  }
  expect_error(setup_Scatter3DConfig(zlim = c(2, 1)), "zlim")
  wrong <- c(10, 0)
  refused <- "two increasing finite numbers, not \\[10, 0\\]"
  expect_error(setup_BarConfig(ylim = wrong), refused)
  expect_error(setup_BoxplotConfig(ylim = wrong), refused)
  expect_error(setup_HeatmapConfig(value_limits = wrong), refused)
  expect_error(setup_SpectrogramConfig(value_limits = wrong), refused)
  expect_error(setup_SpectrogramConfig(freq_range = wrong), refused)
  expect_error(setup_SpectrogramConfig(time_range = wrong), refused)
  expect_error(setup_Scatter3DConfig(zlim = c(1, 2, 3)), "at most 2")
})

test_that("draw functions set the limits of their axes", {
  x <- iris[["Sepal.Length"]]
  for (chart in list(
    draw_density(x, xlim = c(5, 7), ylim = c(0, 1)),
    draw_histogram(x, xlim = c(5, 7), ylim = c(0, 1)),
    draw_ts(x, seq_along(x), xlim = c(5, 7), ylim = c(0, 1))
  )) {
    expect_identical(range_of(chart, "xAxis"), c(5, 7))
    expect_identical(range_of(chart, "yAxis"), c(0, 1))
  }
  chart <- draw_scatter3d(iris[1:3], xlim = c(5, 7), zlim = c(1, 5))
  expect_identical(range_of(chart, "xAxis3D"), c(5, 7))
  expect_identical(range_of(chart, "zAxis3D"), c(1, 5))
})

test_that("a time series takes its time limits as dates", {
  days <- as.Date("2026-01-01") + 0:9
  chart <- draw_ts(1:10, days, xlim = days[c(2, 5)])
  expect_identical(
    range_of(chart, "xAxis"),
    as.numeric(time_axis_ms(days[c(2, 5)]))
  )
})

test_that("an exported 3D chart labels the ticks within its limits", {
  skip_if_no_node()
  path <- tempfile(fileext = ".svg")
  on.exit(unlink(path), add = TRUE)
  chart <- draw_scatter3d(iris[1:3], xlim = c(4.7, 7.3))
  save_drawing(chart, path, width = 600, height = 450)
  svg <- paste(readLines(path, warn = FALSE), collapse = "")
  expect_match(svg, ">6(\\.0)?</text>")
  expect_no_match(svg, ">4\\.7</text>")
})

test_that("an end of axis limits follows the data", {
  open <- c(0, NA)
  setups <- list(
    setup_BarConfig,
    setup_BoxplotConfig,
    setup_DensityConfig,
    setup_HistogramConfig,
    setup_LineConfig,
    setup_ScatterConfig,
    setup_Scatter3DConfig,
    setup_SignificanceConfig,
    setup_TimeSeriesConfig
  )
  for (setup in setups) {
    config <- setup(ylim = open)
    expect_identical(config@ylim, open)
    expect_error(setup(ylim = c(NA_real_, NA)), "ylim")
    expect_error(setup(ylim = c(0, NaN)), "ylim")
    expect_error(setup(ylim = c(0, Inf)), "ylim")
    path <- tempfile(fileext = ".json")
    write_chart_config(config, path)
    expect_identical(jsonlite::read_json(path)[["ylim"]], list(0L, NULL))
    expect_identical(read_chart_config(path)@ylim, open)
    unlink(path)
  }
  expect_error(setup_HeatmapConfig(value_limits = open), "value_limits")
  expect_error(setup_SpectrogramConfig(freq_range = open), "freq_range")
  expect_error(draw_line(1:3, 1:3, ylim = c(NA, NA)), "one and `NA`")
})

test_that("the draw functions fill an open end", {
  x <- iris[["Sepal.Length"]]
  y <- iris[["Petal.Length"]]
  end <- function(chart_of, limits) {
    axis <- raw_option(chart_of(limits))[["yAxis"]]
    list(axis[["min"]], axis[["max"]])
  }
  charts <- list(
    function(ylim) draw_scatter(x, y, ylim = ylim),
    function(ylim) draw_line(sort(x)[c(1, 50, 150)], 1:3, ylim = ylim),
    function(ylim) {
      draw(
        setup_BarConfig(x = "x", y = "y", ylim = ylim),
        data = data.frame(x = c("a", "b", "c"), y = 1:3)
      )
    },
    function(ylim) draw_boxplot(y, ylim = ylim),
    function(ylim) draw_density(x, ylim = ylim),
    function(ylim) draw_ts(1:3, 1:3, ylim = ylim)
  )
  for (chart_of in charts) {
    derived <- end(chart_of, NULL)
    filled <- end(chart_of, c(0.01, NA))
    expect_equal(filled[[1L]], 0.01)
    expect_identical(filled[[2L]], derived[[2L]])
    expect_error(
      chart_of(c(1000, NA)),
      "`ylim` must start below .*, not at 1000"
    )
    expect_error(
      chart_of(c(NA, -1000)),
      "`ylim` must end above .*, not at -1000"
    )
  }
  expect_error(draw_histogram(x, xlim = c(9, NA)), "`xlim` must start below 8")
  expect_error(
    draw(
      setup_BarConfig(x = "x", y = "y", group = "g", ylim = c(5, NA)),
      data = data.frame(x = "a", y = c(3, 4), g = c("u", "v"))
    ),
    "start below 4"
  )
  days <- as.Date("2026-01-01") + 0:9
  chart <- draw_line(days, 1:10, xlim = c(days[[3L]], NA))
  expect_identical(
    raw_option(chart)[["xAxis"]][["min"]],
    as.numeric(time_axis_ms(days[[3L]]))
  )
})

test_that("a record holds the limits with the open end filled", {
  config <- setup_ScatterConfig(x = "x", y = "y", ylim = c(0, NA), pad = 0)
  resolved <- resolve(config, data = data.frame(x = 1:3, y = 4:6))
  expect_equal(resolved@ylim, c(0, 6))
  expect_equal(resolved@xlim, c(1, 3))
  expect_identical(
    resolved@origin[c("xlim", "ylim")],
    c(xlim = "derived", ylim = "user")
  )
  config <- setup_LineConfig(x = "x", y = "y", ylim = c(NA, 9), pad = 0)
  expect_equal(
    resolve(config, data = data.frame(x = 1:3, y = 4:6))@ylim,
    c(4, 9)
  )
})

test_that("a square plot of one scale shares the stated ends", {
  equal <- function(xlim, ylim) {
    equal_axis_limits(1:2, c(3, 5), xlim, ylim, 0, TRUE, TRUE)[["xlim"]]
  }
  expect_equal(equal(NULL, NULL), c(1, 5))
  expect_equal(equal(c(0, NA), NULL), c(0, 5))
  expect_equal(equal(c(0, NA), c(NA, 9)), c(0, 9))
  expect_equal(equal(c(0, NA), c(0, 9)), c(0, 9))
  expect_error(equal(c(0, NA), c(1, 9)), "same interval")
  expect_error(equal(c(9, NA), c(NA, 0)), "same interval")
  expect_error(equal(NULL, c(7, NA)), "`ylim` must start below 5")
})
