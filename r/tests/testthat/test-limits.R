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
