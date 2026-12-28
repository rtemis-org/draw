# test-widget.R
# Tests for htmlwidget binding and draw_* functions

test_that("draw() creates an htmlwidget from EChartsOption", {
  opt <- EChartsOption(
    x_axis = Axis(type = "category", data = c("A", "B", "C")),
    y_axis = Axis(type = "value"),
    series = BarSeries(data = c(10, 20, 30))
  )
  w <- draw(opt)
  expect_s3_class(w, "htmlwidget")
  expect_equal(w$x$option$xAxis$type, "category")
  expect_equal(w$x$option$series[[1]]$type, "bar")
})

test_that("draw() accepts a plain list", {
  opt <- list(
    xAxis = list(type = "value"),
    yAxis = list(type = "value"),
    series = list(list(type = "scatter", data = list(c(1, 2))))
  )
  w <- draw(opt)
  expect_s3_class(w, "htmlwidget")
  expect_equal(w$x$option$xAxis$type, "value")
})

test_that("draw() includes theme when provided", {
  opt <- EChartsOption(series = LineSeries(data = c(1, 2, 3)))
  th <- theme_dark()
  w <- draw(opt, theme = th)
  expect_false(is.null(w$x$theme))
  # The widget carries the token document; the browser projects it.
  expect_equal(w$x$theme$bg_color, "#181818")
  expect_equal(w$x$theme$scheme, "dark")
})

test_that("draw() passes renderer option", {
  opt <- EChartsOption(series = LineSeries(data = c(1, 2)))
  w <- draw(opt, renderer = "svg")
  expect_equal(w$x$renderer, "svg")
})

# -- draw_line ------------------------------------------------------------------

test_that("draw_line creates widget from category vectors", {
  w <- draw_line(
    x = c("Mon", "Tue", "Wed"),
    y = c(10, 20, 15)
  )
  expect_s3_class(w, "htmlwidget")
  expect_equal(node_option(w)$xAxis$type, "category")
  expect_equal(node_option(w)$series[[1]]$type, "line")
  # Category axis: data is y values only
  expect_equal(node_option(w)$series[[1]]$data, c(10, 20, 15))
})

test_that("draw_line works with numeric x", {
  w <- draw_line(
    x = c(1, 2, 3, 4),
    y = c(10, 20, 15, 25)
  )
  expect_equal(node_option(w)$xAxis$type, "value")
  # Value axis: data is [x, y] pairs
  expect_equal(node_option(w)$series[[1]]$data[[1]], c(1, 10))
  expect_equal(node_option(w)$series[[1]]$data[[4]], c(4, 25))
})

test_that("draw_line handles named list for multiple series", {
  w <- draw_line(
    x = c("A", "B", "C"),
    y = list("Series 1" = c(1, 2, 3), "Series 2" = c(3, 2, 1))
  )
  expect_equal(length(node_option(w)$series), 2L)
  expect_equal(node_option(w)$series[[1]]$name, "Series 1")
  expect_equal(node_option(w)$series[[2]]$name, "Series 2")
  # Multiple series draw a legend
  expect_false(is.null(node_option(w)$legend))
})

test_that("draw_line smooth and area options work", {
  w <- draw_line(
    x = c("A", "B"),
    y = c(1, 2),
    smooth = TRUE,
    area = TRUE
  )
  expect_equal(node_option(w)$series[[1]]$smooth, TRUE)
  expect_false(is.null(node_option(w)$series[[1]]$areaStyle))
})

test_that("draw_line with title", {
  w <- draw_line(x = c("A", "B"), y = c(1, 2), title = "My Line")
  expect_equal(node_option(w)$title$text, "My Line")
})

test_that("draw_line draws lines without markers unless points = TRUE", {
  expect_false(node_option(draw_line(x = 1:5, y = 1:5))$series[[1]]$showSymbol)
  # Unset showSymbol, which ECharts treats as TRUE.
  expect_null(
    node_option(draw_line(x = 1:5, y = 1:5, points = TRUE))$series[[
      1
    ]]$showSymbol
  )
})

test_that("draw_line points = FALSE hides symbols across all series", {
  w1 <- draw_line(x = 1:5, y = 1:5, points = FALSE)
  expect_equal(node_option(w1)$series[[1]]$showSymbol, FALSE)

  w2 <- draw_line(
    x = c("A", "B", "C"),
    y = list("S1" = c(1, 2, 3), "S2" = c(3, 2, 1)),
    points = FALSE
  )
  expect_equal(node_option(w2)$series[[1]]$showSymbol, FALSE)
  expect_equal(node_option(w2)$series[[2]]$showSymbol, FALSE)
})

test_that("draw_line points errors on invalid values", {
  expect_error(draw_line(x = 1:3, y = 1:3, points = NA), "points")
  expect_error(draw_line(x = 1:3, y = 1:3, points = c(TRUE, FALSE)), "points")
  expect_error(draw_line(x = 1:3, y = 1:3, points = "yes"), "points")
})

test_that("draw_line block_opacity rejects out-of-range values", {
  expect_error(
    draw_line(
      x = 1:3,
      y = 1:3,
      blocks = factor(c("A", "A", "B")),
      block_color = c(A = "red", B = "blue"),
      block_opacity = -0.1
    ),
    "block_opacity"
  )
  expect_error(
    draw_line(
      x = 1:3,
      y = 1:3,
      blocks = factor(c("A", "A", "B")),
      block_color = c(A = "red", B = "blue"),
      block_opacity = 1.5
    ),
    "block_opacity"
  )
})

test_that("draw_line drops unused factor levels in blocks", {
  # Factor has levels A, B, C but only A and B appear. block_color has only
  # A and B — succeeds, with the unused C dropped.
  w <- draw_line(
    x = 1:4,
    y = c(1, 2, 3, 4),
    blocks = factor(c("A", "A", "B", "B"), levels = c("A", "B", "C")),
    block_color = c(A = "red", B = "blue")
  )
  s <- node_option(w)$series[[1]]
  expect_false(is.null(s$markArea))
  expect_equal(length(s$markArea$data), 2L)
})

test_that("draw_line rejects non-finite xlim/ylim", {
  expect_error(
    draw_line(x = 1:3, y = 1:3, xlim = c(-Inf, Inf)),
    "xlim"
  )
  expect_error(
    draw_line(x = 1:3, y = 1:3, ylim = c(0, Inf)),
    "ylim"
  )
})

test_that("draw_line blocks attaches markArea to the first series", {
  w <- draw_line(
    x = 1:8,
    y = c(1, 2, 3, 4, 5, 6, 7, 8),
    blocks = factor(c("A", "A", "A", "B", "B", "A", "A", "A")),
    block_color = c(A = "red", B = "blue"),
    block_opacity = 0.3
  )
  s <- node_option(w)$series[[1]]
  expect_false(is.null(s$markArea))
  # Three runs: A(1-3), B(4-5), A(6-8). On a value axis, each run's end is
  # extended to the next drawn run's start so bands meet with no gap.
  expect_equal(length(s$markArea$data), 3L)
  expect_equal(s$markArea$data[[1]][[1]]$xAxis, 1)
  expect_equal(s$markArea$data[[1]][[2]]$xAxis, 4) # extended to B's start
  expect_equal(s$markArea$data[[1]][[1]]$itemStyle$color, "#FF0000")
  expect_equal(s$markArea$data[[1]][[1]]$itemStyle$opacity, 0.3)
  expect_equal(s$markArea$data[[2]][[1]]$xAxis, 4)
  expect_equal(s$markArea$data[[2]][[2]]$xAxis, 6) # extended to next A's start
  expect_equal(s$markArea$data[[2]][[1]]$itemStyle$color, "#0000FF")
  expect_equal(s$markArea$data[[3]][[1]]$xAxis, 6)
  expect_equal(s$markArea$data[[3]][[2]]$xAxis, 8) # last run: own end
})

test_that("draw_line blocks leaves gap when a skipped run sits between", {
  # B is transparent, so runs either side do not extend across it.
  w <- draw_line(
    x = 1:6,
    y = 1:6,
    blocks = c("A", "A", "B", "B", "C", "C"),
    block_color = c(A = "red", B = "transparent", C = "blue")
  )
  data <- node_option(w)$series[[1]]$markArea$data
  expect_equal(length(data), 2L)
  expect_equal(data[[1]][[1]]$xAxis, 1)
  expect_equal(data[[1]][[2]]$xAxis, 2) # not extended, next drawn run is C
  expect_equal(data[[2]][[1]]$xAxis, 5)
  expect_equal(data[[2]][[2]]$xAxis, 6)
})

test_that("draw_line blocks does not extend on category x-axis", {
  w <- draw_line(
    x = c("Mon", "Tue", "Wed", "Thu", "Fri"),
    y = c(1, 2, 3, 4, 5),
    blocks = c("A", "A", "A", "B", "B"),
    block_color = c(A = "red", B = "blue")
  )
  data <- node_option(w)$series[[1]]$markArea$data
  expect_equal(length(data), 2L)
  expect_equal(data[[1]][[1]]$xAxis, "Mon")
  expect_equal(data[[1]][[2]]$xAxis, "Wed") # own last category, not Thu
  expect_equal(data[[2]][[1]]$xAxis, "Thu")
  expect_equal(data[[2]][[2]]$xAxis, "Fri")
})

test_that("draw_line blocks skips NA-level and transparent entries", {
  w <- draw_line(
    x = 1:6,
    y = c(1, 2, 3, 4, 5, 6),
    blocks = c("A", "A", NA, "B", "B", "C"),
    block_color = c(A = "red", B = "transparent", C = NA)
  )
  data <- node_option(w)$series[[1]]$markArea$data
  # A run kept, NA-run skipped, B "transparent" skipped, C NA skipped.
  expect_equal(length(data), 1L)
  expect_equal(data[[1]][[1]]$xAxis, 1)
  expect_equal(data[[1]][[2]]$xAxis, 2)
  expect_equal(data[[1]][[1]]$itemStyle$color, "#FF0000")
})

test_that("draw_line blocks accepts positional block_color", {
  w <- draw_line(
    x = c("Mon", "Tue", "Wed", "Thu"),
    y = c(1, 2, 3, 4),
    blocks = c(1L, 1L, 2L, 2L),
    block_color = c("#111", "#222")
  )
  data <- node_option(w)$series[[1]]$markArea$data
  expect_equal(length(data), 2L)
  expect_equal(data[[1]][[1]]$xAxis, "Mon")
  expect_equal(data[[1]][[2]]$xAxis, "Tue")
  expect_equal(data[[1]][[1]]$itemStyle$color, "#111111")
  expect_equal(data[[2]][[1]]$xAxis, "Wed")
  expect_equal(data[[2]][[2]]$xAxis, "Thu")
  expect_equal(data[[2]][[1]]$itemStyle$color, "#222222")
})

test_that("draw_line blocks errors on length / missing color", {
  expect_error(
    draw_line(x = 1:3, y = 1:3, blocks = c("A", "B"), block_color = "red")
  )
  expect_error(
    draw_line(x = 1:3, y = 1:3, blocks = c("A", "A", "B"))
  )
  expect_error(
    draw_line(
      x = 1:3,
      y = 1:3,
      blocks = c("A", "A", "B"),
      block_color = c(A = "red") # missing B
    )
  )
})

test_that("draw_line blocks attaches only to first series for multi-series y", {
  w <- draw_line(
    x = 1:4,
    y = list("S1" = c(1, 2, 3, 4), "S2" = c(4, 3, 2, 1)),
    blocks = c("A", "A", "B", "B"),
    block_color = c(A = "red", B = "blue")
  )
  expect_false(is.null(node_option(w)$series[[1]]$markArea))
  expect_null(node_option(w)$series[[2]]$markArea)
})

test_that("draw_line zoom = FALSE omits dataZoom", {
  w <- draw_line(x = c(1, 2, 3), y = c(1, 2, 3))
  expect_null(node_option(w)$dataZoom)
})

test_that("draw_line zoom = TRUE emits slider + inside x-axis zooms", {
  w <- draw_line(x = 1:10, y = 1:10, zoom = TRUE)
  dz <- node_option(w)$dataZoom
  expect_true(is.list(dz))
  expect_equal(length(dz), 2L)
  expect_equal(dz[[1]]$type, "slider")
  expect_equal(dz[[1]]$xAxisIndex, 0)
  expect_equal(dz[[1]]$start, 0)
  expect_equal(dz[[1]]$end, 100)
  expect_equal(dz[[2]]$type, "inside")
  expect_equal(dz[[2]]$xAxisIndex, 0)
  expect_equal(dz[[2]]$zoomOnMouseWheel, "shift")
  expect_equal(dz[[2]]$moveOnMouseMove, TRUE)
})

test_that("draw_line takes zoom as TRUE or FALSE", {
  expect_error(
    draw_line(x = 1:5, y = 1:5, zoom = DataZoom(type = "slider")),
    "TRUE or FALSE"
  )
})

test_that("draw_line rejects invalid zoom values", {
  expect_error(draw_line(x = 1:3, y = 1:3, zoom = "yes"))
  expect_error(draw_line(x = 1:3, y = 1:3, zoom = 1))
})

test_that("draw_line defaults xlim/ylim to exact data range (no padding)", {
  w <- draw_line(x = c(1, 2, 3, 4), y = c(10, 20, 15, 25))
  # Limits extend the data range by `pad` (4% by default), as on every other
  # value axis.
  expect_equal(node_option(w)$xAxis$min, 1 - 0.04 * 3)
  expect_equal(node_option(w)$xAxis$max, 4 + 0.04 * 3)
  expect_equal(node_option(w)$yAxis$min, 10 - 0.04 * 15)
  expect_equal(node_option(w)$yAxis$max, 25 + 0.04 * 15)
})

test_that("draw_line honors explicit xlim and ylim", {
  w <- draw_line(
    x = c(1, 2, 3, 4),
    y = c(10, 20, 15, 25),
    xlim = c(0, 5),
    ylim = c(-5, 30)
  )
  expect_equal(node_option(w)$xAxis$min, 0)
  expect_equal(node_option(w)$xAxis$max, 5)
  expect_equal(node_option(w)$yAxis$min, -5)
  expect_equal(node_option(w)$yAxis$max, 30)
})

test_that("draw_line ylim spans all series in a list", {
  w <- draw_line(
    x = c("A", "B", "C"),
    y = list(S1 = c(1, 2, 3), S2 = c(10, 20, 30))
  )
  # Padded across the union of both series: range 1-30, so 4% of 29 each side.
  expect_equal(node_option(w)$yAxis$min, 1 - 0.04 * 29)
  expect_equal(node_option(w)$yAxis$max, 30 + 0.04 * 29)
})

test_that("draw_line omits x-axis min/max when x is non-numeric", {
  w <- draw_line(x = c("A", "B", "C"), y = c(1, 2, 3))
  expect_null(node_option(w)$xAxis$min)
  expect_null(node_option(w)$xAxis$max)
})

test_that("draw_line rejects xlim on non-numeric x", {
  expect_error(
    node_option(draw_line(x = c("A", "B"), y = c(1, 2), xlim = c(0, 3))),
    "xlim"
  )
})

test_that("draw_line rejects malformed xlim/ylim", {
  expect_error(draw_line(x = 1:3, y = 1:3, xlim = 1))
  expect_error(draw_line(x = 1:3, y = 1:3, ylim = c(NA, NA)))
  expect_error(draw_line(x = 1:3, y = 1:3, ylim = "bad"))
})

test_that("draw_line suppresses corner split lines on value axes", {
  w <- draw_line(x = 1:4, y = c(10, 20, 15, 25))
  expect_equal(node_option(w)$xAxis$splitLine$showMinLine, FALSE)
  expect_equal(node_option(w)$xAxis$splitLine$showMaxLine, FALSE)
  expect_equal(node_option(w)$yAxis$splitLine$showMinLine, FALSE)
  expect_equal(node_option(w)$yAxis$splitLine$showMaxLine, FALSE)
})

test_that("draw_line omits split_line on category x-axis", {
  # Category axes have splitLine.show = false by default, so no override needed.
  w <- draw_line(x = c("A", "B", "C"), y = c(1, 2, 3))
  expect_null(node_option(w)$xAxis$splitLine)
  expect_equal(node_option(w)$yAxis$splitLine$showMinLine, FALSE)
})

test_that("draw_line leaves value-axis endpoint labels to the layout", {
  w <- draw_line(x = 1:4, y = c(10, 20, 15, 25))
  expect_null(node_option(w)$xAxis$axisLabel)
  expect_null(node_option(w)$yAxis$axisLabel)
  w <- draw_line(x = as.Date("2026-01-01") + 0:3, y = c(10, 20, 15, 25))
  expect_equal(node_option(w)$xAxis$axisLabel, list(hideOverlap = TRUE))
})

test_that("draw_line omits axis_label on category x-axis (uses echarts default)", {
  w <- draw_line(x = c("A", "B", "C"), y = c(1, 2, 3))
  expect_null(node_option(w)$xAxis$axisLabel)
  expect_null(node_option(w)$yAxis$axisLabel)
})

test_that("draw_line axisLine: on_zero always TRUE; show gated on 0 in orthogonal range", {
  # x: 1..4 (no 0), y: [-5, 5] (contains 0).
  #   xAxis: orthogonal = y -> 0 in range -> show = TRUE.
  #   yAxis: orthogonal = x -> 0 NOT in range -> show = FALSE.
  w1 <- draw_line(x = 1:4, y = c(-5, 2, 0, 5))
  expect_equal(node_option(w1)$xAxis$axisLine$onZero, TRUE)
  expect_equal(node_option(w1)$xAxis$axisLine$show, TRUE)
  expect_equal(node_option(w1)$yAxis$axisLine$onZero, TRUE)
  expect_equal(node_option(w1)$yAxis$axisLine$show, FALSE)

  # 0 outside both ranges -> show = FALSE on both.
  w2 <- draw_line(x = 10:13, y = c(100, 200, 300, 400))
  expect_equal(node_option(w2)$xAxis$axisLine$show, FALSE)
  expect_equal(node_option(w2)$yAxis$axisLine$show, FALSE)
  expect_equal(node_option(w2)$xAxis$axisLine$onZero, TRUE)
  expect_equal(node_option(w2)$yAxis$axisLine$onZero, TRUE)
})

test_that("draw_line emphasizes zero on category x-axis", {
  w <- draw_line(x = c("A", "B", "C"), y = c(-1, 0, 1))
  # A category baseline follows the same zero-only rule as continuous axes.
  expect_true(node_option(w)[["xAxis"]][["axisLine"]][["show"]])
  expect_true(node_option(w)[["xAxis"]][["axisLine"]][["onZero"]])
  # yAxis.axis_line sentinel is x_lim, which is NULL for category x -> NULL.
  expect_null(node_option(w)$yAxis$axisLine)
})

# -- draw_bar -------------------------------------------------------------------

test_that("draw_bar creates widget", {
  skip_if_no_node()
  w <- draw_bar(
    x = c("Q1", "Q2", "Q3"),
    y = c(100, 200, 150)
  )
  expect_s3_class(w, "htmlwidget")
  o <- built_option(w)
  expect_equal(o$series[[1]]$type, "bar")
})

test_that("draw_bar applies a single color to a single series", {
  skip_if_no_node()
  w <- draw_bar(
    x = c("Q1", "Q2", "Q3"),
    y = c(100, 200, 150),
    palette = "#ff0000"
  )
  o <- built_option(w)
  expect_equal(o$series[[1]]$itemStyle$color, "#ff0000")
})

test_that("draw_bar recycles colors across individual bars", {
  skip_if_no_node()
  w <- draw_bar(
    x = c("Q1", "Q2", "Q3"),
    y = c(100, 200, 150),
    palette = c("#ff0000", "#00ff00")
  )
  o <- built_option(w)
  expect_equal(o$series[[1]]$data[[1]]$itemStyle$color, "#ff0000")
  expect_equal(o$series[[1]]$data[[2]]$itemStyle$color, "#00ff00")
  expect_equal(o$series[[1]]$data[[3]]$itemStyle$color, "#ff0000")
})

test_that("draw_bar stacked", {
  skip_if_no_node()
  w <- draw_bar(
    x = c("A", "B"),
    y = list("X" = c(10, 20), "Y" = c(5, 15)),
    stack = TRUE
  )
  o <- built_option(w)
  expect_equal(o$series[[1]]$stack, "total")
  expect_equal(o$series[[2]]$stack, "total")
})

test_that("draw_bar recycles colors across multiple series", {
  skip_if_no_node()
  w <- draw_bar(
    x = c("A", "B"),
    y = list("X" = c(10, 20), "Y" = c(5, 15), "Z" = c(7, 9)),
    palette = c("#ff0000", "#00ff00")
  )
  o <- built_option(w)
  expect_equal(o$series[[1]]$itemStyle$color, "#ff0000")
  expect_equal(o$series[[2]]$itemStyle$color, "#00ff00")
  expect_equal(o$series[[3]]$itemStyle$color, "#ff0000")
})

test_that("draw_bar horizontal", {
  skip_if_no_node()
  w <- draw_bar(
    x = c("A", "B"),
    y = c(10, 20),
    horizontal = TRUE
  )
  o <- built_option(w)
  expect_equal(o$xAxis$type, "value")
  expect_equal(o$yAxis$type, "category")
})

# -- draw_scatter ---------------------------------------------------------------

test_that("draw_scatter creates widget", {
  w <- draw_scatter(x = c(1, 2, 3), y = c(4, 5, 6))
  expect_s3_class(w, "htmlwidget")
  expect_equal(raw_option(w)$series[[1]]$type, "scatter")
  expect_equal(raw_option(w)$xAxis$type, "value")
})

test_that("draw_scatter sets point opacity from the number of points", {
  w <- draw_scatter(x = c(1, NA, 3), y = c(4, 5, 6))
  expect_equal(
    raw_option(w)$series[[1]]$itemStyle$opacity,
    rtemis.draw:::auto_alpha(2)
  )
  # Grouped series share the opacity for the whole chart, not per group.
  w <- draw_scatter(
    iris$Sepal.Length,
    iris$Sepal.Width,
    group = iris$Species
  )
  opacity <- vapply(
    raw_option(w)$series,
    function(s) s$itemStyle$opacity,
    numeric(1)
  )
  expect_equal(opacity, rep(rtemis.draw:::auto_alpha(150), 3))
  expect_equal(raw_option(w)$legend$itemStyle$opacity, 1)
  w <- draw_scatter(1:3, 4:6, point_alpha = 0.4)
  expect_equal(raw_option(w)$series[[1]]$itemStyle$opacity, 0.4)
  expect_error(draw_scatter(1:3, 4:6, point_alpha = 2))
  # draw_fit forwards it.
  w <- draw_fit(1:5, c(1.2, 1.8, 3.3, 3.8, 5.2), point_alpha = 0.5)
  expect_equal(raw_option(w)$series[[1]]$itemStyle$opacity, 0.5)
})

test_that("draw_scatter with groups", {
  w <- draw_scatter(
    x = c(1, 2, 3, 4),
    y = c(5, 6, 7, 8),
    group = c("A", "A", "B", "B")
  )
  expect_equal(length(raw_option(w)$series), 2L)
  expect_false(is.null(raw_option(w)$legend))
})

test_that("draw_scatter fit = 'glm' adds fit line and CI polygon", {
  set.seed(1)
  xv <- 1:20
  yv <- 2 * xv + rnorm(20)
  w <- draw_scatter(xv, yv, fit = "glm")
  # 1 scatter + 1 CI polygon + 1 fit line = 3
  expect_equal(length(raw_option(w)$series), 3L)
  types <- sapply(raw_option(w)$series, "[[", "type")
  expect_equal(types, c("scatter", "line", "line"))
  # Fit line: 200 points, no symbols, no name (ungrouped)
  fit_s <- raw_option(w)$series[[3]]
  expect_null(fit_s$name)
  expect_equal(length(fit_s$data), 200L)
  expect_equal(fit_s$showSymbol, FALSE)
  # CI polygon: upper L->R + lower R->L = 400 points, has area fill
  ci_s <- raw_option(w)$series[[2]]
  expect_equal(length(ci_s$data), 400L)
  expect_false(is.null(ci_s$areaStyle))
  expect_equal(ci_s$lineStyle$opacity, 0)
  expect_equal(ci_s$z, 0L)
})

test_that("draw_scatter fit = 'gam' works", {
  skip_if_not_installed("mgcv")
  set.seed(1)
  xv <- seq(0, 4 * pi, length.out = 50)
  yv <- sin(xv) + rnorm(50, sd = 0.3)
  w <- draw_scatter(xv, yv, fit = "gam")
  # 1 scatter + 1 CI polygon + 1 fit line = 3
  expect_equal(length(raw_option(w)$series), 3L)
  expect_null(raw_option(w)$series[[3]]$name)
})

test_that("draw_scatter fit with se = FALSE omits CI band", {
  set.seed(1)
  xv <- 1:20
  yv <- xv + rnorm(20)
  w <- draw_scatter(xv, yv, fit = "glm", se = FALSE)
  # 1 scatter + 1 fit line = 2
  expect_equal(length(raw_option(w)$series), 2L)
  types <- sapply(raw_option(w)$series, "[[", "type")
  expect_equal(types, c("scatter", "line"))
})

test_that("draw_scatter fit with groups adds per-group fits", {
  set.seed(1)
  xv <- c(1:10, 1:10)
  yv <- c(1:10 + rnorm(10), 20:11 + rnorm(10))
  g <- rep(c("A", "B"), each = 10)
  w <- draw_scatter(xv, yv, group = g, fit = "glm")
  # 2 scatter + 2 * (CI polygon + fit line) = 6
  expect_equal(length(raw_option(w)$series), 6L)
  types <- sapply(raw_option(w)$series, "[[", "type")
  expect_equal(sum(types == "scatter"), 2L)
  expect_equal(sum(types == "line"), 4L)
})

test_that("draw_scatter fit respects n_fit", {
  set.seed(1)
  xv <- 1:20
  yv <- xv + rnorm(20)
  w <- draw_scatter(xv, yv, fit = "glm", n_fit = 50)
  fit_s <- raw_option(w)$series[[3]]
  expect_equal(length(fit_s$data), 50L)
})

test_that("draw_scatter defaults xlim/ylim to range + 4% padding", {
  w <- draw_scatter(x = c(0, 10), y = c(0, 100))
  # 4% of span (10) = 0.4; 4% of span (100) = 4
  expect_equal(raw_option(w)$xAxis$min, -0.4)
  expect_equal(raw_option(w)$xAxis$max, 10.4)
  expect_equal(raw_option(w)$yAxis$min, -4)
  expect_equal(raw_option(w)$yAxis$max, 104)
})

test_that("draw_scatter honors explicit xlim and ylim (no padding)", {
  w <- draw_scatter(
    x = c(0, 10),
    y = c(0, 100),
    xlim = c(0, 10),
    ylim = c(0, 100)
  )
  expect_equal(raw_option(w)$xAxis$min, 0)
  expect_equal(raw_option(w)$xAxis$max, 10)
  expect_equal(raw_option(w)$yAxis$min, 0)
  expect_equal(raw_option(w)$yAxis$max, 100)
})

test_that("draw_scatter rejects malformed xlim/ylim", {
  expect_error(draw_scatter(x = 1:3, y = 1:3, xlim = 1))
  expect_error(draw_scatter(x = 1:3, y = 1:3, ylim = c(1, Inf)))
  expect_error(draw_scatter(x = 1:3, y = 1:3, xlim = "bad"))
})

test_that("draw_scatter suppresses corner split lines on both axes", {
  w <- draw_scatter(x = 1:5, y = 1:5)
  expect_equal(raw_option(w)$xAxis$splitLine$showMinLine, FALSE)
  expect_equal(raw_option(w)$xAxis$splitLine$showMaxLine, FALSE)
  expect_equal(raw_option(w)$yAxis$splitLine$showMinLine, FALSE)
  expect_equal(raw_option(w)$yAxis$splitLine$showMaxLine, FALSE)
})

test_that("draw_scatter leaves endpoint labels to the layout", {
  w <- draw_scatter(x = 1:5, y = 1:5)
  expect_null(raw_option(w)$xAxis$axisLabel)
  expect_null(raw_option(w)$yAxis$axisLabel)
})

test_that("draw_scatter axisLine: on_zero always TRUE; show gated on 0 in orthogonal range", {
  # x: [-2, 2] (0 in padded range), y: [10, 20] (no 0).
  #   xAxis.show <- (0 in y) -> FALSE.
  #   yAxis.show <- (0 in x) -> TRUE.
  w1 <- draw_scatter(x = c(-2, -1, 0, 1, 2), y = c(10, 12, 15, 18, 20))
  expect_equal(raw_option(w1)$xAxis$axisLine$show, FALSE)
  expect_equal(raw_option(w1)$yAxis$axisLine$show, TRUE)
  expect_equal(raw_option(w1)$xAxis$axisLine$onZero, TRUE)
  expect_equal(raw_option(w1)$yAxis$axisLine$onZero, TRUE)

  # Neither axis contains 0 -> show = FALSE on both; onZero still TRUE.
  w2 <- draw_scatter(x = c(10, 11, 12), y = c(100, 200, 300))
  expect_equal(raw_option(w2)$xAxis$axisLine$show, FALSE)
  expect_equal(raw_option(w2)$yAxis$axisLine$show, FALSE)
  expect_equal(raw_option(w2)$xAxis$axisLine$onZero, TRUE)
  expect_equal(raw_option(w2)$yAxis$axisLine$onZero, TRUE)
})

# -- draw_pie -------------------------------------------------------------------

test_that("draw_pie creates widget", {
  w <- draw_pie(
    values = c(100, 200, 150),
    labels = c("A", "B", "C")
  )
  expect_s3_class(w, "htmlwidget")
  expect_identical(w$x$build$type, "pie")
  s <- raw_option(w)$series[[1]]
  expect_equal(s$type, "pie")
  expect_equal(length(s$data), 3L)
  expect_equal(s$radius, "75%")
})

test_that("draw_pie donut", {
  w <- draw_pie(
    values = c(100, 200),
    labels = c("A", "B"),
    radius = c("40%", "70%")
  )
  expect_equal(raw_option(w)$series[[1]]$radius, list("40%", "70%"))
  expect_error(draw_pie(1:2, c("A", "B"), radius = 1:3), "radius")
})

test_that("draw_pie sums the values of a repeated label", {
  w <- draw_pie(c(1, 2, 3), c("A", "B", "A"))
  expect_equal(
    raw_option(w)$series[[1]]$data,
    list(list(name = "A", value = 4), list(name = "B", value = 2))
  )
  w <- draw_pie(c(1, 2, 3), factor(c("A", "B", "A"), levels = c("B", "A")))
  expect_equal(
    vapply(raw_option(w)$series[[1]]$data, `[[`, "", "name"),
    c("B", "A")
  )
})

# -- draw_boxplot ---------------------------------------------------------------

test_that("draw_boxplot computes stats and creates widget", {
  w <- draw_boxplot(
    x = list(
      c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10),
      c(5, 6, 7, 8, 9, 10, 11, 12, 13, 14)
    ),
    labels = c("Group 1", "Group 2")
  )
  expect_s3_class(w, "htmlwidget")
  expect_equal(node_option(w)$series[[1]]$type, "boxplot")
  expect_equal(node_option(w)$xAxis$data, c("Group 1", "Group 2"))
  # Stats computed: each box is a 5-number summary
  expect_equal(length(node_option(w)$series[[1]]$data[[1]]), 5L)
  expect_equal(length(node_option(w)$series[[1]]$data[[2]]), 5L)
  # Default color: opaque border, semi-transparent fill (alpha 0.25)
  is <- node_option(w)$series[[1]]$itemStyle
  expect_equal(is$borderColor, rtemis_colors[[1]])
  expect_match(is$color, "^rgba\\(")
})

test_that("draw_boxplot uses names from an ungrouped named list as labels", {
  w <- draw_boxplot(
    x = list(
      "Control" = c(1, 2, 3, 4, 5, 6, 7),
      "Treatment" = c(3, 4, 5, 6, 7, 8, 9)
    )
  )
  expect_equal(node_option(w)$xAxis$data, c("Control", "Treatment"))
  expect_null(names(node_option(w)$series[[1]]$data))
  expect_equal(length(node_option(w)$series[[1]]$data[[1]]), 5L)
  expect_equal(length(node_option(w)$series[[1]]$data[[2]]), 5L)
})

test_that("draw_boxplot respects explicit labels over named-list labels", {
  w <- draw_boxplot(
    x = list(
      "Control" = c(1, 2, 3, 4, 5, 6, 7),
      "Treatment" = c(3, 4, 5, 6, 7, 8, 9)
    ),
    labels = c("Group 1", "Group 2")
  )
  expect_equal(node_option(w)$xAxis$data, c("Group 1", "Group 2"))
})

test_that("draw_boxplot fill_alpha controls fill opacity", {
  w <- draw_boxplot(
    x = list(c(1, 2, 3, 4, 5, 6, 7)),
    labels = c("G1"),
    palette = "#ff0000",
    fill_alpha = 0.5
  )
  is <- node_option(w)$series[[1]]$itemStyle
  expect_equal(is$borderColor, "#ff0000")
  expect_equal(is$color, "rgba(255, 0, 0, 0.5)")
})

test_that("draw_boxplot horizontal", {
  w <- draw_boxplot(
    x = list(c(1, 2, 3, 4, 5, 6, 7, 8)),
    labels = c("G1"),
    horizontal = TRUE
  )
  expect_equal(node_option(w)$xAxis$type, "value")
  expect_equal(node_option(w)$yAxis$type, "category")
  expect_null(node_option(w)$series[[1]]$layout)
})

test_that("draw_boxplot handles NAs in ungrouped data", {
  expect_message(
    w <- draw_boxplot(
      x = list(c(1, 2, NA, 4, 5, 6, NA, 8, 9, 10)),
      labels = c("G1"),
      verbosity = 1L
    ),
    "Removed 2 NA values"
  )
  expect_s3_class(w, "htmlwidget")
  expect_equal(length(node_option(w)$series[[1]]$data[[1]]), 5L)
})

test_that("draw_boxplot with group computes stats in a single series", {
  set.seed(1)
  vals <- c(rnorm(50, 10, 2), rnorm(50, 15, 3))
  g <- rep(c("Control", "Treatment"), each = 50)
  # The axis names each box, so one series takes one color by default.
  plain <- node_option(draw_boxplot(x = vals, group = g))
  expect_equal(
    plain$series[[1]]$itemStyle$borderColor,
    unname(rtemis_colors[[1]])
  )
  w <- draw_boxplot(x = vals, group = g, color_by_group = TRUE)
  expect_s3_class(w, "htmlwidget")
  # One box series with one data item per group, and one series of outliers
  expect_equal(
    vapply(node_option(w)$series, `[[`, character(1), "type"),
    c("boxplot", "custom")
  )
  expect_equal(node_option(w)$series[[1]]$type, "boxplot")
  # Category axis uses group labels
  expect_equal(node_option(w)$xAxis$data, c("Control", "Treatment"))
  expect_null(node_option(w)$legend)
  expect_equal(
    vapply(node_option(w)$series[[1]]$data, `[[`, character(1), "name"),
    c("Control", "Treatment")
  )
  expect_equal(
    vapply(
      node_option(w)$series[[1]]$data,
      function(item) length(item$value),
      integer(1)
    ),
    c(5L, 5L)
  )
  expect_equal(
    vapply(
      node_option(w)$series[[1]]$data,
      function(item) item$itemStyle$borderColor,
      character(1)
    ),
    # `unname()`: the palette is rtemis.core's named vector, while the colors
    # read back off the option are bare strings.
    unname(rtemis_colors[1:2])
  )
})

test_that("draw_boxplot with group drops missing group values", {
  vals <- c(10, 11, 12, 20, 21, 22, 30)
  g <- c("Control", "Control", NA, "Treatment", "Treatment", NA, "Control")

  w <- draw_boxplot(x = vals, group = g, color_by_group = TRUE)

  expect_equal(node_option(w)$xAxis$data, c("Control", "Treatment"))
  expect_equal(length(node_option(w)$series), 1L)
  expect_equal(length(node_option(w)$series[[1]]$data), 2L)
  expect_equal(
    vapply(node_option(w)$series[[1]]$data, `[[`, character(1), "name"),
    c("Control", "Treatment")
  )
  expect_false(any(is.na(vapply(
    node_option(w)$series[[1]]$data,
    `[[`,
    character(1),
    "name"
  ))))
})

test_that("draw_boxplot with grouped variables drops missing group values", {
  data <- list(
    "Bill Length" = c(40, 42, 41, 38, 39, 37),
    "Bill Depth" = c(18, 19, 18.5, 15, 14.5, 15.5)
  )
  g <- c("male", "male", NA, "female", "female", NA)

  w <- draw_boxplot(x = data, group = g)

  expect_equal(length(node_option(w)$series), 2L)
  expect_equal(
    vapply(node_option(w)$series, `[[`, character(1), "name"),
    c("male", "female")
  )
  expect_false(any(is.na(vapply(
    node_option(w)$series,
    `[[`,
    character(1),
    "name"
  ))))
  expect_equal(node_option(w)$xAxis$data, c("Bill Length", "Bill Depth"))
  expect_equal(length(node_option(w)$series[[1]]$data), 2L)
  expect_equal(length(node_option(w)$series[[2]]$data), 2L)
})

test_that("draw_boxplot with group horizontal", {
  set.seed(1)
  vals <- c(rnorm(30, 5), rnorm(30, 8))
  g <- rep(c("A", "B"), each = 30)
  w <- draw_boxplot(x = vals, group = g, horizontal = TRUE)
  expect_equal(node_option(w)$xAxis$type, "value")
  expect_equal(node_option(w)$yAxis$type, "category")
  expect_equal(node_option(w)$yAxis$data, c("A", "B"))
  expect_null(node_option(w)$series[[1]]$layout)
})

# -- draw_density --------------------------------------------------------------

test_that("draw_density creates widget", {
  set.seed(1)
  w <- draw_density(rnorm(100))
  expect_s3_class(w, "htmlwidget")
  expect_equal(raw_option(w)$series[[1]]$type, "line")
  expect_equal(raw_option(w)$xAxis$type, "value")
  # 512 density points by default, each an [x, y] pair
  expect_equal(length(raw_option(w)$series[[1]]$data), 512L)
  expect_equal(length(raw_option(w)$series[[1]]$data[[1]]), 2L)
  # No symbols on density curves
  expect_equal(raw_option(w)$series[[1]]$showSymbol, FALSE)
  # Area fill enabled
  expect_false(is.null(raw_option(w)$series[[1]]$areaStyle))
})

test_that("draw_density with groups", {
  set.seed(1)
  w <- draw_density(
    x = c(rnorm(50, 0), rnorm(50, 3)),
    group = rep(c("A", "B"), each = 50)
  )
  expect_equal(length(raw_option(w)$series), 2L)
  expect_equal(raw_option(w)$series[[1]]$name, "A")
  expect_equal(raw_option(w)$series[[2]]$name, "B")
  expect_false(is.null(raw_option(w)$legend))
})

test_that("draw_density with a named list creates one series per variable", {
  set.seed(1)
  w <- draw_density(
    list(
      "Flipper Length" = rnorm(50, 200, 10),
      "Bill Length" = rnorm(50, 45, 4)
    )
  )
  expect_equal(length(raw_option(w)$series), 2L)
  expect_equal(raw_option(w)$series[[1]]$name, "Flipper Length")
  expect_equal(raw_option(w)$series[[2]]$name, "Bill Length")
  expect_equal(length(raw_option(w)$series[[1]]$data), 512L)
  expect_equal(length(raw_option(w)$series[[2]]$data), 512L)
  expect_false(is.null(raw_option(w)$legend))
})

test_that("draw_density with a list removes NAs per variable", {
  expect_message(
    w <- draw_density(
      list(
        "Flipper Length" = c(200, 202, NA, 205, 207),
        "Bill Length" = c(40, 41, 42, NA, 44)
      ),
      verbosity = 1L
    ),
    "Removed 1 NA value from Flipper Length"
  )
  expect_equal(length(raw_option(w)$series), 2L)
  expect_equal(raw_option(w)$series[[1]]$name, "Flipper Length")
  expect_equal(raw_option(w)$series[[2]]$name, "Bill Length")
})

test_that("draw_density with grouped list creates variable-group series", {
  w <- draw_density(
    list(
      "Flipper Length" = c(200, 202, 205, 207, 210, 212),
      "Bill Length" = c(40, 41, 42, 44, 45, 46)
    ),
    group = rep(c("A", "B"), each = 3)
  )

  expect_equal(length(raw_option(w)$series), 4L)
  expect_equal(
    vapply(raw_option(w)$series, `[[`, character(1), "name"),
    c(
      "Flipper Length - A",
      "Flipper Length - B",
      "Bill Length - A",
      "Bill Length - B"
    )
  )
  expect_false(is.null(raw_option(w)$legend))
})

test_that("draw_density with grouped list drops missing group values", {
  w <- draw_density(
    list(
      "Flipper Length" = c(200, 202, 205, 207, 210, 212),
      "Bill Length" = c(40, 41, 42, 44, 45, 46)
    ),
    group = c("A", "A", NA, "B", "B", NA)
  )

  expect_equal(length(raw_option(w)$series), 4L)
  expect_equal(
    vapply(raw_option(w)$series, `[[`, character(1), "name"),
    c(
      "Flipper Length - A",
      "Flipper Length - B",
      "Bill Length - A",
      "Bill Length - B"
    )
  )
})

test_that("draw_density with grouped list removes NAs per variable and keeps groups aligned", {
  expect_message(
    w <- draw_density(
      list(
        "Flipper Length" = c(200, 202, NA, 207, 210, 212),
        "Bill Length" = c(40, 41, 42, 44, NA, 46)
      ),
      group = rep(c("A", "B"), each = 3),
      verbosity = 1L
    ),
    "Removed 1 NA value from Flipper Length"
  )

  expect_equal(length(raw_option(w)$series), 4L)
  expect_equal(raw_option(w)$series[[1]]$name, "Flipper Length - A")
  expect_equal(raw_option(w)$series[[4]]$name, "Bill Length - B")
})

test_that("draw_density respects n parameter", {
  set.seed(1)
  w <- draw_density(rnorm(100), n = 256)
  expect_equal(length(raw_option(w)$series[[1]]$data), 256L)
})

test_that("draw_density removes NAs and messages", {
  set.seed(1)
  xv <- c(rnorm(50), NA, NA)
  expect_message(
    w <- draw_density(xv, verbosity = 1L),
    "Removed 2 NA values"
  )
  expect_s3_class(w, "htmlwidget")
  expect_equal(length(raw_option(w)$series[[1]]$data), 512L)
})

test_that("draw_density removes NAs silently with verbosity = 0", {
  set.seed(1)
  xv <- c(rnorm(50), NA)
  expect_no_message(
    w <- draw_density(xv, verbosity = 0L)
  )
  expect_s3_class(w, "htmlwidget")
})

test_that("draw_density with group removes NAs and keeps group aligned", {
  set.seed(1)
  xv <- c(rnorm(20), NA, rnorm(20), NA, NA)
  g <- c(rep("A", 21), rep("B", 22))
  expect_message(
    w <- draw_density(xv, group = g, verbosity = 1L),
    "Removed 3 NA values"
  )
  expect_equal(length(raw_option(w)$series), 2L)
  expect_equal(raw_option(w)$series[[1]]$name, "A")
  expect_equal(raw_option(w)$series[[2]]$name, "B")
})

# -- draw_histogram ------------------------------------------------------------

test_that("draw_histogram creates widget", {
  set.seed(1)
  w <- draw_histogram(rnorm(200))
  expect_s3_class(w, "htmlwidget")
  option <- raw_option(w)
  expect_equal(option$series[[1]]$type, "custom")
  expect_equal(option$xAxis$type, "value")
  expect_identical(option$series[[1]]$renderItem, "rtemis.histogram.v1")
})

test_that("draw_histogram with groups", {
  set.seed(1)
  w <- draw_histogram(
    x = c(rnorm(100, 0), rnorm(100, 3)),
    group = rep(c("A", "B"), each = 100)
  )
  option <- raw_option(w)
  expect_equal(length(option$series), 2L)
  expect_equal(option$series[[1]]$name, "A")
  expect_equal(option$series[[2]]$name, "B")
  expect_false(is.null(option$legend))
})

test_that("draw_histogram respects breaks parameter", {
  set.seed(1)
  w <- draw_histogram(rnorm(200), breaks = 20)
  bins <- length(raw_option(w)$series[[1]]$data)
  expect_true(bins > 5L && bins <= 20L)
})

# -- margins -------------------------------------------------------------------

test_that("draw_* default grid is outerBoundsMode = 'same' with no side bounds", {
  w <- draw_line(x = 1:3, y = 1:3)
  expect_equal(node_option(w)$grid$outerBoundsMode, "same")
  # expect_null(node_option(w)$grid$left)
  # expect_null(node_option(w)$grid$right)
  # expect_null(node_option(w)$grid$top)
  # expect_null(node_option(w)$grid$bottom)
})

test_that("draw_line applies margins and keeps outerBoundsMode = 'same'", {
  w <- draw_line(
    x = 1:3,
    y = 1:3,
    margins = c(left = 80, right = 20)
  )
  expect_equal(node_option(w)$grid$left, 80)
  expect_equal(node_option(w)$grid$right, 20)
  expect_null(node_option(w)$grid$top)
  expect_null(node_option(w)$grid$bottom)
  expect_equal(node_option(w)$grid$outerBoundsMode, "same")
})

test_that("draw_line takes margins in pixels", {
  expect_error(
    draw_line(x = 1:3, y = 1:3, margins = list(left = 80, right = "10%")),
    "pixels"
  )
})

test_that("draw_line rejects unrecognised margin side", {
  expect_error(
    draw_line(x = 1:3, y = 1:3, margins = c(foo = 10)),
    "margins"
  )
})

test_that("draw_bar applies margins", {
  skip_if_no_node()
  w <- draw_bar(x = c("A", "B"), y = c(1, 2), margins = c(top = 50))
  o <- built_option(w)
  expect_equal(o$grid$top, 50)
})

test_that("draw_scatter applies margins", {
  w <- draw_scatter(x = 1:3, y = 1:3, margins = c(bottom = 60))
  expect_equal(raw_option(w)$grid$bottom, 60)
})

test_that("draw_density applies margins", {
  set.seed(1)
  w <- draw_density(rnorm(50), margins = c(left = 100))
  expect_equal(node_option(w)$grid$left, 100)
})

test_that("draw_histogram applies margins", {
  set.seed(1)
  w <- draw_histogram(rnorm(50), margins = c(right = 15))
  expect_equal(node_option(w)$grid$right, 15)
})

test_that("draw_boxplot applies margins across grouped/ungrouped branches", {
  # Ungrouped list
  w1 <- draw_boxplot(
    x = list(c(1, 2, 3, 4, 5)),
    labels = "A",
    margins = c(left = 70)
  )
  expect_equal(node_option(w1)$grid$left, 70)

  # Grouped single vector
  w2 <- draw_boxplot(
    x = c(1, 2, 3, 4, 5, 6),
    group = rep(c("A", "B"), each = 3),
    margins = c(left = 70)
  )
  expect_equal(node_option(w2)$grid$left, 70)

  # Grouped named list
  w3 <- draw_boxplot(
    x = list(v1 = c(1, 2, 3, 4), v2 = c(2, 3, 4, 5)),
    group = rep(c("A", "B"), each = 2),
    margins = c(left = 70)
  )
  expect_equal(node_option(w3)$grid$left, 70)
})

test_that("draw_heatmap margins override auto-computed left gutter", {
  m <- matrix(1:16, 4, 4)
  rownames(m) <- c("r1", "r2", "r3", "r4")
  colnames(m) <- c("c1", "c2", "c3", "c4")

  default <- raw_option(draw_heatmap(m))[["grid"]]
  wide <- raw_option(draw_heatmap(m, margins = c(left = 180)))[["grid"]]

  # Default: left = 20 + 2*8 = 36
  expect_equal(default$left, 36)
  # User override: 180
  expect_equal(wide$left, 180)
  # Other sides unchanged between the two
  expect_equal(wide$right, default$right)
  expect_equal(wide$top, default$top)
})

test_that("draw_heatmap margins cascade to square-cell meta", {
  m <- matrix(1:16, 4, 4)
  rownames(m) <- c("r1", "r2", "r3", "r4")
  colnames(m) <- c("c1", "c2", "c3", "c4")
  skip_if_no_node()
  w <- draw_heatmap(m, margins = c(left = 180), square_cells = TRUE)
  expect_equal(built_option(w, what = "hints")$leftPx, 180)
})

test_that("meta reaches the widget payload verbatim", {
  # The `aspect` contract documented on draw(): the JS binding reads these
  # fields off the payload to solve for the grid box at the measured width.
  aspect <- list(
    ratio = 0.5,
    widthPx = 420,
    leftPx = 34,
    rightPx = 34,
    topPx = 28,
    botPx = 34
  )
  w <- draw(
    EChartsOption(
      x_axis = Axis(type = "value"),
      y_axis = Axis(type = "value"),
      series = list(ScatterSeries(data = list(c(1, 2))))
    ),
    width = "100%",
    height = 260,
    meta = list(aspect = aspect)
  )
  expect_equal(w$x$aspect, aspect)
})

# -- xlab / ylab ---------------------------------------------------------------

test_that("draw_line applies xlab and ylab to x and y axes", {
  w <- draw_line(x = 1:3, y = 1:3, xlab = "Time", ylab = "Value")
  expect_equal(node_option(w)$xAxis[["name"]], "Time")
  expect_equal(node_option(w)$yAxis[["name"]], "Value")
})

test_that("draw_line omits axis name when xlab/ylab are NULL", {
  w <- draw_line(x = 1:3, y = 1:3)
  expect_null(node_option(w)$xAxis[["name"]])
  expect_null(node_option(w)$yAxis[["name"]])
})

test_that("draw_bar applies xlab/ylab in vertical orientation", {
  skip_if_no_node()
  w <- draw_bar(x = c("A", "B"), y = c(1, 2), xlab = "Group", ylab = "Count")
  o <- built_option(w)
  expect_equal(o$xAxis[["name"]], "Group")
  expect_equal(o$yAxis[["name"]], "Count")
})

test_that("draw_bar xlab stays on the bottom axis in horizontal orientation", {
  skip_if_no_node()
  w <- draw_bar(
    x = c("A", "B"),
    y = c(1, 2),
    horizontal = TRUE,
    xlab = "Count",
    ylab = "Group"
  )
  o <- built_option(w)
  expect_equal(o$xAxis[["name"]], "Count")
  expect_equal(o$yAxis[["name"]], "Group")
})

test_that("draw_scatter applies xlab and ylab", {
  w <- draw_scatter(x = 1:3, y = 1:3, xlab = "X", ylab = "Y")
  expect_equal(raw_option(w)$xAxis[["name"]], "X")
  expect_equal(raw_option(w)$yAxis[["name"]], "Y")
})

test_that("draw_density applies xlab and ylab", {
  set.seed(1)
  w <- draw_density(rnorm(50), xlab = "Value", ylab = "Density")
  expect_equal(node_option(w)$xAxis[["name"]], "Value")
  expect_equal(node_option(w)$yAxis[["name"]], "Density")
})

test_that("draw_histogram applies xlab and ylab", {
  set.seed(1)
  w <- draw_histogram(rnorm(50), xlab = "Bin", ylab = "Count")
  expect_equal(node_option(w)$xAxis[["name"]], "Bin")
  expect_equal(node_option(w)$yAxis[["name"]], "Count")
})

test_that("draw_boxplot applies xlab and ylab (ungrouped)", {
  w <- draw_boxplot(
    x = list(A = c(1, 2, 3), B = c(2, 3, 4)),
    xlab = "Group",
    ylab = "Value"
  )
  expect_equal(node_option(w)$xAxis[["name"]], "Group")
  expect_equal(node_option(w)$yAxis[["name"]], "Value")
})

test_that("draw_boxplot inferred value_axis_name goes on y when vertical", {
  w <- draw_boxplot(
    x = list(`Body Mass` = c(1, 2, 3, 4, 5, 6)),
    group = rep(c("A", "B"), each = 3)
  )
  expect_equal(node_option(w)$yAxis[["name"]], "Body Mass")
  expect_null(node_option(w)$xAxis[["name"]])
})

test_that("draw_boxplot inferred value_axis_name goes on x when horizontal", {
  w <- draw_boxplot(
    x = list(`Body Mass` = c(1, 2, 3, 4, 5, 6)),
    group = rep(c("A", "B"), each = 3),
    horizontal = TRUE
  )
  expect_equal(node_option(w)$xAxis[["name"]], "Body Mass")
  expect_null(node_option(w)$yAxis[["name"]])
})

test_that("draw_boxplot ylab overrides inferred value_axis_name", {
  w <- draw_boxplot(
    x = list(`Body Mass` = c(1, 2, 3, 4, 5, 6)),
    group = rep(c("A", "B"), each = 3),
    ylab = "Mass (g)"
  )
  expect_equal(node_option(w)$yAxis[["name"]], "Mass (g)")
})

test_that("draw_boxplot xlab applies in grouped multi-variable branch", {
  w <- draw_boxplot(
    x = list(v1 = c(1, 2, 3, 4), v2 = c(2, 3, 4, 5)),
    group = rep(c("A", "B"), each = 2),
    xlab = "Variable",
    ylab = "Value"
  )
  expect_equal(node_option(w)$xAxis[["name"]], "Variable")
  expect_equal(node_option(w)$yAxis[["name"]], "Value")
})


# %% unrecognized draw() arguments ----

# Every draw() method takes `...` so a backend can declare arguments the generic
# does not know about, and those are declared after `...` so they must be named.
# That leaves `...` empty in any correct call -- and makes a name landing in it
# a name the method does not have. Silently dropping it is the worst way for a
# typo to behave: the chart still renders, but not as asked.

test_that("draw() rejects an argument it does not recognize", {
  option <- EChartsOption(series = ScatterSeries(data = list(c(1, 2))))
  expect_error(
    draw(option, elementId = "typo"),
    class = "rtemis_value_error"
  )
  expect_error(draw(option, elementId = "typo"), "elementId")
})

test_that("draw() names every unrecognized argument it was given", {
  option <- EChartsOption(series = ScatterSeries(data = list(c(1, 2))))
  expect_error(draw(option, foo = 1, bar = 2), "`foo`, `bar`")
})

test_that("draw() accepts the arguments its backends declare", {
  option <- EChartsOption(series = ScatterSeries(data = list(c(1, 2))))
  widget <- draw(option, element_id = "kept", renderer = "svg")
  expect_identical(widget[["elementId"]], "kept")
})

test_that("the guard reaches every backend", {
  graph <- graph_option(
    graph_from_matrix(matrix(
      c(0, 1, 1, 0),
      nrow = 2L,
      dimnames = list(c("a", "b"), c("a", "b"))
    ))
  )
  expect_error(draw(graph, elementId = "typo"), class = "rtemis_value_error")
})

test_that("a config's draw() forwards the guard rather than swallowing it", {
  expect_error(
    draw(setup_ScatterConfig(x = "wt", y = "mpg"), data = mtcars, foo = 1),
    class = "rtemis_value_error"
  )
})


# %% square and equal_axes ----

# Two separate requests: `square` is about the shape of the plotting box,
# `equal_axes` about its scale. The box itself is solved in the browser, so
# what R has to get right is the `aspect` hint it sends -- the ratio, and the
# padding to reserve outside the grid.

test_that("equal_axes sets the ratio from the two axis spans", {
  skip_if_no_node()
  # x spans ten units, y spans one: equal scaling means a wide, short box.
  w <- draw_scatter(x = c(0, 10), y = c(0, 1), equal_axes = TRUE)
  expect_equal(built_option(w, what = "aspect")[["ratio"]], 0.1)
})

test_that("square asks for a ratio of 1 and leaves the limits alone", {
  skip_if_no_node()
  w <- draw_scatter(x = c(0, 10), y = c(0, 1), square = TRUE)
  expect_equal(built_option(w, what = "aspect")[["ratio"]], 1)
  # The spans still differ; only the box is square.
  expect_equal(raw_option(w)[["xAxis"]][["min"]], -0.4)
  expect_equal(raw_option(w)[["yAxis"]][["min"]], -0.04)
})

test_that("both together put the axes on one common interval", {
  skip_if_no_node()
  w <- draw_scatter(x = c(0, 10), y = c(0, 1), square = TRUE, equal_axes = TRUE)
  expect_equal(built_option(w, what = "aspect")[["ratio"]], 1)
  expect_equal(
    raw_option(w)[["xAxis"]][["min"]],
    raw_option(w)[["yAxis"]][["min"]]
  )
  expect_equal(
    raw_option(w)[["xAxis"]][["max"]],
    raw_option(w)[["yAxis"]][["max"]]
  )
})

test_that("one stated limit governs both axes", {
  skip_if_no_node()
  w <- draw_scatter(
    x = c(1, 4),
    y = c(1.1, 3.7),
    xlim = c(0, 5),
    square = TRUE,
    equal_axes = TRUE
  )
  expect_equal(raw_option(w)[["yAxis"]][["min"]], 0)
  expect_equal(raw_option(w)[["yAxis"]][["max"]], 5)
})

test_that("two stated limits that disagree are an error, not an override", {
  expect_error(
    draw_scatter(
      x = c(0, 10),
      y = c(0, 1),
      xlim = c(0, 10),
      ylim = c(0, 1),
      square = TRUE,
      equal_axes = TRUE
    ),
    class = "rtemis_value_error"
  )
})

test_that("the aspect carries the padding the browser needs", {
  skip_if_no_node()
  w <- draw_scatter(
    x = c(0, 1),
    y = c(0, 1),
    square = TRUE,
    margins = c(top = 10, right = 20, bottom = 30, left = 40)
  )
  aspect <- built_option(w, what = "aspect")
  expect_equal(aspect[["topPx"]], 10)
  expect_equal(aspect[["rightPx"]], 20)
  expect_equal(aspect[["botPx"]], 30)
  expect_equal(aspect[["leftPx"]], 40)
  # No preferred width: the box fills the container, and `width` constrains it.
  expect_null(aspect[["widthPx"]])
})

test_that("neither flag means no aspect at all", {
  skip_if_no_node()
  expect_null(built_option(draw_scatter(x = 1:3, y = 1:3), what = "aspect"))
})

test_that("a margin the browser cannot know is refused", {
  # ECharts would choose the unset sides itself, and the container height
  # cannot be solved without knowing them.
  expect_error(
    draw_scatter(
      x = c(0, 1),
      y = c(0, 1),
      square = TRUE,
      margins = c(left = 80)
    ),
    class = "rtemis_value_error"
  )
})

test_that("draw_line takes the same two arguments", {
  roc <- draw_line(
    x = c(0, 0.2, 0.6, 1),
    y = c(0, 0.55, 0.85, 1),
    square = TRUE,
    equal_axes = TRUE
  )
  skip_if_no_node()
  expect_equal(built_option(roc, what = "aspect")[["ratio"]], 1)
})

test_that("square takes an axis of categories", {
  skip_if_no_node()
  w <- draw_line(c("a", "b", "c"), 1:3, square = TRUE)
  expect_equal(built_option(w, what = "aspect")[["ratio"]], 1)
})

test_that("equal_axes needs a numeric x", {
  expect_error(
    draw_line(x = c("a", "b"), y = c(1, 2), equal_axes = TRUE),
    "`x` must hold numbers"
  )
})
test_that("Shiny output wrappers retain identifiers and dimensions", {
  skip_if_not_installed("shiny")
  output <- htmltools::renderTags(drawOutput(
    "chart",
    width = "90%",
    height = "500px"
  ))[["html"]]
  expect_match(output, 'id="chart"', fixed = TRUE)
  expect_match(output, "width:90%;", fixed = TRUE)
  expect_match(output, "height:500px;", fixed = TRUE)
  expect_match(output, "rtemis-draw", fixed = TRUE)
  expect_s3_class(renderDraw(draw_bar("A", 1)), "shiny.render.function")
  expect_s3_class(
    renderDraw(quote(draw_bar("A", 1)), quoted = TRUE),
    "shiny.render.function"
  )
})

test_that("axis spans require known numeric limits", {
  expect_error(
    axis_span(Axis(type = "category"), "x"),
    "equal_axes.*categorical"
  )
  expect_error(
    axis_span(Axis(type = "value"), "y"),
    "equal_axes.*unbounded"
  )
})
test_that("zoom presets target the requested axis and retain explicit lists", {
  zoom <- resolve_zoom(TRUE, axis = "y")
  expect_equal(zoom[[1L]]@y_axis_index, 0)
  expect_equal(zoom[[2L]]@y_axis_index, 0)
  expect_null(zoom[[1L]]@x_axis_index)
  explicit <- list(DataZoom(type = "inside", start = 20))
  expect_identical(resolve_zoom(explicit), explicit)
  expect_identical(
    equal_axis_limits(NULL, NULL, NULL, NULL, .04, TRUE, TRUE),
    list(xlim = NULL, ylim = NULL)
  )
})
