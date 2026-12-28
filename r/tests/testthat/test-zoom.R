# test-zoom.R
# ::rtemis.draw::
# 2026- EDG rtemis.org

# %% helpers ----
zoom_types <- function(option) {
  vapply(option[["dataZoom"]], function(z) z[["type"]], character(1))
}

inside_zooms <- function(option) {
  Filter(function(z) identical(z[["type"]], "inside"), option[["dataZoom"]])
}


# %% resolve_zoom ----
test_that("resolve_zoom returns NULL for FALSE and NULL", {
  expect_null(resolve_zoom(FALSE))
  expect_null(resolve_zoom(NULL))
})

test_that("resolve_zoom x and y presets pair a slider with a Shift+wheel inside zoom", {
  zoom <- resolve_zoom(TRUE, axis = "x")
  expect_identical(
    vapply(zoom, function(z) z@type, character(1)),
    c("slider", "inside")
  )
  expect_equal(zoom[[1L]]@x_axis_index, 0)
  expect_identical(zoom[[2L]]@zoom_on_mouse_wheel, "shift")
  expect_true(zoom[[2L]]@move_on_mouse_move)
  expect_null(zoom[[2L]]@filter_mode)
  zoom <- resolve_zoom(TRUE, axis = "y", filter_mode = "none")
  expect_equal(zoom[[1L]]@y_axis_index, 0)
  expect_null(zoom[[1L]]@x_axis_index)
  expect_identical(zoom[[2L]]@filter_mode, "none")
})

test_that("resolve_zoom xy preset gives one inside zoom per axis", {
  zoom <- resolve_zoom(TRUE, axis = "xy", filter_mode = "none")
  expect_length(zoom, 2L)
  expect_identical(
    vapply(zoom, function(z) z@type, character(1)),
    c("inside", "inside")
  )
  expect_equal(zoom[[1L]]@x_axis_index, 0)
  expect_equal(zoom[[2L]]@y_axis_index, 0)
  for (z in zoom) {
    expect_identical(z@zoom_on_mouse_wheel, "shift")
    expect_identical(z@filter_mode, "none")
  }
})

test_that("resolve_zoom wraps a DataZoom and rejects other input", {
  dz <- DataZoom(type = "inside")
  expect_identical(resolve_zoom(dz), list(dz))
  expect_error(resolve_zoom("yes"), class = "rtemis_type_error")
  expect_error(resolve_zoom(TRUE, axis = "z"))
})


# %% zoom_toolbox ----
test_that("zoom_toolbox carries box-zoom and reset, with filterMode only when set", {
  tb <- zoom_toolbox()
  expect_named(tb[["feature"]], c("dataZoom", "restore"))
  expect_null(tb[["feature"]][["dataZoom"]][["filterMode"]])
  expect_identical(
    zoom_toolbox("none")[["feature"]][["dataZoom"]][["filterMode"]],
    "none"
  )
})


# %% reserve_slider_room ----
test_that("reserve_slider_room grows the right margin for a vertical slider", {
  zoom <- resolve_zoom(TRUE, axis = "y")
  placed <- reserve_slider_room(zoom, Grid(right = 36), axis = "y")
  expect_equal(placed[["data_zoom"]][[1L]]@right, 43)
  expect_equal(placed[["data_zoom"]][[1L]]@width, 30)
  expect_equal(placed[["grid"]]@right, 81)
  expect_null(placed[["grid"]]@bottom)
})

test_that("reserve_slider_room leaves a percentage margin unchanged", {
  zoom <- resolve_zoom(TRUE, axis = "y")
  grid <- Grid(right = "10%")
  placed <- reserve_slider_room(zoom, grid, axis = "y")
  expect_identical(placed[["grid"]], grid)
  expect_null(placed[["data_zoom"]][[1L]]@right)
})


# %% zoom_layout ----
test_that("zoom_layout adds a toolbox for xy and leaves the grid unchanged", {
  grid <- Grid(bottom = 36)
  out <- zoom_layout(TRUE, axis = "xy", grid = grid)
  expect_identical(out[["grid"]], grid)
  expect_false(is.null(out[["toolbox"]][["feature"]][["dataZoom"]]))
  out <- zoom_layout(list(DataZoom(type = "inside")), axis = "xy", grid = grid)
  expect_null(out[["toolbox"]])
  expect_null(zoom_layout(FALSE)[["data_zoom"]])
})


# %% draw_scatter ----
test_that("draw_scatter zoom = TRUE adds inside zooms on both axes and a toolbox", {
  skip_if_no_node()
  opt <- built_option(
    draw_scatter(mtcars$wt, mtcars$mpg, zoom = TRUE),
    simplify = FALSE
  )
  expect_identical(zoom_types(opt), c("inside", "inside"))
  for (z in opt[["dataZoom"]]) {
    expect_identical(z[["zoomOnMouseWheel"]], "shift")
    expect_identical(z[["filterMode"]], "none")
  }
  expect_false(is.null(opt[["toolbox"]][["feature"]][["dataZoom"]]))
  opt <- built_option(draw_scatter(mtcars$wt, mtcars$mpg))
  expect_null(opt[["dataZoom"]])
  expect_null(opt[["toolbox"]])
})

test_that("ScatterConfig carries zoom to the option", {
  skip_if_no_node()
  cfg <- setup_ScatterConfig(x = "wt", y = "mpg", zoom = TRUE)
  expect_true(cfg@zoom)
  opt <- built_option(draw(cfg, data = mtcars), simplify = FALSE)
  expect_identical(zoom_types(opt), c("inside", "inside"))
  expect_false(setup_ScatterConfig()@zoom)
})


# %% draw_bar ----
test_that("draw_bar zoom targets the category axis in either orientation", {
  skip_if_no_node()
  opt <- built_option(draw_bar(c("A", "B", "C"), c(3, 7, 2), zoom = TRUE))
  expect_identical(zoom_types(opt), c("slider", "inside"))
  expect_equal(opt[["dataZoom"]][[1L]][["xAxisIndex"]], 0)
  expect_identical(opt[["dataZoom"]][[2L]][["zoomOnMouseWheel"]], "shift")
  opt <- built_option(draw_bar(
    c("A", "B", "C"),
    c(3, 7, 2),
    horizontal = TRUE,
    zoom = TRUE
  ))
  slider <- opt[["dataZoom"]][[1L]]
  expect_equal(slider[["yAxisIndex"]], 0)
  expect_null(slider[["xAxisIndex"]])
  expect_equal(slider[["right"]], DEFAULT_MARGINS[["right"]] + 7)
  expect_equal(opt[["grid"]][["right"]], DEFAULT_MARGINS[["right"]] + 45)
  expect_null(built_option(draw_bar(c("A", "B"), c(1, 2)))[["dataZoom"]])
  expect_error(
    draw_bar(c("A", "B"), c(1, 2), zoom = DataZoom()),
    "TRUE or FALSE"
  )
})

test_that("BarConfig carries zoom to the option", {
  skip_if_no_node()
  data <- data.frame(g = c("a", "b"), v = c(1, 2))
  cfg <- setup_BarConfig(x = "g", y = "v", zoom = TRUE)
  opt <- built_option(draw(cfg, data = data))
  expect_identical(zoom_types(opt), c("slider", "inside"))
})


# %% draw_histogram, draw_density ----
test_that("draw_histogram and draw_density zoom the x-axis without filtering", {
  for (opt in list(
    raw_option(draw_histogram(iris$Sepal.Length, zoom = TRUE)),
    raw_option(draw_density(iris$Sepal.Length, zoom = TRUE))
  )) {
    expect_identical(zoom_types(opt), c("slider", "inside"))
    expect_equal(opt[["dataZoom"]][[1L]][["xAxisIndex"]], 0)
    for (z in opt[["dataZoom"]]) {
      expect_identical(z[["filterMode"]], "none")
    }
    expect_identical(inside_zooms(opt)[[1L]][["zoomOnMouseWheel"]], "shift")
  }
  expect_null(raw_option(draw_density(iris$Sepal.Length))[["dataZoom"]])
})

test_that("ridge distributions zoom every row together without a slider", {
  opt <- raw_option(draw_density(
    split(iris$Sepal.Length, iris$Species),
    mode = "ridge",
    zoom = TRUE
  ))
  expect_identical(zoom_types(opt), "inside")
  expect_equal(unlist(opt[["dataZoom"]][[1L]][["xAxisIndex"]]), 0:2)
  expect_identical(opt[["dataZoom"]][[1L]][["zoomOnMouseWheel"]], "shift")
})

test_that("DensityConfig and HistogramConfig carry zoom to the option", {
  opt <- raw_option(draw(
    setup_DensityConfig(x = "mpg", zoom = TRUE),
    data = mtcars
  ))
  expect_identical(zoom_types(opt), c("slider", "inside"))
  opt <- raw_option(draw(
    setup_HistogramConfig(x = "mpg", zoom = TRUE),
    data = mtcars
  ))
  expect_identical(zoom_types(opt), c("slider", "inside"))
})


# %% Shift+wheel across existing presets ----
test_that("line, time series, and Gantt presets zoom on Shift+wheel", {
  opt <- node_option(draw_line(1:5, 1:5, zoom = TRUE))
  expect_identical(inside_zooms(opt)[[1L]][["zoomOnMouseWheel"]], "shift")
  tasks <- data.frame(
    label = c("a", "b"),
    start = c(0, 1),
    end = c(1, 3)
  )
  opt <- raw_option(draw_gantt(tasks))
  expect_identical(zoom_types(opt), c("inside", "inside"))
  for (z in opt[["dataZoom"]]) {
    expect_identical(z[["zoomOnMouseWheel"]], "shift")
    expect_identical(z[["filterMode"]], "none")
  }
  expect_identical(
    opt[["toolbox"]][["feature"]][["dataZoom"]][["filterMode"]],
    "none"
  )
})


# %% schemas ----
test_that("chart schemas publish zoom as a boolean", {
  for (cls in list(
    ScatterConfig,
    BarConfig,
    DensityConfig,
    HistogramConfig,
    BoxplotConfig,
    SignificanceConfig
  )) {
    s <- chart_schema(
      cls,
      id = "https://example.org/s.json",
      title = "t",
      description = "d"
    )
    expect_identical(s[["properties"]][["zoom"]][["type"]], "boolean")
  }
})


# %% equal scaling ----
test_that("zoom_toolbox(box_zoom = FALSE) keeps reset alone", {
  tb <- zoom_toolbox(box_zoom = FALSE)
  expect_named(tb[["feature"]], "restore")
})

test_that("equally scaled scatter plots omit box zoom", {
  skip_if_no_node()
  for (args in list(list(square = TRUE), list(equal_axes = TRUE))) {
    opt <- built_option(
      do.call(draw_scatter, c(list(mtcars$wt, mtcars$mpg, zoom = TRUE), args)),
      simplify = FALSE
    )
    expect_identical(zoom_types(opt), c("inside", "inside"))
    expect_named(opt[["toolbox"]][["feature"]], "restore")
  }
})


# %% draw_boxplot ----
test_that("draw_boxplot zoom targets the category axis in either orientation", {
  opt <- raw_option(draw_boxplot(iris[1:4], zoom = TRUE))
  expect_identical(zoom_types(opt), c("slider", "inside"))
  expect_equal(opt[["dataZoom"]][[1L]][["xAxisIndex"]], 0)
  opt <- raw_option(draw_boxplot(iris[1:4], horizontal = TRUE, zoom = TRUE))
  expect_equal(opt[["dataZoom"]][[1L]][["yAxisIndex"]], 0)
  expect_null(raw_option(draw_boxplot(iris[1:4]))[["dataZoom"]])
  cfg <- setup_BoxplotConfig(x = c("Sepal.Length", "Sepal.Width"), zoom = TRUE)
  opt <- raw_option(draw(cfg, data = iris))
  expect_identical(zoom_types(opt), c("slider", "inside"))
})


# %% draw_volcano, draw_manhattan ----
test_that("volcano plots zoom both axes and Manhattan plots the outcome axis", {
  set.seed(2026)
  estimates <- rnorm(40)
  pvals <- runif(40)
  opt <- raw_option(draw_volcano(estimates, pvals, zoom = TRUE))
  expect_identical(zoom_types(opt), c("inside", "inside"))
  for (z in opt[["dataZoom"]]) {
    expect_identical(z[["filterMode"]], "none")
  }
  expect_false(is.null(opt[["toolbox"]][["feature"]][["dataZoom"]]))
  opt <- raw_option(draw_manhattan(estimates, pvals, zoom = TRUE))
  expect_identical(zoom_types(opt), c("slider", "inside"))
  expect_equal(opt[["dataZoom"]][[1L]][["xAxisIndex"]], 0)
  expect_gt(opt[["grid"]][["bottom"]], 68)
  expect_null(raw_option(draw_volcano(estimates, pvals))[["dataZoom"]])
  expect_true(setup_SignificanceConfig(zoom = TRUE)@zoom)
})


# %% static export ----
test_that("static_controls drops zoom controls and returns the slider band", {
  # An option R builds; static export of a built chart returns the band in
  # Node.
  zoomed <- zoom_layout(
    TRUE,
    axis = "x",
    grid = resolve_margins(DEFAULT_MARGINS)
  )
  opt <- to_list(EChartsOption(
    data_zoom = zoomed[["data_zoom"]],
    grid = zoomed[["grid"]]
  ))
  expect_identical(opt[["dataZoom"]][[1L]][["id"]], ZOOM_SLIDER_IDS[["x"]])
  out <- static_controls(opt)
  expect_null(out[["dataZoom"]])
  expect_equal(out[["grid"]][["bottom"]], DEFAULT_MARGINS[["bottom"]])
  opt <- raw_option(draw_gantt(data.frame(label = "a", start = 0, end = 1)))
  expect_false(is.null(opt[["toolbox"]]))
  out <- static_controls(opt)
  expect_null(out[["toolbox"]])
  expect_identical(out[["grid"]], opt[["grid"]])
  explicit <- to_list(EChartsOption(
    data_zoom = list(DataZoom(type = "slider")),
    grid = resolve_margins(c(bottom = 50))
  ))
  expect_equal(static_controls(explicit)[["grid"]][["bottom"]], 50)
})

test_that("SVG export contains no zoom slider or toolbox", {
  skip_if_no_node()
  path <- tempfile(fileext = ".svg")
  on.exit(unlink(path), add = TRUE)
  save_drawing(
    draw_scatter(mtcars$wt, mtcars$mpg, zoom = TRUE),
    path,
    width = 600,
    height = 400
  )
  svg <- paste(readLines(path, warn = FALSE), collapse = "\n")
  base <- tempfile(fileext = ".svg")
  on.exit(unlink(base), add = TRUE)
  save_drawing(
    draw_scatter(mtcars$wt, mtcars$mpg),
    base,
    width = 600,
    height = 400
  )
  # Same chart without zoom: identical marks once the controls are removed.
  expect_identical(svg, paste(readLines(base, warn = FALSE), collapse = "\n"))
})


# %% endpoint labels ----
test_that("value-axis endpoint labels appear only at tick multiples", {
  skip_if_no_node()
  path <- tempfile(fileext = ".json")
  on.exit(unlink(path), add = TRUE)
  jsonlite::write_json(
    list(
      echarts = system.file(
        "htmlwidgets/lib/echarts/echarts.min.js",
        package = "rtemis.draw"
      ),
      layout = system.file(
        "htmlwidgets/lib/draw/panels.js",
        package = "rtemis.draw"
      )
    ),
    path,
    auto_unbox = TRUE
  )
  result <- system2(
    Sys.which("node"),
    c(shQuote(test_path("fixtures", "endpoint_labels.js")), shQuote(path)),
    stdout = TRUE,
    stderr = TRUE
  )
  expect_null(attr(result, "status"), info = paste(result, collapse = "\n"))
  expect_match(paste(result, collapse = "\n"), "Endpoint labels passed")
})


test_that("SVG export of a built chart drops zoom and returns the slider band", {
  skip_if_no_node()
  path <- tempfile(fileext = ".svg")
  on.exit(unlink(path), add = TRUE)
  svg <- function(zoom) {
    save_drawing(
      draw_bar(c("a", "b"), 1:2, horizontal = TRUE, zoom = zoom),
      path,
      width = 500,
      height = 300
    )
    paste(readLines(path, warn = FALSE), collapse = "\n")
  }
  expect_identical(svg(TRUE), svg(FALSE))
})
