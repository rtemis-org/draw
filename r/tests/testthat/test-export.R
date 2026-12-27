# test-export.R
# Tests for save_drawing(). The SVG path itself needs a `node` binary, so the
# node-free tests here cover the guards and that a rejected
# export leaves nothing behind at the caller's path.

test_that("save_drawing rejects a non-widget", {
  expect_error(save_drawing(list(), tempfile(fileext = ".svg")), "htmlwidget")
})


test_that("save_drawing requires an extension", {
  w <- draw_bar(x = c("A", "B"), y = c(1, 2))
  expect_error(save_drawing(w, file.path(tempdir(), "chart")), "extension")
})


test_that("an unsupported format errors without creating the file", {
  w <- draw_bar(x = c("A", "B"), y = c(1, 2))
  path <- tempfile(fileext = ".png")
  expect_error(save_drawing(w, path), "only supports")
  expect_false(file.exists(path))
})


test_that("a failed SVG export leaves no file at the destination", {
  # An unusable node fails the export whether or not one is installed.
  local_mocked_bindings(node_version = function(node) {
    numeric_version("16.20.0")
  })
  w <- draw_bar(x = c("A", "B"), y = c(1, 2))
  path <- tempfile(fileext = ".svg")
  expect_error(save_drawing(w, path), "Node.js", class = "rtemis_export_error")
  expect_false(file.exists(path))
})


test_that("find_node requires a node binary", {
  expect_error(
    find_node(node = ""),
    "requires Node.js (>= 18)",
    fixed = TRUE,
    class = "rtemis_export_error"
  )
})


test_that("find_node rejects a node older than the minimum version", {
  expect_error(
    find_node(node = "/opt/node", version = numeric_version("16.20.0")),
    "reports version 16.20.0",
    class = "rtemis_export_error"
  )
  expect_error(
    find_node(
      node = "/opt/node",
      version = numeric_version(NA_character_, strict = FALSE)
    ),
    "no readable version",
    class = "rtemis_export_error"
  )
})


test_that("find_node returns the unnamed path of a supported node", {
  expect_identical(
    find_node(
      node = c(node = "/opt/node"),
      version = numeric_version(NODE_MIN_VERSION)
    ),
    "/opt/node"
  )
})


test_that("node_version is NA when the binary cannot run", {
  expect_true(is.na(node_version(file.path(tempdir(), "no-such-node"))))
})


test_that("node_version reads the installed node", {
  skip_if_no_node()
  expect_true(node_version(Sys.which("node")) >= NODE_MIN_VERSION)
})


test_that("save_drawing writes the SVG and returns its path invisibly", {
  skip_if_no_node()
  w <- draw_bar(x = c("A", "B"), y = c(1, 2))
  path <- tempfile(fileext = ".svg")
  on.exit(unlink(path), add = TRUE)
  expect_invisible(save_drawing(w, path))
  expect_true(file.exists(path))
  expect_match(readLines(path, n = 1L, warn = FALSE), "svg")
})


test_that("static preparation drops only interaction callbacks", {
  callback <- htmlwidgets::JS("function(p) { return p.value; }")
  x <- list(
    tooltip = list(formatter = callback, trigger = "item"),
    xAxis = list(axisPointer = list(label = list(formatter = callback))),
    toolbox = list(feature = list(custom = list(onclick = callback)))
  )
  out <- strip_js(x)
  expect_null(out[["tooltip"]][["formatter"]])
  expect_identical(out[["tooltip"]][["trigger"]], "item")
  expect_null(out[["xAxis"]][["axisPointer"]][["label"]][["formatter"]])
  expect_null(out[["toolbox"]][["feature"]][["custom"]][["onclick"]])
  expect_error(
    strip_js(list(label = list(formatter = callback))),
    "option.label.formatter",
    class = "rtemis_export_error"
  )
  expect_error(
    strip_js(list(renderItem = callback)),
    "option.renderItem",
    class = "rtemis_export_error"
  )
})


test_that("static preparation preserves missing data dimensions and positions", {
  x <- list(
    data = list(list(0L, 0L, NULL), NULL, list(2L, 0L, 1.23456789)),
    absent = NULL
  )
  out <- strip_js(x)
  expect_identical(out[["data"]], x[["data"]])
  expect_false("absent" %in% names(out))
})


test_that("unsupported callbacks and backends leave existing output untouched", {
  # An option built in R, where a caller can attach a JavaScript callback.
  w <- draw(list(
    series = list(list(type = "pie", data = list(list(name = "A", value = 1))))
  ))
  path <- tempfile(fileext = ".svg")
  on.exit(unlink(path), add = TRUE)
  writeLines("existing output", path)
  w[["x"]][["option"]][["series"]][[1L]][["label"]] <- list(
    formatter = htmlwidgets::JS("function(p) { return p.name; }")
  )
  expect_error(
    save_drawing(w, path),
    "series.*label.formatter",
    class = "rtemis_export_error"
  )
  expect_identical(readLines(path), "existing output")
  class(w) <- c("rtemis-network", "htmlwidget")
  expect_error(
    save_drawing(w, path),
    "widgets only",
    class = "rtemis_export_error"
  )
  expect_identical(readLines(path), "existing output")
})


test_that("export validates paths and image dimensions", {
  w <- draw_bar(x = c("A", "B"), y = c(1, 2))
  for (path in list(NULL, NA_character_, "", c("a.svg", "b.svg"))) {
    expect_error(
      save_drawing(w, path),
      "filename",
      class = "rtemis_input_error"
    )
  }
  for (size in list(NA_real_, Inf, 0, -1, c(100, 200), "800", 1i)) {
    expect_error(
      save_drawing(w, tempfile(fileext = ".svg"), width = size),
      "width",
      class = "rtemis_input_error"
    )
    expect_error(
      save_drawing(w, tempfile(fileext = ".svg"), height = size),
      "height",
      class = "rtemis_input_error"
    )
  }
})


test_that("Gantt SVG contains proportional bars, failure outlines, and labels", {
  skip_if_no_node()
  tasks <- data.frame(
    label = c("Load", "Fit", "Predict"),
    start = c(0, 2, 4),
    end = c(2, 6, 10),
    failed = c(FALSE, TRUE, FALSE)
  )
  w <- draw_gantt(
    tasks,
    palette = "#126789",
    border = "failed",
    border_color = "#ed3456",
    border_width = 2,
    zoom = FALSE
  )
  path <- tempfile(fileext = ".svg")
  on.exit(unlink(path), add = TRUE)
  save_drawing(w, path, width = 800, height = 600)
  svg <- readLines(path, warn = FALSE)
  bars <- grep('<path .*fill="#126789"', svg, value = TRUE)
  expect_length(bars, nrow(tasks))
  expect_equal(sum(grepl('stroke="#ed3456" stroke-width="2"', bars)), 1L)
  # The SVG rectangle path contains an initial move followed by its width.
  # Durations 2, 4, 6 must remain proportional, not collapse during SSR.
  widths <- as.numeric(sub('.*d="M[^l]+l([-0-9.]+).*', '\\1', bars))
  expect_true(all(is.finite(widths) & widths > 0))
  expect_equal(widths / widths[[1L]], c(1, 2, 3), tolerance = 0.002)
  for (label in tasks[["label"]]) {
    expect_true(any(grepl(paste0(">", label, "</text>"), svg, fixed = TRUE)))
  }
  expect_false(any(grepl("<image|@keyframes|<animate", svg)))

  # The build request survives a plain JSON round trip. No executable
  # JavaScript is needed to reconstruct the static scene.
  w[["x"]][["build"]] <- jsonlite::fromJSON(
    jsonlite::toJSON(
      w[["x"]][["build"]],
      auto_unbox = TRUE,
      null = "null",
      digits = NA
    ),
    simplifyVector = FALSE
  )
  save_drawing(w, path, width = 800, height = 600)
  expect_identical(readLines(path, warn = FALSE), svg)
})


test_that("Gantt SVG preserves rounded corners and a zero-duration task", {
  skip_if_no_node()
  w <- draw_gantt(
    data.frame(label = c("Milestone", "Run"), start = c(0, 0), end = c(0, 5)),
    palette = "#126789",
    bar_radius = 3,
    zoom = FALSE
  )
  path <- tempfile(fileext = ".svg")
  on.exit(unlink(path), add = TRUE)
  save_drawing(w, path)
  svg <- readLines(path, warn = FALSE)
  bars <- grep('<path .*fill="#126789"', svg, value = TRUE)
  expect_length(bars, 2L)
  expect_match(bars[[2L]], "A3 3", fixed = TRUE)
  expect_match(bars[[1L]], "A0.5 0.5", fixed = TRUE)
})


test_that("heatmap SVG retains cells, labels, and clipped dendrogram merges", {
  skip_if_no_node()
  m <- matrix(
    c(1.23456, 2, 3, 4, 5, 6),
    nrow = 2L,
    dimnames = list(c("rowA", "rowB"), c("colA", "colB", "colC"))
  )
  path <- tempfile(fileext = ".svg")
  on.exit(unlink(path), add = TRUE)
  # Both opposite placements exercise the shared row/column renderer with
  # normal and reversed height axes. Single-panel cases are checked too.
  cases <- list(
    list(cluster_rows = TRUE, cluster_cols = TRUE),
    list(
      cluster_rows = TRUE,
      cluster_cols = TRUE,
      dendro_row_side = "left",
      dendro_col_side = "bottom"
    ),
    list(cluster_rows = TRUE),
    list(cluster_cols = TRUE)
  )
  for (args in cases) {
    w <- do.call(
      draw_heatmap,
      c(
        list(
          x = m,
          show_values = TRUE,
          value_digits = 4L,
          dendro_color = "#ed3456",
          square_cells = FALSE
        ),
        args
      )
    )
    save_drawing(w, path)
    svg <- readLines(path, warn = FALSE)
    merges <- grep('<polyline .*stroke="#ed3456"', svg, value = TRUE)
    expected <- if (isTRUE(args[["cluster_rows"]])) 1L else 0L
    expected <- expected + if (isTRUE(args[["cluster_cols"]])) 2L else 0L
    expect_length(merges, expected)
    points <- sub('.*points="([^"]+)".*', '\\1', merges)
    expect_true(all(lengths(strsplit(points, " ", fixed = TRUE)) == 8L))
    expect_true(any(grepl('clip-path="url\\(#', svg)))
    expect_true(any(grepl("<clipPath", svg, fixed = TRUE)))
    expect_equal(sum(grepl('<path .*ecmeta_series_index=', svg)), length(m))
    for (label in c(rownames(m), colnames(m), "1.2346", "6.0000")) {
      expect_true(any(grepl(paste0(">", label, "</text>"), svg, fixed = TRUE)))
    }
    expect_false(any(grepl("<image|@keyframes|<animate", svg)))
  }
})


test_that("missing heatmap cells remain missing with materialized value labels", {
  skip_if_no_node()
  w <- draw_heatmap(
    matrix(c(1.23456, NA, 2, 3), 2L),
    show_values = TRUE,
    value_digits = 3L,
    show_colorbar = FALSE
  )
  data <- raw_option(w)[["series"]][[1L]][["data"]]
  expect_identical(data[[1L]][["label"]][["formatter"]], "1.235")
  expect_length(data[[3L]][["value"]], 3L)
  expect_null(data[[3L]][["value"]][[3L]])
  expect_identical(data[[3L]][["label"]][["formatter"]], "")
  path <- tempfile(fileext = ".svg")
  on.exit(unlink(path), add = TRUE)
  save_drawing(w, path)
  svg <- readLines(path, warn = FALSE)
  # Three cells hold a value; the gray cell of the second series is missing.
  expect_equal(sum(grepl('<path .*ecmeta_series_index="0"', svg)), 3L)
  expect_equal(sum(grepl('<path .*ecmeta_series_index="1"', svg)), 1L)
  expect_true(any(grepl(">1.235</text>", svg, fixed = TRUE)))
})


test_that("unknown custom renderers fail without replacing an existing file", {
  skip_if_no_node()
  w <- draw(built_option(
    draw_gantt(data.frame(label = "Task", start = 0, end = 1)),
    simplify = FALSE
  ))
  w[["x"]][["option"]][["series"]][[1L]][["renderItem"]] <- "unregistered"
  # An empty series must still be rejected, rather than silently skipped.
  w[["x"]][["option"]][["series"]][[1L]][["data"]] <- list()
  path <- tempfile(fileext = ".svg")
  on.exit(unlink(path), add = TRUE)
  writeLines("existing output", path)
  expect_error(
    save_drawing(w, path),
    "Unsupported custom-series renderer",
    class = "rtemis_export_error"
  )
  expect_identical(readLines(path), "existing output")
})


test_that("SVG export retains numeric precision in point positions and limits", {
  skip_if_no_node()
  w <- draw(list(
    grid = list(
      left = 100,
      right = 100,
      top = 100,
      bottom = 100,
      containLabel = FALSE
    ),
    xAxis = list(type = "value", min = 0, max = 1),
    yAxis = list(type = "value", min = 1, max = 1.000004),
    series = list(list(
      type = "scatter",
      data = list(
        list(0.25, 1.000001),
        list(0.75, 1.000003)
      )
    ))
  ))
  path <- tempfile(fileext = ".svg")
  on.exit(unlink(path), add = TRUE)
  save_drawing(w, path, width = 800, height = 600)
  svg <- readLines(path, warn = FALSE)
  points <- grep('<path .*ecmeta_series_index=', svg, value = TRUE)
  expect_length(points, 2L)
  y <- as.numeric(sub(
    '.*transform="matrix\\([^,]+,[^,]+,[^,]+,[^,]+,[^,]+,([-0-9.]+)\\)".*',
    '\\1',
    points
  ))
  expect_equal(y, c(400, 200), tolerance = 0.1)
})


test_that("SVG dimensions follow numeric widget dimensions unless overridden", {
  skip_if_no_node()
  path <- tempfile(fileext = ".svg")
  on.exit(unlink(path), add = TRUE)
  w <- draw_bar(c("A", "B"), c(1, 2), width = 950, height = 450)
  save_drawing(w, path)
  expect_match(
    readLines(path, n = 1L),
    'width="950" height="450"',
    fixed = TRUE
  )
  save_drawing(w, path, width = 640, height = 360)
  expect_match(
    readLines(path, n = 1L),
    'width="640" height="360"',
    fixed = TRUE
  )
  w[["width"]] <- "100%"
  w[["height"]] <- NULL
  save_drawing(w, path)
  expect_match(
    readLines(path, n = 1L),
    'width="800" height="600"',
    fixed = TRUE
  )
})

test_that("static aspect layout fits both canvas dimensions and rejects unusable margins", {
  option <- list(
    grid = list(
      left = 50,
      right = 50,
      top = 20,
      bottom = 30,
      outerBoundsMode = "same",
      outerBoundsContain = "all"
    )
  )
  hint <- list(ratio = 2, leftPx = 50, rightPx = 50, topPx = 20, botPx = 30)
  expect_identical(static_aspect(option, NULL, 300, 200), option)
  out <- static_aspect(option, hint, 300, 200)
  expect_equal(out[["grid"]][["width"]], 75)
  expect_equal(out[["grid"]][["height"]], 150)
  expect_identical(out[["grid"]][["outerBoundsMode"]], "same")
  expect_equal(out[["grid"]][["left"]], 112.5)
  expect_equal(out[["grid"]][["top"]], 20)
  hint[["widthPx"]] <- 40
  expect_equal(static_aspect(option, hint, 300, 200)[["grid"]][["width"]], 40)
  expect_error(static_aspect(option, hint, 50, 200), "Increase")
  hint[["ratio"]] <- 0
  expect_error(static_aspect(option, hint, 300, 200), "positive aspect")
  expect_error(
    static_aspect(list(grid = list(list())), hint, 300, 200),
    "one named"
  )
})


test_that("native aspect layout reserves labels before fixing the data-area ratio", {
  skip_if_no_node()
  charts <- list(
    draw_fit(
      list(Training = 1:6, Test = 1:4),
      list(
        Training = c(1.2, 2.1, 3.4, 3.8, 5.1, 5.7),
        Test = c(1.3, 1.9, 3.2, 4.1)
      ),
      title = "Paired predictions"
    ),
    draw_line(
      1:4,
      c(2, 3, 6, 8),
      equal_axes = TRUE,
      xlab = "Progress",
      ylab = "Response",
      title = "Equal unit sizes"
    )
  )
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
      ),
      charts = lapply(charts, function(w) strip_js(built_payload(w)))
    ),
    path,
    auto_unbox = TRUE,
    null = "null"
  )
  output <- system2(
    Sys.which("node"),
    c(shQuote(test_path("fixtures", "aspect_geometry.js")), shQuote(path)),
    stdout = TRUE,
    stderr = TRUE
  )
  expect_null(attr(output, "status"), info = paste(output, collapse = "\n"))
  expect_match(paste(output, collapse = "\n"), "Fixed-aspect labels")
})


test_that("SVG export keeps square heatmap cells, themes, and complete panels", {
  skip_if_no_node()
  m <- matrix(
    c(-1, 0, 0.5, 1, -0.5, 0.2),
    2,
    dimnames = list(c("Row A", "Row B"), c("X", "Y", "Z"))
  )
  a <- draw_heatmap(
    m,
    square_cells = TRUE,
    show_values = TRUE,
    theme = theme_dark()
  )
  b <- draw_heatmap(
    m,
    square_cells = TRUE,
    show_values = TRUE,
    cluster_rows = TRUE,
    cluster_cols = TRUE,
    theme = theme_light()
  )
  path <- tempfile(fileext = ".svg")
  on.exit(unlink(path), add = TRUE)
  for (w in list(a, draw_panels(list(a, b), ncol = 2))) {
    save_drawing(w, path, width = 1100, height = 500)
    svg <- paste(readLines(path, warn = FALSE), collapse = "\n")
    marks <- regmatches(
      svg,
      gregexpr('<path[^>]+ecmeta_series_index[^>]+>', svg)
    )[[1L]]
    # Native heatmap rectangles are M x y l width 0 l 0 height ... . Inspect
    # their geometry in the actual exported file, not only render metadata.
    cells <- marks[grepl('d="M[-0-9.]+ [-0-9.]+l[-0-9.]+ 0l0 [-0-9.]+', marks)]
    expect_length(cells, if (inherits(w, "rtemis-panels")) 12L else 6L)
    width <- as.numeric(sub(
      '.*d="M[-0-9.]+ [-0-9.]+l([-0-9.]+) 0l0 .*',
      '\\1',
      cells
    ))
    height <- as.numeric(sub(
      '.*d="M[-0-9.]+ [-0-9.]+l[-0-9.]+ 0l0 ([-0-9.]+).*',
      '\\1',
      cells
    ))
    expect_equal(width, height, tolerance = 0.02)
    expect_true(any(grepl('fill="rgb(24,24,24)"', cells, fixed = TRUE)))
    expect_match(svg, 'fill="(?:#181818|rgb\\(24,24,24\\))"')
    for (label in c("Row A", "Row B", "0.00")) {
      expect_match(svg, label, fixed = TRUE)
    }
    expect_false(grepl('<image', svg, fixed = TRUE))
  }
})


test_that("static export retains visible per-point overrides on transparent line symbols", {
  skip_if_no_node()
  option <- EChartsOption(
    x_axis = Axis(type = "value"),
    y_axis = Axis(type = "value"),
    series = list(LineSeries(
      data = list(
        list(value = c(0, 0), itemStyle = list(opacity = 1)),
        c(1, 1)
      ),
      show_symbol = TRUE,
      symbol = "circle",
      symbol_size = 8,
      item_style = ItemStyle(color = "#123456", opacity = 0)
    ))
  )
  path <- tempfile(fileext = ".svg")
  on.exit(unlink(path), add = TRUE)
  save_drawing(draw(option), path)
  svg <- readLines(path, warn = FALSE)
  point <- grep(
    'ecmeta_data_index="0".*ecmeta_ssr_type="chart"',
    svg,
    value = TRUE
  )
  expect_length(point, 1L)
  expect_match(point, 'fill="#123456"', fixed = TRUE)
  expect_false(grepl('fill-opacity="0"', point, fixed = TRUE))
})
test_that("scene and panel exports pass portable payloads to the SVG renderer", {
  calls <- list()
  # Record the renderer boundary while retaining widget construction and validation.
  local_mocked_bindings(save_svg_ssr = function(...) {
    calls[[length(calls) + 1L]] <<- list(...)
    invisible(TRUE)
  })
  graph <- draw_network(data.frame(source = "A", target = "B"))
  map <- draw_choropleth(
    data.frame(region = "USA", value = 1),
    "region",
    "value"
  )
  panels <- draw_panels(list(draw_bar("A", 1), draw_bar("B", 2)), ncol = 2L)
  path <- tempfile(fileext = ".svg")
  for (widget in list(graph, map, panels)) {
    expect_identical(
      withVisible(save_drawing(widget, path, width = 640, height = 480)),
      list(value = path, visible = FALSE)
    )
  }
  expect_identical(calls[[1L]][["backend"]], "graph")
  expect_identical(
    calls[[1L]][["scene"]],
    strip_js(graph[["x"]], path = "scene")
  )
  expect_identical(calls[[2L]][["backend"]], "map")
  expect_identical(calls[[2L]][["scene"]], strip_js(map[["x"]], path = "scene"))
  expect_length(calls[[3L]][["panels"]], 2L)
  expect_identical(calls[[3L]][["layout"]], panels[["x"]][["layout"]])
  expect_false(file.exists(path))
})

test_that("an SVG export builds in the scheme of its theme's background", {
  skip_if_not_installed("survival")
  skip_if_no_node()
  fit <- survival::survfit(
    survival::Surv(time, status) ~ sex,
    data = survival::lung
  )
  caption <- function(theme) {
    path <- tempfile(fileext = ".svg")
    on.exit(unlink(path))
    w <- draw_survfit(fit, risk_times = c(0, 250, 500, 750), theme = theme)
    save_drawing(w, path, width = 600, height = 450)
    svg <- paste(readLines(path, warn = FALSE), collapse = "")
    regmatches(svg, regexpr("<text[^>]*>At risk</text>", svg))
  }
  # The risk table's caption takes the scheme's text color.
  expect_match(caption(NULL), 'fill="rgb(0,0,0)"', fixed = TRUE)
  expect_match(caption(theme_dark()), 'fill="rgb(255,255,255)"', fixed = TRUE)
})
