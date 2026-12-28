test_that("legend properties share validation, schema, and provenance", {
  expect_named(
    legend_properties(),
    c(
      "legend_position",
      "legend_placement",
      "legend_orientation",
      "legend_title"
    )
  )
  expect_identical(
    to_list(LegendLayout()),
    list(legend_position = "top-right", legend_placement = "outside")
  )
  expect_error(legend_meta("outside"))
  expect_error(legend_meta("top", "beside"))
  expect_error(legend_meta(NA_character_))
  expect_error(legend_meta(c("top", "left")))
  classes <- list(
    LineConfig,
    BarConfig,
    ScatterConfig,
    BoxplotConfig,
    DensityConfig,
    HistogramConfig,
    PieConfig,
    GanttConfig,
    ROCConfig,
    PRConfig,
    CalibrationConfig,
    SurvivalConfig,
    SignificanceConfig,
    HeatmapConfig,
    SpectrogramConfig
  )
  for (Class in classes) {
    setup <- get(paste0("setup_", Class@name))
    config <- setup(legend_position = "top-right", legend_placement = "inside")
    expect_identical(config@origin[["legend_position"]], "user")
    expect_identical(config@origin[["legend_placement"]], "user")
    schema <- chart_schema(
      Class,
      id = "https://example.org/chart.json",
      title = "Chart",
      description = "Chart config."
    )
    expect_identical(
      as.character(schema[["properties"]][["legend_position"]][["enum"]]),
      LEGEND_POSITIONS
    )
    expect_identical(
      as.character(schema[["properties"]][["legend_placement"]][["enum"]]),
      c("outside", "inside")
    )
    for (complete in c(FALSE, TRUE)) {
      path <- tempfile(fileext = ".json")
      write_chart_config(config, path, complete = complete)
      back <- read_chart_config(path)
      expect_identical(back@legend_position, config@legend_position)
      expect_identical(back@legend_placement, config@legend_placement)
      unlink(path)
    }
  }
  expect_identical(setup_HeatmapConfig()@legend_position, "right")
  expect_identical(setup_ChoroplethConfig()@legend_position, "bottom-right")
})

test_that("high-level and config legend hints agree without adding legends", {
  direct <- draw_boxplot(
    iris[1:2],
    group = iris[["Species"]],
    legend_position = "bottom-left",
    legend_placement = "inside"
  )
  configured <- draw(
    setup_BoxplotConfig(
      x = names(iris)[1:2],
      group = "Species",
      legend_position = "bottom-left",
      legend_placement = "inside"
    ),
    data = iris
  )
  for (field in c("legendPosition", "legendPlacement")) {
    expect_identical(direct[["x"]][[field]], configured[["x"]][[field]])
  }
  expect_identical(raw_option(direct), raw_option(configured))
  expect_null(draw_boxplot(iris[1], group = iris[["Species"]])[["x"]][[
    "option"
  ]][["legend"]])
  expect_null(raw_option(draw_line(1:3, 2:4))[["legend"]])
  expect_identical(
    draw_roc(data.frame(fpr = c(0, 1), tpr = c(0, 1)))[["x"]][[
      "legendPlacement"
    ]],
    "outside"
  )
  panels <- draw_panels(list(direct, configured))
  expect_identical(
    panels[["x"]][["panels"]][[1]][["legendPosition"]],
    "bottom-left"
  )
  # Native low-level placement stays caller-owned, without semantic hints.
  expect_null(draw(EChartsOption(legend = Legend(right = 5)))[["x"]][[
    "legendPosition"
  ]])
})

test_that("native legends reserve space across families, anchors, and resizes", {
  skip_if_no_node()
  charts <- list(
    survival = draw_survival(
      data.frame(
        time = c(0, 1, 2),
        survival = c(1, .8, .4),
        group = "Survival"
      ),
      title = "Survival"
    ),
    calibration = draw_calibration(
      data.frame(observed = c(0, 0, 1, 1), probability = c(0, .3, .8, 1)),
      n_bins = 2L,
      title = "Calibration"
    ),
    boxplot = draw_boxplot(
      iris[1:2],
      group = iris[["Species"]],
      title = "Iris measurements"
    ),
    line = draw_line(
      1:3,
      list(Training = c(3, 2, 1), Validation = c(4, 3, 2)),
      zoom = TRUE,
      title = "Learning"
    ),
    scatter = draw_scatter(
      iris[[1]],
      iris[[2]],
      group = iris[["Species"]],
      title = "Iris"
    ),
    pie = draw_pie(
      c(10, 20, 30),
      labels = c("A", "B", "C"),
      title = "Composition"
    ),
    roc = draw_roc(
      data.frame(
        fpr = rep(c(0, .2, 1), 3),
        tpr = rep(c(0, .8, 1), 3),
        class = rep(c("A", "B", "C"), each = 3)
      ),
      title = "Validation"
    ),
    heatmap = draw_heatmap(
      cor(mtcars[1:4]),
      show_values = TRUE,
      title = "Correlation"
    )
  )
  # The boxplot is built in Node; its payload carries the option to rename.
  long <- built_payload(charts[["boxplot"]])
  for (i in seq_along(long[["option"]][["series"]])) {
    long[["option"]][["series"]][[i]][["name"]] <- paste(
      "A longer group label",
      i
    )
  }
  long[["option"]][["legend"]][["data"]] <- lapply(1:3, function(i) {
    paste("A longer group label", i)
  })
  charts[["long"]] <- list(x = long)
  path <- tempfile(fileext = ".json")
  on.exit(unlink(path), add = TRUE)
  jsonlite::write_json(
    list(
      charts = lapply(charts, function(x) strip_js(built_payload(x))),
      echarts = system.file(
        "htmlwidgets/lib/echarts/echarts.min.js",
        package = "rtemis.draw"
      ),
      layout = system.file(
        "htmlwidgets/lib/draw/panels.js",
        package = "rtemis.draw"
      ),
      positions = as.list(LEGEND_POSITIONS)
    ),
    path,
    auto_unbox = TRUE,
    null = "null"
  )
  result <- system2(
    Sys.which("node"),
    c(shQuote(test_path("fixtures", "legend_layout.js")), shQuote(path)),
    stdout = TRUE,
    stderr = TRUE
  )
  expect_null(attr(result, "status"), info = paste(result, collapse = "\n"))
  expect_match(paste(result, collapse = "\n"), "Shared legend layout passed")
})


# %% legend_orientation ----
test_that("legend_orientation is a nullable shared property and an optional render hint", {
  expect_null(LegendLayout()@legend_orientation)
  expect_identical(
    to_list(LegendLayout(legend_orientation = "vertical"))[[
      "legend_orientation"
    ]],
    "vertical"
  )
  expect_false("legendOrientation" %in% names(legend_meta()))
  expect_identical(
    legend_meta(legend_orientation = "vertical")[["legendOrientation"]],
    "vertical"
  )
  expect_error(legend_meta(legend_orientation = "stacked"))
  schema <- chart_schema(
    BarConfig,
    id = "https://example.org/s.json",
    title = "t",
    description = "d"
  )
  expect_true(all(
    LEGEND_ORIENTATIONS %in%
      unlist(schema[["properties"]][["legend_orientation"]])
  ))
})

test_that("draw functions and configs forward legend_orientation to the widget", {
  for (w in list(
    draw_line(1:3, list(a = 1:3, b = 3:1), legend_orientation = "vertical"),
    draw_scatter(1:3, 1:3, legend_orientation = "vertical"),
    draw_heatmap(cor(mtcars[1:4]), legend_orientation = "vertical"),
    draw_boxplot(iris[1:2], legend_orientation = "vertical"),
    draw(
      setup_BarConfig(x = "g", y = "v", legend_orientation = "vertical"),
      data = data.frame(g = c("a", "b"), v = c(1, 2))
    )
  )) {
    expect_identical(w[["x"]][["legendOrientation"]], "vertical")
  }
  expect_null(draw_line(1:3, 2:4)[["x"]][["legendOrientation"]])
})


# %% legend_title ----
test_that("legend_title is a nullable shared property and an optional render hint", {
  expect_null(LegendLayout()@legend_title)
  expect_identical(
    to_list(LegendLayout(legend_title = "Species")),
    list(
      legend_position = "top-right",
      legend_placement = "outside",
      legend_title = "Species"
    )
  )
  expect_false("legendTitle" %in% names(legend_meta()))
  expect_identical(
    legend_meta(legend_title = "Species")[["legendTitle"]],
    "Species"
  )
  expect_error(legend_meta(legend_title = c("a", "b")))
  expect_error(legend_meta(legend_title = 1))
})

test_that("draw functions and configs forward legend_title to the widget", {
  w <- draw_scatter(
    iris[[1]],
    iris[[2]],
    group = iris[["Species"]],
    legend_title = "Species"
  )
  expect_identical(w[["x"]][["legendTitle"]], "Species")
  expect_null(draw_scatter(1:3, 1:3)[["x"]][["legendTitle"]])
  w <- draw_heatmap(cor(mtcars[1:4]), legend_title = "Correlation")
  expect_identical(w[["x"]][["legendTitle"]], "Correlation")
  w <- draw_roc(
    data.frame(fpr = c(0, .2, 1), tpr = c(0, .8, 1)),
    legend_title = "Model"
  )
  expect_identical(w[["x"]][["legendTitle"]], "Model")
  cfg <- setup_BarConfig(x = "g", y = "v", legend_title = "Value")
  expect_identical(cfg@legend_title, "Value")
  w <- draw(cfg, data = data.frame(g = c("a", "b"), v = c(1, 2)))
  expect_identical(w[["x"]][["legendTitle"]], "Value")
  for (cls in list(ScatterConfig, HeatmapConfig, TimeSeriesConfig)) {
    s <- chart_schema(
      cls,
      id = "https://example.org/s.json",
      title = "t",
      description = "d"
    )
    expect_identical(
      s[["properties"]][["legend_title"]][["type"]],
      c("string", "null")
    )
  }
})

test_that("legend titles clear legends and plots across anchors and resizes", {
  skip_if_no_node()
  charts <- list(
    scatter = draw_scatter(
      iris[[1]],
      iris[[2]],
      group = iris[["Species"]],
      title = "Iris",
      legend_title = "Species"
    ),
    long = draw_scatter(
      iris[[1]],
      iris[[2]],
      group = iris[["Species"]],
      legend_title = "Iris species from the Anderson collection, Gaspe Peninsula"
    ),
    pie = draw_pie(
      c(10, 20, 30),
      labels = c("A", "B", "C"),
      legend_title = "Group"
    ),
    heatmap = draw_heatmap(cor(mtcars[1:4]), legend_title = "Correlation")
  )
  untitled <- list(
    scatter = draw_scatter(iris[[1]], iris[[2]], group = iris[["Species"]]),
    heatmap = draw_heatmap(cor(mtcars[1:4]))
  )
  path <- tempfile(fileext = ".json")
  on.exit(unlink(path), add = TRUE)
  jsonlite::write_json(
    list(
      charts = lapply(charts, function(x) strip_js(built_payload(x))),
      untitled = lapply(untitled, function(x) strip_js(built_payload(x))),
      echarts = system.file(
        "htmlwidgets/lib/echarts/echarts.min.js",
        package = "rtemis.draw"
      ),
      layout = system.file(
        "htmlwidgets/lib/draw/panels.js",
        package = "rtemis.draw"
      ),
      positions = as.list(LEGEND_POSITIONS)
    ),
    path,
    auto_unbox = TRUE,
    null = "null"
  )
  result <- system2(
    Sys.which("node"),
    c(shQuote(test_path("fixtures", "legend_title.js")), shQuote(path)),
    stdout = TRUE,
    stderr = TRUE
  )
  expect_null(attr(result, "status"), info = paste(result, collapse = "\n"))
  expect_match(paste(result, collapse = "\n"), "Legend titles passed")
})
