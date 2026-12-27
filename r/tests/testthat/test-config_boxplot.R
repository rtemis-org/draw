test_that("boxplot settings and bindings survive schema and config conversion", {
  cfg <- setup_BoxplotConfig(
    x = "score",
    observation = "fold",
    quartiles = "hinges",
    whisker = 0,
    boxpoints = "all",
    point_spread = 0
  )
  expect_s7_class(cfg, BoxplotConfig)
  expect_identical(cfg@origin[["boxpoints"]], "user")
  expect_false("group" %in% names(to_list(cfg)))
  for (args in list(
    list(quartiles = "bad"),
    list(whisker = -1),
    list(whisker = Inf),
    list(boxpoints = TRUE),
    list(point_spread = 2),
    list(point_size = 0),
    list(point_alpha = NA),
    list(observation = "")
  )) {
    expect_error(do.call(setup_BoxplotConfig, args))
  }
  data <- data.frame(score = c(1, 2, 3, 7), fold = letters[1:4])
  for (complete in c(FALSE, TRUE)) {
    path <- tempfile(fileext = ".json")
    on.exit(unlink(path), add = TRUE)
    write_chart_config(cfg, path, complete = complete)
    back <- read_chart_config(path)
    expect_equal(back@whisker, 0)
    expect_identical(compile(back, data), compile(cfg, data))
  }
  schema <- chart_schema(
    BoxplotConfig,
    id = "https://example.org/box.json",
    title = "Boxplot",
    description = "Boxplot."
  )[["properties"]]
  expect_equal(
    as.character(schema[["quartiles"]][["enum"]]),
    c("linear", "hinges")
  )
  expect_equal(schema[["point_spread"]][["maximum"]], 1)
  expect_equal(schema[["point_size"]][["exclusiveMinimum"]], 0)
  expect_identical(
    compile(cfg, data),
    boxplot_option(
      list(score = data[["score"]]),
      observation = data[["fold"]],
      quartiles = "hinges",
      whisker = 0,
      boxpoints = "all",
      point_spread = 0
    )
  )
})

test_that("boxplot omission diagnostics do not affect labels or margins", {
  values <- c(32.1, 38.5, 39.2, 44.4, 48.8, 59.6)
  for (horizontal in c(FALSE, TRUE)) {
    for (title in list(NULL, "Bill length")) {
      for (margins in list(
        NULL,
        c(top = 12, right = 20, bottom = 30, left = 40)
      )) {
        expect_message(
          missing <- boxplot_option(
            c(values, NA, NA),
            horizontal = horizontal,
            title = title,
            margins = margins
          ),
          "Removed 2 NA values"
        )
        complete <- boxplot_option(
          values,
          horizontal = horizontal,
          title = title,
          margins = margins
        )
        # The entire compiled option, including statistics and geometry, agrees.
        expect_identical(missing, complete)
        expect_null(raw_option(missing)[["title"]][["subtext"]])
      }
    }
  }
  expect_message(boxplot_option(c(values, NA), verbosity = 0), NA)
})

test_that("boxplot baselines emphasize zero and never a nonzero range edge", {
  for (horizontal in c(FALSE, TRUE)) {
    axis <- if (horizontal) "yAxis" else "xAxis"
    for (points in c("none", "all", "outliers")) {
      for (values in list(c(32, 39, 45, 49, 60), c(-60, -49, -45, -39, -32))) {
        opt <- raw_option(boxplot_option(
          values,
          horizontal = horizontal,
          boxpoints = points
        ))
        expect_identical(
          opt[[axis]][["axisLine"]],
          list(show = FALSE, onZero = TRUE)
        )
      }
      for (values in list(c(-5, -2, 0, 2, 5), c(0, 1, 2, 3))) {
        opt <- raw_option(boxplot_option(
          values,
          horizontal = horizontal,
          boxpoints = points
        ))
        expect_identical(
          opt[[axis]][["axisLine"]],
          list(show = TRUE, onZero = TRUE)
        )
      }
    }
  }
  # A hidden extreme does not give the visible box a spurious zero baseline.
  values <- c(-100, 30:50)
  hidden <- raw_option(boxplot_option(values, boxpoints = "none"))
  shown <- raw_option(boxplot_option(values, boxpoints = "all"))
  expect_false(hidden[["xAxis"]][["axisLine"]][["show"]])
  expect_true(shown[["xAxis"]][["axisLine"]][["show"]])
})

test_that("native boxplot SVG emphasizes zero in both orientations and themes", {
  skip_if_no_node()
  charts <- list()
  for (theme in list(theme_light(), theme_dark())) {
    for (horizontal in c(FALSE, TRUE)) {
      for (values in list(
        c(32, 39, 45, 49, 60),
        c(-60, -49, -45, -39, -32),
        c(-5, 0, 5)
      )) {
        charts[[length(charts) + 1L]] <- list(
          option = raw_option(boxplot_option(
            c(values, NA, NA),
            horizontal = horizontal,
            verbosity = 0
          )),
          theme = to_list(theme),
          horizontal = horizontal,
          zero = min(values) <= 0 && max(values) >= 0
        )
      }
    }
  }
  path <- tempfile(fileext = ".json")
  on.exit(unlink(path), add = TRUE)
  jsonlite::write_json(
    list(
      charts = charts,
      echarts = system.file(
        "htmlwidgets/lib/echarts/echarts.min.js",
        package = "rtemis.draw"
      )
    ),
    path,
    auto_unbox = TRUE,
    digits = NA
  )
  output <- system2(
    "node",
    c(shQuote(test_path("fixtures", "axis_baseline.js")), shQuote(path)),
    stdout = TRUE,
    stderr = TRUE
  )
  expect_null(attr(output, "status"), info = paste(output, collapse = "\n"))
  expect_match(paste(output, collapse = "\n"), "passed")
})

test_that("boxplot transforms precede grouping and sorting keeps identities", {
  opt <- raw_option(boxplot_option(
    list(A = c(1, NA, 3), B = c(8, 9, 10)),
    order = "median"
  ))
  expect_equal(unlist(opt[["xAxis"]][["data"]]), c("B", "A"))
  expect_equal(boxplot_transform(c(2, NA, 4), "minmax"), c(0, NA, 1))
  expect_equal(
    boxplot_transform(c(2, NA, 4), "scale"),
    as.numeric(scale(c(2, NA, 4)))
  )
  expect_equal(boxplot_transform(c(2, NA, 2), "scale"), c(0, NA, 0))
  opt <- raw_option(boxplot_option(
    c(1, 2, 3, 10),
    group = c("A", "A", "B", "B"),
    transform = "minmax",
    order = "mean"
  ))
  expect_equal(unlist(opt[["xAxis"]][["data"]]), c("B", "A"))
  expect_equal(opt[["series"]][[1]][["data"]][[1]][[3]], 11 / 18)
  cfg <- setup_BoxplotConfig(
    x = c("Sepal.Length", "Petal.Length"),
    order = "mean",
    transform = "scale"
  )
  expect_equal(
    compile(
      read_chart_config(write_chart_config(cfg, tempfile(fileext = ".json"))),
      iris
    ),
    compile(cfg, iris)
  )
  expect_error(setup_BoxplotConfig(transform = "log"))
})

test_that("one grouped column names the value axis only when its levels are the categories", {
  values <- list(score = c(1, 2, 3, 4))
  group <- c("a", "a", "b", "b")
  axis_name <- function(...) {
    raw_option(boxplot_option(values, group = group, ...))[["yAxis"]][["name"]]
  }
  expect_identical(axis_name(), "score")
  expect_identical(axis_name(group_layout = "x-axis"), "score")
  # In the legend layout the column is the category, named on its axis.
  expect_null(axis_name(group_layout = "legend"))
  expect_identical(axis_name(group_layout = "legend", ylab = "Score"), "Score")
})

test_that("a box draws its outliers by default, and a violin alone no points", {
  values <- c(1:9, 100)
  points <- function(widget) {
    chart_data(widget)[["cells"]][["points"]][[1L]]
  }
  expect_equal(points(draw_boxplot(values))[["value"]], 100)
  expect_equal(
    points(draw_violin(values, show_box = TRUE))[["value"]],
    100
  )
  expect_length(points(draw_violin(values)), 0L)
  expect_identical(setup_BoxplotConfig()@boxpoints, "outliers")
  expect_identical(setup_BoxplotConfig(geometry = "violin")@boxpoints, "none")
  expect_identical(setup_BoxplotConfig()@origin[["boxpoints"]], "default")
})

test_that("a chart draws at most 10,000 observations as points", {
  local_mocked_bindings(MOST_BOXPLOT_POINTS = 3L)
  values <- c(rep(1:9, 20L), 101:104)
  for (boxpoints in list(NULL, "outliers")) {
    args <- c(
      list(values),
      if (!is.null(boxpoints)) list(boxpoints = boxpoints)
    )
    expect_message(
      widget <- do.call(draw_boxplot, args),
      "Drew the boxes without their 4 outliers: a chart draws at most 3\\."
    )
    expect_length(chart_data(widget)[["cells"]][["points"]][[1L]], 0L)
  }
  expect_error(
    draw_boxplot(1:4, boxpoints = "all"),
    "must draw at most 3 values, not 4",
    class = "rtemis_value_error"
  )
})

test_that("an infinite value of a box plot counts as a missing one", {
  expect_message(
    widget <- draw_boxplot(c(1:9, Inf)),
    "Removed 1 NA or infinite value"
  )
  expect_identical(chart_data(widget)[["cells"]][["n"]], 9L)
})
