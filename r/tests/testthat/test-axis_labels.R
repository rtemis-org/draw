# test-axis_labels.R
# ::rtemis.draw::
# 2026- EDG rtemis.org

# Axis labels: the builder names an axis whose label is `NULL` after its column
# or what it shows, and `""` draws no axis name. A chart drawn from vectors
# names an axis by its label alone.

label_data <- function() {
  data.frame(
    g = letters[1:20],
    u = seq_len(20),
    v = seq(2, 40, by = 2)
  )
}

# Each config whose axes the builder names, set up with the given labels.
labeled_configs <- function(...) {
  list(
    scatter = setup_ScatterConfig(x = "u", y = "v", ...),
    line = setup_LineConfig(x = "u", y = "v", ...),
    bar = setup_BarConfig(x = "g", y = "u", ...),
    histogram = setup_HistogramConfig(x = "u", ...),
    density = setup_DensityConfig(x = "u", ...),
    timeseries = setup_TimeSeriesConfig(x = "u", y = "v", ...),
    boxplot = setup_BoxplotConfig(x = "u", group = "g", ...)
  )
}

# The names a request or widget draws at its x and y axes, `NA` for none.
drawn_names <- function(x) {
  option <- built_option(x, simplify = FALSE)
  vapply(
    c("xAxis", "yAxis"),
    function(axis) {
      axis <- option[[axis]]
      if (is.null(names(axis))) {
        axis <- axis[[1L]]
      }
      axis[["name"]] %||% NA_character_
    },
    character(1L),
    USE.NAMES = FALSE
  )
}


# %% configs ----

test_that("an empty label is valid and resolve() keeps it", {
  d <- label_data()
  for (config in labeled_configs(xlab = "", ylab = "")) {
    r <- resolve(config, data = d)
    expect_identical(r@xlab, "")
    expect_identical(r@ylab, "")
  }
  expect_identical(setup_TimeSeriesConfig(y2lab = "")@y2lab, "")
})

test_that("resolve() leaves an unset label to the builder", {
  d <- label_data()
  for (config in labeled_configs()) {
    r <- resolve(config, data = d)
    expect_null(r@xlab)
    expect_null(r@ylab)
    expect_identical(r@origin[["ylab"]], "default")
  }
})

test_that("each schema accepts an empty label: no minLength", {
  classes <- list(
    ScatterConfig,
    LineConfig,
    BarConfig,
    HistogramConfig,
    DensityConfig,
    BoxplotConfig,
    TimeSeriesConfig
  )
  for (cls in classes) {
    schema <- chart_schema(
      cls,
      id = "https://schema.rtemis.org/chart/test/v1/schema.json",
      title = "Test",
      description = "Test."
    )
    for (k in c("xlab", "ylab")) {
      expect_null(schema[["properties"]][[k]][["minLength"]])
    }
  }
})


# %% drawn axes ----

test_that("the builder names an axis without a label, and an empty label draws none", {
  skip_if_no_node()
  d <- label_data()
  names <- list(
    scatter = c("u", "v"),
    line = c("u", "v"),
    bar = c("g", "u"),
    histogram = c("u", "Count"),
    density = c("u", "Density"),
    timeseries = c("u", "v"),
    boxplot = c(NA, "u")
  )
  for (type in names(names)) {
    unset <- labeled_configs()[[type]]
    expect_identical(
      drawn_names(compile(unset, data = d)),
      names[[type]],
      info = type
    )
    blank <- labeled_configs(xlab = "", ylab = "")[[type]]
    expect_identical(
      drawn_names(compile(blank, data = d)),
      c(NA_character_, NA_character_),
      info = type
    )
  }
})

test_that("a chart of vectors draws no name of its internal columns", {
  skip_if_no_node()
  u <- 1:20
  v <- seq(2, 40, by = 2)
  none <- c(NA_character_, NA_character_)
  expect_identical(drawn_names(draw_scatter(u, v)), none)
  expect_identical(drawn_names(draw_line(u, v)), none)
  expect_identical(drawn_names(draw_line(u, list(a = v))), none)
  expect_identical(drawn_names(draw_bar(letters[u], v)), none)
  expect_identical(drawn_names(draw_ts(v, u)), none)
  expect_identical(drawn_names(draw_boxplot(list(a = u, b = v))), none)
  expect_identical(drawn_names(draw_density(v)), c(NA, "Density"))
  expect_identical(drawn_names(draw_histogram(v)), c(NA, "Count"))
  right <- built_option(
    draw_xt(u, list(a = v), y2 = list(b = v)),
    simplify = FALSE
  )
  expect_null(right[["yAxis"]][[2L]][["name"]])
  expect_identical(
    drawn_names(draw_ts(v, u, xlab = "Day", ylab = "Dose")),
    c("Day", "Dose")
  )
})

test_that("axis_title() draws a label and drops NULL or an empty string", {
  expect_identical(axis_title("Age"), "Age")
  expect_null(axis_title(""))
  expect_null(axis_title(NULL))
})
