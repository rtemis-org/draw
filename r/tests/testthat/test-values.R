# test-values.R
# The values that charts take: numbers of every kind R holds, dates on an x
# axis, and the messages for what a chart cannot draw.

table3 <- function(y) {
  out <- data.frame(k = c("a", "b", "c"), x = c(1, 2, 3))
  out[["y"]] <- y
  out
}
value_configs <- list(
  bar = setup_BarConfig(x = "k", y = "y"),
  line = setup_LineConfig(x = "x", y = "y"),
  scatter = setup_ScatterConfig(x = "x", y = "y")
)

test_that("durations and logical values are drawn as numbers", {
  for (config in value_configs) {
    minutes <- draw(config, data = table3(as.difftime(1:3, units = "mins")))
    expect_equal(chart_data(minutes)[["columns"]][["y"]], 1:3)
    flags <- draw(config, data = table3(c(TRUE, FALSE, TRUE)))
    expect_equal(chart_data(flags)[["columns"]][["y"]], c(1, 0, 1))
  }
  line <- draw_line(1:3, as.difftime(1:3, units = "mins"))
  expect_equal(chart_data(line)[["columns"]][["y"]], 1:3)
})

test_that("values that are not numbers stop a chart and name the column", {
  held <- list(
    text = c("3", "4", "5"),
    `a factor` = factor(c("3", "4", "5")),
    dates = as.Date("2025-01-01") + 0:2,
    complex = 1:3 + 1i
  )
  for (config in value_configs) {
    for (kind in names(held)) {
      expect_error(
        draw(config, data = table3(held[[kind]])),
        paste0("`y` must hold numbers\\. Column 'y' held .*", kind),
        class = "rtemis_type_error"
      )
    }
  }
  expect_error(draw_line(1:3, c("1", "5", "9")), "must hold numbers")
})

test_that("an infinite value counts as a missing one, and a message counts it", {
  for (config in value_configs) {
    expect_message(
      widget <- draw(config, data = table3(c(1, -Inf, 3))),
      "infinite value of 'y' as missing|without a finite value of `y`"
    )
    expect_equal(chart_data(widget)[["columns"]][["y"]], c(1, NA, 3))
  }
  expect_message(
    bars <- draw_bar(c("a", "b", "c"), c(1, Inf, 3), order = "increasing"),
    "Took 1 infinite value of 'y' as missing"
  )
  data <- chart_data(bars)[["columns"]]
  expect_equal(data[[".value"]], c(1, 3, NA))
  expect_message(
    points <- draw_scatter(c(1, 2, Inf, 4), c(1, -Inf, 3, 4)),
    "Left out 2 rows without a finite value of `x` or `y`"
  )
  expect_equal(chart_data(points)[["columns"]], list(x = c(1, 4), y = c(1, 4)))
  expect_error(draw_scatter(c(Inf, 1), c(1, -Inf)), "at least one complete")
})

test_that("a message counts the breaks of a line", {
  gaps <- c(NA, 1, NA, NA, 2, Inf, 3, NA)
  expect_message(draw_line(1:8, gaps), "Drew 2 breaks in the lines where")
  # In the order of x, the row without a value is the last.
  expect_message(draw_line(c(1, 3, 2), c(1, NA, 2)), NA)
  # Each group is a line of its own.
  expect_message(
    draw_line(c(1:3, 1:3), c(1, NA, 3, NA, 2, 3), group = rep(1:2, each = 3L)),
    "Drew 1 break in a line where"
  )
  expect_message(draw_line(c("a", "b", "c"), c(1, NA, 3)), "Drew 1 break")
  days <- as.Date("2025-01-01") + 0:2
  expect_message(draw_line(days, c(1, NA, 3)), "Drew 1 break")
})

test_that("a line without a value stops with the reason", {
  expect_error(draw_line(1:3, rep(NA_real_, 3)), "Every value was missing")
  expect_error(draw_line(numeric(), numeric()), "It was empty")
})

test_that("draw_scatter() places dates on a time axis", {
  days <- as.Date("2025-01-01") + 0:2
  ms <- as.numeric(days) * 86400000
  widget <- draw_scatter(days, 1:3, xlim = days[c(1, 3)])
  data <- chart_data(widget)
  expect_equal(data[["columns"]][["x"]], ms)
  expect_identical(data[["types"]][["x"]], "time")
  expect_equal(widget[["x"]][["build"]][["config"]][["xlim"]], ms[c(1, 3)])
  noon <- as.POSIXct("2025-07-01 12:00", tz = "America/New_York") + 0:2
  for (x in list(noon, as.POSIXlt(noon))) {
    expect_equal(
      chart_data(draw_scatter(x, 1:3))[["columns"]][["x"]],
      as.numeric(as.POSIXct("2025-07-01 12:00", tz = "UTC") + 0:2) * 1000
    )
  }
})

test_that("whole numbers up to 2^53 keep every digit", {
  whole <- c(1234567890123457, 2^53, 0.1)
  json <- chart_data(draw_line(1:3, whole))[["columns"]][["y"]]
  expect_identical(json, whole)
  expect_match(
    draw_line(1:3, whole)[["x"]][["build"]][["data"]],
    "[1234567890123457,9007199254740992,0.1]",
    fixed = TRUE
  )
})

test_that("a line over the end of daylight saving time names the change", {
  hours <- as.POSIXct("2026-11-01 00:00", tz = "America/New_York") +
    3600 * 0:4
  for (aggregate in c("none", "mean")) {
    expect_error(
      draw_line(hours, 1:5, aggregate = aggregate),
      "Two times read 2026-11-01 01:00:00, before and after",
      class = "rtemis_value_error"
    )
  }
  attr(hours, "tzone") <- "UTC"
  expect_length(chart_data(draw_line(hours, 1:5))[["columns"]][["y"]], 5L)
})

test_that("Gantt tasks end after they start, and dates take a time axis", {
  tasks <- data.frame(label = c("a", "b"), start = c(1, 5), end = c(3, 2))
  expect_error(
    draw_gantt(tasks),
    "Row 2 \\('b'\\) started at 5 and ended at 2",
    class = "rtemis_value_error"
  )
  # A task without a duration, such as a milestone, is drawn.
  tasks[["end"]] <- c(3, 5)
  expect_s3_class(draw_gantt(tasks), "htmlwidget")
})

test_that("clustering names the rows without a distance", {
  x <- rbind(a = c(1, NA, 3, NA), b = c(NA, 2, NA, 4), c = 1:4)
  expect_error(
    draw_heatmap(x, cluster_rows = TRUE),
    "every two rows.*distance of 'a' and 'b' was not a number",
    class = "rtemis_value_error"
  )
  expect_error(
    draw_heatmap(t(x), cluster_cols = TRUE),
    "every two columns.*'a' and 'b'.*`cluster_cols = FALSE`",
    class = "rtemis_value_error"
  )
})

test_that("one value has one bin under every rule", {
  for (rule in c("Sturges", "Scott", "FD")) {
    counts <- chart_data(draw_histogram(5, breaks = rule))[["samples"]]
    expect_equal(unlist(counts[["counts"]]), 1)
  }
})

test_that("a map row without a location is named", {
  for (empty in c(NA, "")) {
    data <- data.frame(place = c("USA", empty), n = 1:2)
    expect_error(
      draw_choropleth(data, location = "place", value = "n"),
      "Column 'place' was empty in row 2",
      class = "rtemis_value_error"
    )
  }
})

test_that("times within one millisecond name the resolution of the axis", {
  start <- as.POSIXct("2024-01-01", tz = "UTC")
  expect_error(
    draw_line(start + (0:9) * 1e-4, 1:10),
    "at least 1 ms apart.*2024-01-01 00:00:00.000"
  )
  expect_s3_class(draw_line(start + (0:9) / 500, 1:10), "htmlwidget")
})
