# test-check_data.R
# ::rtemis.draw::
# 2026- EDG rtemis.org

# Each case is data that the JavaScript builder refuses when the chart renders.
# The R call stops before that, with a message that names the argument and what
# it held.

refused <- function(call, ...) {
  e <- expect_error(suppressMessages(call), class = "rtemis_input_error")
  # The message without its color codes, on one line.
  message <- gsub("\033\\[[0-9;]*m", "", conditionMessage(e))
  message <- gsub("\\s+", " ", message)
  for (part in c(...)) {
    expect_match(message, part, fixed = TRUE)
  }
}
names3 <- c("a", "b", "c")
days <- as.Date("2026-01-01") + 0:2


# %% Lines ----
test_that("a line chart refuses limits and aspects its x has no scale for", {
  refused(draw_line(names3, 1:3, xlim = c(1, 2)), "`x` must hold", "text")
  refused(draw_line(names3, 1:3, equal_axes = TRUE), "`equal_axes = TRUE`")
  refused(draw_line(days, 1:3, equal_axes = TRUE), "dates or times")
  expect_s3_class(draw_line(names3, 1:3, square = TRUE), "htmlwidget")
  expect_s3_class(draw_line(days, 1:3, square = TRUE), "htmlwidget")
  expect_s3_class(draw_line(days, 1:3, xlim = days[c(1, 3)]), "htmlwidget")
})

test_that("a line holds one row for each x", {
  refused(draw_line(c(1, 2, 1), 1:3), "1 was in rows 1 and 3", "aggregate")
  refused(draw_line(c("a", "a"), 1:2), "'a' was in rows 1 and 2")
  refused(draw_line(days[c(1, 1)], 1:2), "2026-01-01 was in rows 1 and 2")
  refused(
    draw_line(c(1, 1, 1), 1:3, group = c("u", "v", "v")),
    "rows 2 and 3 of group 'v'"
  )
  # Rows without an x or a group are not drawn.
  expect_s3_class(
    suppressMessages(draw_line(c(1, NA, NA), 1:3)),
    "htmlwidget"
  )
  expect_s3_class(
    suppressMessages(draw_line(c(1, 1, 1), 1:3, group = c("u", NA, NA))),
    "htmlwidget"
  )
  expect_s3_class(
    draw_line(c(1, 1), 1:2, group = c("u", "v")),
    "htmlwidget"
  )
  refused(
    draw_line(
      c(1, 1),
      1:2,
      aggregate = "mean",
      blocks = c("u", "v"),
      block_color = c("red", "blue")
    ),
    "`blocks` must hold one value for each `x`",
    "'u' and 'v'"
  )
})

test_that("a line chart takes one color for each value of `blocks`", {
  refused(
    draw_line(1:3, 1:3, blocks = names3, block_color = "red"),
    "`block_color` must hold one color for each value of `blocks`, 3 in all",
    "not 1"
  )
})


# %% Points and bars ----
test_that("a scatter chart refuses columns without a scale", {
  data <- data.frame(p = 1:3, t = names3, d = days, n = c(1, -2, NA))
  scatter <- function(...) draw(setup_ScatterConfig(...), data = data)
  refused(draw_scatter(days, 1:3, equal_axes = TRUE), "`equal_axes = TRUE`")
  refused(scatter(x = "t", y = "p"), "`x` must hold numbers, dates, or times")
  refused(scatter(x = "p", y = "p", size = "t"), "`size` must hold numbers")
  refused(scatter(x = "p", y = "p", color = "t"), "`color` must hold numbers")
  refused(
    scatter(x = "p", y = "p", size = "n"),
    "`size` must hold numbers of 0 or more",
    "Column 'n' held -2 in row 2"
  )
  expect_s3_class(scatter(x = "d", y = "p", color = "d"), "htmlwidget")
})

test_that("a bar chart holds one row for each bar", {
  data <- data.frame(x = c("a", "b", "a"), y = 1:3, g = c("u", "u", "u"))
  bar <- function(...) draw(setup_BarConfig(...), data = data)
  refused(bar(x = "x", y = "y"), "each value has one bar", "rows 1 and 3")
  refused(bar(x = "x", y = "y", group = "g"), "of group 'u'")
  expect_s3_class(bar(x = "x", y = "y", aggregate = "sum"), "htmlwidget")
  expect_s3_class(bar(x = "x"), "htmlwidget")
})

test_that("a box plot refuses one label for two columns", {
  refused(
    draw_boxplot(list(a = 1:3, b = 1:3), labels = c("u", "u")),
    "`labels` must hold a different label",
    "'u'"
  )
})


# %% Parts of a whole ----
test_that("a pie and a funnel refuse values that are no parts", {
  data <- data.frame(n = c(1, -1), z = 0, m = c(1, NA), t = c("a", "b"))
  data[["g"]] <- c("a", NA)
  for (setup in list(setup_PieConfig, setup_FunnelConfig)) {
    part <- function(values, labels = "t") {
      draw(setup(values = values, labels = labels), data = data)
    }
    refused(part("n"), "`values` must hold", "Column 'n' held -1 in row 2")
    refused(part("m"), "Column 'm' held a missing value in row 2")
    refused(part("t"), "Column 't' held 'a' in row 1")
    refused(part("z"), "at least one number above 0", "Every value was 0")
    refused(part("m", "g"), "`labels` must name a part in every row")
    expect_s3_class(
      draw(
        setup(values = "v", labels = "l"),
        data = data.frame(v = 0:1, l = 1:2)
      ),
      "htmlwidget"
    )
  }
})

test_that("a treemap and a sunburst refuse a table that forms no tree", {
  for (tree in list(draw_treemap, draw_sunburst)) {
    table <- data.frame(a = c("x", "y"), b = c("p", "q"), v = c(1, 2))
    held <- function(..., levels = "a") {
      new <- list(...)
      table[names(new)] <- new
      tree(table, levels, "v")
    }
    refused(held(v = c(0, 0)), "`value` must hold at least one number above 0")
    refused(held(v = c(1, -1)), "Column 'v' held -1 in row 2")
    refused(held(a = c("x", NA)), "a node of the first level", "in row 2")
    refused(tree(table[0, ], "a", "v"), "at least one row")
    refused(tree(table[0, ], "a"), "at least one row")
    refused(
      held(a = c("x", "x"), b = c("p", NA), levels = c("a", "b")),
      "Row 2 held a missing value in column 'b'",
      "the child 'p' in row 1"
    )
    # A path may end early where its node has no children.
    expect_s3_class(held(b = c("p", NA), levels = c("a", "b")), "htmlwidget")
  }
})


# %% Links, polygons, and tasks ----
test_that("a Sankey diagram refuses links that draw none", {
  sankey <- function(source, target, value = seq_along(source)) {
    draw_sankey(data.frame(source = source, target = target, value = value))
  }
  refused(sankey("a", "a"), "'a' to 'a'")
  refused(sankey(c("a", "b"), c("b", "a")), "back to itself")
  refused(
    sankey(c("s", "a", "b", "c", "c"), c("a", "b", "c", "a", "t")),
    "They held 'a' to 'b' to 'c' to 'a'."
  )
  refused(sankey(c("a", NA), c("b", "c")), "`source` must name a node")
  refused(sankey(c("a", "b"), c("b", NA)), "`target` must name a node")
  refused(sankey("a", "b", -1), "Column 'value' held -1 in row 1")
  refused(sankey("a", "b", "x"), "Column 'value' held 'x' in row 1")
  refused(sankey(character(), character()), "at least one row")
  expect_null(link_cycle(c("a", "a", "b"), c("b", "c", "c")))
})

test_that("a radar chart refuses a group that is not one polygon", {
  radar <- function(..., group = NULL, aggregate = "none") {
    data <- data.frame(...)
    draw_radar(data, c("a", "b"), group = group, aggregate = aggregate)
  }
  refused(radar(a = 1:2, b = 1:2), "must have one row of data. It had 2")
  refused(
    radar(a = 1:3, b = 1:3, g = c("u", "v", "u"), group = "g"),
    "'u' was in rows 1 and 3"
  )
  refused(radar(a = NA_real_, b = 1), "Column 'a' held a missing value")
  refused(radar(a = Inf, b = 1), "Column 'a' held Inf in row 1")
  refused(radar(a = "u", b = 1), "Column 'a' held 'u' in row 1")
  refused(
    radar(a = c(1, NA), b = 1:2, g = 1:2, group = "g", aggregate = "mean"),
    "held none for group '2'"
  )
  expect_s3_class(
    radar(a = c(1, NA), b = 1:2, aggregate = "mean"),
    "htmlwidget"
  )
})

test_that("a Gantt chart refuses a table without tasks or a missing label", {
  tasks <- data.frame(label = c("a", NA), start = 1:2, end = 2:3)
  refused(draw_gantt(tasks), "`label` must name the task", "row 2")
  refused(draw_gantt(tasks[0, ]), "at least one row")
})


# %% Heatmaps ----
test_that("a heatmap colors only the clusters of a tree it draws", {
  x <- matrix(as.numeric(1:9), 3)
  refused(draw_heatmap(x, row_cut = 2), "`row_cut` must be left out")
  refused(draw_heatmap(x, col_cut = 2), "without a column tree")
  refused(
    draw_heatmap(x, cluster_rows = TRUE, show_row_dendro = FALSE, row_cut = 2),
    "`show_row_dendro = TRUE`"
  )
  refused(
    draw_heatmap(x, cluster_cols = TRUE, col_cut = 9),
    "from 1 to 3, the number of columns clustered, not 9"
  )
})


# %% Time series ----
test_that("a time series chart refuses wrong flags and rows without a point", {
  refused(draw_xt(1:3, 1:3, zt = c(1, NA, 3)), "`zt` must hold", "in row 2")
  refused(draw_xt(1:3, 1:3, shade_bin = c(0, 2, 1)), "0 or 1", "held 2 in row")
  refused(draw_xt(1:3, 1:3, shade_bin = c(TRUE, FALSE, TRUE)), "held TRUE")
  refused(draw_xt(c(NA, 1), c(1, NA)), "at least one common row")
  data <- data.frame(p = 1:3, t = names3, d = days)
  series <- function(...) draw(setup_TimeSeriesConfig(...), data = data)
  refused(series(x = "t", y = "p"), "`x` must hold numbers, dates, or times")
  refused(series(x = "p", y = "t"), "`y` must hold", "Column 't' held 'a'")
  refused(
    series(x = "p", y = "p", x2 = "d", y2 = "p"),
    "`x2` must hold numbers, as `x` does. It held dates or times"
  )
})


# %% Both sides ----
test_that("the builder refuses what the R call refuses", {
  skip_if_no_node()
  none <- function(...) invisible()
  links <- function(...) draw_sankey(data.frame(...))
  tree <- function(...) draw_treemap(data.frame(...), c("a", "b"), "v")
  x <- matrix(as.numeric(1:9), 3)
  pair <- c("u", "u")
  cases <- alist(
    draw_line(names3, 1:3, xlim = c(1, 2)),
    draw_line(names3, 1:3, equal_axes = TRUE),
    draw_line(days, 1:3, equal_axes = TRUE),
    draw_line(c(1, 1), 1:2),
    draw_line(c(1, 1, 1), 1:3, group = c("u", "v", "v")),
    draw_line(1:2, 1:2, blocks = pair, block_color = c("red", "blue")),
    draw_scatter(days, 1:3, equal_axes = TRUE),
    draw(
      setup_ScatterConfig(x = "u", y = "v", size = "v"),
      data = data.frame(u = 1:2, v = c(1, -1))
    ),
    draw(
      setup_BarConfig(x = "u", y = "v"),
      data = data.frame(u = pair, v = 1:2)
    ),
    draw(
      setup_PieConfig(values = "v", labels = "u"),
      data = data.frame(u = pair, v = 0)
    ),
    draw(
      setup_FunnelConfig(values = "v", labels = "u"),
      data = data.frame(u = c("u", NA), v = 1)
    ),
    links(source = "a", target = "b", value = -1),
    links(source = c("a", "b"), target = c("b", "a"), value = 1),
    links(source = c("a", NA), target = "b", value = 1),
    links(source = character(), target = character(), value = numeric()),
    tree(a = pair, b = c("p", NA), v = 1),
    tree(a = c("x", NA), b = "p", v = 1),
    tree(a = pair, b = "p", v = 0),
    draw_radar(data.frame(a = 1:2, b = 1:2), c("a", "b")),
    draw_radar(data.frame(a = NA_real_, b = 1), c("a", "b")),
    draw_radar(data.frame(a = NA_real_, b = 1), c("a", "b"), aggregate = "sum"),
    draw_heatmap(x, row_cut = 2),
    draw_heatmap(x, cluster_cols = TRUE, col_cut = 9),
    draw_xt(1:3, 1:3, zt = c(1, NA, 3)),
    draw_xt(1:3, 1:3, shade_bin = c(0, 2, 1)),
    draw_xt(c(NA, 1), c(1, NA)),
    draw_gantt(data.frame(label = NA_character_, start = 1, end = 2))
  )
  env <- environment()
  for (case in cases) {
    label <- paste(deparse(case), collapse = " ")
    expect_error(
      suppressMessages(eval(case, env)),
      class = "rtemis_input_error",
      label = label
    )
    drawn <- with_mocked_bindings(
      suppressMessages(eval(case, env)),
      check_line = none,
      check_points = none,
      check_one_row = none,
      check_named = none,
      check_parts = none,
      check_links = none,
      check_hierarchy = none,
      check_polygons = none,
      check_tree_cut = none,
      check_times = none
    )
    expect_error(built_option(drawn), label = paste("the builder of", label))
  }
})
