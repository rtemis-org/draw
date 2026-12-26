# test-chart_numbers.R
# One rule says which numbers a chart holds as one: the JSON of the data
# follows it, and so does R code that compares rows.

# Random numbers, common fractions, powers of ten, and whole numbers around
# 2^53, each with its neighbors in the last bit.
many_numbers <- function() {
  set.seed(1)
  eps <- .Machine[["double.eps"]]
  v <- c(
    rnorm(5000),
    runif(5000) * 10^sample(-20:20, 5000L, TRUE),
    unlist(lapply(1:40, function(q) (0:q) / q)),
    10^(-300:300)
  )
  c(v, v * (1 + eps), v * (1 - eps / 2), 0, -0, 2^53 + (-20:20), 1e15 + 0:8 / 8)
}

test_that("a second application of the rule changes nothing", {
  x <- many_numbers()
  once <- chart_numbers(x)
  expect_identical(chart_numbers(once), once)
  expect_lt(max(abs(once - x) / pmax(abs(x), 1e-307)), 1e-14)
  whole <- 2^53 - 0:20
  expect_identical(chart_numbers(whole), whole)
  expect_identical(1 / chart_numbers(-0), Inf)
  expect_identical(chart_numbers(0.1 + 0.2), 0.3)
  expect_identical(chart_numbers(c(NA, NaN, Inf)), c(NA, NaN, Inf))
  for (other in list(1:3, "a", TRUE, NULL, Sys.time(), factor("a"))) {
    expect_identical(chart_numbers(other), other)
  }
})

test_that("the JSON keeps distinct numbers distinct, and equal ones equal", {
  skip_if_not_installed("jsonlite")
  x <- many_numbers()
  for (part in list(x, x[abs(x) < 1e15])) {
    json <- tabular_json(data.frame(x = part), "x")
    text <- strsplit(sub(".*\"x\":\\[([^]]*)\\].*", "\\1", json), ",")[[1L]]
    held <- chart_numbers(part)
    expect_identical(match(text, text), match(held, held))
  }
})

test_that("an ID of 16 digits keeps its last beside ordinary columns", {
  id <- c(9007199254740991, 9007199254740989)
  data <- data.frame(id = id, x = c(0.1 + 0.2, 1 / 3))
  json <- tabular_json(data, c("id", "x"))
  expect_match(json, "[9007199254740991,9007199254740989]", fixed = TRUE)
  expect_match(json, "\"x\":[0.3,0.333333333333333", fixed = TRUE)
})

test_that("`aggregate` leaves no x or group twice", {
  skip_if_no_node()
  x <- many_numbers()
  x <- x[abs(x) < 1e100]
  # The builder stops where two rows of a line or a bar share their place.
  line <- raw_option(draw_line(x, seq_along(x), aggregate = "mean"))
  expect_length(
    line[["series"]][[1L]][["data"]],
    length(unique(chart_numbers(x)))
  )
  few <- c(x[seq(1L, length(x), 40L)], 0, -0, round(-0.4), 0.3, 0.1 + 0.2)
  bars <- raw_option(draw(
    setup_BarConfig(x = "x", y = "y", group = "g", aggregate = "sum"),
    data = data.frame(x = few, y = 1, g = rep_len(c(0, -0, 1), length(few)))
  ))
  expect_length(bars[["xAxis"]][["data"]], length(unique(chart_numbers(few))))
  expect_length(bars[["series"]], 2L)
})

test_that("every numeric group finds its fit and its surface", {
  skip_if_no_node()
  eps <- .Machine[["double.eps"]]
  g <- unlist(lapply(1:40, function(q) (0:q) / q))
  g <- unique(chart_numbers(
    c(g, log10(2:50), 7.3e-8, 1e300, 1e-300, 2^53, 1e15 + 0.25)
  ))
  data <- data.frame(
    x = rep(1:4, length(g)),
    y = rep(c(1, 3, 2, 5), length(g)),
    # The rows of a group differ in the last bit.
    g = rep(g, each = 4L) * c(1, 1, 1, 1 + eps)
  )
  data <- data[data[["g"]] %in% g | chart_numbers(data[["g"]]) %in% g, ]
  names_of <- function(option) {
    unique(unlist(lapply(option[["series"]], `[[`, "name")))
  }
  for (setup in list(setup_ScatterConfig, setup_LineConfig)) {
    config <- setup(x = "x", y = "y", group = "g", fit = "glm")
    expect_length(names_of(raw_option(draw(config, data = data))), length(g))
  }
  some <- rep(c(1 / 11, 10 / 11, 12 / 13, 14 / 15, log10(9), 7.3e-8), each = 9L)
  option <- raw_option(draw_scatter3d(
    rep(rep(1:3, 3L), 6L),
    rep(rep(1:3, each = 3L), 6L),
    sqrt(seq_along(some)),
    group = some,
    fit = "glm",
    n_fit = 3L
  ))
  expect_length(names_of(option), 6L)
})

test_that("stacked lines stand on x values that differ by rounding", {
  skip_if_no_node()
  eps <- .Machine[["double.eps"]]
  x <- unique(chart_numbers(runif(2000)))
  near <- x * (1 + eps)
  near <- ifelse(chart_numbers(near) == x, near, x)
  expect_silent(
    widget <- draw_line(
      c(x, near),
      rep(1, 2L * length(x)),
      group = rep(c("a", "b"), each = length(x)),
      stack = TRUE,
      area = TRUE
    )
  )
  drawn <- lapply(raw_option(widget)[["series"]], function(s) {
    sum(!vapply(s[["data"]], function(d) is.null(d[[2L]]), logical(1L)))
  })
  expect_identical(unlist(drawn), rep(length(x), 2L))
})

test_that("R names a number as the builder does", {
  skip_if_no_node()
  x <- unique(chart_numbers(many_numbers()))
  x <- c(x[seq(1L, length(x), 20L)], 1e5, 1e15 + 1, 2^53, 1e-7, 1.5e-5, 1e21)
  x <- unique(c(x, 12e20, -7e18))
  bars <- raw_option(draw_bar(x, seq_along(x)))
  expect_identical(chart_text(x), unlist(bars[["xAxis"]][["data"]]))
  expect_identical(chart_text(c(1L, NA)), c("1", NA))
  expect_identical(chart_text(factor("a")), "a")
})

test_that("two IDs of 16 digits stay two names, and 1e5 is one", {
  skip_if_no_node()
  id <- 17e14 + 1:2
  named <- c("1700000000000001", "1700000000000002")
  pie <- raw_option(draw_pie(c(10, 20), labels = id))
  drawn <- vapply(pie[["series"]][[1L]][["data"]], `[[`, "", "name")
  expect_identical(drawn, named)
  expect_identical(group_levels(rep(id, 2L)), named)
  edges <- data.frame(source = c(1e5, 2e5), target = c(2e5, 3e5))
  nodes <- data.frame(id = 1:3 * 100000L, label = c("A", "B", "C"))
  graph <- graph_from_edge_list(edges, nodes)
  expect_identical(graph[["nodes"]][["label"]], c("A", "B", "C"))
  pairs <- confusion_input(id, rev(id), classes = id)
  expect_true(all(named %in% unlist(pairs)))
})

test_that("a column's long whole numbers leave the digits of the others", {
  data <- data.frame(x = c(7e-11, 1), y = c(6e17, 1), g = 17e14 + 1:2)
  json <- tabular_json(data, c("x", "y", "g"), group = "g")
  expect_match(json, "7e-11", fixed = TRUE)
  expect_match(json, "[1700000000000001,1700000000000002]", fixed = TRUE)
})

test_that("blocks of one number are one block", {
  skip_if_no_node()
  blocks <- c(0.3, 0.1 + 0.2, 0.5, 0.5)
  colors <- c("0.3" = "#ff0000", "0.5" = "#0000ff")
  line <- draw_line(1:4, 1:4, blocks = blocks, block_color = colors)
  expect_type(raw_option(line), "list")
})

test_that("the largest size is that of either end", {
  expect_identical(largest_size(c(-3, NA, 2)), 3)
  expect_identical(largest_size(c(1L, 5L)), 5)
  expect_identical(largest_size(c(NA, NaN, -Inf)), Inf)
  expect_identical(largest_size(c(NA_real_, NaN)), 0)
  expect_identical(largest_size(numeric()), 0)
})
