# The values, names, and times a drawing takes from the caller's data.

# A `bit64::integer64` vector of `low + high * 2^32`, built without bit64.
int64 <- function(low, high = 0) {
  words <- as.integer(rbind(low, rep_len(high, length(low))))
  bytes <- writeBin(words, raw(), endian = "little")
  structure(
    readBin(bytes, "double", n = length(low), endian = "little"),
    class = "integer64"
  )
}
int64_na <- function() int64(0L, NA_integer_)
request_json <- function(x) x[["x"]][["build"]][["data"]]

test_that("a 64-bit integer is read as its number", {
  expect_identical(as_doubles(int64(c(10, 20, 5))), c(10, 20, 5))
  expect_identical(as_doubles(int64(-1L, -1L)), -1)
  expect_identical(as_doubles(int64(0L, 1L)), 2^32)
  expect_identical(as_doubles(int64_na()), NA_real_)
  table <- as_doubles(list(a = int64(7), b = "x"))
  expect_identical(table, list(a = 7, b = "x"))
  expect_identical(as_doubles(1:3), 1:3)
  expect_silent(as_doubles(int64(1L, 2^20)))
})

test_that("a message says where a 64-bit integer loses a digit", {
  expect_message(
    value <- as_doubles(int64(1L, 2^21)),
    "2\\^53 are drawn at 15 significant digits"
  )
  expect_identical(value, 2^53)
})

test_that("charts draw 64-bit integers from vectors and columns", {
  ten <- int64(c(10, 20))
  data <- data.frame(g = c("a", "b"))
  data[["n"]] <- ten
  expect_match(
    request_json(draw_scatter(ten, c(1, 2))),
    '"x":[10,20]',
    fixed = TRUE
  )
  expect_match(request_json(draw_bar(ten)), "[10,20]", fixed = TRUE)
  expect_match(request_json(draw_line(1:2, ten)), "[10,20]", fixed = TRUE)
  expect_match(
    request_json(draw_scatter3d(ten, 1:2, 1:2)),
    "[10,20]",
    fixed = TRUE
  )
  expect_match(
    request_json(draw_treemap(data, levels = "g", value = "n")),
    "[10,20]",
    fixed = TRUE
  )
  expect_match(
    request_json(draw_volcano(ten, c(0.1, 0.2))),
    '"estimate":[10,20]',
    fixed = TRUE
  )
  edges <- data.frame(source = c("a", "b"), target = c("b", "c"))
  edges[["weight"]] <- ten
  graph <- graph_from_edge_list(edges)
  expect_identical(graph[["edges"]][["weight"]], c(10, 20))
})

test_that("a factor is refused where a map or a network takes numbers", {
  regions <- data.frame(iso = c("USA", "FRA"), v = factor(c("10", "5")))
  expect_error(
    draw_choropleth(regions, "iso", "v"),
    "Column 'v' must hold numbers, not a factor",
    class = "rtemis_type_error"
  )
  edges <- data.frame(source = "a", target = "b", weight = factor("10"))
  expect_error(
    draw_network(edges),
    "Column 'weight' must hold numbers, not a factor",
    class = "rtemis_type_error"
  )
})

test_that("two series or columns of one name are refused", {
  expect_error(
    draw_line(1:2, list(a = 1:2, a = 3:4)),
    "`y` must name each series once; 'a' names 2 of them.",
    fixed = TRUE
  )
  expect_error(
    draw_boxplot(list(a = 1:3, a = 4:6)),
    "`x` must name each column once; 'a' names 2 of them.",
    fixed = TRUE
  )
})

test_that("a series takes any name, an internal column's included", {
  line <- draw_line(c(1, 2), list(.x = c(5, 6), .group = c(7, 8)))
  expect_match(request_json(line), '".x":[5,6]', fixed = TRUE)
  expect_match(request_json(line), '"..x":[1,2]', fixed = TRUE)
  bar <- draw_bar(data.frame(.category = c(5, 6), row.names = c("a", "b")))
  expect_match(request_json(bar), '".category":[5,6]', fixed = TRUE)
  xt <- draw_xt(c(1, 2), list(.x = c(5, 6)))
  expect_match(request_json(xt), '".x":[5,6]', fixed = TRUE)
})

test_that("dates beside date-times are placed at their midnight", {
  day <- as.Date("2024-03-01") + 0:1
  for (zone in c("UTC", "America/New_York")) {
    time <- as.POSIXct(c("2024-03-01 12:00", "2024-03-02 12:00"), tz = zone)
    midnight <- as.POSIXct(format(day), tz = zone)
    placed <- function(...) {
      table <- timeseries_table(list(...), list(a = 1:2, b = 3:4))
      time_axis_ms(table[["data"]][[1L]])
    }
    expect_identical(placed(day, time), placed(midnight, time))
    expect_identical(placed(time, day), placed(time, midnight))
  }
})

test_that("a time axis holds the wall clock of the times' zone", {
  clock <- function(x) {
    text <- format(x, "%Y-%m-%d %H:%M:%OS6")
    utc <- as.POSIXct(text, tz = "UTC", format = "%Y-%m-%d %H:%M:%OS")
    round(as.numeric(utc) * 1000)
  }
  # Every 37 minutes across both changes of the clock.
  spring <- as.POSIXct("2024-03-09 12:00", tz = "UTC") + 60 * 37 * 0:200
  autumn <- as.POSIXct("2024-11-02 12:00", tz = "UTC") + 60 * 37 * 0:200
  for (zone in c("UTC", "America/New_York", "Asia/Kolkata")) {
    x <- c(spring, autumn, NA)
    attr(x, "tzone") <- zone
    expect_identical(time_axis_ms(x), clock(x))
    expect_identical(time_axis_ms(as.POSIXlt(x)), clock(x))
  }
})

test_that("a spectrogram in decibels is the same in any unit", {
  power <- matrix(c(1, 0.1, 0.01, 1e-9), 2L)
  decibels <- function(scale) {
    spectrogram_data(
      power * scale,
      time = 1:2,
      frequency = 1:2,
      db = TRUE,
      db_range = 60
    )
  }
  expect_equal(
    diff(range(decibels(1)[["values"]])),
    diff(range(decibels(1e-18)[["values"]]))
  )
})

test_that("a missing category is apart from the text NA", {
  data <- data.frame(g = c("a", NA, "a", "NA"), y = c(1, 2, 3, 4))
  counts <- request_json(draw(setup_BarConfig(x = "g"), data = data))
  expect_match(counts, '".count":[2,1,1]', fixed = TRUE)
  expect_match(counts, '"g":["a",null,"NA"]', fixed = TRUE)
  sums <- request_json(draw(
    setup_BarConfig(x = "g", y = "y", aggregate = "sum"),
    data = data
  ))
  expect_match(sums, '"y":[4,2,4]', fixed = TRUE)
})

test_that("a one-column matrix is read as a vector", {
  scaled <- scale(1:3)
  expect_match(request_json(draw_line(1:3, scaled)), "[-1,0,1]", fixed = TRUE)
  data <- data.frame(x = c("a", "b", "c"))
  data[["y"]] <- scaled
  bar <- draw(setup_BarConfig(x = "x", y = "y"), data = data)
  expect_match(request_json(bar), '"y":[-1,0,1]', fixed = TRUE)
  expect_identical(vector_columns(scaled), scaled)
})

test_that("dates are drawn at midnight in a zone that skips one", {
  # Santiago's clocks go from 2024-09-07 24:00 to 01:00.
  days <- seq(as.Date("2024-09-06"), as.Date("2024-09-10"), by = 1)
  times <- as.POSIXct("2024-09-06 12:00", tz = "America/Santiago") + 0:2 * 3600
  table <- timeseries_table(list(days, times), list(a = 1:5, b = 1:3))
  expect_identical(
    format(table[["data"]][[1L]], "%Y-%m-%d %H:%M"),
    c(paste(days, "00:00"), paste("2024-09-06", c("12:00", "13:00", "14:00")))
  )
})
