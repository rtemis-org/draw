# test-histogram_edges.R
# ::rtemis.draw::
# 2026- EDG rtemis.org

# The cases state the bins of one rule for every language: `@rtemis/draw`
# tests its `histogramEdges()` on the same file.
cases <- jsonlite::fromJSON(
  test_path("fixtures", "histogram-bins.json"),
  simplifyDataFrame = FALSE
)[["cases"]]

test_that("the default bins are those of the shared cases", {
  for (case in cases) {
    x <- rep(as.numeric(case[["values"]]), case[["times"]])
    edges <- decimal_edges(
      length(x),
      min(x),
      max(x),
      case[["is_whole"]],
      case[["bins"]]
    )
    expect_identical(edges, as.numeric(case[["edges"]]), info = case[["name"]])
    expect_equal(
      tabulate(bin_of(x, edges), length(edges) - 1L),
      case[["counts"]],
      info = case[["name"]]
    )
  }
})

test_that("the shared cases are those of the TypeScript package", {
  source <- test_path("../../../typescript/tests/fixtures/histogram-bins.json")
  skip_if_not(file.exists(source), "the TypeScript sources are not here")
  expect_identical(
    readLines(test_path("fixtures", "histogram-bins.json")),
    readLines(source)
  )
})

bins_of <- function(...) {
  data <- chart_data(draw_histogram(...))
  list(
    edges = unlist(data[["edges"]]),
    counts = unlist(data[["samples"]][["counts"]])
  )
}

test_that("a bin holds its lower edge, and the last one of the user its upper edge", {
  # By `graphics::hist()`, the 3 values of 10 and the 4 of 15 are one bar of 7.
  x <- rep(c(10, 15, 20), c(3, 4, 1))
  bins <- bins_of(x, bin_edges = c(10, 15, 20))
  expect_equal(bins[["counts"]], c(3, 5))
  # 0.3 is an edge of every rule, not the sum of three steps.
  x <- c(0, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7)
  expect_equal(bins_of(x, bins = 8L)[["counts"]], rep(1, 8))
  for (rule in c("Sturges", "Scott", "FD")) {
    expect_equal(sum(bins_of(x, breaks = rule)[["counts"]]), length(x))
    expect_equal(bins_of(5, breaks = rule)[["edges"]], c(5, 10))
  }
  bins <- bins_of(1:5, breaks = "Sturges")
  expect_equal(bins[["edges"]], 1:6)
  expect_equal(bins[["counts"]], rep(1, 5))
})

test_that("`bins` is the most bins", {
  x <- c(0, 2.5, 10)
  expect_equal(bins_of(x, bins = 8)[["edges"]], seq(0, 12, 2))
  expect_equal(bins_of(x, breaks = 8)[["edges"]], seq(0, 12, 2))
  expect_equal(bins_of(x, breaks = "FD", bins = 8)[["edges"]], seq(0, 12, 2))
  for (n in c(2, 3, 7, 30, 1000)) {
    expect_lte(length(bins_of(c(-1.3, 0, 7.9), bins = n)[["counts"]]), n)
  }
  expect_error(draw_histogram(x, bins = 1), "2")
})

test_that("a statistic reads the values of its bin", {
  data <- chart_data(draw_histogram(
    c(1, 2, 2, 3, 4),
    bin_edges = c(1, 2, 4),
    bin_stat = "sum",
    normalization = "count"
  ))
  expect_equal(unlist(data[["samples"]][["values"]]), c(1, 11))
})

test_that("a column of integers has bins of whole width", {
  expect_equal(bins_of(c(1L, 2L, 2L, 3L))[["edges"]], 1:4)
  expect_equal(bins_of(c(1, 2, 2, 3))[["edges"]], c(1, 1.5, 2, 2.5, 3, 3.5))
  # The bits of 1, 2, 2, and 3 as 64-bit integers.
  wide <- structure(c(1, 2, 2, 3) * 2^-1074, class = "integer64")
  expect_equal(bins_of(wide)[["edges"]], 1:4)
  # A config document reads the type from the data.
  for (x in list(c(1L, 2L, 2L, 3L), wide)) {
    request <- compile(setup_HistogramConfig(x = "v"), list(v = x))
    data <- jsonlite::fromJSON(request@data)
    expect_equal(data[["edges"]], 1:4)
  }
})
