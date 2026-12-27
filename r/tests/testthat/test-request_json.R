# The data a build request writes as JSON: arrays of vectors, matrices, and
# tables, with null for a missing value.

request_data <- function(x) x[["x"]][["build"]][["data"]]

test_that("a heatmap writes its matrix by rows, with null for a missing cell", {
  data <- request_data(draw_heatmap(
    matrix(c(1, NA, 0.5, 4), 2L, dimnames = list(c("a", "b"), c("x", "y"))),
    cluster_rows = FALSE,
    cluster_cols = FALSE
  ))
  expect_match(data, '"values":[[1,0.5],[null,4]]', fixed = TRUE)
  expect_match(data, '"row_names":["a","b"]', fixed = TRUE)
})

test_that("one-element vectors stay arrays", {
  heatmap <- request_data(draw_heatmap(
    matrix(2, dimnames = list("a", "x")),
    cluster_rows = FALSE,
    cluster_cols = FALSE
  ))
  expect_match(heatmap, '"values":[[2]],"row_names":["a"]', fixed = TRUE)
  volcano <- request_data(draw_volcano(1.5, 0.01, "g"))
  expect_match(
    volcano,
    '"label":["g"],"estimate":[1.5],"p_value":[0.01]',
    fixed = TRUE
  )
})

test_that("a boxplot writes one record per drawn observation", {
  data <- request_data(draw_boxplot(list(a = c(2, NA, 3)), boxpoints = "all"))
  expect_match(
    data,
    '"points":[{"value":2,"id":"1","index":1},{"value":3,"id":"3","index":3}]',
    fixed = TRUE
  )
})

test_that("large data is written in the time of its size", {
  skip_on_cran()
  skip_if_not_installed("survival")
  elapsed <- function(expr) system.time(expr)[["elapsed"]]
  set.seed(1)
  n <- 30000L
  expect_lt(
    elapsed(draw_volcano(rnorm(n), runif(n), paste0("g", seq_len(n)))),
    3
  )
  expect_lt(
    elapsed(draw_heatmap(
      matrix(rnorm(250000), 500L),
      cluster_rows = FALSE,
      cluster_cols = FALSE
    )),
    3
  )
  expect_lt(
    elapsed(draw_boxplot(list(a = rnorm(10000L)), boxpoints = "all")),
    3
  )
  fit <- survival::survfit(survival::Surv(rexp(n), rbinom(n, 1L, 0.5)) ~ 1)
  expect_lt(elapsed(draw_survfit(fit)), 3)
})
