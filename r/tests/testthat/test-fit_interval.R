# test-fit_interval.R
# ::rtemis.draw::
# 2026- EDG rtemis.org

# The default models of the fits, their confidence intervals, and the groups
# without a fit.

set.seed(2026)
dose <- stats::runif(120, 0, 10)
response <- sin(dose) + stats::rnorm(120, sd = 0.3)
event <- as.numeric(stats::runif(120) < stats::plogis(dose - 5))
grid <- data.frame(x = seq(0.5, 9.5, length.out = 7L))
interval_of <- function(y, fit, params = NULL, se_times = NULL) {
  fit_model_values(
    data.frame(x = dose),
    y,
    grid,
    fit,
    TRUE,
    params,
    se_times
  )
}

test_that("a GAM is a cubic regression spline of dimension 10 fitted by REML", {
  skip_if_not_installed("mgcv")
  fit <- interval_of(response, "gam")
  data <- data.frame(x = dose, y = response)
  model <- mgcv::gam(y ~ s(x, bs = "cr", k = 10), method = "REML", data = data)
  p <- stats::predict(model, grid, se.fit = TRUE)
  times <- stats::qt(0.975, model[["df.residual"]])
  expect_equal(fit[["fitted"]], as.numeric(p[["fit"]]))
  expect_equal(fit[["lower"]], as.numeric(p[["fit"]] - times * p[["se.fit"]]))
  expect_equal(fit[["upper"]], as.numeric(p[["fit"]] + times * p[["se.fit"]]))
  # fit_params set another basis and another criterion.
  other <- interval_of(response, "gam", list(bs = "tp", k = 6, method = "ML"))
  model <- mgcv::gam(y ~ s(x, bs = "tp", k = 6), method = "ML", data = data)
  expect_equal(other[["fitted"]], as.numeric(stats::predict(model, grid)))
})

test_that("the interval of a binomial and a Poisson fit stands on the link", {
  counts <- stats::rpois(120, exp(dose / 5))
  cases <- list(
    list(y = event, family = "binomial", inverse = stats::plogis),
    list(y = counts, family = "poisson", inverse = exp)
  )
  for (case in cases) {
    fit <- interval_of(case[["y"]], "glm", list(family = case[["family"]]))
    model <- stats::glm(
      y ~ x,
      family = case[["family"]],
      data = data.frame(x = dose, y = case[["y"]])
    )
    p <- stats::predict(model, grid, se.fit = TRUE)
    margin <- 1.959963984540054 * p[["se.fit"]]
    expect_equal(fit[["lower"]], unname(case[["inverse"]](p[["fit"]] - margin)))
    expect_equal(fit[["upper"]], unname(case[["inverse"]](p[["fit"]] + margin)))
    expect_null(fit[["rsq"]])
  }
  binomial <- interval_of(event, "glm", list(family = "binomial"))
  expect_true(all(binomial[["lower"]] > 0 & binomial[["upper"]] < 1))
})

test_that("an estimated dispersion takes the t quantile", {
  fit <- interval_of(response, "loess")
  model <- stats::loess(y ~ x, data = data.frame(x = dose, y = response))
  p <- stats::predict(model, grid, se = TRUE)
  expect_equal(
    fit[["upper"]],
    unname(p[["fit"]] + stats::qt(0.975, p[["df"]]) * p[["se.fit"]])
  )
  model <- stats::glm(event ~ dose, family = "quasibinomial")
  expect_equal(se_quantile(model), stats::qt(0.975, 118))
  model <- stats::glm(event ~ dose, family = "binomial")
  expect_equal(se_quantile(model), stats::qnorm(0.975))
})

test_that("se_times replaces the quantile, and a falling link keeps the order", {
  wide <- interval_of(response, "glm", se_times = 4)
  one <- interval_of(response, "glm", se_times = 1)
  expect_equal(
    wide[["upper"]] - wide[["fitted"]],
    4 * (one[["upper"]] - one[["fitted"]])
  )
  family <- stats::Gamma()
  bounds <- fit_bounds(c(1, 2), c(0.1, 0.1), 2, family)
  expect_equal(bounds[["lower"]], c(1 / 1.2, 1 / 2.2))
  expect_equal(bounds[["upper"]], c(1 / 0.8, 1 / 1.8))
  # The interval has no upper bound beyond the pole of the inverse link.
  expect_null(fit_bounds(c(0.1, 2), c(0.1, 0.1), 2, family)[["upper"]])
  # Without residual degrees of freedom no interval is stated.
  for (times in c(NaN, Inf)) {
    expect_null(fit_bounds(c(1, 2), c(0.1, 0.1), times)[["lower"]])
  }
  for (se in c(NaN, Inf)) {
    expect_null(fit_bounds(c(1, 2), c(0.1, se), 2)[["lower"]])
  }
  expect_null(fit_bounds(800, 1, 2, stats::poisson())[["upper"]])
})

test_that("a group without a fit keeps its points, and a message names it", {
  x <- c(1:12, 1, 2)
  y <- c(sqrt(1:12), 3, 4)
  g <- rep(c("a", "b"), c(12L, 2L))
  expect_message(
    widget <- draw_scatter(x, y, group = g, fit = "glm", rsq = TRUE),
    "Drew group 'b' without a fit: A fit must have at least 3 rows"
  )
  data <- chart_data(widget)
  expect_length(data[["columns"]][["x"]], 14L)
  expect_length(data[["fits"]], if (is.data.frame(data[["fits"]])) 7L else 1L)
  skip_if_not_installed("mgcv")
  g <- rep(c("a", "b"), c(12L, 9L))
  expect_message(
    draw_line(c(1:12, 1:9), sqrt(1:21), group = g, fit = "gam"),
    "group 'b' without a fit: .*at least 10 distinct values"
  )
})

test_that("a call without any fit stops with the reason", {
  expect_error(
    draw_scatter(1:2, 1:2, fit = "glm", se = FALSE),
    "at least 3 rows",
    class = "rtemis_value_error"
  )
  skip_if_not_installed("mgcv")
  expect_error(
    draw_scatter(1:9, sqrt(1:9), fit = "gam"),
    "^`x` must have at least 10 distinct values.*fit = \"glm\"",
    class = "rtemis_value_error"
  )
  expect_s3_class(
    draw_scatter(1:9, sqrt(1:9), fit = "gam", fit_params = list(k = 5)),
    "htmlwidget"
  )
})

test_that("the legend states an R-squared of a Gaussian fit alone", {
  skip_if_no_node()
  name <- function(y, params = NULL) {
    widget <- draw_scatter(
      dose,
      y,
      fit = "glm",
      fit_params = params,
      rsq = TRUE
    )
    raw_option(widget)[["series"]][[1L]][["name"]] %||% ""
  }
  expect_match(name(response), "R\u00b2 = ")
  expect_no_match(name(event, list(family = "binomial")), "R\u00b2")
})

test_that("a loess fit to few rows draws its curve without a band", {
  x <- c(1, 2, 3, 4, 5, 6)
  y <- c(2, 1, 4, 3, 6, 5)
  for (n in 4:6) {
    curve <- suppressWarnings(fit_model_values(
      data.frame(x = x[seq_len(n)]),
      y[seq_len(n)],
      data.frame(x = c(1, 2.5)),
      "loess",
      TRUE,
      NULL
    ))
    expect_true(all(is.finite(curve[["fitted"]])))
    expect_null(curve[["lower"]])
    expect_null(curve[["upper"]])
  }
})

test_that("a loess fit above the limit of its band draws its curve alone", {
  local_mocked_bindings(MOST_LOESS_BAND_ROWS = 30L)
  n <- c(a = 31L, b = 30L, c = 40L)
  data <- data.frame(x = unlist(lapply(n, seq_len)), g = rep(names(n), n))
  data[["y"]] <- sin(data[["x"]] / 5)
  config <- ScatterConfig(x = "x", y = "y", group = "g", fit = "loess")
  expect_message(
    curves <- fit_curves(config, data),
    paste0(
      "without a band for group 'a' \\(31 rows\\); group 'c' \\(40 rows\\)\\.",
      ".*at most 30 rows in one fit.*`fit = \"gam\"`"
    )
  )
  expect_identical(
    vapply(curves, function(curve) is.null(curve[["lower"]]), logical(1L)),
    c(TRUE, FALSE, TRUE)
  )

  one <- ScatterConfig(x = "x", y = "y", fit = "loess")
  expect_message(fit_curves(one, data), "without a band for 101 rows\\.")
  one@se <- FALSE
  expect_no_message(fit_curves(one, data))
})

test_that("a loess curve is the same with and without a band", {
  x <- data.frame(x = seq(0, 10, length.out = 80L))
  y <- sin(x[["x"]]) + rep(c(-0.2, 0.1, 0.15, -0.05), 20L)
  at <- data.frame(x = c(0, 2.2, 7.1, 10))
  banded <- fit_model_values(x, y, at, "loess", TRUE)
  alone <- fit_model_values(x, y, at, "loess", FALSE)
  expect_equal(alone[["fitted"]], banded[["fitted"]])
  expect_equal(alone[["rsq"]], banded[["rsq"]])
  expect_null(alone[["lower"]])
})

test_that("residual degrees of freedom left by rounding give no quantile", {
  # Platforms round the sums of a saturated fit to different values near 0.
  loess_model <- function(one, two) {
    structure(
      list(one.delta = one, two.delta = two, residuals = numeric(6L)),
      class = "loess"
    )
  }
  for (sum in list(0, NaN, 1e-300, 8.9e-16, -8.9e-16)) {
    expect_identical(se_quantile(loess_model(sum, sum)), NaN)
  }
  # Their ratio alone would read as 1 degree of freedom.
  expect_identical(se_quantile(loess_model(1e-15, 1e-30)), NaN)
  expect_equal(se_quantile(loess_model(3, 2)), stats::qt(0.975, 4.5))

  gaussian_model <- function(df) {
    list(
      family = stats::gaussian(),
      df.residual = df,
      residuals = numeric(6L)
    )
  }
  for (df in list(0, NaN, 1e-300, -8.9e-16)) {
    expect_identical(se_quantile(gaussian_model(df)), NaN)
  }
  expect_equal(se_quantile(gaussian_model(4)), stats::qt(0.975, 4))
})

test_that("a saturated fit has no band at a given multiplier", {
  # Rounding can leave the standard errors of a saturated loess fit finite.
  x <- c(1, 2, 3, 4, 5, 6)
  y <- c(2, 1, 4, 3, 6, 5)
  curve <- suppressWarnings(fit_model_values(
    data.frame(x = x),
    y,
    data.frame(x = c(1, 2.5)),
    "loess",
    TRUE,
    NULL,
    se_times = 2
  ))
  expect_null(curve[["lower"]])
})
