# test-caption.R
# ::rtemis.draw::
# 2026- EDG rtemis.org

# The caption of the charts with axes: a property of their configs, and an
# argument of their functions.

CAPTIONED <- list(
  LineConfig,
  BarConfig,
  ScatterConfig,
  BoxplotConfig,
  HistogramConfig,
  DensityConfig,
  HeatmapConfig,
  SpectrogramConfig,
  SurvivalConfig,
  ROCConfig,
  PRConfig,
  CalibrationConfig,
  SignificanceConfig
)

test_that("each chart with axes has a caption, unset by default", {
  for (cls in CAPTIONED) {
    setup <- get(paste0("setup_", cls@name))
    expect_null(setup()@caption)
    config <- setup(caption = "Source: survey")
    expect_identical(config@caption, "Source: survey")
    expect_identical(config@origin[["caption"]], "user")
    expect_identical(config_members(config)[["caption"]], "Source: survey")
    expect_error(setup(caption = 1))
    expect_error(setup(caption = c("a", "b")))
  }
})

test_that("a chart without axes has no caption", {
  expect_false("caption" %in% names(ChartConfig@properties))
  expect_false("caption" %in% names(PieConfig@properties))
})

test_that("each function hands its caption to the chart", {
  skip_if_no_node()
  time <- seq(0, 1, length.out = 512L)
  charts <- list(
    line = draw_line(1:3, 1:3, caption = "Below"),
    bar = draw_bar(c("a", "b"), 1:2, caption = "Below"),
    scatter = draw_scatter(1:3, 1:3, caption = "Below"),
    fit = draw_fit(1:9, c(2, 1, 4, 3, 6, 5, 8, 7, 9), caption = "Below"),
    boxplot = draw_boxplot(1:9, caption = "Below"),
    violin = draw_violin(1:9, caption = "Below"),
    histogram = draw_histogram(1:9, caption = "Below"),
    density = draw_density(1:9 / 2, caption = "Below"),
    heatmap = draw_heatmap(matrix(1:4, 2L), caption = "Below"),
    spectrogram = draw_spectrogram(
      sin(2 * pi * 50 * time),
      sample_rate = 512,
      caption = "Below"
    ),
    survival = draw_survival(
      data.frame(time = c(0, 2, 5), survival = c(1, 0.6, 0.2)),
      caption = "Below"
    ),
    roc = draw_roc(c(0, 0, 1, 1), c(.1, .4, .35, .8), caption = "Below"),
    pr = draw_pr(c(0, 0, 1, 1), c(.1, .4, .35, .8), caption = "Below"),
    calibration = draw_calibration(
      rep(c(0, 1), 10L),
      seq(.05, .95, length.out = 20L),
      caption = "Below"
    ),
    volcano = draw_volcano(c(-1, 0, 2), c(.01, .5, .02), caption = "Below")
  )
  for (name in names(charts)) {
    title <- raw_option(charts[[name]])[["title"]]
    # The title component is a list of components where a caption is set.
    drawn <- Filter(\(one) identical(one[["id"]], "rtemis-caption"), title)
    expect_length(drawn, 1L)
    expect_identical(drawn[[1L]][["subtext"]], "Below", info = name)
  }
})
