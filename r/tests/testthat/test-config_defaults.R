# test-config_defaults.R
# A member left out of a config takes the default of the R class in the
# @rtemis/draw builder too, so a config document draws one chart in every host.
# `point_size` of a scatter chart with `size` is the exception: left out, the
# largest symbol follows the width of the plot.

test_that("the builders apply the defaults of the config classes", {
  skip_if_no_node()
  set.seed(1)
  n <- 40L
  v <- stats::rnorm(n)
  g <- rep(c("a", "b"), n / 2)
  p <- stats::plogis(v)
  labels <- factor(rep(c("yes", "no"), n / 2), levels = c("yes", "no"))
  parts <- data.frame(name = c("a", "b", "c"), value = 3:1)
  tree <- data.frame(top = "t", name = "a", u = 3, v = 2, w = 1)
  widgets <- list(
    draw_scatter(v, rev(v), group = g, size = abs(v), fit = "glm"),
    draw_scatter(v, rev(v), color = v),
    draw_scatter3d(v, rev(v), p, group = g),
    draw_line(1:n, v, group = NULL, fit = "glm"),
    draw_line(1:4, list(a = 1:4, b = 4:1), area = TRUE, stack = TRUE),
    draw_bar(c("a", "b"), list(u = 1:2, v = 2:1)),
    draw_boxplot(split(v, g)),
    draw_histogram(v, group = g, density = TRUE),
    draw_density(v, group = g),
    draw_ts(v, time = 1:n, roll_fn = "mean"),
    draw_heatmap(matrix(v, 8), cluster_rows = TRUE, cluster_cols = TRUE),
    draw_confusion(labels, rev(labels)),
    draw_roc(labels, p),
    draw_pr(labels, p),
    draw_calibration(labels, p),
    draw_survival(data.frame(
      time = 0:3,
      survival = c(1, 0.8, 0.5, 0.4),
      lower = c(1, 0.6, 0.3, 0.2),
      upper = c(1, 1, 0.8, 0.7)
    )),
    draw_volcano(v, p, xnames = paste0("g", seq_len(n))),
    draw_manhattan(v, p, xnames = paste0("g", seq_len(n))),
    draw_pairs(data.frame(v = v, p = p, g = g)),
    draw_pie(parts[["value"]], parts[["name"]]),
    draw_gantt(data.frame(label = c("a", "b"), start = 0:1, end = 2:3)),
    draw_spectrogram(sin(1:2000 / 3), sample_rate = 1000),
    draw(setup_RadarConfig(indicators = c("u", "v", "w")), data = tree),
    draw(setup_FunnelConfig(labels = "name", values = "u"), data = tree),
    draw(
      setup_TreemapConfig(levels = c("top", "name"), value = "u"),
      data = tree
    ),
    draw(
      setup_SunburstConfig(levels = c("top", "name"), value = "u"),
      data = tree
    ),
    draw_sankey(data.frame(source = "a", target = c("b", "c"), value = 1:2))
  )
  registry <- chart_registry()
  cases <- lapply(widgets, function(widget) {
    build <- widget[["x"]][["build"]]
    default <- config_members(registry[[build[["type"]]]][["cls"]]())
    config <- build[["config"]]
    at_default <- vapply(
      names(config),
      function(name) identical(config[[name]], default[[name]]),
      logical(1L)
    )
    c(
      build[c("type", "data", "config", "appearance")],
      list(defaults = I(names(config)[at_default]))
    )
  })
  input <- tempfile(fileext = ".json")
  on.exit(unlink(input), add = TRUE)
  jsonlite::write_json(
    list(cases = cases),
    input,
    auto_unbox = TRUE,
    na = "null",
    null = "null",
    digits = I(16)
  )
  out <- system2(
    Sys.which("node"),
    shQuote(c(
      test_path("fixtures", "config_defaults.js"),
      input,
      system.file(
        "htmlwidgets/lib/draw/rtemis-draw-builders.js",
        package = "rtemis.draw"
      )
    )),
    stdout = TRUE
  )
  out <- jsonlite::fromJSON(out)
  expect_length(out[["types"]], length(widgets))
  expect_identical(as.character(out[["differ"]]), "scatter: point_size")
})
