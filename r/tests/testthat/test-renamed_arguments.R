# test-renamed_arguments.R
# ::rtemis.draw::
# 2026- EDG rtemis.org

# The arguments that 0.6.0 takes by their old names as well, with a warning.
RENAMED <- list(
  draw_heatmap = c("colorbar_orient", "zlim"),
  draw_spectrogram = c("colormap_reverse", "zlim"),
  draw_sankey = "orient",
  setup_HeatmapConfig = c("colorbar_orient", "zlim"),
  setup_SpectrogramConfig = c("colormap_reverse", "zlim"),
  setup_SankeyConfig = "orient",
  theme_light = "color",
  theme_dark = "color"
)

# The config that a widget sends to its builder.
sent_config <- function(widget) widget[["x"]][["build"]][["config"]]

flow_links <- data.frame(source = "A", target = "B", value = 1)
signal <- sin(1:2000 / 3)

test_that("an old name sets the argument of the new name and warns", {
  expect_warning(
    old <- draw_sankey(flow_links, orient = "vertical"),
    paste(
      "`orient` is now `orientation`; the next release of rtemis.draw removes",
      "`orient`."
    ),
    fixed = TRUE
  )
  expect_identical(
    sent_config(old),
    sent_config(draw_sankey(flow_links, orientation = "vertical"))
  )
  expect_warning(
    old <- draw_spectrogram(
      signal,
      sample_rate = 1000,
      verbosity = 0L,
      colormap_reverse = TRUE
    ),
    "`colormap_reverse` is now `reverse_colormap`",
    fixed = TRUE
  )
  expect_true(sent_config(old)[["reverse_colormap"]])
  for (theme in list(theme_light, theme_dark)) {
    expect_warning(
      old <- theme(color = c("#112233", "#445566")),
      "`color` is now `palette`",
      fixed = TRUE
    )
    expect_identical(old, theme(palette = c("#112233", "#445566")))
  }
})

test_that("colormap = \"diverging\" of a spectrogram draws the colors of the theme", {
  expect_warning(
    old <- draw_spectrogram(
      signal,
      sample_rate = 1000,
      verbosity = 0L,
      colormap = "diverging"
    ),
    "`colormap = \"diverging\"` is now `colormap = \"theme\"`",
    fixed = TRUE
  )
  expect_identical(sent_config(old)[["colormap"]], "theme")
})

test_that("colorbar_orient places a horizontal scale below the cells", {
  x <- matrix(1:4, 2L)
  expect_warning(
    below <- draw_heatmap(x, colorbar_orient = "horizontal"),
    "`legend_orientation`, with `legend_position = \"bottom\"`",
    fixed = TRUE
  )
  expect_identical(
    sent_config(below),
    sent_config(draw_heatmap(
      x,
      legend_orientation = "horizontal",
      legend_position = "bottom"
    ))
  )
  expect_warning(
    top <- draw_heatmap(
      x,
      colorbar_orient = "horizontal",
      legend_position = "top"
    ),
    "`colorbar_orient` is now `legend_orientation`;",
    fixed = TRUE
  )
  expect_identical(sent_config(top)[["legend_position"]], "top")
  expect_warning(
    beside <- draw_heatmap(x, colorbar_orient = "vertical"),
    "`colorbar_orient` is now `legend_orientation`;",
    fixed = TRUE
  )
  expect_identical(sent_config(beside)[["legend_position"]], "right")
})

test_that("zlim sets the limits of a color scale", {
  x <- matrix(1:4, 2L)
  warned <- "`zlim` is now `value_limits`"
  expect_warning(old <- draw_heatmap(x, zlim = c(0, 5)), warned, fixed = TRUE)
  expect_identical(
    sent_config(old),
    sent_config(draw_heatmap(x, value_limits = c(0, 5)))
  )
  expect_warning(
    old <- draw_spectrogram(
      signal,
      sample_rate = 1000,
      verbosity = 0L,
      zlim = c(-60, 0)
    ),
    warned,
    fixed = TRUE
  )
  expect_equal(unlist(sent_config(old)[["value_limits"]]), c(-60, 0))
  for (setup in list(setup_HeatmapConfig, setup_SpectrogramConfig)) {
    expect_warning(config <- setup(zlim = c(0, 5)), warned, fixed = TRUE)
    expect_identical(config, setup(value_limits = c(0, 5)))
    expect_error(
      setup(value_limits = c(0, 5), zlim = c(0, 5)),
      "must not be given together"
    )
  }
  # The 3D scatter chart has a z axis.
  expect_no_warning(setup_Scatter3DConfig(zlim = c(0, 5)))
})

test_that("an abbreviated clustering method is its full name, with a warning", {
  x <- matrix(c(1, 4, 2, 8, 5, 7, 3, 9, 6, 1, 2, 5), nrow = 4L)
  expect_warning(
    old <- draw_heatmap(x, cluster_rows = TRUE, dist_method = "man"),
    "`dist_method = \"man\"` is now `dist_method = \"manhattan\"`",
    fixed = TRUE
  )
  expect_identical(
    sent_config(old),
    sent_config(draw_heatmap(x, cluster_rows = TRUE, dist_method = "manhattan"))
  )
  expect_warning(
    config <- setup_HeatmapConfig(hclust_method = "ward"),
    "`hclust_method = \"ward\"` is now `hclust_method = \"ward.D\"`",
    fixed = TRUE
  )
  expect_identical(config, setup_HeatmapConfig(hclust_method = "ward.D"))
  expect_no_warning(setup_HeatmapConfig(hclust_method = "ward.D2"))
})

test_that("the setup functions take the old names, and record them as given", {
  expect_warning(
    config <- setup_SankeyConfig(orient = "vertical"),
    "`orient` is now `orientation`",
    fixed = TRUE
  )
  expect_identical(config, setup_SankeyConfig(orientation = "vertical"))
  expect_warning(
    config <- setup_SpectrogramConfig(colormap_reverse = TRUE),
    "`colormap_reverse` is now `reverse_colormap`",
    fixed = TRUE
  )
  expect_identical(config, setup_SpectrogramConfig(reverse_colormap = TRUE))
  expect_warning(
    config <- setup_SpectrogramConfig(colormap = "diverging"),
    "`colormap = \"theme\"`",
    fixed = TRUE
  )
  expect_identical(config, setup_SpectrogramConfig(colormap = "theme"))
  expect_warning(
    config <- setup_HeatmapConfig(colorbar_orient = "horizontal"),
    "with `legend_position = \"bottom\"`",
    fixed = TRUE
  )
  expect_identical(
    config,
    setup_HeatmapConfig(
      legend_orientation = "horizontal",
      legend_position = "bottom"
    )
  )
  expect_error(
    setup_SankeyConfig(orientation = "vertical", orient = "vertical"),
    "must not be given together"
  )
})

test_that("an argument given by both names stops the call", {
  both <- "must not be given together"
  expect_error(
    draw_sankey(flow_links, orientation = "vertical", orient = "vertical"),
    both,
    class = "rtemis_value_error"
  )
  expect_error(
    draw_spectrogram(signal, reverse_colormap = TRUE, colormap_reverse = TRUE),
    both
  )
  expect_error(
    draw_heatmap(
      matrix(1:4, 2L),
      legend_orientation = "vertical",
      colorbar_orient = "vertical"
    ),
    both
  )
  expect_error(theme_light(palette = "#112233", color = "#112233"), both)
  expect_error(theme_dark(palette = "#112233", color = "#112233"), both)
})

test_that("the old names stand last, and none stands after 0.6.0", {
  standing <- character()
  for (name in names(RENAMED)) {
    arguments <- names(formals(get(name, envir = asNamespace("rtemis.draw"))))
    old <- intersect(RENAMED[[name]], arguments)
    expect_identical(utils::tail(arguments, length(old)), old)
    if (length(old) > 0L) {
      standing <- c(standing, paste0("`", old, "` of ", name, "()"))
    }
  }
  is_later <- utils::packageVersion("rtemis.draw") > "0.6.0"
  expect_true(
    !is_later || length(standing) == 0L,
    label = paste0(
      "The old names leave after 0.6.0. Remove ",
      paste(standing, collapse = ", "),
      ", `colormap = \"diverging\"` of a spectrogram, the helpers ",
      "renamed_*() and warn_renamed(), RENAMED_MEMBERS, and this file. ",
      "The state"
    )
  )
})
