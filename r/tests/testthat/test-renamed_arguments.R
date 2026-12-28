# test-renamed_arguments.R
# ::rtemis.draw::
# 2026- EDG rtemis.org

# The arguments that 0.6.0 takes by their old names as well, with a warning.
RENAMED <- list(
  draw_heatmap = "colorbar_orient",
  draw_spectrogram = "colormap_reverse",
  draw_sankey = "orient",
  setup_HeatmapConfig = "colorbar_orient",
  setup_SpectrogramConfig = "colormap_reverse",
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

test_that("each old name stands last, and none stands after 0.6.0", {
  standing <- character()
  for (name in names(RENAMED)) {
    arguments <- names(formals(get(name, envir = asNamespace("rtemis.draw"))))
    if (RENAMED[[name]] %in% arguments) {
      expect_identical(arguments[[length(arguments)]], RENAMED[[name]])
      standing <- c(standing, paste0("`", RENAMED[[name]], "` of ", name, "()"))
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
