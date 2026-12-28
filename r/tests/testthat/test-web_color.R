# test-web_color.R
# ::rtemis.draw::
# 2026- EDG rtemis.org

test_that("web_color() writes names and short codes as hex codes", {
  expect_identical(
    web_color(c(a = "Light Blue", b = "steelblue4", c = "teal", d = "#abc")),
    c(a = "#ADD8E6", b = "#36648B", c = "#008080", d = "#AABBCC")
  )
  # CSS and R give these names different colors; the CSS color is drawn.
  expect_identical(
    web_color(c("gray", "grey", "green", "maroon", "purple")),
    c("#808080", "#808080", "#008000", "#800000", "#800080")
  )
  kept <- c("transparent", "#FF000080", "rgb(1, 2, 3)", "rgba(0,0,0,.7)")
  expect_identical(web_color(kept), kept)
  expect_true(all(is.na(web_color(c(
    "viridis",
    "1",
    "",
    "rgb(1 2 3)",
    "hsl(9,5%,5%)"
  )))))
})


test_that("a config, a layer, a theme, and an option refuse a wrong color", {
  xy <- list(x = "u", y = "v")
  line <- function(...) do.call(setup_LineConfig, c(xy, list(...)))
  expect_error(line(palette = c("red", "rde")), "@palette must hold .*'rde'")
  expect_error(line(palette = "Dark 3"), "hcl.colors\\(9, \"Dark 3\"\\)")
  expect_error(
    setup_HeatmapConfig(colormap = "Blues 3"),
    "one of magma.* Write a scheme as `hcl.colors\\(9, \"Blues 3\"\\)`"
  )
  for (name in COLORMAP_NAMES) {
    expect_no_error(setup_HeatmapConfig(colormap = name))
    expect_no_error(setup_ScatterConfig(colormap = name))
  }
  expect_error(setup_ConfusionConfig(correct_color = "gren"), "must be a hex")
  expect_error(theme_light(bg_color = "whte"), "@bg_color must be a hex")
  expect_error(A3Theme(variant_color = "x1"), "@variant_color")
  expect_error(FitLayer(x = 1:2, y = 1:2, color = "x1"), "@color")
  expect_error(PeleOption(source = "graph TD", critical_color = "x1"), "@crit")
  sankey <- function(color) {
    setup_SankeyConfig("a", "b", "v", link_color = color)
  }
  expect_error(sankey("srce"), "@link_color")
  for (color in c("gradient", "source", "target", "steelblue4")) {
    expect_no_error(sankey(color))
  }
  expect_no_error(setup_SpectrogramConfig(colormap = "magma"))
  expect_no_error(setup_ScatterConfig(x = "u", y = "v", color = "column"))
})


test_that("a chart draws every color name of R", {
  skip_if_no_node()
  option <- built_option(draw_line(1:2, 1:2, palette = "steelblue4"))
  expect_identical(
    option[["series"]][[1L]][["itemStyle"]][["color"]],
    "#36648B"
  )
  x <- matrix(as.numeric(1:4), 2)
  option <- built_option(draw_heatmap(x, colormap = c("white", "tomato3")))
  expect_identical(
    unlist(option[["visualMap"]][["inRange"]][["color"]]),
    c("#FFFFFF", "#CD4F39")
  )
  # A scheme's name stands for its 256 colors.
  scheme <- built_option(draw_heatmap(x, colormap = "viridis"))
  colors <- unlist(scheme[["visualMap"]][["inRange"]][["color"]])
  expect_length(colors, 256L)
  scheme <- built_option(
    draw_heatmap(x, colormap = "viridis", reverse_colormap = TRUE)
  )
  expect_identical(
    unlist(scheme[["visualMap"]][["inRange"]][["color"]]),
    rev(colors)
  )
  # The scale of a heatmap mixes the theme's colors.
  theme <- theme_light(bg_color = "white", positive_color = "steelblue4")
  expect_no_error(built_option(draw_heatmap(x, theme = theme)))
  expect_identical(to_list(theme)[["bg_color"]], "#FFFFFF")
  # `rgb()` text mixes as the hex code of the same color.
  scale <- function(...) {
    built <- built_option(draw_spectrogram(x, colormap = c(...)))
    built[["visualMap"]][["inRange"]][["color"]]
  }
  expect_identical(scale("rgb(0, 0, 255)", "#fff"), scale("blue", "white"))
  box <- built_option(draw_boxplot(1:9, palette = "steelblue"))
  expect_true("rgba(70, 130, 180, 0.25)" %in% unlist(box[["series"]]))
})
