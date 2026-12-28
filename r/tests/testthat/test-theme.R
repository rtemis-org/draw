# test-theme.R
# ::rtemis.draw::
# 2026- EDG rtemis.org

# The theme token document (Theme), the built-in themes, the deprecated
# arguments, and the projection @rtemis/draw makes of R's documents.

# The ECharts theme objects the bundled @rtemis/draw projects from `themes`.
project_themes <- function(themes) {
  path <- tempfile(fileext = ".json")
  on.exit(unlink(path), add = TRUE)
  jsonlite::write_json(
    list(
      builders = system.file(
        "htmlwidgets/lib/draw/rtemis-draw-builders.js",
        package = "rtemis.draw"
      ),
      themes = lapply(themes, to_list)
    ),
    path,
    auto_unbox = TRUE,
    null = "null"
  )
  output <- system2(
    Sys.which("node"),
    c(shQuote(test_path("fixtures", "theme_projection.js")), shQuote(path)),
    stdout = TRUE,
    stderr = TRUE
  )
  jsonlite::fromJSON(paste(output, collapse = ""), simplifyVector = FALSE)
}

# -- Theme -----------------------------------------------------------------------

test_that("Theme() holds the light theme's tokens", {
  th <- Theme()
  expect_true(S7::S7_inherits(th, Theme))
  out <- to_list(th)
  expect_identical(out[["scheme"]], "light")
  expect_identical(out[["base_font_size"]], 14)
  expect_identical(out[["bg_color"]], "#ffffff")
  expect_identical(out[["fg_color"]], "rgba(0, 0, 0, 0.7)")
  expect_identical(as.character(out[["palette"]]), unname(rtemis_colors))
  expect_identical(out[["negative_color"]], SIGN_COLORS[["negative"]])
  # Unset tokens are left out of the document.
  expect_false(any(c("font_family", "title_color", "echarts") %in% names(out)))
})

test_that("to_list() writes the token document under the tokens' names", {
  th <- Theme(
    palette = "#123456",
    font_family = "Geist",
    font_weight = 500,
    grid_opacity = 0.5,
    grid_style = "dashed",
    axis_label_gap = 0.5,
    axis_name_gap = 0.625,
    axis_name_location = "middle",
    show_axis_lines = FALSE,
    colorbar_font_size = 11,
    echarts = list(title = list(textStyle = list(fontSize = 20)))
  )
  out <- to_list(th)
  expect_false(out[["show_axis_lines"]])
  expect_identical(out[["colorbar_font_size"]], 11)
  expect_identical(out[["font_family"]], "Geist")
  expect_identical(out[["font_weight"]], 500)
  expect_identical(out[["grid_style"]], "dashed")
  expect_identical(out[["axis_name_location"]], "middle")
  expect_identical(out[["echarts"]][["title"]][["textStyle"]][["fontSize"]], 20)
  # A one-color palette is still an array in JSON.
  json <- jsonlite::toJSON(out, auto_unbox = TRUE)
  expect_match(json, '"palette":["#123456"]', fixed = TRUE)
})

test_that("Theme validates its tokens", {
  expect_error(Theme(scheme = "sepia"))
  expect_error(Theme(base_font_size = 0))
  expect_error(Theme(font_weight = 2000))
  expect_error(Theme(grid_opacity = 1.5))
  expect_error(Theme(grid_style = "wavy"))
  expect_error(Theme(axis_name_location = "left"))
  expect_error(Theme(show_axis_lines = "no"))
  expect_error(Theme(colorbar_font_size = 0))
  expect_error(Theme(palette = character()))
  expect_error(Theme(palette = 123))
  expect_error(Theme(font_family = ""))
})

test_that("deprecated Theme() arguments map to tokens and the ECharts patch", {
  expect_warning(
    th <- Theme(
      color = c("#5470c6", "#91cc75"),
      background_color = "#fafafa",
      text_style = TextStyle(font_size = 14),
      title = list(textStyle = list(fontSize = 20)),
      category_axis = list(splitLine = list(show = TRUE)),
      data_zoom = list(fillerColor = "#777777")
    ),
    "Deprecated `Theme\\(\\)` argument"
  )
  expect_identical(th@palette, c("#5470c6", "#91cc75"))
  expect_identical(th@bg_color, "#fafafa")
  expect_identical(th@echarts[["textStyle"]][["fontSize"]], 14)
  expect_identical(th@echarts[["title"]][["textStyle"]][["fontSize"]], 20)
  expect_identical(th@echarts[["categoryAxis"]][["splitLine"]][["show"]], TRUE)
  expect_identical(th@echarts[["dataZoom"]][["fillerColor"]], "#777777")
  # The old properties are gone.
  expect_error(th@background_color)
})

test_that("a list theme is deprecated and becomes a Theme", {
  expect_warning(th <- as_theme(list(bg_color = "#202830")), "deprecated")
  expect_identical(th@bg_color, "#202830")
  expect_warning(
    th <- as_theme(list(backgroundColor = "#202830")),
    "deprecated"
  )
  expect_identical(th@scheme, "light")
  expect_identical(th@echarts[["backgroundColor"]], "#202830")
  expect_null(as_theme(NULL))
  expect_identical(as_theme(NA), NA)
  expect_error(as_theme("dark"), class = "rtemis_type_error")
})

# -- Built-in themes -----------------------------------------------------------

test_that("theme_light() and theme_dark() state their scheme and colors", {
  old <- options(rtemis.font_family = NULL)
  on.exit(options(old), add = TRUE)
  light <- theme_light()
  expect_identical(light@scheme, "light")
  expect_identical(light@bg_color, "#ffffff")
  expect_null(light@font_family)
  dark <- theme_dark(base_font_size = 14, grid_style = "dotted")
  expect_identical(dark@scheme, "dark")
  expect_identical(dark@bg_color, "#181818")
  expect_identical(dark@fg_color, "rgba(255, 255, 255, 0.7)")
  expect_identical(dark@grid_color, "rgba(255, 255, 255, 0.1)")
  expect_identical(dark@base_font_size, 14)
  expect_identical(dark@grid_style, "dotted")
})

test_that("the rtemis.font_family option sets the theme font", {
  old <- options(rtemis.font_family = "Geist")
  on.exit(options(old), add = TRUE)
  for (th in list(theme_light(), theme_dark())) {
    expect_identical(th@font_family, "Geist")
  }
  # An explicit argument takes precedence over the option.
  expect_identical(
    theme_light(font_family = "Arial, sans-serif")@font_family,
    "Arial, sans-serif"
  )
  options(rtemis.font_family = 12)
  expect_error(theme_light())
})

# -- Projection ------------------------------------------------------------------

test_that("@rtemis/draw projects R's theme documents to ECharts themes", {
  skip_if_no_node()
  old <- options(rtemis.font_family = "Geist")
  on.exit(options(old), add = TRUE)
  out <- project_themes(list(
    theme_light(),
    theme_dark(),
    theme_light(echarts = list(title = list(textStyle = list(fontSize = 30))))
  ))
  light <- out[[1L]]
  dark <- out[[2L]]
  expect_identical(light[["backgroundColor"]], "#ffffff")
  expect_identical(
    light[["textStyle"]][["fontFamily"]],
    paste0("Geist, ", DEFAULT_FONT_FAMILY)
  )
  expect_identical(light[["textStyle"]][["fontSize"]], 14L)
  expect_identical(light[["title"]][["textStyle"]][["fontSize"]], 17L)
  expect_false(light[["categoryAxis"]][["splitLine"]][["show"]])
  # Neutral zoom sliders, by scheme.
  expect_identical(light[["dataZoom"]][["handleStyle"]][["color"]], "#ffffff")
  expect_identical(dark[["dataZoom"]][["handleStyle"]][["color"]], "#303030")
  # The radar coordinate system takes the axis and grid colors.
  expect_identical(dark[["radar"]][["symbol"]], "circle")
  expect_identical(
    dark[["radar"]][["axisLine"]][["lineStyle"]][["color"]],
    "rgba(255, 255, 255, 0.3)"
  )
  expect_null(light[["radar"]][["splitLine"]])
  # The ECharts patch merges over the projection.
  patched <- out[[3L]][["title"]][["textStyle"]]
  expect_identical(patched[["fontSize"]], 30L)
  expect_identical(patched[["color"]], "rgba(0, 0, 0, 0.7)")
})

test_that("neutral slider themes survive native rendering and allow chart overrides", {
  skip_if_no_node()
  path <- tempfile(fileext = ".json")
  on.exit(unlink(path), add = TRUE)
  jsonlite::write_json(
    list(
      echarts = system.file(
        "htmlwidgets/lib/echarts/echarts.min.js",
        package = "rtemis.draw"
      ),
      builders = system.file(
        "htmlwidgets/lib/draw/rtemis-draw-builders.js",
        package = "rtemis.draw"
      ),
      themes = list(to_list(theme_light()), to_list(theme_dark()))
    ),
    path,
    auto_unbox = TRUE,
    null = "null"
  )
  output <- system2(
    Sys.which("node"),
    c(shQuote(test_path("fixtures", "slider_theme.js")), shQuote(path)),
    stdout = TRUE,
    stderr = TRUE
  )
  expect_null(attr(output, "status"), info = paste(output, collapse = "\n"))
  expect_match(paste(output, collapse = "\n"), "Neutral slider themes")
})

# -- Font family -------------------------------------------------------------------

test_that("font_stack appends the system UI fallback to a font family", {
  expect_identical(font_stack(NULL), DEFAULT_FONT_FAMILY)
  expect_identical(font_stack("Geist"), paste0("Geist, ", DEFAULT_FONT_FAMILY))
  expect_identical(font_stack("Geist, sans-serif"), "Geist, sans-serif")
  expect_identical(font_stack("Geist, system-ui"), "Geist, system-ui")
  expect_identical(
    font_stack("Source Sans 3"),
    paste0("'Source Sans 3', ", DEFAULT_FONT_FAMILY)
  )
  expect_identical(
    font_stack("var(--font-sans), sans-serif"),
    "var(--font-sans), sans-serif"
  )
  expect_identical(
    font_stack("\"Helvetica Neue\", Arial"),
    paste0("\"Helvetica Neue\", Arial, ", DEFAULT_FONT_FAMILY)
  )
})

test_that("font_stack rejects anything but a nonempty string", {
  for (bad in list(1, NA_character_, "", " , ", c("Geist", "Arial"))) {
    expect_error(font_stack(bad), class = "rtemis_type_error")
  }
})

test_that("font_stack_entries returns unquoted family names", {
  expect_identical(
    font_stack_entries("'Source Sans 3', \"Geist\", sans-serif"),
    c("Source Sans 3", "Geist", "sans-serif")
  )
})

# -- Record ------------------------------------------------------------------------

test_that("a theme record resolves the derived tokens and validates", {
  skip_if_not_installed("jsonvalidate", "1.5.0")
  record <- theme_record(theme_dark(base_font_size = 14))
  expect_identical(record[["title_font_size"]], 17)
  expect_identical(record[["legend_color"]], "rgba(255, 255, 255, 0.7)")
  expect_identical(record[["font_family"]], DEFAULT_FONT_FAMILY)
  expect_null(record[["font_weight"]])
  expect_identical(record[["origin"]][["base_font_size"]], "user")
  expect_identical(record[["origin"]][["title_font_size"]], "derived")
  expect_identical(record[["origin"]][["bg_color"]], "default")
  expect_identical(record[["writer"]][["name"]], "rtemis.draw")
  schema <- theme_schema("https://example.org/theme", complete = TRUE)
  expect_true(jsonvalidate::json_validate(
    jsonlite::toJSON(record, auto_unbox = TRUE, null = "null", digits = I(17)),
    jsonlite::toJSON(schema, auto_unbox = TRUE, null = "null"),
    engine = "ajv"
  ))
  # The automatic theme is recorded as light, every token a default.
  automatic <- theme_record(NULL)
  expect_identical(automatic[["scheme"]], "light")
  expect_false(any(unlist(automatic[["origin"]]) == "user"))
})

test_that("title_position places the title of a chart at its top", {
  expect_identical(to_list(theme_light())[["title_position"]], "left")
  expect_identical(
    to_list(theme_dark(title_position = "right"))[["title_position"]],
    "right"
  )
  expect_error(Theme(title_position = "middle"), "title_position")
  skip_if_no_node()
  out <- project_themes(list(Theme(), theme_light(title_position = "center")))
  expect_identical(out[[1L]][["title"]][["left"]], "left")
  expect_identical(out[[2L]][["title"]][["left"]], "center")
})

test_that("title_align_to names what the title aligns with", {
  expect_identical(to_list(theme_light())[["title_align_to"]], "plot_area")
  expect_identical(
    to_list(theme_dark(title_align_to = "chart"))[["title_align_to"]],
    "chart"
  )
  expect_error(Theme(title_align_to = "panel"), "title_align_to")
  skip_if_no_node()
  # Where the title of an exported chart begins, by the theme.
  start <- function(align_to) {
    path <- tempfile(fileext = ".svg")
    on.exit(unlink(path), add = TRUE)
    chart <- draw_scatter(
      1:10,
      1:10,
      ylab = "Value",
      title = "Title",
      theme = theme_light(title_align_to = align_to)
    )
    save_drawing(chart, path, width = 600, height = 400)
    svg <- paste(readLines(path, warn = FALSE), collapse = "")
    text <- regmatches(svg, regexpr("<text[^>]*>Title</text>", svg))
    expect_length(text, 1L)
    x <- sub(".*translate\\(([0-9.]+).*", "\\1", text)
    as.numeric(x)
  }
  expect_lt(start("chart") + 20, start("plot_area"))
})

test_that("title_coordinates and legend_coordinates take two numbers in [0, 1]", {
  th <- theme_light(title_coordinates = c(0, 1), legend_coordinates = c(0.5, 0))
  out <- to_list(th)
  expect_identical(out[["title_coordinates"]], c(0, 1))
  expect_identical(out[["legend_coordinates"]], c(0.5, 0))
  unset <- names(to_list(theme_dark()))
  expect_false(any(c("title_coordinates", "legend_coordinates") %in% unset))
  for (wrong in list(
    0.5,
    c(0, 0.5, 1),
    c(0, 1.2),
    c(-0.1, 0),
    c(NA, 1),
    "top"
  )) {
    expect_error(Theme(title_coordinates = wrong), "title_coordinates")
    expect_error(theme_dark(legend_coordinates = wrong), "legend_coordinates")
  }
})

# The upper left corner and the anchor of the text `text` of an exported chart.
text_place <- function(chart, text, width = 600, height = 400) {
  path <- tempfile(fileext = ".svg")
  on.exit(unlink(path), add = TRUE)
  save_drawing(chart, path, width = width, height = height)
  svg <- paste(readLines(path, warn = FALSE), collapse = "")
  tag <- regmatches(
    svg,
    regexpr(paste0("<text[^>]*>(<tspan[^>]*>)?", text, "<"), svg)
  )
  expect_length(tag, 1L)
  if (grepl("translate(", tag, fixed = TRUE)) {
    at <- sub(".*translate\\(([-0-9.]+)[ ,]+([-0-9.]+)\\).*", "\\1 \\2", tag)
  } else {
    at <- sub(".* x=\"([-0-9.]+)\" y=\"([-0-9.]+)\".*", "\\1 \\2", tag)
  }
  c(as.numeric(strsplit(at, " ", fixed = TRUE)[[1L]]), grepl("\"end\"", tag))
}

# A map of two states.
draw_states <- function(...) {
  draw_choropleth(
    data.frame(state = c("CA", "TX"), value = c(1, 2)),
    location = "state",
    value = "value",
    resolution = "state",
    ...
  )
}

test_that("title_coordinates places the title of every kind of chart", {
  skip_if_no_node()
  corner <- function(coordinates) theme_light(title_coordinates = coordinates)
  edges <- data.frame(source = c("A", "B"), target = c("B", "C"))
  charts <- list(
    scatter = \(theme) draw_scatter(1:5, 1:5, title = "Title", theme = theme),
    pie = \(theme) {
      draw_pie(c(1, 2), labels = c("a", "b"), title = "Title", theme = theme)
    },
    scatter3d = \(theme) {
      draw_scatter3d(1:3, c(2, 1, 3), 3:1, title = "Title", theme = theme)
    },
    network = \(theme) {
      draw_network(edges, layout = "circular", title = "Title", theme = theme)
    },
    map = \(theme) draw_states(title = "Title", theme = theme)
  )
  for (name in names(charts)) {
    low <- text_place(charts[[name]](corner(c(0, 0))), "Title")
    high <- text_place(charts[[name]](corner(c(1, 1))), "Title")
    expect_lt(low[[1L]], 10)
    expect_gt(low[[2L]], 380)
    expect_gt(high[[1L]], 540)
    expect_lt(high[[2L]], 20)
  }
})

test_that("legend_coordinates places the legend and leaves its room to the plot", {
  skip_if_no_node()
  theme <- \(at) theme_light(legend_coordinates = at)
  charts <- list(
    scatter = \(theme) {
      draw_scatter(1:4, 1:4, group = c("one", "one", "b", "b"), theme = theme)
    },
    scatter3d = \(theme) {
      draw_scatter3d(
        1:4,
        1:4,
        4:1,
        group = c("one", "one", "b", "b"),
        theme = theme
      )
    }
  )
  for (name in names(charts)) {
    low <- text_place(charts[[name]](theme(c(0, 0))), "one")
    high <- text_place(charts[[name]](theme(c(1, 1))), "one")
    expect_lt(low[[1L]], 50)
    expect_gt(low[[2L]], 350)
    expect_gt(high[[1L]], 540)
    expect_lt(high[[2L]], 25)
  }
  # The upper left corner of the box of a map's legend.
  corner <- function(at) {
    path <- tempfile(fileext = ".svg")
    on.exit(unlink(path), add = TRUE)
    save_drawing(
      draw_states(theme = theme(at)),
      path,
      width = 600,
      height = 400
    )
    svg <- paste(readLines(path, warn = FALSE), collapse = "")
    box <- regmatches(
      svg,
      regexpr("translate\\([-0-9.,]+\\)\"><rect[^>]*rx", svg)
    )
    expect_length(box, 1L)
    as.numeric(regmatches(box, gregexpr("[0-9.]+", box))[[1L]][1:4])
  }
  # Each vector holds the left and the upper edge, the width, and the height.
  low <- corner(c(0, 0))
  expect_equal(low[[1L]], 0)
  expect_equal(low[[2L]] + low[[4L]], 400)
  high <- corner(c(1, 1))
  expect_equal(high[[1L]] + high[[3L]], 600)
  expect_equal(high[[2L]], 0)
})

test_that("R's resolve_theme() equals @rtemis/draw's resolveTheme()", {
  skip_if_no_node()
  themes <- list(
    theme_light(),
    theme_dark(
      base_font_size = 15,
      font_family = "Geist",
      legend_color = "#cccccc"
    ),
    Theme(scheme = "dark", base_font_size = 13, title_font_size = 21),
    theme_light(title_position = "center", title_align_to = "chart")
  )
  path <- tempfile(fileext = ".json")
  on.exit(unlink(path), add = TRUE)
  jsonlite::write_json(
    list(
      builders = system.file(
        "htmlwidgets/lib/draw/rtemis-draw-builders.js",
        package = "rtemis.draw"
      ),
      themes = lapply(themes, to_list)
    ),
    path,
    auto_unbox = TRUE,
    null = "null",
    digits = I(17)
  )
  output <- system2(
    Sys.which("node"),
    c(shQuote(test_path("fixtures", "theme_resolve.js")), shQuote(path)),
    stdout = TRUE,
    stderr = TRUE
  )
  from_ts <- jsonlite::fromJSON(
    paste(output, collapse = ""),
    simplifyVector = FALSE
  )
  for (i in seq_along(themes)) {
    from_r <- jsonlite::fromJSON(
      jsonlite::toJSON(
        theme_record(themes[[i]]),
        auto_unbox = TRUE,
        null = "null",
        digits = I(17)
      ),
      simplifyVector = FALSE
    )
    # resolveTheme() leaves the writer to the host that writes the record, and
    # omits the tokens a backend's default leaves unset.
    from_r[["writer"]] <- NULL
    from_r <- from_r[!vapply(from_r, is.null, logical(1L))]
    expect_identical(
      from_ts[[i]][order(names(from_ts[[i]]))],
      from_r[order(names(from_r))],
      info = i
    )
  }
})

test_that("a chart record carries its theme, and drawing it uses that theme", {
  config <- resolve(setup_ScatterConfig(x = "wt", y = "mpg"), data = mtcars)
  path <- tempfile(fileext = ".json")
  on.exit(unlink(path), add = TRUE)
  # The automatic theme stays automatic.
  write_chart_config(config, path, complete = TRUE)
  back <- read_chart_config(path)
  expect_null(back@theme)
  expect_true(isTRUE(draw(back, data = mtcars)$x$autoTheme))
  # An explicit theme returns, and draw() uses it unless the caller passes one.
  config@theme <- theme_dark(base_font_size = 14)
  write_chart_config(config, path, complete = TRUE)
  back <- read_chart_config(path)
  expect_identical(back@theme@scheme, "dark")
  expect_identical(back@theme@base_font_size, 14)
  widget <- draw(back, data = mtcars)
  expect_identical(widget$x$theme$scheme, "dark")
  expect_identical(
    draw(back, data = mtcars, theme = theme_light())$x$theme$scheme,
    "light"
  )
})

test_that("A3Theme holds the A3 colors, and the built-in themes fill them by scheme", {
  expect_error(A3Theme(region_palette = character()), "must not be empty")
  expect_error(A3Theme(label_color = 1))
  light <- theme_light()@a3
  dark <- theme_dark()@a3
  expect_identical(to_list(light)[["residue_fill_color"]], "#efefef")
  expect_identical(dark@residue_fill_color, "#181818")
  expect_identical(dark@region_palette, A3_THEME_DEFAULTS$dark$region_palette)
  # A member the author sets replaces the scheme's; the rest stay.
  set <- theme_dark(a3 = A3Theme(variant_color = "#d62728"))
  expect_identical(set@a3@variant_color, "#d62728")
  expect_identical(set@a3@label_color, A3_THEME_DEFAULTS$dark$label_color)
  expect_identical(set@origin[["a3"]], "user")
  expect_identical(theme_dark()@origin[["a3"]], "default")
  # Theme() leaves `a3` unset; resolving the theme derives it from the scheme.
  bare <- Theme(scheme = "dark")
  expect_null(bare@a3)
  resolved <- resolve_theme(bare)
  expect_identical(resolved@a3@label_color, A3_THEME_DEFAULTS$dark$label_color)
  expect_identical(resolved@origin[["a3"]], "derived")
  # A one-color palette serializes as a JSON array.
  one <- to_list(theme_light(a3 = A3Theme(site_palette = "#123456")))
  expect_match(
    jsonlite::toJSON(one[["a3"]], auto_unbox = TRUE),
    '"site_palette":["#123456"]',
    fixed = TRUE
  )
})

test_that("legend_item_gap is a nullable em token that the projection writes", {
  skip_if_no_node()
  expect_null(theme_light()@legend_item_gap)
  expect_error(theme_light(legend_item_gap = -1))
  theme <- theme_light(legend_font_size = 16, legend_item_gap = 0.5)
  expect_identical(to_list(theme)[["legend_item_gap"]], 0.5)
  path <- tempfile(fileext = ".json")
  on.exit(unlink(path), add = TRUE)
  jsonlite::write_json(
    list(
      builders = system.file(
        "htmlwidgets/lib/draw/rtemis-draw-builders.js",
        package = "rtemis.draw"
      ),
      theme = to_list(theme)
    ),
    path,
    auto_unbox = TRUE,
    null = "null",
    digits = I(17)
  )
  script <- tempfile(fileext = ".js")
  on.exit(unlink(script), add = TRUE)
  writeLines(
    c(
      "const input = JSON.parse(require('node:fs').readFileSync(process.argv[2], 'utf8'));",
      "const theme = require(input.builders).themeObject(input.theme);",
      "process.stdout.write(JSON.stringify(theme.legend.itemGap));"
    ),
    script
  )
  output <- system2(
    Sys.which("node"),
    c(shQuote(script), shQuote(path)),
    stdout = TRUE,
    stderr = TRUE
  )
  expect_identical(output, "8")
})

test_that("a chart record's theme keeps its A3 colors", {
  config <- resolve(setup_ScatterConfig(x = "wt", y = "mpg"), data = mtcars)
  path <- tempfile(fileext = ".json")
  on.exit(unlink(path), add = TRUE)
  config@theme <- theme_light(
    legend_item_gap = 0.75,
    a3 = A3Theme(ptm_palette = c("#111111", "#222222"))
  )
  write_chart_config(config, path, complete = TRUE)
  back <- read_chart_config(path)
  expect_true(S7::S7_inherits(back@theme@a3, A3Theme))
  expect_identical(back@theme@a3@ptm_palette, c("#111111", "#222222"))
  expect_identical(
    back@theme@a3@label_color,
    A3_THEME_DEFAULTS$light$label_color
  )
  expect_identical(back@theme@legend_item_gap, 0.75)
})
