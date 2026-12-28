# test-map.R
# Tests for MapRow, MapModel, MapLibreOption, the model builder
# (map_from_data_frame), the geometry loader, draw_map(), draw_choropleth(),
# and draw() dispatch to the MapLibre backend.

# -- MapRow ---------------------------------------------------------------------

test_that("MapRow serializes location/value and optional extras", {
  r <- MapRow(location = "USA", value = 25.5, extras = list(region = "NA"))
  expect_true(S7::S7_inherits(r, MapRow))
  out <- to_list(r)
  expect_equal(out[["location"]], "USA")
  expect_equal(out[["value"]], 25.5)
  expect_equal(out[["extras"]][["region"]], "NA")
})

test_that("MapRow drops extras when NULL", {
  out <- to_list(MapRow(location = "CAN", value = 2.1))
  expect_equal(names(out), c("location", "value"))
})

test_that("MapRow rejects a non-scalar value and unnamed extras", {
  expect_error(MapRow(location = "USA", value = c(1, 2)))
  expect_error(MapRow(location = "USA", value = 1, extras = list(1, 2)))
})

# -- MapModel -------------------------------------------------------------------

test_that("MapModel assembles rows + resolution + labels", {
  m <- MapModel(
    rows = list(
      MapRow(location = "USA", value = 1),
      MapRow(location = "CAN", value = 2)
    ),
    resolution = "country",
    value_label = "GDP",
    tooltip_fields = "region"
  )
  out <- to_list(m)
  expect_named(out, c("rows", "resolution", "valueLabel", "tooltipFields"))
  expect_length(out[["rows"]], 2L)
  expect_null(names(out[["rows"]]))
  expect_equal(out[["valueLabel"]], "GDP")
  # tooltipFields must serialize as a JSON array (unnamed list)
  expect_type(out[["tooltipFields"]], "list")
  expect_null(names(out[["tooltipFields"]]))
})

test_that("MapModel tooltipFields is an empty array by default", {
  out <- to_list(MapModel(rows = list(MapRow(location = "USA", value = 1))))
  expect_length(out[["tooltipFields"]], 0L)
})

test_that("MapModel rejects an invalid resolution and non-MapRow rows", {
  expect_error(MapModel(resolution = "planet"))
  expect_error(MapModel(rows = list(list(location = "USA", value = 1))))
})

# -- MapLibreOption -------------------------------------------------------------

test_that("MapLibreOption applies sensible style defaults", {
  m <- MapModel(rows = list(MapRow(location = "USA", value = 1)))
  opt <- MapLibreOption(model = m)
  expect_true(S7::S7_inherits(opt, MapLibreOption))
  expect_equal(opt@classification, "quantile")
  expect_equal(opt@colormap, "blues")
  expect_equal(opt@num_classes, 5)
  expect_equal(opt@opacity, 1)
  expect_true(opt@show_boundaries)
  expect_false(opt@show_insets)
  expect_equal(opt@legend_position, "bottom-right")
})

test_that("MapLibreOption to_list produces the {model, config} payload shape", {
  m <- MapModel(rows = list(MapRow(location = "USA", value = 1)))
  out <- to_list(MapLibreOption(
    model = m,
    classification = "jenks",
    colormap = "viridis",
    num_classes = 7
  ))
  expect_named(out, c("model", "config"))
  # config members take the chart/choropleth/v1 names
  expect_equal(out[["config"]][["classification"]], "jenks")
  expect_equal(out[["config"]][["colormap"]], "viridis")
  expect_equal(out[["config"]][["num_classes"]], 7)
  expect_equal(out[["config"]][["resolution"]], "country")
  expect_true(all(
    c(
      "show_boundaries",
      "outline_width",
      "show_insets",
      "legend_position",
      "tooltip_position"
    ) %in%
      names(out[["config"]])
  ))
  expect_false("title" %in% names(out))
})

test_that("MapLibreOption validates enums and ranges", {
  m <- MapModel(rows = list(MapRow(location = "USA", value = 1)))
  expect_error(MapLibreOption(model = m, classification = "kmeans"))
  expect_error(MapLibreOption(model = m, colormap = "rainbow"))
  expect_error(MapLibreOption(model = m, num_classes = 1))
  expect_error(MapLibreOption(model = m, num_classes = 99))
  expect_error(MapLibreOption(model = m, legend_position = "middle"))
})

test_that("MapLibreOption accepts a plain list model but rejects one without rows", {
  expect_no_error(MapLibreOption(
    model = list(rows = list(), resolution = "country")
  ))
  expect_error(MapLibreOption(model = list(resolution = "country")), "rows")
  expect_error(MapLibreOption(model = 42), "MapModel")
})

# -- map_from_data_frame --------------------------------------------------------

test_that("map_from_data_frame builds rows with extras from tooltip columns", {
  df <- data.frame(
    iso = c("USA", "CAN"),
    gdp = c(25.5, 2.1),
    region = c("NA", "NA"),
    stringsAsFactors = FALSE
  )
  m <- map_from_data_frame(
    df,
    location = "iso",
    value = "gdp",
    resolution = "country",
    tooltip = "region"
  )
  out <- to_list(m)
  expect_length(out[["rows"]], 2L)
  expect_equal(out[["rows"]][[1L]][["location"]], "USA")
  expect_equal(out[["rows"]][[1L]][["extras"]][["region"]], "NA")
  expect_equal(out[["tooltipFields"]][[1L]], "region")
  # value_label defaults to the value column name
  expect_equal(out[["valueLabel"]], "gdp")
})

test_that("map_from_data_frame errors on missing columns", {
  df <- data.frame(iso = "USA", gdp = 1)
  expect_error(
    map_from_data_frame(df, "iso", "nope", "country"),
    "`value` names column 'nope'"
  )
})

# -- geometry loader ------------------------------------------------------------

test_that("load_map_geometry returns embedded topojson + metadata per resolution", {
  g <- load_map_geometry("country")
  expect_equal(g[["object"]], "countries")
  expect_gt(nchar(g[["topojson"]]), 1000)
  # the string is valid JSON describing a TopoJSON
  topo <- jsonlite::fromJSON(g[["topojson"]], simplifyVector = FALSE)
  expect_equal(topo[["type"]], "Topology")
  expect_true("countries" %in% names(topo[["objects"]]))

  expect_equal(load_map_geometry("state")[["object"]], "states")
  expect_equal(load_map_geometry("county")[["object"]], "counties")
})

test_that("bundled country boundaries retain their pinned provenance and join keys", {
  skip_if_no_node()
  result <- system2(
    Sys.which("node"),
    c(
      shQuote(test_path("fixtures", "country_provenance.js")),
      shQuote(system.file("htmlwidgets/lib/geo", package = "rtemis.draw"))
    ),
    stdout = TRUE,
    stderr = TRUE
  )
  expect_null(attr(result, "status"), info = paste(result, collapse = "\n"))
  expect_match(paste(result, collapse = "\n"), "Country provenance passed")
})

# -- draw() dispatch + widget ---------------------------------------------------

test_that("draw() dispatches a MapLibreOption to the rtemis-map backend", {
  m <- MapModel(rows = list(MapRow(location = "USA", value = 1)))
  w <- draw(MapLibreOption(model = m))
  expect_s3_class(w, "htmlwidget")
  expect_equal(attr(w, "package"), "rtemis.draw")
  # Map payload shape: model/config/geo, not the ECharts shape (option)
  expect_false(is.null(w$x$model))
  expect_false(is.null(w$x$config))
  expect_false(is.null(w$x$geo))
  expect_null(w$x$option)
  # geometry embedded for the model's resolution
  expect_equal(w$x$geo$object, "countries")
  expect_gt(nchar(w$x$geo$topojson), 1000)
  # theme resolved uniformly by draw()
  expect_true(w$x$autoTheme)
})

test_that("draw_choropleth returns a configured htmlwidget", {
  df <- data.frame(
    iso = c("USA", "CAN", "MEX", "BRA", "FRA"),
    gdp = c(25.5, 2.1, 1.4, 1.9, 2.9),
    region = c("N", "N", "N", "S", "E"),
    stringsAsFactors = FALSE
  )
  w <- draw_choropleth(
    df,
    location = "iso",
    value = "gdp",
    tooltip = "region",
    colormap = "viridis",
    classification = "jenks"
  )
  expect_s3_class(w, "htmlwidget")
  expect_length(w$x$model$rows, 5L)
  expect_equal(w$x$config$colormap, "viridis")
  expect_equal(w$x$config$classification, "jenks")
  expect_equal(w$x$model$tooltipFields[[1L]], "region")
})

test_that("draw_choropleth embeds the US geometry for state / county resolutions", {
  ws <- draw_choropleth(
    data.frame(st = c("CA", "TX"), v = c(1, 2)),
    location = "st",
    value = "v",
    resolution = "state"
  )
  expect_equal(ws$x$geo$object, "states")

  wc <- draw_choropleth(
    data.frame(fips = "06075", v = 1),
    location = "fips",
    value = "v",
    resolution = "county"
  )
  expect_equal(wc$x$geo$object, "counties")
})

test_that("a map names the states with values outside the view it opens on", {
  draw_us <- function(keys, resolution, v = seq_along(keys), ...) {
    draw_choropleth(data.frame(k = keys, v = v), "k", "v", resolution, ...)
  }
  expect_message(
    draw_us(c("CA", "ak", " Hawaii ", "PR"), "state"),
    "outside: Alaska, Hawaii, Puerto Rico.*`show_insets = TRUE` draws"
  )
  expect_message(draw_us(c("06075", "2020"), "county"), "outside: Alaska.")
  expect_message(
    draw_us(c("CA", "pr", " Guam "), "state"),
    "outside: Guam, Puerto Rico."
  )
  expect_message(draw_us(c("6", "72"), "state"), "outside: Puerto Rico.")
  expect_message(
    draw_us(c("06075", "72001"), "county"),
    "outside: Puerto Rico."
  )
  expect_no_message(draw_us(c("CA", "AK", "PR"), "state", c(1, NA, NA)))
  # An inset stands in the view, and a territory outside it.
  expect_message(
    draw_us(c("AK", "PR"), "state", show_insets = TRUE),
    "50 states and Washington, D.C. Values can lie outside: Puerto Rico."
  )
  for (k in list(c("AK", "HI"), c("2020", "15001"))) {
    resolution <- if (nchar(k[1]) == 2) "state" else "county"
    expect_no_message(draw_us(k, resolution, show_insets = TRUE))
  }
  expect_no_message(draw_us("USA", "country"))
})

test_that("draw_choropleth honours an explicit theme and NA (no theme)", {
  df <- data.frame(iso = "USA", gdp = 1)
  wt <- draw_choropleth(df, "iso", "gdp", theme = theme_dark())
  expect_false(is.null(wt$x$theme))
  expect_null(wt$x$autoTheme)

  wna <- draw_choropleth(df, "iso", "gdp", theme = NA)
  expect_null(wna$x$theme)
  expect_null(wna$x$autoTheme)
})

test_that("draw_choropleth exports map SVG", {
  skip_if_no_node()
  path <- tempfile(fileext = ".svg")
  on.exit(unlink(path), add = TRUE)
  df <- data.frame(iso = "USA", gdp = 1)
  w <- draw_choropleth(df, "iso", "gdp", filename = path)
  expect_s3_class(w, "htmlwidget")
  expect_true(file.exists(path))
  expect_match(paste(readLines(path, warn = FALSE), collapse = ""), "<svg")
})

test_that("draw_choropleth rejects an invalid resolution / scheme", {
  df <- data.frame(iso = "USA", gdp = 1)
  expect_error(draw_choropleth(df, "iso", "gdp", resolution = "planet"))
  expect_error(draw_choropleth(df, "iso", "gdp", colormap = "rainbow"))
})
test_that("map builders validate column arguments and preserve factor tooltips", {
  data <- data.frame(place = "USA", value = 2, group = factor("A"))
  expect_error(
    map_from_data_frame(list(), "place", "value", "country"),
    "data frame",
    class = "rtemis_type_error"
  )
  expect_error(map_from_data_frame(data, 1, "value", "country"), "location")
  expect_error(
    map_from_data_frame(data, "place", c("value", "group"), "country"),
    "value"
  )
  model <- map_from_data_frame(
    data,
    "place",
    "value",
    "country",
    tooltip = "group"
  )
  expect_identical(to_list(model)[["rows"]][[1L]][["extras"]][["group"]], "A")
  expect_identical(
    to_list(MapLibreOption(model = model, title = "Map"))[["title"]],
    "Map"
  )
  expect_error(
    load_map_geometry("district"),
    "Unknown map resolution",
    class = "rtemis_value_error"
  )
})

test_that("a choropleth with two rows for one region stops its export", {
  skip_if_no_node()
  path <- tempfile(fileext = ".svg")
  on.exit(unlink(path), add = TRUE)
  w <- draw_choropleth(
    data.frame(st = c("CA", "TX", "California"), v = c(1, 2, 3)),
    location = "st",
    value = "v",
    resolution = "state"
  )
  expect_error(
    save_drawing(w, path),
    "rows 1 and 3 both name region '06'",
    class = "rtemis_export_error"
  )
})

test_that("aggregate combines the rows of a region in the payload and the export", {
  skip_if_no_node()
  path <- tempfile(fileext = ".svg")
  on.exit(unlink(path), add = TRUE)
  counties <- data.frame(
    st = c("CA", "CA", "TX", "California"),
    v = c(1, 4, 2, NA)
  )
  w <- draw_choropleth(
    counties,
    location = "st",
    value = "v",
    resolution = "state",
    aggregate = "mean"
  )
  expect_equal(w$x$config$aggregate, "mean")
  save_drawing(w, path, width = 600, height = 400)
  svg <- paste(readLines(path, warn = FALSE), collapse = "")
  expect_match(svg, 'data-region-id="06"', fixed = TRUE)
  expect_equal(
    setup_ChoroplethConfig(
      location = "st",
      value = "v",
      aggregate = "sum"
    )@aggregate,
    "sum"
  )
  expect_error(setup_ChoroplethConfig(aggregate = "max"))
  expect_error(draw_choropleth(counties, "st", "v", aggregate = "max"))
})

test_that("a map opens inside its panel and stays where the reader moves it", {
  skip_if_no_node()
  output <- system2(
    Sys.which("node"),
    c(
      shQuote(test_path("fixtures", "map_view.js")),
      shQuote(system.file(package = "rtemis.draw"))
    ),
    stdout = TRUE,
    stderr = TRUE
  )
  expect_null(attr(output, "status"), info = paste(output, collapse = "\n"))
  expect_match(paste(output, collapse = "\n"), "Map view checks passed")
})

test_that("an exported map draws the frames of the insets with their names and scale", {
  skip_if_no_node()
  path <- tempfile(fileext = ".svg")
  on.exit(unlink(path), add = TRUE)
  states <- data.frame(st = c("AK", "HI", "CA"), v = 1:3)
  export <- function(show_insets) {
    w <- suppressMessages(draw_choropleth(
      states,
      location = "st",
      value = "v",
      resolution = "state",
      show_insets = show_insets
    ))
    save_drawing(w, path, width = 800, height = 500)
    paste(readLines(path, warn = FALSE), collapse = "")
  }
  svg <- export(TRUE)
  expect_length(gregexpr('data-inset="frame"', svg, fixed = TRUE)[[1L]], 2L)
  for (text in c(">Alaska<", ">1/2 scale<", ">Hawaii<")) {
    expect_match(svg, text, fixed = TRUE)
  }
  expect_false(grepl("NaN", svg, fixed = TRUE))
  expect_false(grepl("data-inset", export(FALSE), fixed = TRUE))
})
