# Backend contracts exercise shared calculations and real SVG geometry, including
# failed exports preserving an existing destination.
test_that("network and map scene calculations have portable vector contracts", {
  skip_if_no_node()
  output <- system2(
    Sys.which("node"),
    c(
      shQuote(test_path("fixtures", "vector_geometry.js")),
      shQuote(system.file(package = "rtemis.draw"))
    ),
    stdout = TRUE,
    stderr = TRUE
  )
  expect_null(attr(output, "status"), info = paste(output, collapse = "\n"))
  expect_match(paste(output, collapse = "\n"), "Vector contracts passed")
})

test_that("network and map exports retain vector geometry, themes, and labels", {
  skip_if_no_node()
  edges <- data.frame(
    source = c("A & B", "C", "D"),
    target = c("C", "D", "A & B"),
    weight = c(1, -0.5, 0.7)
  )
  graph <- draw_network(
    edges,
    layout = "circular",
    title = "Network <one>",
    theme = theme_dark()
  )
  map <- draw_choropleth(
    data.frame(region = c("CA", "NY", "TX"), value = c(1, 3, 5)),
    "region",
    "value",
    resolution = "state",
    title = "State values",
    theme = theme_dark()
  )
  path <- tempfile(fileext = ".svg")
  on.exit(unlink(path), add = TRUE)
  for (widget in list(graph, map)) {
    expect_invisible(save_drawing(widget, path, width = 800, height = 600))
    svg <- paste(readLines(path, warn = FALSE), collapse = "\n")
    expect_match(svg, "#181818", fixed = TRUE)
    expect_match(svg, "<path", fixed = TRUE)
    expect_false(grepl("<image|<foreignObject|NaN|Infinity", svg))
    if (inherits(widget, "rtemis-graph")) {
      expect_match(svg, 'data-node-id="A &amp; B"', fixed = TRUE)
      expect_match(svg, "Network &lt;one&gt;", fixed = TRUE)
      expect_equal(lengths(regmatches(svg, gregexpr("<circle ", svg))), 3L)
    } else {
      expect_match(svg, 'data-region-id="06"', fixed = TRUE)
      expect_match(svg, "State values", fixed = TRUE)
      expect_false(grepl("matched", svg, fixed = TRUE))
    }
  }
  writeLines("existing figure", path)
  map[["x"]][["geo"]][["topojson"]] <- "invalid JSON"
  expect_error(save_drawing(map, path), class = "rtemis_export_error")
  expect_identical(readLines(path), "existing figure")
})

test_that("the theme places the title of an exported network", {
  skip_if_no_node()
  title_of <- function(position) {
    path <- tempfile(fileext = ".svg")
    on.exit(unlink(path), add = TRUE)
    draw_network(
      data.frame(source = c("A", "B"), target = c("B", "C")),
      layout = "circular",
      title = "Network",
      theme = theme_light(title_position = position),
      filename = path,
      width = 600,
      height = 400
    )
    svg <- paste(readLines(path, warn = FALSE), collapse = "\n")
    regmatches(svg, regexpr("<text[^>]*>(?=Network<)", svg, perl = TRUE))
  }
  expect_match(title_of("left"), 'x="8".*text-anchor="start"')
  expect_match(title_of("center"), 'x="300".*text-anchor="middle"')
  expect_match(title_of("right"), 'x="592".*text-anchor="end"')
})

test_that("the labels of an exported network keep apart, those of the hubs first", {
  skip_if_no_node()
  path <- tempfile(fileext = ".svg")
  on.exit(unlink(path), add = TRUE)
  # Every fifth node has edges to the four after it.
  leaf <- setdiff(1:60, seq(1, 60, 5))
  hub <- 5 * ((leaf - 1) %/% 5) + 1
  draw_network(
    data.frame(source = paste0("N", hub), target = paste0("N", leaf)),
    layout = "random",
    filename = path,
    width = 300,
    height = 300
  )
  svg <- paste(readLines(path, warn = FALSE), collapse = "\n")
  text <- regmatches(svg, gregexpr("<text x=[^>]*>N[0-9]+<", svg))[[1L]]
  read <- function(pattern) as.numeric(sub(pattern, "\\1", text))
  x <- read('.*x="([0-9.]+)".*')
  y <- read('.*y="([0-9.]+)".*')
  id <- read(".*>N([0-9]+)<")
  expect_lt(length(text), 60L)
  near <- abs(outer(y, y, "-")) < 14 & abs(outer(x, x, "-")) < 12
  expect_identical(which(near & upper.tri(near)), integer())
  # The labels are written in the order in which they are chosen.
  is_hub <- id %in% hub
  expect_true(any(is_hub))
  expect_false(is.unsorted(!is_hub))
})
