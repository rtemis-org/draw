# test-draw_pairs.R
# ::rtemis.draw::
# 2026- EDG rtemis.org
# spec: draw/pairs

pairs_data <- function(widget) {
  jsonlite::parse_json(widget[["x"]][["build"]][["data"]])
}
values <- iris[c("Sepal.Length", "Sepal.Width", "Petal.Length")]
species <- iris[["Species"]]

test_that("draw_pairs sends each column once, with densities and correlations", {
  widget <- draw_pairs(values)
  expect_s3_class(widget, "htmlwidget")
  expect_equal(widget[["x"]][["build"]][["type"]], "pairs")
  data <- pairs_data(widget)
  expect_named(data[["columns"]], names(values))
  expect_equal(unlist(data[["columns"]][["Sepal.Width"]]), values[[2L]])
  expect_equal(
    vapply(data[["densities"]], `[[`, "", "variable"),
    names(values)
  )
  expect_equal(
    vapply(data[["associations"]], `[[`, 0, "value"),
    stats::cor(values)[cbind(c(1, 1, 2), c(2, 3, 3))]
  )
  expect_null(data[["associations"]][[1L]][["groups"]])
})

test_that("cor_method selects the coefficient", {
  for (method in c("spearman", "kendall")) {
    first <- pairs_data(draw_pairs(values, cor_method = method))[[
      "associations"
    ]][[1L]]
    expect_equal(first[["statistic"]], method)
    expect_equal(
      first[["value"]],
      stats::cor(values[[1L]], values[[2L]], method = method)
    )
  }
  expect_error(draw_pairs(values, cor_method = "phi"))
})

test_that("group adds curves and correlations per level, in level order", {
  group <- factor(species, levels = rev(levels(species)))
  data <- pairs_data(draw_pairs(values, group = group))
  expect_equal(unlist(data[["levels"]][["group"]]), levels(group))
  expect_equal(
    vapply(data[["densities"]][[1L]][["samples"]], `[[`, "", "name"),
    levels(group)
  )
  groups <- data[["associations"]][[1L]][["groups"]]
  expect_equal(vapply(groups, `[[`, "", "name"), levels(group))
  virginica <- values[species == "virginica", ]
  expect_equal(
    groups[[1L]][["value"]],
    stats::cor(virginica[[1L]], virginica[[2L]])
  )
})

test_that("a variable may be named group", {
  x <- stats::setNames(values, c("group", "b", "c"))
  widget <- draw_pairs(x, group = species)
  key <- widget[["x"]][["build"]][["config"]][["group"]]
  expect_false(key %in% names(x))
  expect_equal(
    unlist(pairs_data(widget)[["columns"]][[key]]),
    as.character(species)
  )
})

test_that("missing values are removed for each cell", {
  x <- values
  x[1:10, 1L] <- NA
  associations <- pairs_data(draw_pairs(x))[["associations"]]
  expect_equal(vapply(associations, `[[`, 0L, "n"), c(140L, 140L, 150L))
  # A row without a group is in no cell and no correlation.
  group <- species
  group[1:20] <- NA
  associations <- pairs_data(draw_pairs(x, group = group))[["associations"]]
  expect_equal(vapply(associations, `[[`, 0L, "n"), c(130L, 130L, 130L))
})

test_that("a constant variable has no density and no correlation, without a warning", {
  x <- cbind(values, k = 1)
  expect_no_warning(data <- pairs_data(draw_pairs(x)))
  expect_length(data[["densities"]][[4L]][["samples"]], 0L)
  expect_null(data[["associations"]][[3L]][["value"]])
})

test_that("upper_panel = 'mirror' sends no associations", {
  data <- pairs_data(draw_pairs(values, upper_panel = "mirror"))
  expect_null(data[["associations"]])
  expect_error(draw_pairs(values, upper_panel = "scatter"))
})

test_that("draw_pairs reads an integer matrix", {
  m <- matrix(1:12, 4L)
  expect_equal(
    names(pairs_data(draw_pairs(m))[["columns"]]),
    c("V1", "V2", "V3")
  )
})

test_that("draw_pairs names what it cannot draw", {
  expect_error(draw_pairs(iris), "'Species' is of class 'factor'")
  dated <- cbind(values, day = as.Date("2026-01-01") + 0:149)
  expect_error(draw_pairs(dated), "'day' is of class 'Date'")
  expect_error(draw_pairs(values[1L]), "two or more variables")
  expect_error(draw_pairs(values[c(1L, 1L)][0L, ]), "at least one row")
  twice <- stats::setNames(values, c("a", "b", "a"))
  expect_error(draw_pairs(twice), "'a' repeats")
  expect_error(draw_pairs(list(1, 2)), "data frame or a matrix")
  expect_error(draw_pairs(data.frame(a = c(1, Inf), b = 1:2)), "infinite")
  expect_error(draw_pairs(values, group = 1:3), "same length")
  expect_error(draw_pairs(values, groups = species))
})

test_that("PairsConfig derives its variables and draws as draw_pairs does", {
  config <- setup_PairsConfig(group = "Species")
  resolved <- resolve(config, iris)
  expect_equal(resolved@variables, names(iris)[1:4])
  expect_equal(resolved@origin[["variables"]], "derived")
  request <- compile(config, data = iris)
  drawn <- draw_pairs(iris[1:4], group = species)
  data <- jsonlite::parse_json(request@data)
  expected <- pairs_data(drawn)
  expect_equal(data[["associations"]], expected[["associations"]])
  expect_equal(data[["densities"]], expected[["densities"]])
  expect_equal(
    draw(config, data = iris)[["height"]],
    drawn[["height"]]
  )
  expect_error(
    compile(setup_PairsConfig(variables = c("a", "b")), data = iris),
    "names column 'a'"
  )
})

test_that("PairsConfig round-trips through JSON", {
  path <- tempfile(fileext = ".json")
  on.exit(unlink(path), add = TRUE)
  config <- setup_PairsConfig(
    variables = c("a", "b"),
    upper_panel = "mirror",
    cor_method = "kendall"
  )
  write_chart_config(config, path)
  read <- read_chart_config(path)
  expect_equal(read@variables, c("a", "b"))
  expect_equal(read@upper_panel, "mirror")
  expect_equal(read@cor_method, "kendall")
})

test_that("SVG export places the cells and writes the correlations", {
  skip_if_no_node()
  path <- tempfile(fileext = ".svg")
  on.exit(unlink(path), add = TRUE)
  draw_pairs(
    values,
    group = species,
    filename = path,
    width = 800,
    height = 700
  )
  svg <- paste(readLines(path, warn = FALSE), collapse = "\n")
  expect_match(svg, "r = -0.12", fixed = TRUE)
  expect_match(svg, "setosa 0.74", fixed = TRUE)
  expect_match(svg, "Petal.Length", fixed = TRUE)
})
