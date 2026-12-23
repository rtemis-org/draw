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
  dated <- cbind(values, day = as.Date("2026-01-01") + 0:149)
  expect_error(draw_pairs(dated), "'day' is of class 'Date'")
  many <- data.frame(a = 1:21, id = sprintf("id%d", 1:21))
  expect_error(draw_pairs(many), "'id' has 21 categories")
  expect_no_error(draw_pairs(many[-1L, ]))
  expect_error(draw_pairs(values[1L]), "two or more variables")
  expect_error(draw_pairs(values[c(1L, 1L)][0L, ]), "at least one row")
  twice <- stats::setNames(values, c("a", "b", "a"))
  expect_error(draw_pairs(twice), "'a' repeats")
  expect_error(draw_pairs(list(1, 2)), "data frame or a matrix")
  expect_error(draw_pairs(data.frame(a = c(1, Inf), b = 1:2)), "infinite")
  expect_error(draw_pairs(values, group = 1:3), "same length")
  expect_error(draw_pairs(values, groups = species))
})

test_that("a categorical variable sends its categories and no density", {
  x <- data.frame(
    n = c(3, 1, 2, 5, NA),
    f = factor(c("b", "a", "b", NA, "a"), levels = c("b", "a", "unused")),
    s = c("z", "y", "y", "z", "x"),
    l = c(TRUE, FALSE, TRUE, FALSE, NA),
    empty = NA
  )
  data <- pairs_data(draw_pairs(x))
  expect_equal(
    lapply(data[["levels"]], unlist),
    list(f = c("b", "a"), s = c("z", "y", "x"), l = c("FALSE", "TRUE"))
  )
  expect_equal(unlist(data[["columns"]][["l"]][1:2]), c("TRUE", "FALSE"))
  expect_null(data[["columns"]][["f"]][[4L]])
  expect_equal(
    vapply(data[["densities"]], `[[`, "", "variable"),
    c("n", "empty")
  )
  expect_equal(
    vapply(data[["associations"]], `[[`, "", "statistic"),
    # n with f, s, l, empty; f with s, l, empty; s with l, empty; l with empty.
    c(
      c("eta", "eta", "eta", "pearson"),
      c("cramer", "cramer", "eta"),
      c("cramer", "eta"),
      "eta"
    )
  )
})

test_that("the associations of categorical variables match their definitions", {
  associations <- pairs_data(draw_pairs(iris))[["associations"]]
  fit <- summary(stats::lm(iris[[1L]] ~ species))
  expect_equal(associations[[4L]][["value"]], sqrt(fit[["r.squared"]]))

  cars <- data.frame(
    cyl = factor(mtcars[["cyl"]]),
    gear = factor(mtcars[["gear"]])
  )
  chi <- suppressWarnings(stats::chisq.test(
    cars[["cyl"]],
    cars[["gear"]],
    correct = FALSE
  ))
  result <- pairs_cramer(cars[["cyl"]], cars[["gear"]])
  expect_equal(result[["value"]], sqrt(unname(chi[["statistic"]]) / (32 * 2)))
  expect_equal(pairs_cramer(species, species)[["value"]], 1)
  expect_equal(
    pairs_correlation_ratio(species, as.numeric(species))[["value"]],
    1
  )
  one <- factor(rep("a", 150))
  expect_identical(pairs_cramer(one, species)[["value"]], NA_real_)
  expect_identical(
    pairs_correlation_ratio(one, iris[[1L]])[["value"]],
    NA_real_
  )
  expect_identical(
    pairs_correlation_ratio(species, rep(1, 150))[["value"]],
    NA_real_
  )
})

test_that("the association of a categorical variable uses every row", {
  group <- species
  group[1:20] <- NA
  associations <- pairs_data(draw_pairs(iris, group = group))[["associations"]]
  n <- vapply(associations, `[[`, 0L, "n")
  eta <- vapply(associations, `[[`, "", "statistic") == "eta"
  expect_equal(unique(n[eta]), 150L)
  expect_equal(unique(n[!eta]), 130L)
  expect_null(associations[eta][[1L]][["groups"]])
})

test_that("the variables and the points of a chart are bounded", {
  wide <- as.data.frame(matrix(1:32, 2L))
  expect_error(draw_pairs(wide), "16 variables")
  expect_no_error(draw_pairs(wide[1:15]))
  x <- pairs_columns(list(a = 1:2, b = 1:2, c = 1:2, f = c("u", "v")))
  # Three numeric variables have three scatterplots.
  expect_no_error(check_pairs_points(x, 333333L, FALSE))
  expect_error(check_pairs_points(x, 333334L, FALSE), "1,000,002 points")
  expect_error(check_pairs_points(x, 333333L, TRUE), "1,999,998 points")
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

  draw_pairs(iris[3:5], filename = path, width = 800, height = 700)
  svg <- paste(readLines(path, warn = FALSE), collapse = "\n")
  expect_match(svg, "\u03b7 = 0.97", fixed = TRUE)
  expect_match(svg, "versicolor", fixed = TRUE)
})
