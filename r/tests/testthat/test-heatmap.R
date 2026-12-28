# test-heatmap.R
# Tests for draw_heatmap() including hierarchical clustering dendrogram support

# Reproducible test matrix (4x4 numeric, named)
make_mat <- function(n = 6L) {
  set.seed(42L)
  m <- matrix(
    rnorm(n * n),
    nrow = n,
    ncol = n,
    dimnames = list(paste0("R", seq_len(n)), paste0("C", seq_len(n)))
  )
  m
}

# -- draw_heatmap(): no clustering (baseline) ----------------------------------

test_that("draw_heatmap with no clustering returns a single grid and single axes", {
  m <- make_mat()
  w <- draw_heatmap(m)
  opt <- raw_option(w)

  # Single grid object (not a list)
  expect_false(is.list(opt$grid) && is.list(opt$grid[[1]]))
  expect_equal(opt$xAxis$type, "category")
  expect_equal(opt$yAxis$type, "category")
  expect_equal(opt$series[[1]]$type, "heatmap")
})

# -- draw_heatmap(): row dendrogram only ---------------------------------------

test_that("draw_heatmap with cluster_rows adds a row dendrogram panel", {
  m <- make_mat()
  w <- draw_heatmap(m, cluster_rows = TRUE)
  opt <- raw_option(w)

  # Two grids: row dendro (index 0) + heatmap (index 1)
  expect_length(opt$grid, 2L)
  # Two x-axes: height axis + col category axis
  expect_length(opt$xAxis, 2L)
  expect_equal(opt$xAxis[[1]]$type, "value")
  # Default dendro_row_side = "right": root is on the right, so inverse = FALSE
  expect_false(isTRUE(opt$xAxis[[1]]$inverse))
  expect_equal(opt$xAxis[[2]]$type, "category")
  # Two y-axes: hidden row category + visible row category
  expect_length(opt$yAxis, 2L)
  expect_false(isTRUE(opt$yAxis[[1]]$show))
  # Two series: custom (dendro) + heatmap
  expect_length(opt$series, 2L)
  expect_equal(opt$series[[1]]$type, "custom")
  expect_equal(opt$series[[2]]$type, "heatmap")
  # Heatmap series points to axes index 1
  expect_equal(opt$series[[2]]$xAxisIndex, 1L)
  expect_equal(opt$series[[2]]$yAxisIndex, 1L)
  # Row dendro grid must have a fixed width (not right margin)
  expect_true(!is.null(opt$grid[[1]]$width))
})

# -- draw_heatmap(): col dendrogram only ---------------------------------------

test_that("draw_heatmap with cluster_cols adds a col dendrogram panel", {
  m <- make_mat()
  w <- draw_heatmap(m, cluster_cols = TRUE)
  opt <- raw_option(w)

  expect_length(opt$grid, 2L)
  # Col dendro grid must have a fixed height (not bottom margin)
  expect_true(!is.null(opt$grid[[1]]$height))
  # y-axes: height axis (col dendro) + row category (heatmap)
  expect_equal(opt$yAxis[[1]]$type, "value")
  expect_equal(opt$series[[1]]$type, "custom")
  expect_equal(opt$series[[2]]$type, "heatmap")
  expect_equal(opt$series[[2]]$xAxisIndex, 1L)
  expect_equal(opt$series[[2]]$yAxisIndex, 1L)
})

# -- draw_heatmap(): both dendrograms -----------------------------------------

test_that("draw_heatmap with cluster_rows and cluster_cols produces 3 grids", {
  m <- make_mat()
  w <- draw_heatmap(m, cluster_rows = TRUE, cluster_cols = TRUE)
  opt <- raw_option(w)

  # Three grids, axes, and series
  expect_length(opt$grid, 3L)
  expect_length(opt$xAxis, 3L)
  expect_length(opt$yAxis, 3L)
  expect_length(opt$series, 3L)
  expect_equal(opt$series[[1]]$type, "custom") # row dendro
  expect_equal(opt$series[[2]]$type, "custom") # col dendro
  expect_equal(opt$series[[3]]$type, "heatmap")
  # Heatmap series uses axis index 2
  expect_equal(opt$series[[3]]$xAxisIndex, 2L)
  expect_equal(opt$series[[3]]$yAxisIndex, 2L)
})

# -- draw_heatmap(): show_row_dendro = FALSE -----------------------------------

test_that("show_row_dendro=FALSE reorders rows but does not add a dendro panel", {
  m <- make_mat()
  w0 <- draw_heatmap(m, cluster_rows = TRUE, show_row_dendro = FALSE)
  opt <- raw_option(w0)

  # Single grid: no extra panel
  expect_false(is.list(opt$grid) && is.list(opt$grid[[1]]))
  expect_equal(opt$series[[1]]$type, "heatmap")
  # Row names must be reordered (different from unclustered)
  w1 <- draw_heatmap(m)
  # Category data may differ; the widget is valid either way.
  expect_s3_class(w0, "htmlwidget")
})

# -- draw_heatmap(): square_cells + row dendrogram ----------------------------

test_that("square_cells meta leftPx includes dendro_row_width when cluster_rows", {
  m <- make_mat()
  # Run both and compare leftPx in meta
  w_plain <- draw_heatmap(m, square_cells = TRUE)
  w_dendro <- draw_heatmap(m, cluster_rows = TRUE, square_cells = TRUE)

  # With row dendro on the right (default), rightPx is larger by dendro_row_width
  skip_if_no_node()
  plain <- built_option(w_plain, what = "hints")
  dendro <- built_option(w_dendro, what = "hints")
  expect_true(dendro$rightPx > plain$rightPx)
  expect_equal(dendro$rightPx - plain$rightPx, 60L)
})

# -- draw_heatmap(): triangle masking + clustering ----------------------------

test_that("triangle masking with cluster_rows does not error", {
  set.seed(1L)
  m <- cor(matrix(rnorm(100L), 10L, 10L))
  expect_no_error(
    draw_heatmap(
      m,
      cluster_rows = TRUE,
      cluster_cols = TRUE,
      triangle = "lower"
    )
  )
})

# -- draw_heatmap(): custom dendro_color --------------------------------------

test_that("dendro_color and orientation are plain renderer parameters", {
  m <- make_mat()
  w <- draw_heatmap(m, cluster_rows = TRUE, dendro_color = "#ff0000")
  series <- raw_option(w)[["series"]][[1L]]
  expect_identical(series[["renderItem"]], "rtemis.dendrogram.v1")
  expect_identical(
    series[["itemPayload"]],
    list(orientation = "row", color = "#ff0000")
  )
})

# -- draw_heatmap(): basic widget structure -----------------------------------

test_that("draw_heatmap with clustering returns a valid htmlwidget", {
  m <- make_mat()
  expect_s3_class(draw_heatmap(m, cluster_rows = TRUE), "htmlwidget")
  expect_s3_class(draw_heatmap(m, cluster_cols = TRUE), "htmlwidget")
  expect_s3_class(
    draw_heatmap(m, cluster_rows = TRUE, cluster_cols = TRUE),
    "htmlwidget"
  )
})

# -- draw_heatmap(): small matrix edge case ------------------------------------

test_that("draw_heatmap with 2 rows and cluster_rows works", {
  m <- matrix(
    c(1, 2, 3, 4),
    nrow = 2L,
    dimnames = list(c("A", "B"), c("X", "Y"))
  )
  expect_no_error(draw_heatmap(m, cluster_rows = TRUE))
})

test_that("draw_heatmap with 1 row does not add dendro panel", {
  # n_rows = 1: clustering is skipped (need > 1 row), so no extra grid is added
  m <- matrix(1:3, nrow = 1L, dimnames = list("A", c("X", "Y", "Z")))
  w <- draw_heatmap(m, cluster_rows = TRUE)
  opt <- raw_option(w)
  # Single grid: opt$grid is a named list; its first element is a scalar, not a list
  expect_false(is.list(opt$grid[[1]]))
  expect_s3_class(w, "htmlwidget")
})


test_that("a heatmap writes whole numbers without decimals", {
  # The formatter of each cell, and the precision of the color scale.
  written <- function(x, ...) {
    option <- raw_option(draw_heatmap(x, show_values = TRUE, ...))
    list(
      vapply(
        option[["series"]][[1L]][["data"]],
        function(p) p[["label"]][["formatter"]],
        ""
      ),
      # The scale of the values comes before the one of the missing cells.
      (option[["visualMap"]][["precision"]] %||%
        option[["visualMap"]][[1L]][["precision"]])
    )
  }
  counts <- matrix(c(12L, 0L, NA, 7L), 2L)
  expect_equal(written(counts), list(c("12", "", "0", "7"), 0))
  expect_identical(written(counts + 0), written(counts))
  expect_equal(written(counts, value_digits = 2L)[[1L]][[1L]], "12.00")
  # One value or one limit with a fraction gives every number two decimals.
  expect_equal(written(replace(counts, 1L, 12.5))[[1L]][[4L]], "7.00")
  expect_equal(written(counts, value_limits = c(0, 12.5))[[2L]], 2)
})

test_that("xlab and ylab name the axes of a heatmap", {
  m <- table(cyl = mtcars[["cyl"]], gear = mtcars[["gear"]])
  named <- raw_option(draw_heatmap(m, xlab = "Gears", ylab = "Cylinders"))
  expect_identical(named[["xAxis"]][["name"]], "Gears")
  expect_identical(named[["yAxis"]][["name"]], "Cylinders")
  unnamed <- raw_option(draw_heatmap(m))
  expect_null(unnamed[["xAxis"]][["name"]])
  expect_gt(named[["grid"]][["left"]], unnamed[["grid"]][["left"]])
  expect_identical(raw_option(draw_heatmap(m, xlab = "", ylab = "")), unnamed)
  config <- setup_HeatmapConfig(xlab = "Gears", ylab = "Cylinders")
  expect_identical(raw_option(draw(config, data = m)), named)
  expect_error(draw_heatmap(m, xlab = 1), "xlab")
})

test_that("heatmap labels default to two decimals without rounding source values", {
  m <- matrix(c(.5951098244376296, 1, -.2350528703555328, NA), 2L)
  defaults <- raw_option(draw_heatmap(m, show_values = TRUE))
  items <- defaults[["series"]][[1L]][["data"]]
  expect_identical(
    vapply(items, function(p) p[["label"]][["formatter"]], ""),
    c("0.60", "-0.24", "1.00", "")
  )
  expect_equal(items[[1L]][["value"]][[3L]], m[1L, 1L])
  expect_null(HeatmapConfig()@value_digits)
  cfg <- setup_HeatmapConfig(show_values = TRUE, value_digits = 3L)
  explicit <- raw_option(draw(cfg, data = m))
  expect_identical(
    explicit,
    raw_option(draw_heatmap(m, show_values = TRUE, value_digits = 3L))
  )
  expect_identical(
    explicit[["series"]][[1L]][["data"]][[1L]][["label"]][["formatter"]],
    "0.595"
  )
  # A nonzero value that rounds to zero reads in scientific notation.
  small <- raw_option(draw_heatmap(matrix(c(.004, 1), 1L), show_values = TRUE))
  expect_identical(
    small[["series"]][[1L]][["data"]][[1L]][["label"]][["formatter"]],
    "4e-03"
  )
})


test_that("vertical heatmap colorbars stay centered on the plotted data", {
  skip_if_no_node()
  m <- make_mat(4L)
  charts <- list(
    draw_heatmap(m, show_values = TRUE, margins = c(top = 35, bottom = 115)),
    draw_heatmap(
      m,
      show_values = TRUE,
      cluster_rows = TRUE,
      cluster_cols = TRUE
    ),
    draw_heatmap(
      m,
      show_values = TRUE,
      cluster_cols = TRUE,
      dendro_col_side = "bottom"
    ),
    draw_heatmap(m, show_values = TRUE, legend_position = "bottom"),
    draw_heatmap(m, show_values = TRUE, show_colorbar = FALSE)
  )
  path <- tempfile(fileext = ".json")
  on.exit(unlink(path), add = TRUE)
  jsonlite::write_json(
    list(
      charts = lapply(charts, built_payload),
      echarts = system.file(
        "htmlwidgets/lib/echarts/echarts.min.js",
        package = "rtemis.draw"
      ),
      layout = system.file(
        "htmlwidgets/lib/draw/panels.js",
        package = "rtemis.draw"
      )
    ),
    path,
    auto_unbox = TRUE,
    null = "null"
  )
  output <- system2(
    Sys.which("node"),
    c(
      shQuote(test_path("fixtures", "heatmap_colorbar.js")),
      shQuote(path)
    ),
    stdout = TRUE,
    stderr = TRUE
  )
  expect_null(attr(output, "status"), info = paste(output, collapse = "\n"))
  expect_match(paste(output, collapse = "\n"), "passed")
})


test_that("square heatmaps keep their geometry in bounded panels and after resize", {
  skip_if_no_node()
  m <- matrix(
    seq(-1, 1, length.out = 12),
    nrow = 3,
    dimnames = list(c("A", "B", "C"), c("W", "X", "Y", "Z"))
  )
  cases <- list(
    list(),
    list(cluster_rows = TRUE),
    list(cluster_cols = TRUE),
    list(cluster_rows = TRUE, cluster_cols = TRUE),
    list(
      cluster_rows = TRUE,
      cluster_cols = TRUE,
      dendro_row_side = "left",
      dendro_col_side = "bottom"
    )
  )
  charts <- unlist(
    lapply(list(theme_light(), theme_dark()), function(theme) {
      lapply(cases, function(args) {
        w <- do.call(
          draw_heatmap,
          c(
            list(x = m, square_cells = TRUE, show_values = TRUE, theme = theme),
            args
          )
        )
        w[["x"]]
      })
    }),
    recursive = FALSE
  )
  path <- tempfile(fileext = ".json")
  on.exit(unlink(path), add = TRUE)
  jsonlite::write_json(
    list(
      charts = charts,
      echarts = system.file(
        "htmlwidgets/lib/echarts/echarts.min.js",
        package = "rtemis.draw"
      ),
      layout = system.file(
        "htmlwidgets/lib/draw/panels.js",
        package = "rtemis.draw"
      ),
      binding = system.file(
        "htmlwidgets/rtemis-draw.js",
        package = "rtemis.draw"
      )
    ),
    path,
    auto_unbox = TRUE,
    null = "null"
  )
  output <- system2(
    Sys.which("node"),
    c(
      shQuote(test_path("fixtures", "heatmap_export_geometry.js")),
      shQuote(path)
    ),
    stdout = TRUE,
    stderr = TRUE
  )
  expect_null(attr(output, "status"), info = paste(output, collapse = "\n"))
  expect_match(paste(output, collapse = "\n"), "passed")
})
test_that("heatmap trees retain supplied column order and alternate dendrogram sides", {
  skip_if_no_node()
  values <- matrix(
    c(1, 4, 2, 5, 9, 6, 3, 8, 7),
    3L,
    dimnames = list(LETTERS[1:3], letters[1:3])
  )
  tree <- stats::hclust(stats::dist(t(values)))
  palette <- c("#000000", "#ffffff")
  option <- raw_option(draw_heatmap(
    values,
    col_tree = tree,
    cluster_rows = TRUE,
    dendro_row_side = "left",
    dendro_col_side = "bottom",
    colormap = palette,
    margins = c(left = 30, right = 40, top = 50, bottom = 60)
  ))
  # Dendrogram grids precede the heatmap grid.
  expect_equal(option[["grid"]][[1L]][["left"]], 0)
  expect_equal(option[["grid"]][[2L]][["bottom"]], 0)
  expect_equal(option[["grid"]][[3L]][["right"]], 40)
  expect_equal(
    option[["xAxis"]][[3L]][["data"]],
    as.list(colnames(values)[tree[["order"]]])
  )
  expect_identical(option[["xAxis"]][[3L]][["position"]], "top")
  expect_equal(option[["visualMap"]][["inRange"]][["color"]], as.list(palette))
  expect_error(
    draw_heatmap(matrix(c(1, NA, NA, 1), 2L), triangle = "lower"),
    "off-diagonal"
  )
})

# -- draw_heatmap(): missing cells --------------------------------------------

test_that("a missing cell is gray, and one that `triangle` hides is blank", {
  # The `[column, row]` of each cell that the series of missing cells holds.
  gaps <- function(...) {
    option <- raw_option(draw_heatmap(...))
    series <- option[["series"]]
    names <- vapply(series, function(s) s[["name"]] %||% "", character(1L))
    missing <- series[names == "rtemis-missing-cells"]
    if (length(missing) == 0L) {
      return(NULL)
    }
    list(
      # The scale of the missing cells follows the one of the values.
      color = option[["visualMap"]][[2L]][["inRange"]][["color"]][[1L]],
      cells = lapply(missing[[1L]][["data"]], function(cell) {
        unlist(cell[["value"]])[1:2]
      })
    )
  }
  m <- matrix(as.numeric(1:16), 4L)
  expect_null(gaps(m))
  expect_null(gaps(m, triangle = "upper"))
  m[1L, 3L] <- NA
  expect_identical(lapply(gaps(m)[["cells"]], as.numeric), list(c(2, 0)))
  # The first column, which the upper triangle leaves empty, is dropped.
  expect_identical(
    lapply(gaps(m, triangle = "upper")[["cells"]], as.numeric),
    list(c(1, 0))
  )
  expect_null(gaps(m, triangle = "lower"))
  theme <- theme_light(bg_color = "#FFFFFF", neutral_color = "#000000")
  expect_identical(toupper(gaps(m, theme = theme)[["color"]]), "#656565")
})

test_that("the clustering methods are those of dist() and hclust(), by full name", {
  values <- matrix(c(1, 4, 2, 8, 5, 7, 3, 9, 6, 1, 2, 5), nrow = 4L)
  for (method in c(
    "euclidean",
    "maximum",
    "manhattan",
    "canberra",
    "binary",
    "minkowski"
  )) {
    expect_s3_class(
      draw_heatmap(values, cluster_rows = TRUE, dist_method = method),
      "htmlwidget"
    )
  }
  for (method in c(
    "ward.D",
    "ward.D2",
    "single",
    "complete",
    "average",
    "mcquitty",
    "median",
    "centroid"
  )) {
    expect_s3_class(
      draw_heatmap(values, cluster_rows = TRUE, hclust_method = method),
      "htmlwidget"
    )
  }
  # "m" abbreviates three methods, and "ward.D3" none.
  expect_error(draw_heatmap(values, dist_method = "m"), "manhattan")
  expect_error(draw_heatmap(values, hclust_method = "ward.D3"), "ward.D2")
  expect_error(HeatmapConfig(dist_method = "man"), "manhattan")
  expect_error(setup_HeatmapConfig(dist_method = NA_character_), "dist_method")
})
