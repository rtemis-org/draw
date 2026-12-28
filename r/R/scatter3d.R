# scatter3d.R
# Native ECharts-GL interaction, with a deterministic vector projection for SVG.

#' Three-Dimensional Scatter Configuration
#'
#' Uses ECharts-GL Scatter3DSeries, Grid3DModel, Cartesian3D, and OrbitControl.
#' Coordinates are independently scaled to equal box dimensions. Perspective
#' projection scales coordinates by camera depth; orthographic projection keeps
#' parallel lines parallel. Exported point positions match the configured browser
#' view. Browser rotation/zoom is interactive;
#' saving the R widget exports its configured initial camera.
#' @param x,y,z Optional Character: Numeric coordinate column bindings.
#' @param group Optional Character: Group column binding.
#' @param alpha Numeric `[-80, 80]`: Camera elevation in degrees.
#' @param beta Numeric `[-180, 180]`: Camera azimuth in degrees.
#' @param projection Character \{"perspective", "orthographic"\}: Camera projection.
#' @param distance Numeric `[100, 400]`: Perspective camera distance from the center
#'   of the 100-unit cube. Narrow and portrait layouts increase the distance
#'   to preserve space for axes.
#' @param view_size Numeric `[175, 400]`: Orthographic viewing extent for a 100-unit cube.
#' @param point_size Numeric `(0, 100]`: Marker diameter in pixels.
#' @param opacity Optional Numeric `[0, 1]`: Point and line opacity. `NULL`
#'   sets it from the number of complete observations, as in [draw_scatter()]'s
#'   `point_alpha`, and draws paths alone (`mode = "lines"`) opaque.
#' @param mode Character `c("points", "lines", "both")`: Geometry to draw.
#' @param order Character `c("input", "x")`: Order within complete path runs.
#'   Missing coordinates break paths; sorting never joins across those breaks.
#' @param line_width Numeric `(0, 100]`: Path width in pixels.
#' @param xlim,ylim,zlim Optional Numeric: Axis limits, length 2. Observations
#'   beyond them are left out, a path ends at them, and a surface shows its part
#'   within them. `NULL` derives them from the data, and an end of `NA`, as in
#'   `c(0, NA)`, that end. A fit uses every observation.
#' @param xlab,ylab,zlab Optional Character: Axis names.
#' @param show_x_grid,show_y_grid,show_z_grid Optional Logical: Draw the
#'   gridlines at the ticks of the axis. `NULL` draws them. An exported SVG
#'   holds the edges of the box alone.
#' @param palette Optional Character: Group colors.
#' @param fit Optional Character: Model of z on x and y drawn as a surface:
#'   `"glm"`, `"polynomial"`, `"loess"`, `"gam"`, or an rtemis supervised
#'   learning algorithm name such as `"LINAD"`, which requires the rtemis
#'   package (>= 1.4.1). See [draw_scatter()]. `NULL` draws no surface.
#' @param fit_params Optional Named list: Arguments passed to the learner named
#'   in `fit`, such as `list(degree = 2)` for a quadratic surface with
#'   `"polynomial"`. See [draw_scatter()].
#' @param fit_per_group Logical: Fit each group. `FALSE` fits one surface over
#'   every group, drawn in gray under its own legend entry.
#' @param n_fit Integer `[2, Inf)`: Grid points per axis for fitted surfaces.
#' @param fit_alpha Numeric `[0, 1]`: Opacity of fitted surfaces.
#' @inheritParams ChartConfig
#' @return Scatter3DConfig: Validated portable settings.
#' @export
#' @examples
#' setup_Scatter3DConfig(x = "Sepal.Length", y = "Sepal.Width", z = "Petal.Length")
Scatter3DConfig <- new_class(
  "Scatter3DConfig",
  parent = ChartConfig,
  package = "rtemis.draw",
  properties = c(
    gridline_properties(c("x", "y", "z")),
    limit_properties(c("x", "y", "z")),
    list(
      type = prop_chart_type("scatter3d"),
      x = column_property(
        prop_string(
          NULL,
          nullable = TRUE,
          description = "Column of x values."
        ),
        required_to_draw = TRUE
      ),
      y = column_property(
        prop_string(
          NULL,
          nullable = TRUE,
          description = "Column of y values."
        ),
        required_to_draw = TRUE
      ),
      z = column_property(
        prop_string(
          NULL,
          nullable = TRUE,
          description = "Column of z values."
        ),
        required_to_draw = TRUE
      ),
      group = column_property(prop_string(
        NULL,
        nullable = TRUE,
        description = paste(
          "Column whose values split the observations into one series per",
          "group."
        )
      )),
      alpha = prop_number(
        20,
        min = -80,
        max = 80,
        description = "Camera elevation in degrees."
      ),
      beta = prop_number(
        40,
        min = -180,
        max = 180,
        description = "Camera azimuth in degrees."
      ),
      projection = prop_string(
        "perspective",
        enum = c("perspective", "orthographic"),
        description = "Camera projection: perspective scales by camera depth; orthographic keeps parallel lines parallel."
      ),
      distance = prop_number(
        250,
        min = 100,
        max = 400,
        description = "Perspective camera distance from the center of the 100-unit cube, increased for narrow and portrait layouts."
      ),
      view_size = prop_number(
        190,
        min = 175,
        max = 400,
        description = "Orthographic viewing extent for the 100-unit cube."
      ),
      point_size = prop_number(
        8,
        exclusive_min = 0,
        max = 100,
        description = "Marker diameter in pixels."
      ),
      opacity = prop_number(
        NULL,
        min = 0,
        max = 1,
        nullable = TRUE,
        description = paste(
          "Point and line opacity. Unset sets it from the number of complete",
          "observations, or draws paths alone opaque."
        )
      ),
      mode = prop_string(
        "points",
        enum = c("points", "lines", "both"),
        description = "Draw points, paths, or both."
      ),
      order = prop_string(
        "input",
        enum = c("input", "x"),
        description = "Order observations within complete path runs."
      ),
      line_width = prop_number(
        2,
        exclusive_min = 0,
        max = 100,
        description = "Path width in pixels."
      ),
      xlab = prop_string(
        NULL,
        nullable = TRUE,
        description = "X axis name. Unset uses the name of the x column."
      ),
      ylab = prop_string(
        NULL,
        nullable = TRUE,
        description = "Y axis name. Unset uses the name of the y column."
      ),
      zlab = prop_string(
        NULL,
        nullable = TRUE,
        description = "Z axis name. Unset uses the name of the z column."
      ),
      palette = prop_array(
        prop_string(),
        nullable = TRUE,
        description = paste(
          "Group colors, overriding the theme palette. Unset uses the",
          "theme's."
        )
      ),
      fit = prop_string(
        NULL,
        nullable = TRUE,
        description = paste(
          "Surface of z on x and y to overlay: glm, polynomial, loess, gam, or",
          "an rtemis supervised learning algorithm name. Unset draws no surface."
        )
      ),
      fit_params = prop_map(
        prop_any(),
        nullable = TRUE,
        description = paste(
          "Arguments of the model: degree for polynomial, span for loess, those",
          "of the generalized linear model for glm, those of the additive model",
          "for gam, where k sets each smooth's basis dimension, or the",
          "hyperparameters of an rtemis algorithm. Unset uses the model's",
          "defaults."
        )
      ),
      fit_per_group = prop_boolean(
        TRUE,
        description = "Fit each group. False fits one surface over every group."
      ),
      n_fit = prop_integer(
        25L,
        min = 2L,
        description = "Grid points per axis for fitted surfaces."
      ),
      fit_alpha = prop_number(
        .35,
        min = 0,
        max = 1,
        description = "Opacity of fitted surfaces."
      )
    )
  ),
  validator = config_validator(
    list(FIT_PARAMS_RULE),
    extra = config_ordered_limits
  )
)

#' Set Up a Three-Dimensional Scatter Configuration
#' @inheritParams Scatter3DConfig
#' @return Scatter3DConfig: Validated settings.
#' @export
#' @examples
#' draw(setup_Scatter3DConfig(x = "Sepal.Length", y = "Sepal.Width",
#'   z = "Petal.Length", group = "Species"), data = iris)
setup_Scatter3DConfig <- function(
  x = NULL,
  y = NULL,
  z = NULL,
  group = NULL,
  alpha = 20,
  beta = 40,
  view_size = 190,
  point_size = 8,
  opacity = NULL,
  xlab = NULL,
  ylab = NULL,
  zlab = NULL,
  palette = NULL,
  title = NULL,
  dat_path = NULL,
  origin = NULL,
  writer = NULL,
  mode = "points",
  order = "input",
  line_width = 2,
  fit = NULL,
  fit_params = NULL,
  n_fit = 25L,
  fit_alpha = .35,
  projection = "perspective",
  distance = 250,
  show_x_grid = NULL,
  show_y_grid = NULL,
  show_z_grid = NULL,
  xlim = NULL,
  ylim = NULL,
  zlim = NULL,
  fit_per_group = TRUE
) {
  clean_integer_args(Scatter3DConfig)
  origin <- origin %||%
    chart_origin(
      match.call(),
      setdiff(names(Scatter3DConfig@properties), c("type", PROVENANCE_PROPS))
    )
  Scatter3DConfig(
    x = x,
    y = y,
    z = z,
    group = group,
    alpha = alpha,
    beta = beta,
    projection = projection,
    distance = distance,
    view_size = view_size,
    point_size = point_size,
    opacity = opacity,
    mode = mode,
    order = order,
    line_width = line_width,
    xlab = xlab,
    ylab = ylab,
    zlab = zlab,
    show_x_grid = show_x_grid,
    show_y_grid = show_y_grid,
    show_z_grid = show_z_grid,
    xlim = xlim,
    ylim = ylim,
    zlim = zlim,
    palette = palette,
    fit = fit,
    fit_params = fit_params,
    fit_per_group = fit_per_group,
    n_fit = clean_int(n_fit),
    fit_alpha = fit_alpha,
    title = title,
    dat_path = dat_path,
    origin = origin,
    writer = writer
  )
}

method(resolve, Scatter3DConfig) <- function(config, data = NULL, ...) {
  coords <- list(
    config_column(data, config@x, "x"),
    config_column(data, config@y, "y"),
    config_column(data, config@z, "z"),
    config_column(data, config@group, "group")
  )
  bound <- !any(vapply(coords[1:3], is.null, logical(1)))
  config_derive(
    config,
    list(
      xlab = config@x,
      ylab = config@y,
      zlab = config@z,
      opacity = if (bound) {
        scatter3d_opacity(config@mode, complete_rows(coords))
      }
    )
  )
}
method(render_meta, Scatter3DConfig) <- function(config, option) {
  legend_meta()
}
# The request for the 3D scatter builder.
# R checks the coordinates and fits the surfaces; the builder draws them.
method(compile, Scatter3DConfig) <- function(
  config,
  data = NULL,
  theme = NULL,
  ...
) {
  if (is.null(config@x) || is.null(config@y) || is.null(config@z)) {
    abort(
      "A Scatter3DConfig needs `x`, `y`, and `z` set to draw.",
      class = c("rtemis_null_input", "rtemis_input_error")
    )
  }
  x <- config_column(data, config@x, "x")
  y <- config_column(data, config@y, "y")
  z <- config_column(data, config@z, "z")
  group <- config_column(data, config@group, "group")
  input <- scatter3d_input(x, y, z, group, config@mode)
  report_left_out(list(x = x, y = y, z = z, group = group))
  surfaces <- NULL
  if (!is.null(config@fit)) {
    pooled <- !is.null(group) && !config@fit_per_group
    # The builder gives a surface over every group the color of no group.
    surfaces <- lapply(if (pooled) "Fit" else input[["groups"]], function(g) {
      index <- input[["keep"]] & (pooled | input[["group"]] %in% g)
      surface <- fit_surface(
        x[index],
        y[index],
        z[index],
        chart_text(g),
        config
      )
      surface[["name"]] <- g
      surface
    })
  }
  BuildRequest(
    type = "scatter3d",
    data = tabular_json(
      data,
      unique(c(config@x, config@y, config@z, config@group)),
      surfaces = surfaces,
      group = config@group
    ),
    config = config_members(config),
    appearance = list()
  )
}

#' Default 3D point and line opacity
#'
#' Points use `auto_alpha()` on the number of complete observations. Paths
#' alone are drawn opaque, since the count of vertices says little about how
#' much a path overdraws.
#' @param mode Character: `Scatter3DConfig@mode`.
#' @param n Integer: Number of complete observations.
#' @return Numeric `[0, 1]`: Opacity.
#' @keywords internal
#' @noRd
scatter3d_opacity <- function(mode, n) {
  if (mode == "lines") 1 else auto_alpha(n)
}

#' Count rows complete across the non-NULL vectors in a list
#' @param values List: Equally sized vectors, or `NULL` entries to skip.
#' @return Integer: Number of rows without a missing value.
#' @keywords internal
#' @noRd
complete_rows <- function(values) {
  values <- Filter(Negate(is.null), values)
  sum(Reduce(`&`, lapply(values, function(v) !is.na(v))))
}

#' Check 3D coordinates and find the complete observations
#'
#' The checks the 3D scatter builder repeats, raised in R where the chart is
#' set up.
#' @param x,y,z Numeric: Coordinate vectors.
#' @param group Optional vector: Group identities.
#' @param mode Character: `Scatter3DConfig@mode`.
#' @return List: `keep`, the complete rows; `group`, the group of each row as
#'   text (`"Observations"` without a group); and `groups`, the groups in level
#'   order, or in order of first appearance.
#' @keywords internal
#' @noRd
scatter3d_input <- new_generic("scatter3d_input", "x")
method(scatter3d_input, class_any) <- function(x, y, z, group, mode) {
  values <- list(x, y, z)
  if (
    length(unique(lengths(values))) != 1L ||
      !length(x) ||
      any(
        !vapply(
          values,
          function(v) {
            is.numeric(v) &&
              !is.complex(v) &&
              is.null(dim(v)) &&
              !any(is.infinite(v))
          },
          logical(1)
        )
      )
  ) {
    abort(
      "Supply equally sized numeric x, y, and z vectors, allowing NA but not infinity.",
      class = c("rtemis_type_error", "rtemis_input_error")
    )
  }
  group <- group_values(group, length(x)) %||% rep("Observations", length(x))
  keep <- !is.na(x) & !is.na(y) & !is.na(z) & !is.na(group)
  if (!any(keep)) {
    abort(
      "Supply at least one complete 3D observation.",
      class = c("rtemis_null_input", "rtemis_input_error")
    )
  }
  groups <- group_keys(group, keep)
  group <- groups[["key"]]
  groups <- groups[["levels"]]
  for (v in values) {
    limits <- range(v[keep])
    if (!is.finite(diff(limits))) {
      abort(
        "Rescale 3D coordinates to a finite nonzero range.",
        class = c("rtemis_value_error", "rtemis_input_error")
      )
    }
  }
  if (mode == "lines") {
    # A path needs two consecutive complete rows of one group.
    paths <- vapply(
      groups,
      function(g) {
        runs <- rle(keep[!is.na(group) & group == g])
        any(runs[["values"]] & runs[["lengths"]] >= 2L)
      },
      logical(1)
    )
    if (!any(paths)) {
      abort(
        "Supply at least two consecutive complete observations in a group to draw a 3D path.",
        class = c("rtemis_value_error", "rtemis_input_error")
      )
    }
  }
  list(keep = keep, group = group, groups = groups)
}

#' Fit one surface
#'
#' Predicts z on a regular `n_fit` by `n_fit` grid spanning the x and y ranges
#' of the observations, using the same fitting step as 2D scatter fits.
#' @param x,y,z Numeric: Complete coordinates of one group, or of every group.
#' @param name Character: Surface name. The name of a group gives the surface
#'   the group's color and legend entry.
#' @param config Scatter3DConfig: Settings naming the fit and grid.
#' @return List: `name`, the grid coordinates `x` and `y`, and the prediction
#'   matrix `z`, one row per `x`.
#' @keywords internal
#' @noRd
fit_surface <- function(x, y, z, name, config) {
  if (length(z) < 3L || length(unique(x)) < 2L || length(unique(y)) < 2L) {
    abort(
      "Each fitted surface needs at least 3 complete observations and two ",
      "distinct x and y values; add observations or set `fit = NULL`.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  grid_x <- seq(min(x), max(x), length.out = config@n_fit)
  grid_y <- seq(min(y), max(y), length.out = config@n_fit)
  # expand.grid varies x first, so the predictions fill one column per y.
  pred <- fit_model_values(
    data.frame(x = x, y = y),
    z,
    expand.grid(x = grid_x, y = grid_y),
    config@fit,
    se = FALSE,
    params = config@fit_params
  )
  layer <- SurfaceLayer(
    x = grid_x,
    y = grid_y,
    z = matrix(pred[["fitted"]], nrow = length(grid_x)),
    name = name
  )
  list(name = name, x = layer@x, y = layer@y, z = layer@z)
}

#' Draw Interactive Three-Dimensional Points and Paths
#'
#' Drawn by the `@rtemis/draw` 3D scatter builder: ECharts-GL in the browser,
#' and vector circles, paths, and text for SVG.
#' The saved view uses the configured camera, not later browser rotations.
#' Points omit missing coordinate/group rows together. Missing coordinates break
#' paths within each group; groups keep their input order. A data frame or matrix
#' can supply the coordinates in its first three columns, which must be numeric.
#' @param x Numeric, matrix, or data frame: X values, or three coordinate columns.
#' @param y,z Optional Numeric: Y and Z values for vector x.
#' @param group Optional vector: Group identities, ordered by factor level, or
#'   by first appearance for other vectors.
#' @param ... Additional settings passed to [setup_Scatter3DConfig()].
#' @inheritParams draw_line theme width height element_id filename
#' @return htmlwidget: Interactive, exportable 3D drawing.
#' @export
#' @examples
#' draw_scatter3d(iris[1:3], group = iris$Species)
draw_scatter3d <- function(
  x,
  y = NULL,
  z = NULL,
  group = NULL,
  ...,
  theme = NULL,
  width = NULL,
  height = NULL,
  element_id = NULL,
  filename = NULL
) {
  config <- setup_Scatter3DConfig(...)
  labels <- c("x", "y", "z")
  if (is.data.frame(x) || is.matrix(x)) {
    if (!is.null(y) || !is.null(z) || ncol(x) < 3L) {
      abort(
        "Supply three coordinate columns alone, or separate x/y/z vectors.",
        class = c("rtemis_value_error", "rtemis_input_error")
      )
    }
    labels <- colnames(x)[1:3] %||% labels
    z <- x[, 3L]
    y <- x[, 2L]
    x <- x[, 1L]
  }
  x <- as_doubles(x)
  y <- as_doubles(y)
  z <- as_doubles(z)
  group <- group_values(group, length(x))
  scatter3d_input(x, y, z, group, config@mode)
  config <- config_derive(
    config,
    list(xlab = labels[[1]], ylab = labels[[2]], zlab = labels[[3]])
  )
  config@x <- ".x"
  config@y <- ".y"
  config@z <- ".z"
  data <- list(.x = x, .y = y, .z = z)
  if (!is.null(group)) {
    config@group <- ".group"
    data[[".group"]] <- group
  }
  draw(
    config,
    data = data,
    theme = theme,
    width = width,
    height = height,
    element_id = element_id,
    filename = filename
  )
}
