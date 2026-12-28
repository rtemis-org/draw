# config_boxplot.R
# ::rtemis.draw::
# 2026- EDG rtemis.org

# The boxplot's config. Multi-column like bar and line -- one box per bound
# column -- with an optional grouping column that splits each box into one per
# level.
#
# `labels` is the one property here that names *values* rather than columns: it
# overrides the box labels, which otherwise come from the bound column names.

# %% BoxplotConfig ----
#' Boxplot Configuration
#'
#' A serializable description of a boxplot. Build one with
#' [setup_BoxplotConfig()] rather than calling this constructor directly.
#'
#' `x` names **one or more** columns, one box each. `group` optionally names a
#' column that splits every box into one per level. Statistics and point
#' placement follow [draw_boxplot()]. Compiles to `BoxplotSeriesOption` and
#' `CustomSeriesOption` in ECharts `src/chart/boxplot/BoxplotSeries.ts` and
#' `src/chart/custom/CustomSeries.ts`.
#'
#' @param x Optional Character: Columns to summarize, one box each.
#' @param group Optional Character: Column that splits each box by level.
#' @param labels Optional Character: Box labels. `NULL` uses the bound column
#'   names.
#' @param horizontal Logical: Draw the boxes horizontally.
#' @param zoom Logical: Enable a slider, Shift+wheel zoom, and drag panning on
#'   the category axis.
#' @inheritParams draw_boxplot
#' @param observation Optional Character: Column identifying observations for tooltips and pairing.
#' @param comparisons Optional Character: Name of a comparison data frame in the
#'   bound data list. Its columns follow [draw_boxplot()].
#' @param palette Optional Character: Box colors, overriding the theme palette
#'   for this chart. `NULL` uses the theme palette.
#' @param fill_alpha Numeric `[0, 1]`: Box fill opacity.
#' @param xlab,ylab Optional Character: Axis labels. `NULL` names the value axis
#'   after the column of `x` where there is one alone and the group levels are
#'   the categories, and draws no other label. `""` draws no label.
#' @param margin_top,margin_right,margin_bottom,margin_left Optional Integer
#'   `[0, Inf)`: Plot margins in pixels.
#' @inheritParams draw_line caption category_label_angle legend_position legend_placement legend_orientation legend_title show_x_grid show_y_grid
#' @inheritParams ChartConfig
#'
#' @return `BoxplotConfig` object.
#'
#' @author EDG
#' @export
#'
#' @examples
#' setup_BoxplotConfig(x = c("Sepal.Length", "Petal.Length"))@type
BoxplotConfig <- new_class(
  name = "BoxplotConfig",
  parent = ChartConfig,
  package = "rtemis.draw",
  properties = c(
    legend_properties(),
    gridline_properties(),
    caption_properties(),
    category_label_properties(),
    list(
      type = prop_chart_type("boxplot"),
      # -- data binding ------------------------------------------------------
      x = column_property(
        prop_array(
          prop_string(),
          nullable = TRUE,
          description = "Columns to summarize, one box each."
        ),
        required_to_draw = TRUE
      ),
      group = column_property(prop_string(
        NULL,
        nullable = TRUE,
        description = "Column that splits each box into one per level."
      )),
      observation = column_property(prop_string(
        NULL,
        nullable = TRUE,
        description = "Column identifying observations in point tooltips."
      )),
      order = prop_string(
        "input",
        enum = c("input", "mean", "median"),
        description = "Order categories by descending mean or median; empty categories last."
      ),
      transform = prop_string(
        "none",
        enum = c("none", "scale", "minmax"),
        description = "Transform each input column before grouping; constant columns become zero."
      ),
      geometry = prop_string(
        "box",
        enum = c("box", "violin", "both"),
        description = "Distribution geometry."
      ),
      bandwidth = prop_number(
        NULL,
        nullable = TRUE,
        exclusive_min = 0,
        description = "Gaussian density bandwidth. Unset uses Silverman's rule of thumb."
      ),
      adjust = prop_number(
        1,
        exclusive_min = 0,
        description = "Multiplier for the density bandwidth."
      ),
      density_points = prop_integer(
        512L,
        min = 16L,
        max = 4096L,
        description = "Number of density evaluation points."
      ),
      paired = prop_boolean(
        FALSE,
        description = "Connect matching observation IDs in adjacent categories."
      ),
      pair_alpha = prop_number(
        0.35,
        min = 0,
        max = 1,
        description = "Paired line opacity."
      ),
      pair_width = prop_number(
        1,
        exclusive_min = 0,
        description = "Paired line width in pixels."
      ),
      comparisons = prop_string(
        NULL,
        nullable = TRUE,
        description = "Data entry containing comparison endpoint and label records."
      ),
      quartiles = prop_string(
        "linear",
        enum = c("linear", "hinges"),
        description = "Linear type-7 quartiles or Tukey hinges."
      ),
      whisker = prop_number(
        1.5,
        min = 0,
        description = "IQR multiplier for whisker fences; zero uses the full range."
      ),
      boxpoints = prop_string(
        "outliers",
        enum = c("none", "all", "outliers"),
        description = paste(
          "Which observed values to overlay, at most 10,000. Unset draws the",
          "outliers of a box and no points of a violin alone."
        )
      ),
      point_size = prop_number(
        5,
        exclusive_min = 0,
        description = "Point diameter in pixels."
      ),
      point_alpha = prop_number(
        0.6,
        min = 0,
        max = 1,
        description = "Point opacity."
      ),
      point_spread = prop_number(
        0.5,
        min = 0,
        max = 1,
        description = "Fraction of box width occupied by deterministic point offsets."
      ),
      mean_marker = prop_boolean(
        FALSE,
        description = "Mark each box's mean with a diamond."
      ),
      # -- semantics ---------------------------------------------------------
      horizontal = prop_boolean(
        FALSE,
        description = "Draw the boxes horizontally."
      ),
      zoom = prop_boolean(
        FALSE,
        description = paste(
          "Enable a slider, Shift+wheel zoom, and drag panning on the",
          "category axis."
        )
      ),
      na_rm = prop_boolean(
        TRUE,
        description = "Drop missing values before summarizing; false rejects missing input."
      ),
      # -- appearance --------------------------------------------------------
      labels = prop_array(
        prop_string(),
        nullable = TRUE,
        description = "Box labels. Unset uses the bound column names."
      ),
      palette = prop_array(
        prop_string(),
        nullable = TRUE,
        description = "Box colors. Unset uses the theme palette."
      ),
      fill_alpha = prop_number(
        0.25,
        min = 0,
        max = 1,
        description = "Box fill opacity."
      ),
      group_layout = prop_string(
        "auto",
        enum = c("auto", "x-axis", "legend"),
        description = paste(
          "Where group levels go: x-axis makes them the categories with one",
          "series per column; legend makes the columns the categories with",
          "one series per level; auto is x-axis for one column, legend for",
          "several."
        )
      ),
      color_by_group = prop_boolean(
        FALSE,
        description = "Color each box of a one-series chart by its category."
      ),
      ylim = axis_limits_property(
        "Value axis limits. Unset fits the drawn marks."
      ),
      xlab = prop_string(
        NULL,
        min_length = 0L,
        nullable = TRUE,
        description = paste(
          "X axis label. Unset, a horizontal chart of one column whose group",
          "levels are the categories names the axis after the column, and any",
          "other chart draws no label. An empty string draws no label."
        )
      ),
      ylab = prop_string(
        NULL,
        min_length = 0L,
        nullable = TRUE,
        description = paste(
          "Y axis label. Unset, a vertical chart of one column whose group",
          "levels are the categories names the axis after the column, and any",
          "other chart draws no label. An empty string draws no label."
        )
      ),
      margin_top = prop_integer(
        NULL,
        min = 0L,
        nullable = TRUE,
        description = paste(
          "Top margin in pixels. Unset leaves room for the title, labels, and",
          "legend at that side."
        )
      ),
      margin_right = prop_integer(
        NULL,
        min = 0L,
        nullable = TRUE,
        description = paste(
          "Right margin in pixels. Unset leaves room for the title, labels,",
          "and legend at that side."
        )
      ),
      margin_bottom = prop_integer(
        NULL,
        min = 0L,
        nullable = TRUE,
        description = paste(
          "Bottom margin in pixels. Unset leaves room for the title, labels,",
          "and legend at that side."
        )
      ),
      margin_left = prop_integer(
        NULL,
        min = 0L,
        nullable = TRUE,
        description = paste(
          "Left margin in pixels. Unset leaves room for the title, labels,",
          "and legend at that side."
        )
      )
    )
  ),
  validator = config_validator(list(), extra = config_ordered_limits)
) # /rtemis.draw::BoxplotConfig


# %% BOXPLOT_ORIGIN_NAMES ----
BOXPLOT_ORIGIN_NAMES <- setdiff(
  names(BoxplotConfig@properties),
  c("type", PROVENANCE_PROPS)
)


# %% setup_BoxplotConfig ----
#' Set up a Boxplot Configuration
#'
#' The seam between convenient input and a complete, validated object. **Every
#' argument is optional**, which is what lets the published schema require
#' nothing.
#'
#' @inheritParams BoxplotConfig
#' @param origin Optional Named character: Where each value came from. Normally
#'   computed from which arguments were supplied; pass it only when restoring a
#'   config that already carries provenance.
#' @param writer Optional Named character: Which interface wrote the config.
#'
#' @return [BoxplotConfig] object.
#'
#' @author EDG
#' @export
#'
#' @examples
#' # Two lengths in centimeters, on one axis.
#' draw(
#'   setup_BoxplotConfig(
#'     x = c("Sepal.Length", "Petal.Length"),
#'     labels = c("Sepal length", "Petal length"),
#'     ylab = "Length (cm)"
#'   ),
#'   data = iris
#' )
setup_BoxplotConfig <- function(
  x = NULL,
  group = NULL,
  labels = NULL,
  horizontal = FALSE,
  na_rm = TRUE,
  observation = NULL,
  quartiles = "linear",
  whisker = 1.5,
  boxpoints = if (geometry == "violin") "none" else "outliers",
  point_size = 5,
  point_alpha = 0.6,
  point_spread = 0.5,
  mean_marker = FALSE,
  palette = NULL,
  fill_alpha = 0.25,
  xlab = NULL,
  ylab = NULL,
  title = NULL,
  margin_top = NULL,
  margin_right = NULL,
  margin_bottom = NULL,
  margin_left = NULL,
  dat_path = NULL,
  origin = NULL,
  writer = NULL,
  legend_position = "top-right",
  legend_placement = "outside",
  legend_orientation = NULL,
  legend_title = NULL,
  show_x_grid = NULL,
  show_y_grid = NULL,
  geometry = "box",
  bandwidth = NULL,
  adjust = 1,
  density_points = 512L,
  paired = FALSE,
  pair_alpha = 0.35,
  pair_width = 1,
  comparisons = NULL,
  order = "input",
  transform = "none",
  zoom = FALSE,
  group_layout = "auto",
  color_by_group = FALSE,
  ylim = NULL,
  caption = NULL,
  category_label_angle = 90
) {
  clean_integer_args(BoxplotConfig)
  origin <- origin %||% chart_origin(match.call(), BOXPLOT_ORIGIN_NAMES)
  BoxplotConfig(
    x = x,
    group = group,
    labels = labels,
    horizontal = horizontal,
    na_rm = na_rm,
    observation = observation,
    order = order,
    transform = transform,
    zoom = zoom,
    geometry = geometry,
    bandwidth = bandwidth,
    adjust = adjust,
    density_points = density_points,
    paired = paired,
    pair_alpha = pair_alpha,
    pair_width = pair_width,
    comparisons = comparisons,
    quartiles = quartiles,
    whisker = whisker,
    boxpoints = boxpoints,
    point_size = point_size,
    point_alpha = point_alpha,
    point_spread = point_spread,
    mean_marker = mean_marker,
    # A named color vector, such as a subset of `rtemis_colors`, is a palette.
    palette = if (!is.null(palette)) unname(palette),
    fill_alpha = fill_alpha,
    group_layout = group_layout,
    color_by_group = color_by_group,
    ylim = ylim,
    xlab = xlab,
    ylab = ylab,
    title = title,
    caption = caption,
    category_label_angle = category_label_angle,
    margin_top = margin_top,
    margin_right = margin_right,
    margin_bottom = margin_bottom,
    margin_left = margin_left,
    dat_path = dat_path,
    legend_position = legend_position,
    legend_placement = legend_placement,
    legend_orientation = legend_orientation,
    legend_title = legend_title,
    show_x_grid = show_x_grid,
    show_y_grid = show_y_grid,
    origin = origin,
    writer = writer
  )
} # /rtemis.draw::setup_BoxplotConfig


# %% resolve.BoxplotConfig ----
# The box labels are the bound column names, which the builder already derives
# from the named list it is handed -- so nothing is resolved here beyond
# recording that. The builder names the axes.
method(resolve, BoxplotConfig) <- function(config, data = NULL, ...) {
  config
}


# %% compile.BoxplotConfig ----
# The builder takes a named list, one element per box, and uses the names as
# labels -- so the bound column names carry through without a `labels` argument.
method(compile, BoxplotConfig) <- function(
  config,
  data = NULL,
  theme = NULL,
  ...
) {
  if (is.null(config@x)) {
    abort(
      "A BoxplotConfig needs `x` set to draw.",
      class = c("rtemis_null_input", "rtemis_input_error")
    )
  }
  values <- lapply(config@x, function(column) config_column(data, column, "x"))
  names(values) <- config@x
  boxplot_option(
    x = values,
    labels = config@labels,
    group = config_column(data, config@group, "group"),
    horizontal = config@horizontal,
    palette = config@palette,
    fill_alpha = config@fill_alpha,
    na_rm = config@na_rm,
    observation = config_column(data, config@observation, "observation"),
    order = config@order,
    transform = config@transform,
    geometry = config@geometry,
    bandwidth = config@bandwidth,
    adjust = config@adjust,
    density_points = config@density_points,
    paired = config@paired,
    pair_alpha = config@pair_alpha,
    pair_width = config@pair_width,
    comparisons = config_column(data, config@comparisons, "comparisons"),
    quartiles = config@quartiles,
    whisker = config@whisker,
    boxpoints = config@boxpoints,
    point_size = config@point_size,
    point_alpha = config@point_alpha,
    point_spread = config@point_spread,
    mean_marker = config@mean_marker,
    xlab = config@xlab,
    ylab = config@ylab,
    title = config@title,
    caption = config@caption,
    category_label_angle = config@category_label_angle,
    margins = config_margins(config),
    zoom = config@zoom,
    group_layout = config@group_layout,
    color_by_group = config@color_by_group,
    ylim = config@ylim,
    legend_position = config@legend_position,
    legend_placement = config@legend_placement,
    legend_orientation = config@legend_orientation,
    legend_title = config@legend_title,
    show_x_grid = config@show_x_grid,
    show_y_grid = config@show_y_grid
  )
}

# Convert semantic settings through the shared chart-config serializer.
method(to_list, BoxplotConfig) <- function(x) chart_config_to_list(x)
