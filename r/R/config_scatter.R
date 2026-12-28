# config_scatter.R
# ::rtemis.draw::
# 2026- EDG rtemis.org

# The scatter chart's config, the setup function that builds it, and its
# compile method, which returns the build request the @rtemis/draw scatter
# builder draws.

# %% ScatterConfig ----
#' Scatter Chart Configuration
#'
#' A serializable description of a scatter chart: which columns it binds, its
#' semantics, and its appearance. Build one with [setup_ScatterConfig()] rather
#' than calling this constructor directly.
#'
#' The data-binding properties (`x`, `y`, `size`, `group`, `color`, `hover`)
#' hold **column names**, not values. The values come from the `data` argument
#' to [draw()], or from the inherited `dat_path`.
#'
#' The fit members name a model, which rtemis.draw fits in R; the
#' `@rtemis/draw` scatter builder draws the points and the fitted curves.
#'
#' Margins are four scalars, one per side; [draw_scatter()] takes them as one
#' `margins` vector. Sides left `NULL` take the chart's layout.
#'
#' @param x Optional Character: Column drawn on the x axis: numeric, or a date
#'   or date-time.
#' @param y Optional Character: Numeric columns drawn on the y axis, one series
#'   each.
#' @param size Optional Character: Nonnegative numeric column that sets each
#'   symbol's area in proportion to its value, the largest value at five times
#'   `point_size` across (30 pixels at the default).
#' @param group Optional Character: Column to group and color points by.
#' @param color Optional Character: Numeric column mapped to a continuous color
#'   scale. Excludes `group`.
#' @param color_scale_type Character: Color scale of `color`: `"sequential"`, from
#'   the lowest to the highest value, or `"diverging"`, centered on zero.
#' @param colormap Optional Character: The name of a color scheme (`"magma"`,
#'   `"inferno"`, `"plasma"`, `"viridis"`, `"cividis"`, `"rocket"`, `"mako"`,
#'   `"turbo"`), or two or more colors of the color scale, low to high. `NULL`
#'   uses the theme's sign colors.
#' @param reverse_colormap Logical: Reverse the color scale, one from the theme
#'   as well.
#' @param fit Optional Character: Model fitted to each series: `"glm"`,
#'   `"polynomial"`, `"loess"`, `"gam"`, or an rtemis supervised learning
#'   algorithm name such as `"LINAD"`, which requires the rtemis package.
#'   `NULL` draws no fit. See [draw_scatter()].
#' @param fit_params Optional Named list: Arguments of the model, e.g.
#'   `list(degree = 2)` for `"polynomial"` or `list(max_leaves = 8)` for
#'   `"LINAD"`. See [draw_scatter()].
#' @param fit_per_group Logical: Fit each series. `FALSE` fits one curve over
#'   every group.
#' @param fit_name Optional Character: Text added to the legend entry of each
#'   fitted series.
#' @param rug Logical: Show marginal marks along the x and y axes.
#' @param hover Optional Character: Column containing per-observation tooltip labels.
#' @inheritParams draw_scatter se se_times rsq
#' @param diagonal Logical: Draw the identity line within the axis limits.
#' @param diagonal_color Optional Character: Identity-line color.
#' @param n_fit Integer `[2, Inf)`: Points each fitted curve is evaluated at.
#' @param fit_alpha Numeric `[0, 1]`: Opacity of the interval.
#' @param point_size Numeric `(0, Inf)`: Symbol diameter in pixels of points
#'   without `size`; with `size`, the largest value's symbol is five times it
#'   across. This function always sets it: a config document of another host
#'   that leaves it out draws the largest symbol of `size` at a twelfth of the
#'   plot's width, from 10 to 30 pixels.
#' @param color_title Optional Character: Title of the color scale. `NULL` uses
#'   the `color` column's name.
#' @param size_title Optional Character: Title of the size key. `NULL` uses the
#'   `size` column's name.
#' @param zoom Logical: Enable Shift+wheel zoom, drag panning, and box-zoom
#'   controls on both axes. With `square` or `equal_axes`, the controls omit
#'   box zoom, which sets each axis independently.
#' @param point_alpha Optional Numeric `[0, 1]`: Point opacity. `NULL` sets it
#'   from the number of points drawn, falling from 0.9 for a handful of points
#'   to 0.15 for 100,000 or more, so that overlapping points stay visible.
#' @param palette Optional Character: Series colors, overriding the theme
#'   palette for this chart. `NULL` uses the theme's.
#' @param pad Numeric `[0, Inf)`: Fraction of the data range to extend each axis
#'   by when `xlim` / `ylim` are not given. The default matches base R's
#'   `xaxs = "r"`, which extends the range by 4% at each end.
#' @param square Logical: If TRUE, draw the plotting box square -- equal height
#'   and width in pixels, excluding axis labels and margins.
#' @param equal_axes Logical: If TRUE, give one data unit the same size in
#'   pixels on both axes. Set with `square` for a plot that is both, such as a
#'   true-versus-predicted plot whose identity line runs at 45 degrees; the two
#'   axes are then made to span the same interval.
#' @param xlim,ylim Optional Numeric: Axis limits, length 2. `NULL` derives them
#'   from the data, padded by `pad`, and an end of `NA`, as in `c(0, NA)`, that
#'   end.
#' @param xlab,ylab Optional Character: Axis labels. `NULL` names the x axis
#'   after the `x` column, and the y axis after the `y` column where there is
#'   one alone. `""` draws no label.
#' @param margin_top,margin_right,margin_bottom,margin_left Optional Integer
#'   `[0, Inf)`: Plot margins in pixels.
#' @param dat_path Optional Character: Path to the data, read at draw time. The
#'   serializable alternative to passing `data` to [draw()].
#' @inheritParams draw_line caption legend_position legend_placement legend_orientation legend_title show_x_grid show_y_grid
#' @inheritParams ChartConfig
#'
#' @return `ScatterConfig` object.
#'
#' @author EDG
#' @export
#'
#' @examples
#' cfg <- setup_ScatterConfig(x = "wt", y = "mpg", fit = "glm")
#' cfg@fit
ScatterConfig <- new_class(
  name = "ScatterConfig",
  parent = ChartConfig,
  package = "rtemis.draw",
  properties = c(
    legend_properties(),
    gridline_properties(),
    caption_properties(),
    fit_properties(),
    list(
      type = prop_chart_type("scatter"),
      # -- data binding: column names, never values --------------------------
      x = column_property(
        prop_string(
          NULL,
          nullable = TRUE,
          description = "Column drawn on the x axis: numeric, or a date or date-time."
        ),
        required_to_draw = TRUE
      ),
      y = column_property(
        prop_array(
          prop_string(),
          nullable = TRUE,
          description = "Numeric columns drawn on the y axis, one series each."
        ),
        required_to_draw = TRUE
      ),
      size = column_property(prop_string(
        NULL,
        nullable = TRUE,
        description = paste(
          "Nonnegative numeric column that sets each symbol's area in",
          "proportion to its value."
        )
      )),
      group = column_property(prop_string(
        NULL,
        nullable = TRUE,
        description = "Column to group and color points by."
      )),
      color = column_property(prop_string(
        NULL,
        nullable = TRUE,
        description = "Numeric column mapped to a continuous color scale. Excludes group."
      )),
      hover = column_property(prop_string(
        NULL,
        nullable = TRUE,
        description = "Column containing literal observation tooltip labels."
      )),
      rug = prop_boolean(
        FALSE,
        description = "Show marginal marks on both axes."
      ),
      # -- semantics ---------------------------------------------------------
      diagonal = prop_boolean(
        FALSE,
        description = "Draw the identity line within the axis limits."
      ),
      diagonal_color = prop_string(
        NULL,
        nullable = TRUE,
        description = "Identity-line color. Unset uses a neutral gray."
      ),
      zoom = prop_boolean(
        FALSE,
        description = paste(
          "Enable Shift+wheel zoom, drag panning, and box-zoom controls on",
          "both axes. Square or equally scaled plots omit box zoom."
        )
      ),
      # -- appearance --------------------------------------------------------
      color_scale_type = prop_string(
        "sequential",
        enum = c("sequential", "diverging"),
        description = paste(
          "Color scale of color: sequential from the lowest to the highest",
          "value, or diverging, centered on zero."
        )
      ),
      colormap = prop_array(
        prop_string(),
        nullable = TRUE,
        description = paste(
          "Name of a color scheme (magma, inferno, plasma, viridis, cividis,",
          "rocket, mako, turbo), or two or more colors of the color scale, low",
          "to high. Unset uses the theme's sign colors."
        )
      ),
      reverse_colormap = prop_boolean(
        FALSE,
        description = "Reverse the color scale, one from the theme as well."
      ),
      color_title = prop_string(
        NULL,
        nullable = TRUE,
        description = "Title of the color scale. Unset uses the color column's name."
      ),
      size_title = prop_string(
        NULL,
        nullable = TRUE,
        description = "Title of the size key. Unset uses the size column's name."
      ),
      point_size = prop_number(
        6,
        exclusive_min = 0,
        description = paste(
          "Symbol diameter in pixels of points without size; with size, the",
          "largest value's symbol is five times it across."
        )
      ),
      point_alpha = prop_number(
        NULL,
        min = 0,
        max = 1,
        nullable = TRUE,
        description = paste(
          "Point opacity. Unset sets it from the number of points drawn, so",
          "that overlapping points stay visible."
        )
      ),
      palette = prop_array(
        prop_string(),
        nullable = TRUE,
        description = "Series colors, overriding the theme palette. Unset uses the theme's."
      ),
      square = prop_boolean(
        FALSE,
        description = paste(
          "Draw the plotting box square: equal height and width in pixels,",
          "excluding axis labels and margins."
        )
      ),
      equal_axes = prop_boolean(
        FALSE,
        description = paste(
          "Give one data unit the same size in pixels on both axes. In a",
          "square plotting box, both axes span the same interval."
        )
      ),
      pad = prop_number(
        DEFAULT_PAD,
        min = 0,
        description = paste(
          "Fraction of the data range to extend each axis by when the limits",
          "are not given."
        )
      ),
      xlim = axis_limits_property(
        "X axis limits. Unset derives them from the data."
      ),
      ylim = axis_limits_property(
        "Y axis limits. Unset derives them from the data."
      ),
      xlab = prop_string(
        NULL,
        min_length = 0L,
        nullable = TRUE,
        description = paste(
          "X axis label. Unset names what the axis measures, and an empty",
          "string draws no label."
        )
      ),
      ylab = prop_string(
        NULL,
        min_length = 0L,
        nullable = TRUE,
        description = paste(
          "Y axis label. Unset names what the axis measures, and an empty",
          "string draws no label."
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
  validator = config_validator(
    list(FIT_PARAMS_RULE, COLOR_GROUP_RULE, COLOR_Y_RULE),
    extra = config_ordered_limits
  )
) # /rtemis.draw::ScatterConfig


# %% SCATTER_ORIGIN_NAMES ----
# The properties an origin map covers: every settable one, so a complete map
# records the provenance of every member.
SCATTER_ORIGIN_NAMES <- setdiff(
  names(ScatterConfig@properties),
  c("type", PROVENANCE_PROPS)
)


# %% setup_ScatterConfig ----
#' Set up a Scatter Chart Configuration
#'
#' Builds a complete, validated [ScatterConfig] from the arguments given, every
#' other member at its default. **Every argument is optional**, so the
#' published schema requires nothing: an authored config is a subset of the
#' full set. [draw_scatter()] takes vectors instead, and requires `x` and `y`.
#'
#' @inheritParams ScatterConfig
#' @param origin Optional Named character: Where each value came from. Normally
#'   computed from which arguments were supplied; pass it only when restoring a
#'   config that already carries provenance.
#' @param writer Optional Named character: Which interface wrote the config, as
#'   `name` and `version`.
#'
#' @return [ScatterConfig] object.
#'
#' @author EDG
#' @export
#'
#' @examples
#' cfg <- setup_ScatterConfig(x = "wt", y = "mpg", fit = "glm", title = "Cars")
#' draw(cfg, data = mtcars)
setup_ScatterConfig <- function(
  x = NULL,
  y = NULL,
  size = NULL,
  group = NULL,
  color = NULL,
  color_scale_type = "sequential",
  colormap = NULL,
  reverse_colormap = FALSE,
  color_title = NULL,
  size_title = NULL,
  fit = NULL,
  fit_params = NULL,
  fit_per_group = TRUE,
  se = TRUE,
  n_fit = 200L,
  fit_alpha = 0.25,
  point_size = 6,
  palette = NULL,
  pad = DEFAULT_PAD,
  square = FALSE,
  equal_axes = FALSE,
  xlim = NULL,
  ylim = NULL,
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
  se_times = NULL,
  rsq = FALSE,
  diagonal = FALSE,
  diagonal_color = NULL,
  legend_position = "top-right",
  legend_placement = "outside",
  legend_orientation = NULL,
  legend_title = NULL,
  show_x_grid = NULL,
  show_y_grid = NULL,
  fit_name = NULL,
  rug = FALSE,
  hover = NULL,
  point_alpha = NULL,
  zoom = FALSE,
  caption = NULL
) {
  clean_integer_args(ScatterConfig)
  # An explicit `origin` (from read_chart_config()) is carried through a round
  # trip as given, so a defaulted value keeps its provenance.
  origin <- origin %||% chart_origin(match.call(), SCATTER_ORIGIN_NAMES)
  ScatterConfig(
    x = x,
    y = y,
    size = size,
    group = group,
    color = color,
    color_scale_type = color_scale_type,
    colormap = colormap,
    reverse_colormap = reverse_colormap,
    color_title = color_title,
    size_title = size_title,
    fit = fit,
    fit_params = fit_params,
    fit_per_group = fit_per_group,
    fit_name = fit_name,
    rug = rug,
    hover = hover,
    se = se,
    se_times = se_times,
    rsq = rsq,
    diagonal = diagonal,
    diagonal_color = diagonal_color,
    n_fit = n_fit,
    fit_alpha = fit_alpha,
    point_size = point_size,
    point_alpha = point_alpha,
    zoom = zoom,
    palette = palette,
    pad = pad,
    square = square,
    equal_axes = equal_axes,
    xlim = xlim,
    ylim = ylim,
    xlab = xlab,
    ylab = ylab,
    title = title,
    caption = caption,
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
} # /rtemis.draw::setup_ScatterConfig


# %% resolve.ScatterConfig ----
# Fills in what the data determines: axis limits from the rows drawn, and point
# opacity from their number. A property the author set is kept. The builder
# names the axes, and `palette` stays NULL, so each interface applies its own.
# With `fit`, unset limits stay NULL: the curves and their bands count toward
# them, and the builder, which holds the curves, derives them.
method(resolve, ScatterConfig) <- function(config, data = NULL, ...) {
  data <- measure_columns(data, config@y)
  keep <- if (!is.null(data) && !is.null(config@x) && !is.null(config@y)) {
    scatter_keep(config, data)
  }
  x <- if (!is.null(keep)) config_column(data, config@x, "x")[keep]
  ys <- if (!is.null(keep)) {
    unlist(
      lapply(config@y, function(y) config_column(data, y, "y")[keep]),
      use.names = FALSE
    )
  }
  numeric_x <- if (!is.null(x) && is.numeric(x)) x
  time_x <- if (!is.null(x) && is_time_axis(x)) time_axis_ms(x)
  # `square` with `equal_axes` sets both axes to one interval, recorded in the
  # document so that reading it back draws the same chart.
  if (!is.null(config@fit)) {
    numeric_x <- time_x <- ys <- NULL
  }
  common <- equal_axis_limits(
    numeric_x,
    ys,
    config@xlim,
    config@ylim,
    config@pad,
    config@square,
    config@equal_axes
  )
  config_derive(
    config,
    list(
      xlim = fill_limits(
        common[["xlim"]],
        if (!is.null(numeric_x %||% time_x)) {
          calc_limits(numeric_x %||% time_x, config@pad)
        },
        "xlim"
      ),
      ylim = fill_limits(
        common[["ylim"]],
        if (!is.null(ys)) calc_limits(ys, config@pad),
        "ylim"
      ),
      point_alpha = if (!is.null(keep)) auto_alpha(sum(keep) * length(config@y))
    )
  )
}


# %% scatter_keep ----
#' The rows a scatter chart draws
#'
#' A row is drawn when its x, its group, its size, and its color are present;
#' each `y` column then draws the rows where it has a value.
#'
#' @param config [ScatterConfig].
#' @param data data.frame: The chart data.
#'
#' @return Logical, one per row of `data`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
scatter_keep <- function(config, data) {
  keep <- !is.na(config_column(data, config@x, "x"))
  for (role in c("group", "size", "color")) {
    values <- config_column(data, prop(config, role), role)
    if (!is.null(values)) {
      keep <- keep & !is.na(values)
    }
  }
  keep &
    Reduce(
      `|`,
      lapply(config@y, function(y) !is.na(config_column(data, y, "y")))
    )
} # /rtemis.draw::scatter_keep


# %% compile.ScatterConfig ----
# A build request for the @rtemis/draw scatter builder: the bound columns, and
# the curves `fit` names, fitted in R.
method(compile, ScatterConfig) <- function(
  config,
  data = NULL,
  theme = NULL,
  ...
) {
  if (is.null(config@x) || is.null(config@y)) {
    abort(
      "A ScatterConfig needs both `x` and `y` set to draw.",
      class = c("rtemis_null_input", "rtemis_input_error")
    )
  }
  columns <- bound_columns(
    config,
    data,
    c("x", "y", "group", "size", "color", "hover")
  )
  check_points(config, data)
  given <- measure_columns(data, config@y, keep_infinite = TRUE)
  data <- measure_columns(data, config@y)
  report_left_out(list(
    x = data[[config@x]],
    # A row with a value in one of several `y` columns is drawn.
    y = Reduce(
      function(a, b) {
        ifelse(is.finite(a), a, ifelse(is.finite(b) | is.na(a), b, a))
      },
      given[config@y]
    ),
    group = config_column(data, config@group, "group"),
    size = config_column(data, config@size, "size"),
    color = config_column(data, config@color, "color")
  ))
  BuildRequest(
    type = "scatter",
    data = tabular_json(
      data,
      columns,
      fits = fit_curves(config, data, keep = scatter_keep(config, data)),
      group = config@group
    ),
    config = config_members(config),
    appearance = list()
  )
}


# %% render_meta.ScatterConfig ----
# The widget and SVG export place the legend, the color scale, and the size
# key from the legend members.
method(render_meta, ScatterConfig) <- function(config, option) {
  legend_meta(
    config@legend_position,
    config@legend_placement,
    config@legend_orientation,
    config@legend_title
  )
}
