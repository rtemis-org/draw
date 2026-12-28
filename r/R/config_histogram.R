# config_histogram.R
# ::rtemis.draw::
# 2026- EDG rtemis.org

# Histograms share density settings and numeric-column/group bindings.
# Bin and normalization settings determine their additional statistical contract.

# %% HistogramConfig ----
#' Histogram Configuration
#'
#' A serializable description of a histogram. Build one with
#' [setup_HistogramConfig()] rather than calling this constructor directly.
#'
#' `x` names one or more columns to bin. `group` names a column to split them
#' by, drawing one series per level. The output uses `CustomSeriesOption` in
#' ECharts `src/chart/custom/CustomSeries.ts` and `LineSeriesOption` in
#' `src/chart/line/LineSeries.ts` for optional density overlays.
#'
#' @param x Optional Character: Columns to bin, one distribution per column.
#' @param group Optional Character: Column to split the bins by.
#' @inheritParams draw_histogram breaks bins bin_edges normalization density na_rm bin_stat bar_mode fill_alpha border_alpha
#' @inheritParams draw_density n bw bandwidth kernel adjust mode order
#' @param zoom Logical: Enable a slider, Shift+wheel zoom, and drag panning on
#'   the x-axis. Ridge rows zoom together, without a slider.
#' @param palette Optional Character: Series colors, overriding the theme
#'   palette for this chart. `NULL` uses the theme's.
#' @param xlim,ylim Optional Numeric: Axis limits, length 2. What lies beyond
#'   them is cut off. `NULL` derives them from the data.
#'   On a time axis `xlim` is in epoch milliseconds.
#' @param xlab,ylab Optional Character: Axis labels. `NULL` derives them from
#'   the data, and `""` draws no label.
#' @param margin_top,margin_right,margin_bottom,margin_left Optional Integer
#'   `[0, Inf)`: Plot margins in pixels.
#' @inheritParams draw_line caption legend_position legend_placement legend_orientation legend_title show_x_grid show_y_grid
#' @inheritParams ChartConfig
#'
#' @return `HistogramConfig` object.
#'
#' @author EDG
#' @export
#'
#' @examples
#' setup_HistogramConfig(x = "mpg")@type
HistogramConfig <- new_class(
  name = "HistogramConfig",
  parent = ChartConfig,
  package = "rtemis.draw",
  properties = c(
    legend_properties(),
    gridline_properties(),
    caption_properties(),
    limit_properties(is_time = TRUE),
    # Reuse the density declarations so shared controls have identical schemas.
    DensityConfig@properties[c(
      "mode",
      "order",
      "n",
      "bw",
      "bandwidth",
      "kernel",
      "adjust",
      "na_rm"
    )],
    list(
      type = prop_chart_type("histogram"),
      # -- data binding ------------------------------------------------------
      x = prop_array(
        prop_string(),
        nullable = TRUE,
        description = "Columns to bin."
      ),
      group = prop_string(
        NULL,
        nullable = TRUE,
        description = "Column to split the bins by, one series per level."
      ),
      # -- semantics ---------------------------------------------------------
      breaks = prop_string(
        NULL,
        nullable = TRUE,
        enum = c("Sturges", "Scott", "FD", "Freedman-Diaconis"),
        description = paste(
          "Class-count rule. Unset puts the edges at multiples of a round",
          "width, 1, 2, or 5 times a power of ten, in at most 20 bins."
        )
      ),
      bins = prop_integer(
        NULL,
        nullable = TRUE,
        min = 2L,
        max = 1000000L,
        description = paste(
          "The most bins. The edges are at multiples of the smallest width, 1,",
          "2, or 5 times a power of ten, that gives at most this many."
        )
      ),
      bin_edges = prop_array(
        prop_number(),
        nullable = TRUE,
        min_items = 2L,
        description = "Strictly increasing bin edges spanning every retained value."
      ),
      normalization = prop_string(
        "count",
        enum = c("count", "probability", "percent", "density", "count_density"),
        description = "Histogram height normalization within each sample."
      ),
      bin_stat = prop_string(
        "count",
        enum = c("count", "sum", "mean", "min", "max"),
        description = "Statistic of the x observations falling in each bin."
      ),
      bar_mode = prop_string(
        "overlay",
        enum = c("overlay", "group", "stack"),
        description = "Overlay, dodge, or stack histogram groups; stacks separate positive and negative values."
      ),
      zoom = prop_boolean(
        FALSE,
        description = paste(
          "Enable a slider, Shift+wheel zoom, and drag panning on the x-axis.",
          "Ridge rows zoom together, without a slider."
        )
      ),
      density = prop_boolean(
        FALSE,
        description = "Overlay a kernel density on the histogram scale."
      ),
      # -- appearance --------------------------------------------------------
      fill_alpha = prop_number(
        NULL,
        min = 0,
        max = 1,
        nullable = TRUE,
        description = paste(
          "Bar fill opacity. Unset uses 0.5 when overlaid groups overlap and",
          "0.75 otherwise."
        )
      ),
      border_alpha = prop_number(
        1,
        min = 0,
        max = 1,
        description = "Bar border opacity. 0 draws no border."
      ),
      palette = prop_array(
        prop_string(),
        nullable = TRUE,
        description = "Series colors, overriding the theme palette. Unset uses the theme's."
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
    c(
      CONFIG_LIMIT_RULES,
      list(
        list(
          schema = list(
            `if` = list(
              required = list("bin_stat"),
              properties = list(
                bin_stat = list(not = list(const = "count"))
              )
            ),
            then = list(
              properties = list(
                normalization = list(const = "count"),
                density = list(const = FALSE)
              )
            )
          ),
          message = "Use normalization = 'count' and density = FALSE with non-count bin statistics."
        ),
        list(
          schema = list(
            `if` = list(
              required = list("bar_mode"),
              properties = list(
                bar_mode = list(not = list(const = "overlay"))
              )
            ),
            then = list(
              properties = list(
                mode = list(not = list(const = "ridge")),
                density = list(const = FALSE)
              )
            )
          ),
          message = "Use overlay bars with ridgelines or density curves."
        ),
        list(
          schema = list(
            not = list(
              required = list("bins", "bin_edges"),
              properties = list(
                bins = list(not = list(type = "null")),
                bin_edges = list(not = list(type = "null"))
              )
            )
          ),
          message = "Supply bins or bin_edges, not both."
        )
      )
    ),
    extra = function(self) {
      edges <- if (
        !is.null(self@bin_edges) &&
          any(!is.finite(diff(self@bin_edges)) | diff(self@bin_edges) <= 0)
      ) {
        "Supply strictly increasing bin_edges."
      }
      c(edges, config_ordered_limits(self))
    }
  )
) # /rtemis.draw::HistogramConfig


# %% HISTOGRAM_ORIGIN_NAMES ----
HISTOGRAM_ORIGIN_NAMES <- setdiff(
  names(HistogramConfig@properties),
  c("type", PROVENANCE_PROPS)
)


# %% setup_HistogramConfig ----
#' Set up a Histogram Configuration
#'
#' The seam between convenient input and a complete, validated object. **Every
#' argument is optional**, which is what lets the published schema require
#' nothing.
#'
#' @inheritParams HistogramConfig
#' @param origin Optional Named character: Where each value came from. Normally
#'   computed from which arguments were supplied; pass it only when restoring a
#'   config that already carries provenance.
#' @param writer Optional Named character: Which interface wrote the config.
#'
#' @return [HistogramConfig] object.
#'
#' @author EDG
#' @export
#'
#' @examples
#' draw(setup_HistogramConfig(x = "mpg"), data = mtcars)
setup_HistogramConfig <- function(
  x = NULL,
  group = NULL,
  breaks = NULL,
  palette = NULL,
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
  bins = NULL,
  bin_edges = NULL,
  normalization = "count",
  density = FALSE,
  n = 512L,
  bw = "nrd0",
  bandwidth = NULL,
  kernel = "gaussian",
  adjust = 1,
  fill_alpha = NULL,
  border_alpha = 1,
  na_rm = TRUE,
  mode = "overlap",
  order = "input",
  bin_stat = "count",
  bar_mode = "overlay",
  zoom = FALSE,
  caption = NULL,
  xlim = NULL,
  ylim = NULL
) {
  clean_integer_args(HistogramConfig)
  origin <- origin %||% chart_origin(match.call(), HISTOGRAM_ORIGIN_NAMES)
  if (is.numeric(breaks)) {
    if (!is.null(bins) || !is.null(bin_edges)) {
      abort(
        "Use numeric `breaks` or `bins`/`bin_edges`, not both.",
        class = c("rtemis_value_error", "rtemis_input_error")
      )
    }
    if (length(breaks) == 1L) {
      bins <- breaks
      origin[["bins"]] <- "user"
    } else {
      bin_edges <- breaks
      origin[["bin_edges"]] <- "user"
    }
    breaks <- NULL
    origin[["breaks"]] <- "default"
  }
  if (!is.null(bins)) {
    check_integer_scalar(bins)
    bins <- as.integer(bins)
  }
  smoothing <- setup_DensityConfig(
    n = n,
    bw = bw,
    bandwidth = bandwidth,
    kernel = kernel,
    adjust = adjust,
    na_rm = na_rm
  )
  if (is.numeric(bw)) {
    origin[["bw"]] <- "default"
    origin[["bandwidth"]] <- "user"
  }
  HistogramConfig(
    bin_stat = bin_stat,
    bar_mode = bar_mode,
    zoom = zoom,
    mode = mode,
    order = order,
    bins = bins,
    bin_edges = bin_edges,
    normalization = normalization,
    density = density,
    n = smoothing@n,
    bw = smoothing@bw,
    bandwidth = smoothing@bandwidth,
    kernel = smoothing@kernel,
    adjust = smoothing@adjust,
    fill_alpha = fill_alpha,
    border_alpha = border_alpha,
    na_rm = smoothing@na_rm,
    x = x,
    group = group,
    breaks = breaks,
    palette = palette,
    xlab = xlab,
    ylab = ylab,
    title = title,
    caption = caption,
    xlim = xlim,
    ylim = ylim,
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
} # /rtemis.draw::setup_HistogramConfig


# %% resolve.HistogramConfig ----
# The x label and the bar opacity. The label is the name of the bound column. The y
# axis shows a bin count, which has no name in the data -- and a constant like
# "Density" would be an invented default, not a derivation. Labels come from
# names; no name, no label. If such a label is wanted it belongs in the builder,
# applying to the vector path too, rather than being written into the document
# by one of them. The opacity depends on whether bars overlap, which the data
# decides through the number of nonempty samples.
method(resolve, HistogramConfig) <- function(config, data = NULL, ...) {
  x <- histogram_config_x(config, data)
  config_derive(
    config,
    list(
      xlab = if (length(config@x) == 1L) config@x else NULL,
      ylab = histogram_value_label(config),
      fill_alpha = if (!is.null(x)) {
        histogram_fill_alpha(
          distribution_samples(
            x,
            config_column(data, config@group, "group"),
            config@na_rm,
            verbosity = 0L
          ),
          config@bar_mode,
          config@mode
        )
      }
    )
  )
}


# %% histogram_config_x ----
#' Read the bound x columns of a histogram config
#'
#' @param config HistogramConfig: Config naming the columns.
#' @param data Optional data.frame: Data the columns are read from.
#' @return Numeric vector for one column, named list for several, or `NULL`
#'   when nothing is bound.
#'
#' @author EDG
#' @keywords internal
#' @noRd
histogram_config_x <- function(config, data) {
  if (length(config@x) > 1L) {
    stats::setNames(
      lapply(config@x, function(column) config_column(data, column, "x")),
      config@x
    )
  } else {
    config_column(data, config@x, "x")
  }
} # /rtemis.draw::histogram_config_x


# %% compile.HistogramConfig ----
method(compile, HistogramConfig) <- function(
  config,
  data = NULL,
  theme = NULL,
  ...
) {
  x <- histogram_config_x(config, data)
  if (is.null(x)) {
    abort(
      "A HistogramConfig needs `x` set to draw.",
      class = c("rtemis_null_input", "rtemis_input_error")
    )
  }
  histogram_option(
    x = x,
    bin_stat = config@bin_stat,
    bar_mode = config@bar_mode,
    mode = config@mode,
    order = config@order,
    group = config_column(data, config@group, "group"),
    breaks = config@breaks,
    bins = config@bins,
    bin_edges = config@bin_edges,
    normalization = config@normalization,
    density = config@density,
    n = config@n,
    bw = config@bw,
    bandwidth = config@bandwidth,
    kernel = config@kernel,
    adjust = config@adjust,
    fill_alpha = config@fill_alpha,
    border_alpha = config@border_alpha,
    na_rm = config@na_rm,
    palette = config@palette,
    xlab = config@xlab,
    ylab = config@ylab %||% histogram_value_label(config),
    title = config@title,
    caption = config@caption,
    xlim = config@xlim,
    ylim = config@ylim,
    margins = config_margins(config),
    zoom = config@zoom,
    legend_position = config@legend_position,
    legend_placement = config@legend_placement,
    legend_orientation = config@legend_orientation,
    legend_title = config@legend_title,
    show_x_grid = config@show_x_grid,
    show_y_grid = config@show_y_grid,
    is_whole = holds_whole_numbers(lapply(config@x, function(k) data[[k]]))
  )
}
