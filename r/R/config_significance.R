# config_significance.R
# ::rtemis.draw::
# 2026- EDG rtemis.org

#' Significance Plot Configuration
#'
#' One portable specification for volcano plots and categorical significance
#' bars. The latter is the MassGLM Manhattan view, not a genomic-position plot.
#' Compiles to `ScatterSeriesOption` / `BarSeriesOption` in ECharts
#' `src/chart/scatter/ScatterSeries.ts` and `src/chart/bar/BarSeries.ts`, with
#' `MarkLineOption` from `src/component/marker/MarkLineModel.ts`.
#' `to_list()` serializes the semantic configuration using schema keys;
#' `compile()` returns a [BuildRequest] for `@rtemis/draw`'s significance
#' builder.
#'
#' @section Statistical semantics:
#' P-values are adjusted once over the full supplied family before rows with
#' missing estimates or p-values are omitted from the marks. Missing hypotheses
#' still count in `n_tests`; they do not become observed p-values of one.
#' Raw and adjusted values remain in the compiled data. Function-valued
#' transforms are not accepted by this portable configuration.
#'
#' Under `neg_log10`, zero p-values have infinite mathematical height. They
#' retain their zero value but are displayed at `zero_cap`, identified by
#' triangles and a caption. No positive p-value is clamped. For identity and
#' one-minus transforms, zeros are finite and no cap is used.
#'
#' A result is significant when its adjusted p-value is below `p_thresh`. A
#' significant result is negative (low) when its estimate is below `x_thresh`
#' and positive (high) otherwise. The legend names the groups "Significant
#' negative", "Not significant", and "Significant positive", or "Significant
#' low" and "Significant high" when `x_thresh` is not zero. The bundled
#' `@rtemis/draw` builds the chart.
#'
#' @param view Character \{"volcano", "manhattan"\}: Scatter or categorical bar view.
#' @param estimate Character: Column containing coefficients or other signed effects.
#' @param p_value Character: Column containing unadjusted p-values.
#' @param label Optional Character: Outcome-label column. Unset generates row labels.
#' @param group Optional Character: Display-group column. Unset colors by significance
#'   and effect direction. Missing groups omit marks after full-family adjustment.
#'   Groups never change significance thresholds or annotation ranking.
#' @param palette Optional Character vector: Display-group colors in first-appearance
#'   order; unset uses the theme. Requires a group binding.
#' @param p_adjust_method Character: Method from [stats::p.adjust.methods]. Adjustment precedes transformation.
#' @param n_tests Optional Integer [1, Inf): Hypothesis-family size, at least the number of supplied rows. Unset counts all rows, including missing p-values.
#' @param p_transform Character \{"neg_log10", "identity", "one_minus"\}: Named display transform of adjusted p-values.
#' @param p_thresh Numeric (0, 1]: Significance threshold on adjusted p-values; the comparison is strict.
#' @param x_thresh Numeric: Effect threshold separating low and high significant results.
#' @param zero_cap Optional Numeric (0, Inf): Finite display height for zero p-values under neg_log10; must exceed all finite heights and the significance reference. Unset computes a cap one unit above their rounded-up maximum.
#' @param annotate_n Integer [0, Inf): Maximum significant feature labels per side in the volcano view, ranked by raw p-value with input-order ties.
#' @param reference Logical: Show the transformed significance threshold and, for volcanoes, the effect threshold.
#' @param legend Logical: Show the nonempty significance groups.
#' @param zoom Logical: Enable Shift+wheel zoom and drag panning: on both axes
#'   with box-zoom, undo, and reset controls for volcano plots, and with a
#'   slider on the outcome axis for Manhattan plots.
#' @param negative_color Optional Character: Color for significant effects
#'   below x_thresh. `NULL` uses the theme's negative color.
#' @param neutral_color Optional Character: Color for results that are not
#'   significant. `NULL` uses the theme's neutral color.
#' @param positive_color Optional Character: Color for significant effects at
#'   or above x_thresh. `NULL` uses the theme's positive color.
#' @param alpha Numeric `[0, 1]`: Mark opacity.
#' @param point_size Numeric (0, Inf): Scatter symbol size in pixels.
#' @param xlab Optional Character: X-axis label.
#' @param ylab Optional Character: Y-axis label.
#' @param xlim Optional Numeric: Exactly two increasing finite volcano x-axis limits. Not used by the categorical view.
#' @param ylim Optional Numeric: Exactly two increasing finite y-axis limits.
#' @param margin_top Optional Integer [0, Inf): Top plot margin in pixels.
#' @param margin_right Optional Integer [0, Inf): Right plot margin in pixels.
#' @param margin_bottom Optional Integer [0, Inf): Bottom plot margin in pixels.
#' @param margin_left Optional Integer [0, Inf): Left plot margin in pixels.
#' @inheritParams draw_line caption legend_position legend_placement legend_orientation legend_title show_x_grid show_y_grid
#' @inheritParams ChartConfig
#' @return A `SignificanceConfig` object.
#' @export
#' @examples
#' cfg <- setup_SignificanceConfig(estimate = "effect", p_value = "p")
#' draw(cfg, data = data.frame(effect = c(-2, 0.1, 3), p = c(0.001, 0.6, 0.002)))
SignificanceConfig <- new_class(
  name = "SignificanceConfig",
  parent = ChartConfig,
  package = "rtemis.draw",
  properties = c(
    legend_properties(),
    gridline_properties(),
    caption_properties(),
    list(
      type = prop_chart_type("significance"),
      view = prop_string(
        "volcano",
        enum = c("volcano", "manhattan"),
        description = "Scatter or categorical bar view."
      ),
      estimate = prop_string(
        "estimate",
        description = "Column containing coefficients or other signed effects."
      ),
      p_value = prop_string(
        "p_value",
        description = "Column containing unadjusted p-values."
      ),
      label = prop_string(
        NULL,
        nullable = TRUE,
        description = "Outcome-label column. Unset generates row labels."
      ),
      group = prop_string(
        NULL,
        nullable = TRUE,
        description = "Optional display-group column, independent of significance."
      ),
      palette = prop_array(
        prop_string(),
        nullable = TRUE,
        min_items = 1L,
        description = "Display-group colors in first-appearance order; unset uses the theme."
      ),
      p_adjust_method = prop_string(
        "holm",
        enum = stats::p.adjust.methods,
        description = "Multiple-testing adjustment method. Adjustment precedes transformation."
      ),
      n_tests = prop_integer(
        NULL,
        nullable = TRUE,
        min = 1L,
        description = "Hypothesis-family size, at least the number of supplied rows. Unset counts all rows, including missing p-values."
      ),
      p_transform = prop_string(
        "neg_log10",
        enum = c("neg_log10", "identity", "one_minus"),
        description = "Named display transform of adjusted p-values."
      ),
      p_thresh = prop_number(
        0.05,
        exclusive_min = 0,
        max = 1,
        description = "Significance threshold on adjusted p-values; the comparison is strict."
      ),
      x_thresh = prop_number(
        0,
        description = "Effect threshold separating low and high significant results."
      ),
      zero_cap = prop_number(
        NULL,
        nullable = TRUE,
        exclusive_min = 0,
        description = "Finite display height for zero p-values under neg_log10; must exceed all finite heights and the significance reference. Unset computes a cap one unit above their rounded-up maximum."
      ),
      annotate_n = prop_integer(
        7L,
        min = 0L,
        description = "Maximum significant feature labels per side in the volcano view, ranked by raw p-value with input-order ties."
      ),
      reference = prop_boolean(
        TRUE,
        description = "Show the transformed significance threshold and, for volcanoes, the effect threshold."
      ),
      legend = prop_boolean(
        TRUE,
        description = "Show the nonempty significance groups."
      ),
      zoom = prop_boolean(
        FALSE,
        description = paste(
          "Enable Shift+wheel zoom and drag panning: on both axes with box-zoom",
          "controls for volcano plots, with a slider on the outcome axis for",
          "Manhattan plots."
        )
      ),
      negative_color = prop_string(
        NULL,
        nullable = TRUE,
        description = "Color for significant effects below x_thresh. Unset uses the theme's negative color."
      ),
      neutral_color = prop_string(
        NULL,
        nullable = TRUE,
        description = "Color for results that are not significant. Unset uses the theme's neutral color."
      ),
      positive_color = prop_string(
        NULL,
        nullable = TRUE,
        description = "Color for significant effects at or above x_thresh. Unset uses the theme's positive color."
      ),
      alpha = prop_number(0.8, min = 0, max = 1, description = "Mark opacity."),
      point_size = prop_number(
        8,
        exclusive_min = 0,
        description = "Scatter symbol size in pixels."
      ),
      xlab = prop_string(
        NULL,
        nullable = TRUE,
        description = paste(
          "X axis label. Unset names what the axis measures, and an empty",
          "string draws no label."
        )
      ),
      ylab = prop_string(
        NULL,
        nullable = TRUE,
        description = paste(
          "Y axis label. Unset names what the axis measures, and an empty",
          "string draws no label."
        )
      ),
      xlim = prop_array(
        prop_number(),
        nullable = TRUE,
        min_items = 2L,
        description = paste(
          "X axis limits of the volcano view, two increasing numbers. Unset",
          "derives them from the data."
        )
      ),
      ylim = prop_array(
        prop_number(),
        nullable = TRUE,
        min_items = 2L,
        description = paste(
          "Y axis limits, two increasing numbers. Unset derives them from the",
          "data."
        )
      ),
      margin_top = prop_integer(
        NULL,
        nullable = TRUE,
        min = 0L,
        description = paste(
          "Top margin in pixels. Unset leaves room for the title, labels, and",
          "legend at that side."
        )
      ),
      margin_right = prop_integer(
        NULL,
        nullable = TRUE,
        min = 0L,
        description = paste(
          "Right margin in pixels. Unset leaves room for the title, labels,",
          "and legend at that side."
        )
      ),
      margin_bottom = prop_integer(
        NULL,
        nullable = TRUE,
        min = 0L,
        description = paste(
          "Bottom margin in pixels. Unset leaves room for the title, labels,",
          "and legend at that side."
        )
      ),
      margin_left = prop_integer(
        NULL,
        nullable = TRUE,
        min = 0L,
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
              required = list("palette"),
              properties = list(
                palette = list(not = list(type = "null"))
              )
            ),
            then = list(
              properties = list(group = list(not = list(type = "null")))
            )
          ),
          message = "Supply a group binding with palette, or use the significance color settings."
        ),
        list(
          schema = list(
            `if` = list(
              required = list("view"),
              properties = list(view = list(const = "manhattan"))
            ),
            then = list(properties = list(xlim = list(type = "null")))
          ),
          message = "Use xlim only for the volcano view."
        ),
        list(
          schema = list(
            `if` = list(
              required = list("p_transform"),
              properties = list(
                p_transform = list(not = list(const = "neg_log10"))
              )
            ),
            then = list(
              properties = list(zero_cap = list(type = "null"))
            )
          ),
          message = "Use zero_cap only with neg_log10."
        )
      )
    ),
    extra = config_ordered_limits
  )
)

SIGNIFICANCE_ORIGIN_NAMES <- setdiff(
  names(SignificanceConfig@properties),
  c("type", PROVENANCE_PROPS)
)

#' Set Up a Significance Plot Configuration
#'
#' Build a validated configuration with provenance for authored settings.
#' @inheritParams SignificanceConfig
#' @param origin Optional Named character: Per-property provenance.
#' @param writer Optional Named character: Interface name and version.
#' @return A [SignificanceConfig] object.
#' @export
#' @examples
#' setup_SignificanceConfig(view = "manhattan", p_adjust_method = "BH")
setup_SignificanceConfig <- function(
  view = "volcano",
  estimate = "estimate",
  p_value = "p_value",
  label = NULL,
  p_adjust_method = "holm",
  n_tests = NULL,
  p_transform = "neg_log10",
  p_thresh = 0.05,
  x_thresh = 0,
  zero_cap = NULL,
  annotate_n = 7L,
  reference = TRUE,
  legend = TRUE,
  negative_color = NULL,
  neutral_color = NULL,
  positive_color = NULL,
  alpha = 0.8,
  point_size = 8,
  xlab = NULL,
  ylab = NULL,
  xlim = NULL,
  ylim = NULL,
  margin_top = NULL,
  margin_right = NULL,
  margin_bottom = NULL,
  margin_left = NULL,
  title = NULL,
  dat_path = NULL,
  origin = NULL,
  writer = NULL,
  legend_position = "top-right",
  legend_placement = "outside",
  legend_orientation = NULL,
  legend_title = NULL,
  show_x_grid = NULL,
  show_y_grid = NULL,
  group = NULL,
  palette = NULL,
  zoom = FALSE,
  caption = NULL
) {
  clean_integer_args(SignificanceConfig)
  origin <- origin %||% chart_origin(match.call(), SIGNIFICANCE_ORIGIN_NAMES)
  SignificanceConfig(
    view = view,
    estimate = estimate,
    p_value = p_value,
    label = label,
    group = group,
    palette = palette,
    p_adjust_method = p_adjust_method,
    n_tests = n_tests,
    p_transform = p_transform,
    p_thresh = p_thresh,
    x_thresh = x_thresh,
    zero_cap = zero_cap,
    annotate_n = annotate_n,
    reference = reference,
    legend = legend,
    zoom = zoom,
    negative_color = negative_color,
    neutral_color = neutral_color,
    positive_color = positive_color,
    alpha = alpha,
    point_size = point_size,
    xlab = xlab,
    ylab = ylab,
    xlim = xlim,
    ylim = ylim,
    margin_top = margin_top,
    margin_right = margin_right,
    margin_bottom = margin_bottom,
    margin_left = margin_left,
    title = title,
    caption = caption,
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
}

# %% significance_axis_names ----
#' Axis names of a significance chart when the author sets none
#'
#' x: "Coefficient" for a volcano and "Outcome" for Manhattan bars. y: the
#' transformed adjusted p-value, "-log10(Holm-adjusted p)", "Holm-adjusted p",
#' or "1 - Holm-adjusted p", with "p" alone for `none`. `@rtemis/draw`'s
#' `significanceAxisNames()` writes the same text.
#' @param config [SignificanceConfig].
#' @return Named list of `x` and `y`.
#' @keywords internal
#' @noRd
significance_axis_names <- function(config) {
  method <- c(
    holm = "Holm",
    hochberg = "Hochberg",
    hommel = "Hommel",
    bonferroni = "Bonferroni",
    BH = "BH",
    BY = "BY",
    fdr = "FDR",
    none = ""
  )[[config@p_adjust_method]]
  p <- if (nzchar(method)) paste0(method, "-adjusted p") else "p"
  list(
    x = if (config@view == "volcano") "Coefficient" else "Outcome",
    y = switch(
      config@p_transform,
      neg_log10 = paste0("-log10(", p, ")"),
      identity = p,
      one_minus = paste("1 -", p)
    )
  )
} # /rtemis.draw::significance_axis_names


# Resolve inexpensive metadata here. Data adjustment and mark preparation run
# once in compile(), which always starts from the unadjusted p-value column.
method(resolve, SignificanceConfig) <- function(config, data = NULL, ...) {
  names <- significance_axis_names(config)
  config_derive(
    config,
    list(
      n_tests = if (!is.null(data)) {
        as.integer(length(config_column(data, config@p_value, "p_value")))
      } else {
        NULL
      },
      xlab = names[["x"]],
      ylab = names[["y"]]
    )
  )
}

method(compile, SignificanceConfig) <- function(
  config,
  data = NULL,
  theme = NULL,
  ...
) {
  check_dots_empty(...)
  significance_request(config, data, theme = theme)
}

# Serialize the semantic configuration; compile() produces the ECharts option.
method(to_list, SignificanceConfig) <- function(x) {
  chart_config_to_list(x)
}
