# config_pie.R
# ::rtemis.draw::
# 2026- EDG rtemis.org

# The pie chart's config: no axes, so no axis labels and no margins. The
# @rtemis/draw pie builder draws it.

# %% PieConfig ----
#' Pie Chart Configuration
#'
#' A serializable description of a pie chart. Build one with
#' [setup_PieConfig()] rather than calling this constructor directly.
#'
#' @param values Optional Character: Column holding the slice values.
#' @param labels Optional Character: Column holding the slice labels.
#' @inheritParams draw_pie label_format percent_digits
#' @param radius Character: Outer radius, as a CSS length or percentage.
#' @param inner_radius Optional Character: Inner radius of a donut, as a CSS
#'   length or percentage. `NULL` draws a full pie.
#' @param show_labels Logical: Whether each slice carries its label.
#' @param rose_type Optional Character \{"radius", "area"\}: Draw as a
#'   Nightingale rose chart, sizing slices by radius or by area. `NULL` draws a
#'   plain pie.
#' @param palette Optional Character: Slice colors, overriding the theme
#'   palette for this chart. `NULL` uses the theme's.
#' @inheritParams draw_line legend_position legend_placement legend_orientation legend_title
#' @inheritParams ChartConfig
#'
#' @return `PieConfig` object.
#'
#' @author EDG
#' @export
#'
#' @examples
#' setup_PieConfig(values = "n", labels = "kind")@type
PieConfig <- new_class(
  name = "PieConfig",
  parent = ChartConfig,
  package = "rtemis.draw",
  properties = c(
    legend_properties(),
    list(
      type = prop_chart_type("pie"),
      # -- data binding ------------------------------------------------------
      values = column_property(
        prop_string(
          NULL,
          nullable = TRUE,
          description = "Column holding the slice values."
        ),
        required_to_draw = TRUE
      ),
      labels = column_property(
        prop_string(
          NULL,
          nullable = TRUE,
          description = "Column holding the slice labels."
        ),
        required_to_draw = TRUE
      ),
      label_format = prop_string(
        "name",
        enum = c("name", "value", "percent", "name_value", "name_percent"),
        description = "What the label of a slice holds."
      ),
      percent_digits = prop_integer(
        1L,
        min = 0L,
        max = 6L,
        description = "Decimal places of the percents."
      ),
      show_labels = prop_boolean(
        TRUE,
        description = "Whether each slice carries its label."
      ),
      # -- semantics ---------------------------------------------------------
      rose_type = prop_string(
        NULL,
        enum = c("radius", "area"),
        nullable = TRUE,
        description = "Draw as a Nightingale rose chart. Unset draws a plain pie."
      ),
      # -- appearance --------------------------------------------------------
      radius = prop_string(
        "75%",
        description = "Outer radius, as a CSS length or percentage."
      ),
      inner_radius = prop_string(
        NULL,
        nullable = TRUE,
        description = "Inner radius of a donut, as a CSS length or percentage. Unset draws a full pie."
      ),
      palette = prop_array(
        prop_string(),
        nullable = TRUE,
        description = "Slice colors, overriding the theme palette. Unset uses the theme's."
      )
    )
  )
) # /rtemis.draw::PieConfig


# %% PIE_ORIGIN_NAMES ----
PIE_ORIGIN_NAMES <- setdiff(
  names(PieConfig@properties),
  c("type", PROVENANCE_PROPS)
)


# %% setup_PieConfig ----
#' Set up a Pie Chart Configuration
#'
#' The seam between convenient input and a complete, validated object. **Every
#' argument is optional**, which is what lets the published schema require
#' nothing.
#'
#' @inheritParams PieConfig
#' @param origin Optional Named character: Where each value came from. Normally
#'   computed from which arguments were supplied; pass it only when restoring a
#'   config that already carries provenance.
#' @param writer Optional Named character: Which interface wrote the config.
#'
#' @return [PieConfig] object.
#'
#' @author EDG
#' @export
#'
#' @examples
#' counts <- data.frame(kind = c("a", "b", "c"), n = c(3, 5, 2))
#' draw(setup_PieConfig(values = "n", labels = "kind"), data = counts)
setup_PieConfig <- function(
  values = NULL,
  labels = NULL,
  radius = "75%",
  inner_radius = NULL,
  rose_type = NULL,
  label_format = "name",
  percent_digits = 1L,
  show_labels = TRUE,
  palette = NULL,
  title = NULL,
  dat_path = NULL,
  origin = NULL,
  writer = NULL,
  legend_position = "top-right",
  legend_placement = "outside",
  legend_orientation = NULL,
  legend_title = NULL
) {
  clean_integer_args(PieConfig)
  origin <- origin %||% chart_origin(match.call(), PIE_ORIGIN_NAMES)
  PieConfig(
    values = values,
    labels = labels,
    radius = radius,
    inner_radius = inner_radius,
    rose_type = rose_type,
    label_format = label_format,
    percent_digits = percent_digits,
    show_labels = show_labels,
    palette = palette,
    title = title,
    dat_path = dat_path,
    legend_position = legend_position,
    legend_placement = legend_placement,
    legend_orientation = legend_orientation,
    legend_title = legend_title,
    origin = origin,
    writer = writer
  )
} # /rtemis.draw::setup_PieConfig


# %% resolve.PieConfig ----
# Nothing to derive: a pie has no axes to label and no limits to compute. The
# method exists so every config type resolves through the same call, rather than
# `draw()` having to know which types have one.
method(resolve, PieConfig) <- function(config, data = NULL, ...) {
  config
}


# %% compile.PieConfig ----
# The request for the pie builder, which sums the rows of each label and checks
# the values.
method(compile, PieConfig) <- function(config, data = NULL, theme = NULL, ...) {
  if (is.null(config@values) || is.null(config@labels)) {
    abort(
      "A PieConfig needs both `values` and `labels` set to draw.",
      class = c("rtemis_null_input", "rtemis_input_error")
    )
  }
  check_named(data, config@labels, "labels", "a part")
  check_parts(data, config@values, "values")
  BuildRequest(
    type = "pie",
    data = tabular_json(data, unique(c(config@labels, config@values))),
    config = config_members(config),
    appearance = list()
  )
}
