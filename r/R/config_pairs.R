# config_pairs.R
# ::rtemis.draw::
# 2026- EDG rtemis.org

# %% PairsConfig ----
#' Pairs Chart Configuration
#'
#' A serializable description of a pairs chart. Build one with
#' [setup_PairsConfig()] rather than calling this constructor directly.
#'
#' `variables` names the columns to draw, and `group` optionally names a
#' column that colors them. Data given without `variables` draws every column
#' other than `group`.
#'
#' @param variables Optional Character: Two or more columns to draw, in order. `NULL` draws every column of the data other than `group`.
#' @param group Optional Character: Column whose levels color the
#'   scatterplots, densities, and correlations.
#' @inheritParams draw_pairs upper_panel cor_method point_size point_alpha pad
#' @param palette Optional Character: Group colors, overriding the theme
#'   palette for this chart. `NULL` uses the theme's.
#' @param margin_top,margin_right,margin_bottom,margin_left Optional Integer
#'   `[0, Inf)`: Plot margins in pixels.
#' @inheritParams draw_line legend_position legend_placement legend_orientation legend_title show_x_grid show_y_grid
#' @inheritParams ChartConfig
#'
#' @return `PairsConfig` object.
#'
#' @author EDG
#' @export
#'
#' @examples
#' setup_PairsConfig(group = "Species")@type
PairsConfig <- new_class(
  name = "PairsConfig",
  parent = ChartConfig,
  package = "rtemis.draw",
  properties = c(
    legend_properties(),
    gridline_properties(),
    list(
      type = prop_chart_type("pairs"),
      # -- data binding ------------------------------------------------------
      variables = column_property(prop_array(
        prop_string(),
        nullable = TRUE,
        description = "Columns to draw, one row and one column of cells each. Unset draws every column other than group."
      )),
      group = column_property(prop_string(
        NULL,
        nullable = TRUE,
        description = "Column whose levels color the scatterplots, densities, and correlations."
      )),
      # -- semantics ---------------------------------------------------------
      upper_panel = prop_string(
        "association",
        enum = c("association", "mirror"),
        description = "Cells above the diagonal: the association of the two variables, or the cells below the diagonal mirrored."
      ),
      cor_method = prop_string(
        "pearson",
        enum = c("pearson", "spearman", "kendall"),
        description = "Correlation coefficient of two numeric variables."
      ),
      # -- appearance --------------------------------------------------------
      point_size = prop_number(
        3,
        exclusive_min = 0,
        description = "Symbol diameter in pixels."
      ),
      point_alpha = prop_number(
        NULL,
        nullable = TRUE,
        min = 0,
        max = 1,
        description = "Point opacity. Unset sets it from the number of rows drawn."
      ),
      palette = prop_array(
        prop_string(),
        nullable = TRUE,
        description = "Group colors, overriding the theme palette. Unset uses the theme's."
      ),
      pad = prop_number(
        DEFAULT_PAD,
        min = 0,
        description = "Fraction of the data range each axis extends by."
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
  )
) # /rtemis.draw::PairsConfig


# %% PAIRS_ORIGIN_NAMES ----
PAIRS_ORIGIN_NAMES <- setdiff(
  names(PairsConfig@properties),
  c("type", PROVENANCE_PROPS)
)


# %% setup_PairsConfig ----
#' Set up a Pairs Chart Configuration
#'
#' @inheritParams PairsConfig
#' @param origin Optional Named character: Where each value came from. Normally
#'   computed from which arguments were supplied; pass it only when restoring a
#'   config that already carries provenance.
#' @param writer Optional Named character: Which interface wrote the config.
#'
#' @return [PairsConfig] object.
#'
#' @author EDG
#' @export
#'
#' @examples
#' draw(setup_PairsConfig(group = "Species"), data = iris)
setup_PairsConfig <- function(
  variables = NULL,
  group = NULL,
  upper_panel = "association",
  cor_method = "pearson",
  point_size = 3,
  point_alpha = NULL,
  palette = NULL,
  pad = DEFAULT_PAD,
  title = NULL,
  margin_top = NULL,
  margin_right = NULL,
  margin_bottom = NULL,
  margin_left = NULL,
  legend_position = "top-right",
  legend_placement = "outside",
  legend_orientation = NULL,
  legend_title = NULL,
  show_x_grid = NULL,
  show_y_grid = NULL,
  dat_path = NULL,
  origin = NULL,
  writer = NULL
) {
  clean_integer_args(PairsConfig)
  origin <- origin %||% chart_origin(match.call(), PAIRS_ORIGIN_NAMES)
  PairsConfig(
    variables = variables,
    group = group,
    upper_panel = upper_panel,
    cor_method = cor_method,
    point_size = point_size,
    point_alpha = point_alpha,
    palette = palette,
    pad = pad,
    title = title,
    margin_top = margin_top,
    margin_right = margin_right,
    margin_bottom = margin_bottom,
    margin_left = margin_left,
    legend_position = legend_position,
    legend_placement = legend_placement,
    legend_orientation = legend_orientation,
    legend_title = legend_title,
    show_x_grid = show_x_grid,
    show_y_grid = show_y_grid,
    dat_path = dat_path,
    origin = origin,
    writer = writer
  )
} # /rtemis.draw::setup_PairsConfig


# %% resolve.PairsConfig ----
method(resolve, PairsConfig) <- function(config, data = NULL, ...) {
  if (is.null(data)) {
    return(config)
  }
  config_derive(config, list(variables = setdiff(names(data), config@group)))
}


# %% compile.PairsConfig ----
method(compile, PairsConfig) <- function(
  config,
  data = NULL,
  theme = NULL,
  ...
) {
  check_dots_empty(...)
  variables <- config@variables
  columns <- stats::setNames(
    lapply(variables, function(name) config_column(data, name, "variables")),
    variables
  )
  pairs_request(columns, config_column(data, config@group, "group"), config)
}


# %% render_height.PairsConfig ----
method(render_height, PairsConfig) <- function(config, data = NULL) {
  config <- resolve(config, data)
  if (is.null(config@variables)) {
    return(NULL)
  }
  pairs_height(length(config@variables))
}


# %% to_list.PairsConfig ----
method(to_list, PairsConfig) <- function(x) chart_config_to_list(x)
