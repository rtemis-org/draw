# Semantic legend controls shared by high-level functions and config schemas.
# Geometry is resolved from native ECharts LegendModel/LegendView measurements.

LEGEND_POSITIONS <- c(
  "top",
  "bottom",
  "left",
  "right",
  "top-left",
  "top-right",
  "bottom-left",
  "bottom-right"
)

LEGEND_ORIENTATIONS <- c("horizontal", "vertical")

#' Shared legend properties
#' @param position Character: Default anchor.
#' @param placement Character: Default relation to the plotting area.
#' @return Named list of validated S7 properties with schema metadata.
#' @keywords internal
#' @noRd
legend_properties <- function(position = "top-right", placement = "outside") {
  list(
    legend_position = prop_string(
      position,
      enum = LEGEND_POSITIONS,
      description = "Legend anchor: an edge or corner of the plotting area."
    ),
    legend_placement = prop_string(
      placement,
      enum = c("outside", "inside"),
      description = "Place the legend outside or inside the plotting area."
    ),
    legend_orientation = prop_string(
      NULL,
      enum = LEGEND_ORIENTATIONS,
      nullable = TRUE,
      description = paste(
        "Entries of the legend in rows (horizontal) or in a column (vertical),",
        "and the direction of a color scale's bar. Unset follows the position:",
        "vertical at the left or right, horizontal elsewhere. The keys of a",
        "scatter chart follow the position."
      )
    ),
    legend_title = prop_string(
      NULL,
      nullable = TRUE,
      description = "Legend title. Unset draws no title."
    )
  )
}

#' Gridline properties of a chart with axes
#' @param axes Character: Names of the axes, of `"x"`, `"y"`, and `"z"`.
#' @return Named list with one validated S7 property for each axis and its
#'   schema metadata.
#' @keywords internal
#' @noRd
gridline_properties <- function(axes = c("x", "y")) {
  props <- lapply(axes, function(axis) {
    prop_boolean(
      NULL,
      nullable = TRUE,
      description = paste0(
        "Draw the gridlines at the ticks of the ",
        axis,
        " axis. Unset follows the type of the axis: drawn for numbers, and ",
        "not for categories or times."
      )
    )
  })
  names(props) <- paste0("show_", axes, "_grid")
  props
}

#' Property of the limits of an axis
#'
#' Two numbers, the lower first, of which one may be missing: that end of the
#' axis follows the data. In JSON it is `null`.
#' @param description Character: What the limits are, and what unset gives.
#' @return Validated S7 property with its schema metadata.
#' @keywords internal
#' @noRd
axis_limits_property <- function(description) {
  prop_array(
    prop_number(nullable = TRUE),
    contains = prop_number(),
    nullable = TRUE,
    min_items = 2L,
    max_items = 2L,
    description = paste(description, "An end of null follows the data.")
  )
}

#' Axis limit properties of a chart
#'
#' The validator of the class checks their order (`config_ordered_limits()`).
#' @param axes Character: Names of the axes, of `"x"`, `"y"`, and `"z"`.
#' @param is_time Logical: Whether the x axis can be a time axis.
#' @return Named list with one validated S7 property for each axis and its
#'   schema metadata.
#' @keywords internal
#' @noRd
limit_properties <- function(axes = c("x", "y"), is_time = FALSE) {
  props <- lapply(axes, function(axis) {
    axis_limits_property(paste0(
      toupper(axis),
      " axis limits. Unset derives them from the data.",
      if (is_time && axis == "x") " On a time axis, epoch milliseconds."
    ))
  })
  names(props) <- paste0(axes, "lim")
  props
}

#' Caption property of a chart with axes
#' @return Named list with one validated S7 property and its schema metadata.
#' @keywords internal
#' @noRd
caption_properties <- function() {
  list(
    caption = prop_string(
      NULL,
      nullable = TRUE,
      description = paste(
        "Text drawn below the plot, at the left, wrapped to the chart's width.",
        "Unset draws no caption."
      )
    )
  )
}

#' Category label property of a chart with a category axis
#' @return Named list with one validated S7 property and its schema metadata.
#' @keywords internal
#' @noRd
category_label_properties <- function() {
  list(
    category_label_angle = prop_number(
      90,
      enum = c(45, 90),
      description = paste(
        "Angle in degrees of the labels of a horizontal category axis where",
        "they do not all fit level."
      )
    )
  )
}

#' Validated semantic legend layout
#' @return S7 layout object. These settings are not native ECharts fields.
#' @keywords internal
#' @noRd
LegendLayout <- new_class(
  "LegendLayout",
  package = "rtemis.draw",
  properties = legend_properties()
)

#' Build renderer hints from shared legend settings
#' @param legend_position Character: Edge or corner anchor.
#' @param legend_placement Character: Outside or inside the plotting area.
#' @param legend_orientation Optional Character: Entries in rows or in a
#'   column; `NULL` follows the position.
#' @param legend_title Optional Character: Legend title; `NULL` draws none.
#' @return Named list for the browser and SVG renderers. `legendOrientation`
#'   and `legendTitle` are present only when their arguments are set.
#' @keywords internal
#' @noRd
legend_meta <- function(
  legend_position = "top-right",
  legend_placement = "outside",
  legend_orientation = NULL,
  legend_title = NULL
) {
  layout <- LegendLayout(
    legend_position = legend_position,
    legend_placement = legend_placement,
    legend_orientation = legend_orientation,
    legend_title = legend_title
  )
  meta <- list(
    legendPosition = layout@legend_position,
    legendPlacement = layout@legend_placement
  )
  meta[["legendOrientation"]] <- layout@legend_orientation
  meta[["legendTitle"]] <- layout@legend_title
  meta
}

#' Serialize a semantic legend layout
#' @param x LegendLayout: Validated layout.
#' @return Plain named list with portable configuration fields;
#'   `legend_orientation` and `legend_title` are present only when set.
#' @keywords internal
#' @noRd
method(to_list, LegendLayout) <- function(x) {
  out <- list(
    legend_position = x@legend_position,
    legend_placement = x@legend_placement
  )
  out[["legend_orientation"]] <- x@legend_orientation
  out[["legend_title"]] <- x@legend_title
  out
}
