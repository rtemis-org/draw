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

#' Shared legend properties
#' @param position Character: Default anchor.
#' @param placement Character: Default relation to the plotting area.
#' @return Named list of validated S7 properties with schema metadata.
#' @keywords internal
#' @noRd
legend_properties <- function(position = "top", placement = "outside") {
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
    legend_title = prop_string(
      NULL,
      nullable = TRUE,
      description = "Legend title. Unset draws no title."
    )
  )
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
#' @param legend_title Optional Character: Legend title; `NULL` draws none.
#' @return Named list for the browser and SVG renderers. `legendTitle` is
#'   present only when `legend_title` is set.
#' @keywords internal
#' @noRd
legend_meta <- function(
  legend_position = "top",
  legend_placement = "outside",
  legend_title = NULL
) {
  layout <- LegendLayout(
    legend_position = legend_position,
    legend_placement = legend_placement,
    legend_title = legend_title
  )
  meta <- list(
    legendPosition = layout@legend_position,
    legendPlacement = layout@legend_placement
  )
  meta[["legendTitle"]] <- layout@legend_title
  meta
}

#' Serialize a semantic legend layout
#' @param x LegendLayout: Validated layout.
#' @return Plain named list with portable configuration fields; `legend_title`
#'   is present only when set.
#' @keywords internal
#' @noRd
method(to_list, LegendLayout) <- function(x) {
  out <- list(
    legend_position = x@legend_position,
    legend_placement = x@legend_placement
  )
  out[["legend_title"]] <- x@legend_title
  out
}
