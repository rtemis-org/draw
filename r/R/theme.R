# theme.R
# ::rtemis.draw::
# 2026- EDG rtemis.org

# A chart theme is a document of tokens: the constants chosen once for a set of
# charts, independent of the data and the surface. @rtemis/draw projects the
# tokens to each backend's theme in the browser and in Node: `themeObject()` for
# ECharts, `networkTheme()`, `choroplethTheme()`, and `diagramTheme()` for the
# Sigma.js, MapLibre, and Pele widgets. R holds no projection.

# The arguments `Theme()` accepted before the token document, for one release.
THEME_LEGACY_ARGS <- c(
  color = "palette",
  background_color = "bg_color",
  text_style = "textStyle",
  title = "title",
  legend = "legend",
  tooltip = "tooltip",
  data_zoom = "dataZoom",
  line = "line",
  radar = "radar",
  bar = "bar",
  pie = "pie",
  scatter = "scatter",
  category_axis = "categoryAxis",
  value_axis = "valueAxis",
  log_axis = "logAxis",
  time_axis = "timeAxis"
)

# A color: a nonempty character scalar.
theme_color_property <- function(default = NULL, description = "") {
  prop_string(default, nullable = is.null(default), description = description)
}

# A font size in pixels, unset to follow `base_font_size`.
theme_size_property <- function(description) {
  prop_number(nullable = TRUE, exclusive_min = 0, description = description)
}

# A place on the whole chart: from the left and from the bottom, each from 0 to 1.
theme_coordinates_property <- function(description) {
  prop_array(
    prop_number(min = 0, max = 1),
    nullable = TRUE,
    min_items = 2L,
    max_items = 2L,
    description = description
  )
}

# The palettes A3 diagrams recycle in both schemes.
A3_PALETTES <- list(
  region_palette = c(
    "#0F766E",
    "#2563EB",
    "#D97706",
    "#7C3AED",
    "#DC2626",
    "#0891B2"
  ),
  site_palette = c(
    "#0EA5E9",
    "#14B8A6",
    "#E11D48",
    "#A855F7",
    "#F97316",
    "#16A34A"
  ),
  ptm_palette = c(
    "#0284C7",
    "#F59E0B",
    "#10B981",
    "#8B5CF6",
    "#EF4444",
    "#14B8A6"
  ),
  processing_palette = c(
    "#D97706",
    "#DC2626",
    "#0EA5E9",
    "#9333EA",
    "#16A34A",
    "#DB2777"
  )
)

# The A3 tokens of the light and dark themes. `just ts-options` writes them for
# `A3_THEME_TOKENS` of @rtemis/draw, with the tokens of `theme_light()` and
# `theme_dark()`.
A3_THEME_DEFAULTS <- list(
  light = c(
    A3_PALETTES,
    list(
      residue_fill_color = "#efefef",
      residue_stroke_color = "#44403C",
      label_color = "#1C1917",
      position_label_color = "#78716C",
      variant_color = "#FA6E1E",
      disease_variant_color = "#E266AE"
    )
  ),
  dark = c(
    A3_PALETTES,
    list(
      residue_fill_color = "#181818",
      residue_stroke_color = "#a1a1aa",
      label_color = "#fafafa",
      position_label_color = "#a1a1aa",
      variant_color = "#fb923c",
      disease_variant_color = "#f472b6"
    )
  )
)

#' A3 Theme
#'
#' The annotation colors of A3 diagrams in a [Theme]: the palettes recycled for
#' regions, sites, post-translational modifications, and processing
#' annotations, and the colors of residue markers, labels (residue and
#' position), and variants. A `NULL` member takes the value of the theme's scheme, set by
#' [theme_light()] and [theme_dark()]. An [A3Config] color member replaces the
#' theme's.
#'
#' Corresponds to `A3ThemeTokens` in `@rtemis/draw` `src/theme/tokens.ts`.
#'
#' @param region_palette,site_palette,ptm_palette,processing_palette Optional
#'   Character: Colors recycled for regions, sites, modifications, and
#'   processing annotations.
#' @param residue_fill_color Optional Character: Residue marker fill.
#' @param residue_stroke_color Optional Character: Residue marker outline and
#'   backbone line.
#' @param label_color Optional Character: Residue label color.
#' @param position_label_color Optional Character: Position label color.
#' @param variant_color Optional Character: Variant label color.
#' @param disease_variant_color Optional Character: Disease-associated variant
#'   label color.
#'
#' @return `A3Theme` object.
#'
#' @author EDG
#' @export
#'
#' @examples
#' theme_light(a3 = A3Theme(variant_color = "#d62728"))
A3Theme <- S7::new_class(
  "A3Theme",
  properties = list(
    region_palette = prop_array(
      prop_string(),
      nullable = TRUE,
      description = "Colors recycled for regions."
    ),
    site_palette = prop_array(
      prop_string(),
      nullable = TRUE,
      description = "Colors recycled for sites."
    ),
    ptm_palette = prop_array(
      prop_string(),
      nullable = TRUE,
      description = "Colors recycled for post-translational modifications."
    ),
    processing_palette = prop_array(
      prop_string(),
      nullable = TRUE,
      description = "Colors recycled for processing annotations."
    ),
    residue_fill_color = theme_color_property(
      description = "Residue marker fill."
    ),
    residue_stroke_color = theme_color_property(
      description = "Residue marker outline and backbone line."
    ),
    label_color = theme_color_property(description = "Residue label color."),
    position_label_color = theme_color_property(
      description = "Position label color."
    ),
    variant_color = theme_color_property(description = "Variant label color."),
    disease_variant_color = theme_color_property(
      description = "Disease-associated variant label color."
    )
  ),
  validator = function(self) color_issues(self)
)

#' The token list of an A3 theme
#'
#' Every set member, the palettes as `AsIs` vectors so that a one-color palette
#' serializes as a JSON array.
#'
#' @param x `A3Theme` object.
#' @param ... Not used.
#' @return Named list.
#' @keywords internal
#' @noRd
S7::method(to_list, A3Theme) <- function(x, ...) {
  x <- web_colors(x)
  out <- lapply(
    stats::setNames(nm = S7::prop_names(x)),
    function(name) S7::prop(x, name)
  )
  out <- out[!vapply(out, is.null, logical(1L))]
  for (name in intersect(names(out), names(A3_PALETTES))) {
    out[[name]] <- I(out[[name]])
  }
  out
}

#' The A3 theme of a scheme
#'
#' Each `NULL` member of `a3` set to the value of the light or dark theme. A
#' port of `a3ThemeTokens()` in `@rtemis/draw`.
#'
#' @param scheme Character \{"light", "dark"\}: The theme's scheme.
#' @param a3 Optional `A3Theme` object.
#' @return `A3Theme` object with every member set.
#' @keywords internal
#' @noRd
a3_theme_tokens <- function(scheme, a3 = NULL) {
  defaults <- A3_THEME_DEFAULTS[[
    if (identical(scheme, "dark")) "dark" else "light"
  ]]
  set <- if (is.null(a3)) list() else to_list(a3)
  set <- lapply(set, unclass)
  do.call(A3Theme, utils::modifyList(defaults, set))
}

#' Theme
#'
#' The tokens of a chart theme, which every backend reads: fonts, text sizes,
#' text weights, surface colors, text colors, the categorical palette, the sign
#' colors, gridline style, and axis spacing. `@rtemis/draw` projects them to the
#' ECharts theme object (`themeOption()`) and to the themes of the network, map,
#' and diagram widgets, in the browser and in SVG export. [theme_light()] and
#' [theme_dark()] build the two built-in themes.
#'
#' A theme, a chart, a layer, and an option take each color as a hex code, a name
#' of CSS or of [grDevices::colors()], "transparent", or `rgb()` or `rgba()`
#' text with commas. CSS and R give "gray" (in both spellings), "green",
#' "maroon", and "purple" different colors, and the CSS color is drawn: "green"
#' is `#008000`, and "green1" is R's `#00FF00`. Any other value is an error.
#'
#' Corresponds to `ThemeTokens` and `ThemeDocument` in `@rtemis/draw`
#' `src/theme/tokens.ts`.
#'
#' The arguments `color`, `background_color`, `text_style`, `title`, `legend`,
#' `tooltip`, `data_zoom`, `line`, `radar`, `bar`, `pie`, `scatter`,
#' `category_axis`, `value_axis`, `log_axis`, and `time_axis` are deprecated:
#' `color` sets `palette`, `background_color` sets `bg_color`, and the others
#' set the matching key of `echarts`, with a warning.
#'
#' @param scheme Character \{"light", "dark"\}: Which neutral control colors the
#'   theme uses.
#' @param font_family Optional Character: Font family name or CSS font stack,
#'   e.g. `"Geist"`. `NULL` uses the system UI font stack.
#' @param base_font_size Numeric `(0, Inf)`: Size in pixels of all text.
#' @param title_font_size,subtitle_font_size,axis_label_font_size,legend_font_size,tooltip_font_size
#'   Optional Numeric `(0, Inf)`: Text sizes in pixels. `NULL` sets the title
#'   to 1.2 times `base_font_size` and the others to `base_font_size`.
#' @param colorbar_font_size Optional Numeric `(0, Inf)`: Text size in
#'   pixels of color scale labels. `NULL` uses `base_font_size`.
#' @param font_weight Optional Numeric `[1, 1000]`: Weight of all text; 400 is
#'   normal, 700 bold. `NULL` uses ECharts' default, 400.
#' @param title_position Character \{"left", "center", "right"\}: Where the
#'   title of a chart stands at its top: at the left edge, in the center, or at
#'   the right edge of what `title_align_to` names. The title of a map, a network,
#'   a diagram, or a 3D scatter plot stands at the edge or in the center of the
#'   whole chart, since a reader moves what is drawn there.
#' @param title_align_to Character \{"plot_area", "chart"\}: What the title
#'   aligns with. `"plot_area"` is the area that the axes bound, such as the cells
#'   of a heatmap. `"chart"` is everything that the chart draws: its left edge is
#'   usually the name or the labels of the y axis, its right edge that of the plot
#'   or of a legend beside it, and its center that of the whole width. A chart
#'   without axes, such as a pie chart, takes `"chart"`. A title wider than the
#'   plotting area begins or ends at the edge of the chart.
#' @param title_coordinates Optional Numeric `[0, 1]`: Two numbers that place the
#'   title anywhere on the chart, from the left and from the bottom: `c(0, 0)` is
#'   the bottom left corner, `c(1, 1)` the top right, and `c(0.5, 0.5)` the center. The title stays
#'   within the chart at every size, and the plot takes its room. `title_position`
#'   then aligns the lines of the title with one another, and `title_align_to` has
#'   no effect. A Mermaid diagram keeps the empty line above it. `NULL` places the
#'   title by these two.
#' @param legend_coordinates Optional Numeric `[0, 1]`: Two numbers that place the
#'   legend anywhere on the chart, as `title_coordinates` does the title. It takes
#'   the place of the chart's `legend_position` and `legend_placement`, and the
#'   entries stand in a column unless `legend_orientation` is `"horizontal"`. The
#'   plot keeps no room for the legend; the `margin_*` arguments of a chart make
#'   room. A color scale without a legend moves in the same way. On a chart with a
#'   legend and keys of size or color, the legend moves and the keys stay at the
#'   right of the plot. `NULL` places the legend by the arguments of the chart.
#' @param title_font_weight Optional Numeric `[1, 1000]`: Weight of titles.
#'   `NULL` uses ECharts' default, 700.
#' @param palette Character: Categorical palette.
#' @param bg_color Character: Chart background color.
#' @param fg_color Character: Text color.
#' @param title_color,subtitle_color,legend_color,axis_color,grid_color,tooltip_bg,tooltip_border_color,tooltip_color
#'   Optional Character: Colors of titles, subtitles, legend text, axis lines,
#'   gridlines, the tooltip background, its border, and its text. `NULL`
#'   follows `fg_color` for text and ECharts' default otherwise.
#' @param grid_opacity Optional Numeric `[0, 1]`: Opacity of gridlines.
#' @param grid_style Optional Character \{"solid", "dashed", "dotted"\}: Dash
#'   style of gridlines.
#' @param negative_color,neutral_color,positive_color Character: Colors of
#'   negative values, values of neither sign, and positive values, in every
#'   chart that colors by sign. A chart's own color arguments take precedence.
#' @param axis_label_gap Optional Numeric `[0, Inf)`: Distance from the plot to
#'   the tick labels, in em of the axis label font size. `NULL` uses ECharts'
#'   default, 8 pixels.
#' @param axis_name_gap Optional Numeric `[0, Inf)`: Margin around an axis
#'   name, in em of `base_font_size`; a centered name keeps it from the tick
#'   labels. `NULL` uses ECharts' default.
#' @param axis_name_location Optional Character \{"start", "middle", "end"\}:
#'   Where every axis name sits along its axis. `NULL` leaves it to each chart.
#' @param legend_item_gap Optional Numeric `[0, Inf)`: Gap between legend
#'   items, in em of the legend font size. `NULL` uses the ECharts default, 10
#'   pixels.
#' @param a3 Optional [A3Theme]: The annotation colors of A3 diagrams. `NULL`
#'   uses those of the theme's scheme; [theme_light()] and [theme_dark()] fill
#'   each `NULL` member from their scheme.
#' @param show_axis_lines Optional Logical: Whether axis lines show. `NULL` uses
#'   ECharts' default for each axis type.
#' @param echarts Optional Named list: ECharts theme-object patch, merged over
#'   the projection of the tokens: objects merge recursively, any other value
#'   replaces, and `NULL` inside the patch removes a key. Keys are ECharts'
#'   camelCase names. Only ECharts charts read it.
#' @param origin Optional Named character \{"user", "default", "derived"\}:
#'   Where each token came from, one entry per token. [theme_light()],
#'   [theme_dark()], and `Theme()` record it; a resolved theme marks the tokens
#'   it derived.
#' @param writer Optional Named character: Which interface wrote the theme, as
#'   `name` and `version`. Absent on an authored theme.
#' @param color,background_color,text_style,title,legend,tooltip,data_zoom,line,radar,bar,pie,scatter,category_axis,value_axis,log_axis,time_axis
#'   Deprecated; see Details.
#'
#' @return `Theme` object.
#'
#' @author EDG
#' @export
#'
#' @examples
#' Theme(palette = c("#16a085", "#e67e22"), base_font_size = 14)
Theme <- S7::new_class(
  "Theme",
  properties = list(
    scheme = prop_string(
      "light",
      enum = c("light", "dark"),
      description = "Which neutral control colors the theme uses."
    ),
    font_family = prop_string(
      nullable = TRUE,
      description = paste(
        "Font family name or CSS font stack. Unset uses the system's",
        "interface font."
      )
    ),
    base_font_size = prop_number(
      12,
      exclusive_min = 0,
      description = "Size in pixels of all text."
    ),
    title_font_size = theme_size_property(
      "Title size in pixels. Unset is 1.2 times the size of all text."
    ),
    subtitle_font_size = theme_size_property(
      "Subtitle size in pixels. Unset is the size of all text."
    ),
    axis_label_font_size = theme_size_property(
      "Axis label size in pixels. Unset is the size of all text."
    ),
    legend_font_size = theme_size_property(
      "Legend text size in pixels. Unset is the size of all text."
    ),
    tooltip_font_size = theme_size_property(
      "Tooltip text size in pixels. Unset is the size of all text."
    ),
    colorbar_font_size = theme_size_property(
      "Color scale label size in pixels. Unset is the size of all text."
    ),
    font_weight = prop_number(
      nullable = TRUE,
      min = 1,
      max = 1000,
      description = "Weight of all text. Unset is 400, normal."
    ),
    title_font_weight = prop_number(
      nullable = TRUE,
      min = 1,
      max = 1000,
      description = "Weight of titles. Unset is 700, bold."
    ),
    title_position = prop_string(
      "left",
      enum = c("left", "center", "right"),
      description = "Where the title of a chart stands, at its top."
    ),
    title_align_to = prop_string(
      "plot_area",
      enum = c("plot_area", "chart"),
      description = "What the title aligns with: the area that the axes bound, or everything that the chart draws."
    ),
    title_coordinates = theme_coordinates_property(paste(
      "Place of the title on the whole chart, from the left and from the",
      "bottom: [0, 0] is the bottom left corner and [1, 1] the top right. The plot takes its room.",
      "Unset places the title by its position."
    )),
    legend_coordinates = theme_coordinates_property(paste(
      "Place of the legend on the whole chart, from the left and from the",
      "bottom: [0, 0] is the bottom left corner and [1, 1] the top right. The plot keeps no room",
      "for it. On a chart with a legend and keys of size or color, the legend",
      "moves and the keys stay at the right of the plot. Unset places the legend",
      "by its position."
    )),
    palette = prop_array(
      prop_string(),
      default = quote(palette_colors(rtemis_colors)),
      description = "Categorical palette."
    ),
    bg_color = theme_color_property("#ffffff", "Chart background color."),
    fg_color = theme_color_property("rgba(0, 0, 0, 0.7)", "Text color."),
    title_color = theme_color_property(
      description = "Title color. Unset is the text color."
    ),
    subtitle_color = theme_color_property(
      description = "Subtitle color. Unset is the text color."
    ),
    legend_color = theme_color_property(
      description = "Legend text color. Unset is the text color."
    ),
    axis_color = theme_color_property(
      description = "Axis line color. Unset uses the chart library's default."
    ),
    grid_color = theme_color_property(
      description = "Gridline color. Unset uses the chart library's default."
    ),
    grid_opacity = prop_number(
      nullable = TRUE,
      min = 0,
      max = 1,
      description = "Opacity of gridlines. Unset uses the chart library's default."
    ),
    grid_style = prop_string(
      nullable = TRUE,
      enum = c("solid", "dashed", "dotted"),
      description = "Dash style of gridlines. Unset uses the chart library's default."
    ),
    tooltip_bg = theme_color_property(
      description = "Tooltip background. Unset uses the chart library's default."
    ),
    tooltip_border_color = theme_color_property(
      description = "Tooltip border color. Unset uses the chart library's default."
    ),
    tooltip_color = theme_color_property(
      description = "Tooltip text color. Unset is the text color."
    ),
    negative_color = theme_color_property(
      SIGN_COLORS[["negative"]],
      "Color of negative values."
    ),
    neutral_color = theme_color_property(
      SIGN_COLORS[["neutral"]],
      "Color of values of neither sign."
    ),
    positive_color = theme_color_property(
      SIGN_COLORS[["positive"]],
      "Color of positive values."
    ),
    axis_label_gap = prop_number(
      nullable = TRUE,
      min = 0,
      description = paste(
        "Distance from the plot to the tick labels, in em of their size.",
        "Unset is 8 pixels."
      )
    ),
    axis_name_gap = prop_number(
      nullable = TRUE,
      min = 0,
      description = paste(
        "Margin around an axis name, in em of the size of all text. Unset",
        "uses the chart library's default."
      )
    ),
    axis_name_location = prop_string(
      nullable = TRUE,
      enum = c("start", "middle", "end"),
      description = paste(
        "Where every axis name sits along its axis. Unset leaves it to each",
        "chart."
      )
    ),
    show_axis_lines = prop_boolean(
      nullable = TRUE,
      description = "Whether axis lines show. Unset follows the type of each axis."
    ),
    legend_item_gap = prop_number(
      nullable = TRUE,
      min = 0,
      description = paste(
        "Gap between legend items, in em of the legend font size. Unset is 10",
        "pixels."
      )
    ),
    a3 = prop_instance(
      A3Theme,
      nullable = TRUE,
      description = paste(
        "Annotation colors of A3 diagrams. Unset uses those of the theme's",
        "scheme."
      )
    ),
    echarts = prop_map(
      prop_any(),
      nullable = TRUE,
      description = "ECharts theme-object patch merged over the projection."
    ),
    # Provenance, as a chart config's: where each token came from, and which
    # interface wrote a resolved theme.
    origin = prop_map(
      prop_string(enum = ORIGIN_VALUES),
      nullable = TRUE,
      description = paste(
        "Where each token came from: 'user' if the author set it, 'default'",
        "if the theme's constructor filled it in, 'derived' if resolving the",
        "theme computed it from other tokens."
      )
    ),
    writer = prop_map(
      prop_string(),
      nullable = TRUE,
      description = paste(
        "Which interface wrote this document, as `name` and `version`.",
        "Absent on an authored theme."
      )
    )
  ),
  validator = function(self) {
    if (!is.null(self@font_family)) {
      # Errors on a family `font_stack()` cannot resolve.
      font_stack(self@font_family)
    }
    if (length(self@palette) == 0L) {
      return("`palette` must hold at least one color.")
    }
    origin_extra <- setdiff(names(self@origin), THEME_TOKENS)
    if (length(origin_extra) > 0L) {
      return(paste0(
        "@origin names tokens a theme does not have: ",
        paste(origin_extra, collapse = ", "),
        "."
      ))
    }
    color_issues(self)
  },
  constructor = function(
    scheme = "light",
    font_family = NULL,
    base_font_size = 12,
    title_font_size = NULL,
    subtitle_font_size = NULL,
    axis_label_font_size = NULL,
    legend_font_size = NULL,
    tooltip_font_size = NULL,
    colorbar_font_size = NULL,
    font_weight = NULL,
    title_font_weight = NULL,
    title_position = "left",
    title_align_to = "plot_area",
    title_coordinates = NULL,
    legend_coordinates = NULL,
    palette = palette_colors(rtemis_colors),
    bg_color = "#ffffff",
    fg_color = "rgba(0, 0, 0, 0.7)",
    title_color = NULL,
    subtitle_color = NULL,
    legend_color = NULL,
    axis_color = NULL,
    grid_color = NULL,
    grid_opacity = NULL,
    grid_style = NULL,
    tooltip_bg = NULL,
    tooltip_border_color = NULL,
    tooltip_color = NULL,
    negative_color = SIGN_COLORS[["negative"]],
    neutral_color = SIGN_COLORS[["neutral"]],
    positive_color = SIGN_COLORS[["positive"]],
    axis_label_gap = NULL,
    axis_name_gap = NULL,
    axis_name_location = NULL,
    show_axis_lines = NULL,
    legend_item_gap = NULL,
    a3 = NULL,
    echarts = NULL,
    origin = NULL,
    writer = NULL,
    color = NULL,
    background_color = NULL,
    text_style = NULL,
    title = NULL,
    legend = NULL,
    tooltip = NULL,
    data_zoom = NULL,
    line = NULL,
    radar = NULL,
    bar = NULL,
    pie = NULL,
    scatter = NULL,
    category_axis = NULL,
    value_axis = NULL,
    log_axis = NULL,
    time_axis = NULL
  ) {
    legacy <- list(
      color = color,
      background_color = background_color,
      text_style = text_style,
      title = title,
      legend = legend,
      tooltip = tooltip,
      data_zoom = data_zoom,
      line = line,
      radar = radar,
      bar = bar,
      pie = pie,
      scatter = scatter,
      category_axis = category_axis,
      value_axis = value_axis,
      log_axis = log_axis,
      time_axis = time_axis
    )
    legacy <- legacy[!vapply(legacy, is.null, logical(1L))]
    origin <- origin %||% theme_origin(match.call())
    if (length(legacy) > 0L) {
      warn(
        "Deprecated `Theme()` argument(s): ",
        paste0("`", names(legacy), "`", collapse = ", "),
        ". `color` sets `palette`, `background_color` sets `bg_color`, and ",
        "the others set keys of `echarts`.",
        use_warning = TRUE
      )
      if (!is.null(legacy[["color"]])) {
        palette <- legacy[["color"]]
      }
      if (!is.null(legacy[["background_color"]])) {
        bg_color <- legacy[["background_color"]]
      }
      patch <- legacy[setdiff(names(legacy), c("color", "background_color"))]
      if (
        !is.null(patch[["text_style"]]) &&
          S7::S7_inherits(patch[["text_style"]], TextStyle)
      ) {
        patch[["text_style"]] <- to_list(patch[["text_style"]])
      }
      names(patch) <- unname(THEME_LEGACY_ARGS[names(patch)])
      echarts <- utils::modifyList(patch, echarts %||% list())
      if (length(echarts) == 0L) echarts <- NULL
    }
    S7::new_object(
      S7::S7_object(),
      scheme = scheme,
      font_family = font_family,
      base_font_size = base_font_size,
      title_font_size = title_font_size,
      subtitle_font_size = subtitle_font_size,
      axis_label_font_size = axis_label_font_size,
      legend_font_size = legend_font_size,
      tooltip_font_size = tooltip_font_size,
      colorbar_font_size = colorbar_font_size,
      font_weight = font_weight,
      title_font_weight = title_font_weight,
      title_position = title_position,
      title_align_to = title_align_to,
      title_coordinates = title_coordinates,
      legend_coordinates = legend_coordinates,
      palette = palette_colors(palette),
      bg_color = bg_color,
      fg_color = fg_color,
      title_color = title_color,
      subtitle_color = subtitle_color,
      legend_color = legend_color,
      axis_color = axis_color,
      grid_color = grid_color,
      grid_opacity = grid_opacity,
      grid_style = grid_style,
      tooltip_bg = tooltip_bg,
      tooltip_border_color = tooltip_border_color,
      tooltip_color = tooltip_color,
      negative_color = negative_color,
      neutral_color = neutral_color,
      positive_color = positive_color,
      axis_label_gap = axis_label_gap,
      axis_name_gap = axis_name_gap,
      axis_name_location = axis_name_location,
      show_axis_lines = show_axis_lines,
      legend_item_gap = legend_item_gap,
      a3 = a3,
      echarts = echarts,
      origin = origin,
      writer = writer
    )
  }
)

# The tokens of a theme: every property but its provenance.
THEME_TOKENS <- setdiff(names(Theme@properties), c("origin", "writer"))

#' Where each token of a theme came from
#'
#' The tokens named in `call` are `"user"`, the rest `"default"`. The
#' deprecated `Theme()` arguments map to the tokens they set: `color` to
#' `palette`, `background_color` to `bg_color`, and the others to `echarts`.
#'
#' @param call Call: The call of `Theme()`, [theme_light()], or [theme_dark()].
#'
#' @return Named character vector, one entry per token.
#' @keywords internal
#' @noRd
theme_origin <- function(call) {
  supplied <- setdiff(names(as.list(call))[-1L], "")
  supplied[supplied == "color"] <- "palette"
  supplied[supplied == "background_color"] <- "bg_color"
  supplied[
    supplied %in%
      setdiff(names(THEME_LEGACY_ARGS), c("color", "background_color"))
  ] <- "echarts"
  stats::setNames(
    ifelse(THEME_TOKENS %in% supplied, "user", "default"),
    THEME_TOKENS
  )
}

#' The token document of a theme
#'
#' Every set property of `x`, under its own name, for the widgets and SVG export
#' to project in JavaScript. The palette is an `AsIs` vector, so a one-color
#' palette serializes as a JSON array.
#'
#' @param x `Theme` object.
#' @param ... Not used.
#' @return Named list: The theme document (`ThemeDocument` in `@rtemis/draw`).
#' @keywords internal
#' @noRd
S7::method(to_list, Theme) <- function(x, ...) {
  x <- web_colors(x)
  out <- lapply(
    stats::setNames(nm = S7::prop_names(x)),
    function(name) S7::prop(x, name)
  )
  out <- out[!vapply(out, is.null, logical(1L))]
  out[["palette"]] <- I(out[["palette"]])
  if (!is.null(out[["a3"]])) {
    out[["a3"]] <- to_list(out[["a3"]])
  }
  # Maps serialize as JSON objects.
  for (map in c("origin", "writer")) {
    if (!is.null(out[[map]])) out[[map]] <- as.list(out[[map]])
  }
  out
}

#' A theme argument as a `Theme`
#'
#' `NULL` and `NA` pass through. A `Theme` is returned as it is. A list is
#' deprecated: one whose names are `Theme()` arguments builds a `Theme` from
#' them; any other list is an ECharts theme object and becomes the `echarts`
#' patch of the light theme.
#'
#' @param theme Optional `Theme`, list, or `NA`: The theme, as passed to
#'   [draw()].
#' @return `Theme` object, `NULL`, or `NA`.
#' @keywords internal
#' @noRd
as_theme <- function(theme) {
  if (is.null(theme) || identical(theme, NA) || S7::S7_inherits(theme, Theme)) {
    return(theme)
  }
  if (is.list(theme)) {
    warn(
      "A list `theme` is deprecated; pass a `Theme`, e.g. ",
      "`theme_light(echarts = list(...))`.",
      use_warning = TRUE
    )
    if (length(theme) > 0L && all(names(theme) %in% names(formals(Theme)))) {
      return(do.call(Theme, theme))
    }
    return(theme_light(echarts = theme))
  }
  abort(
    "`theme` must be a `Theme`, `NULL`, or `NA`.",
    class = c("rtemis_type_error", "rtemis_input_error")
  )
}

# -- Font family ----------------------------------------------------------------

# Font stack that follows a user's font family, and the whole font family of a
# theme when neither `font_family` nor the `rtemis.font_family` option is set.
DEFAULT_FONT_FAMILY <- "system-ui, -apple-system, BlinkMacSystemFont, 'Segoe UI', sans-serif"

# CSS generic family names and the vendor keywords for the system UI font.
# These are keywords: quoting one turns it into a family name that no font has.
GENERIC_FONT_FAMILIES <- c(
  "serif",
  "sans-serif",
  "monospace",
  "cursive",
  "fantasy",
  "math",
  "emoji",
  "fangsong",
  "system-ui",
  "ui-serif",
  "ui-sans-serif",
  "ui-monospace",
  "ui-rounded",
  "-apple-system",
  "blinkmacsystemfont"
)

#' Split a CSS font stack into its family names
#'
#' @param x Character scalar: CSS `font-family` value.
#' @return Character vector: Family names without surrounding quotes or
#'   whitespace, in stack order.
#' @keywords internal
#' @noRd
font_stack_entries <- function(x) {
  entries <- trimws(strsplit(x, ",", fixed = TRUE)[[1L]])
  entries <- entries[nzchar(entries)]
  sub("^(['\"])(.*)\\1$", "\\2", entries)
}

#' Resolve a font family into a complete CSS font stack
#'
#' Quotes every family name that is not a sequence of CSS identifiers or a CSS
#' variable reference, e.g. `Source Sans 3`, and appends `DEFAULT_FONT_FAMILY`
#' unless the stack ends in a generic family, so that text falls back to the
#' system UI font when the named fonts are missing.
#'
#' @param font_family Optional Character scalar: Font family name or CSS font
#'   stack. `NULL` returns `DEFAULT_FONT_FAMILY`.
#' @return Character scalar: CSS `font-family` value.
#' @keywords internal
#' @noRd
font_stack <- function(font_family) {
  if (is.null(font_family)) {
    return(DEFAULT_FONT_FAMILY)
  }
  entries <- if (
    is.character(font_family) &&
      length(font_family) == 1L &&
      !is.na(font_family)
  ) {
    trimws(strsplit(font_family, ",", fixed = TRUE)[[1L]])
  }
  entries <- entries[nzchar(entries)]
  if (length(entries) == 0L) {
    abort(
      "`font_family` and the `rtemis.font_family` option must be a nonempty ",
      "character scalar, e.g. \"Geist\".",
      class = c("rtemis_type_error", "rtemis_input_error")
    )
  }
  quoted <- grepl("^(['\"]).*\\1$", entries)
  generic <- tolower(entries) %in% GENERIC_FONT_FAMILIES
  ident <- grepl(
    "^-?[A-Za-z_][A-Za-z0-9_-]*( +-?[A-Za-z_][A-Za-z0-9_-]*)*$",
    entries
  )
  # A CSS variable reference (`var(--font-sans)`) is kept as written.
  variable <- grepl("^var\\(.*\\)$", entries, ignore.case = TRUE)
  bare <- !quoted & !generic & !ident & !variable
  entries[bare] <- paste0("'", gsub("'", "\\\\'", entries[bare]), "'")
  if (!generic[length(generic)]) {
    entries <- c(entries, DEFAULT_FONT_FAMILY)
  }
  paste(entries, collapse = ", ")
}


# -- Resolution ------------------------------------------------------------------

#' Resolve a theme's derived tokens
#'
#' Fills the tokens a theme leaves to rules of the theme itself, and marks each
#' one `"derived"`: the title size, 1.2 times `base_font_size` rounded half to
#' even; the subtitle, axis label, legend, tooltip, and color scale sizes,
#' `base_font_size`; the title, subtitle, legend, and tooltip colors,
#' `fg_color`; the font family, the system UI font stack; and each unset member
#' of `a3`, from the theme's scheme. Tokens left to a
#' backend's own default, such as `axis_color`, stay unset. A port of
#' `resolveTheme()` in `@rtemis/draw`, held equal to it by shared fixtures.
#'
#' @param theme `Theme` object.
#' @return `Theme` object with the derived tokens set and `writer` stamped.
#' @keywords internal
#' @noRd
resolve_theme <- function(theme) {
  origin <- theme@origin %||% theme_origin(quote(Theme()))
  sizes <- c(
    "subtitle_font_size",
    "axis_label_font_size",
    "legend_font_size",
    "tooltip_font_size",
    "colorbar_font_size"
  )
  colors <- c("title_color", "subtitle_color", "legend_color", "tooltip_color")
  derived <- c(
    # R's round() rounds half to even, as the TypeScript port does.
    list(title_font_size = round(theme@base_font_size * 1.2)),
    stats::setNames(rep(list(theme@base_font_size), length(sizes)), sizes),
    stats::setNames(rep(list(theme@fg_color), length(colors)), colors),
    list(font_family = DEFAULT_FONT_FAMILY)
  )
  if (is.null(theme@a3)) {
    derived[["a3"]] <- a3_theme_tokens(theme@scheme)
  } else {
    theme@a3 <- a3_theme_tokens(theme@scheme, theme@a3)
  }
  for (name in names(derived)) {
    if (is.null(S7::prop(theme, name))) {
      S7::prop(theme, name) <- derived[[name]]
      origin[[name]] <- "derived"
    }
  }
  theme@origin <- origin
  theme@writer <- chart_writer()
  theme
} # /rtemis.draw::resolve_theme

#' The record of a theme
#'
#' The resolved theme as a list for a chart record's `theme` member: every
#' token, unset ones as explicit nulls, with its origin and writer. `NULL`
#' (the automatic light/dark theme) records the light theme with every origin
#' `"default"`, so a reader may resolve it again for its own scheme.
#'
#' @param theme Optional `Theme` object.
#' @return Named list.
#' @keywords internal
#' @noRd
theme_record <- function(theme = NULL) {
  if (is.null(theme)) {
    theme <- theme_light()
    theme@origin <- stats::setNames(
      rep("default", length(THEME_TOKENS)),
      THEME_TOKENS
    )
  }
  resolved <- web_colors(resolve_theme(theme))
  out <- lapply(stats::setNames(nm = S7::prop_names(resolved)), function(name) {
    S7::prop(resolved, name)
  })
  out[["palette"]] <- I(out[["palette"]])
  out[["a3"]] <- to_list(out[["a3"]])
  out[["origin"]] <- as.list(out[["origin"]])
  out[["writer"]] <- as.list(out[["writer"]])
  out
} # /rtemis.draw::theme_record


# -- Built-in themes -----------------------------------------------------------

#' Light Theme
#'
#' Returns the light theme: dark text on white, the rtemis palette, and the sign
#' colors. Title text defaults to 1.2 times `base_font_size`; all other text to
#' `base_font_size`. Tick labels sit 2/3 em from the plot, axis names 0.625 em
#' clear of the tick labels, and axis names are centered on their axis.
#'
#' @inheritParams Theme
#' @param font_family Optional Character: Font family name or CSS font stack,
#'   e.g. `"Geist"` or `"Geist, Helvetica, sans-serif"`. Unless the stack ends
#'   in a generic family such as `sans-serif`, the system UI font stack follows
#'   it as the fallback. A family name that is not a sequence of CSS
#'   identifiers, e.g. `Source Sans 3`, is quoted. `NULL` uses the system UI
#'   font stack. The default is the `rtemis.font_family` option, which sets the
#'   font of every rtemis plot, e.g. `options(rtemis.font_family = "Geist")`. A
#'   widget uses the font when the viewer's system has it installed or the page
#'   loads it.
#' @param color Deprecated Character: Old name of `palette`, which the next
#'   release removes.
#' @return [Theme]: Theme object.
#' @author EDG
#' @export
#'
#' @examples
#' theme_light(base_font_size = 14)
theme_light <- function(
  base_font_size = 12,
  title_font_size = NULL,
  subtitle_font_size = NULL,
  axis_label_font_size = NULL,
  legend_font_size = NULL,
  tooltip_font_size = NULL,
  font_family = getOption("rtemis.font_family"),
  palette = palette_colors(rtemis_colors),
  bg_color = "#ffffff",
  fg_color = "rgba(0, 0, 0, 0.7)",
  title_color = NULL,
  subtitle_color = "rgba(0, 0, 0, 0.54)",
  legend_color = NULL,
  axis_color = NULL,
  grid_color = NULL,
  tooltip_bg = NULL,
  tooltip_border_color = NULL,
  tooltip_color = NULL,
  negative_color = SIGN_COLORS[["negative"]],
  neutral_color = SIGN_COLORS[["neutral"]],
  positive_color = SIGN_COLORS[["positive"]],
  font_weight = NULL,
  title_font_weight = NULL,
  title_position = "left",
  title_align_to = "plot_area",
  title_coordinates = NULL,
  legend_coordinates = NULL,
  grid_opacity = NULL,
  grid_style = NULL,
  axis_label_gap = 2 / 3,
  axis_name_gap = 0.625,
  axis_name_location = "middle",
  show_axis_lines = NULL,
  colorbar_font_size = NULL,
  legend_item_gap = NULL,
  a3 = NULL,
  echarts = NULL,
  color = NULL
) {
  if (!is.null(color)) {
    palette <- renamed_argument(color, "color", "palette", !missing(palette))
  }
  Theme(
    scheme = "light",
    font_family = font_family,
    base_font_size = base_font_size,
    title_font_size = title_font_size,
    subtitle_font_size = subtitle_font_size,
    axis_label_font_size = axis_label_font_size,
    legend_font_size = legend_font_size,
    tooltip_font_size = tooltip_font_size,
    font_weight = font_weight,
    title_font_weight = title_font_weight,
    title_position = title_position,
    title_align_to = title_align_to,
    title_coordinates = title_coordinates,
    legend_coordinates = legend_coordinates,
    palette = palette,
    bg_color = bg_color,
    fg_color = fg_color,
    title_color = title_color,
    subtitle_color = subtitle_color,
    legend_color = legend_color,
    axis_color = axis_color,
    grid_color = grid_color,
    grid_opacity = grid_opacity,
    grid_style = grid_style,
    tooltip_bg = tooltip_bg,
    tooltip_border_color = tooltip_border_color,
    tooltip_color = tooltip_color,
    negative_color = negative_color,
    neutral_color = neutral_color,
    positive_color = positive_color,
    axis_label_gap = axis_label_gap,
    axis_name_gap = axis_name_gap,
    axis_name_location = axis_name_location,
    show_axis_lines = show_axis_lines,
    colorbar_font_size = colorbar_font_size,
    legend_item_gap = legend_item_gap,
    a3 = a3_theme_tokens("light", a3),
    echarts = echarts,
    origin = theme_origin(match.call())
  )
} # /rtemis.draw::theme_light

#' Dark Theme
#'
#' Returns the dark theme: light text on near-black, the rtemis palette, and the
#' sign colors, which keep their contrast on either background. Title text
#' defaults to 1.2 times `base_font_size`; all other text to `base_font_size`.
#' The axis spacing is that of [theme_light()].
#'
#' @inheritParams theme_light
#' @return [Theme]: Theme object.
#' @author EDG
#' @export
#'
#' @examples
#' theme_dark(base_font_size = 14)
theme_dark <- function(
  base_font_size = 12,
  title_font_size = NULL,
  subtitle_font_size = NULL,
  axis_label_font_size = NULL,
  legend_font_size = NULL,
  tooltip_font_size = NULL,
  font_family = getOption("rtemis.font_family"),
  palette = palette_colors(rtemis_colors),
  bg_color = "#181818",
  fg_color = "rgba(255, 255, 255, 0.7)",
  title_color = "rgba(255, 255, 255, 0.9)",
  subtitle_color = "rgba(255, 255, 255, 0.5)",
  legend_color = NULL,
  axis_color = "rgba(255, 255, 255, 0.3)",
  grid_color = "rgba(255, 255, 255, 0.1)",
  tooltip_bg = "rgba(20, 20, 20, 0.9)",
  tooltip_border_color = "rgba(255, 255, 255, 0.1)",
  tooltip_color = NULL,
  negative_color = SIGN_COLORS[["negative"]],
  neutral_color = SIGN_COLORS[["neutral"]],
  positive_color = SIGN_COLORS[["positive"]],
  font_weight = NULL,
  title_font_weight = NULL,
  title_position = "left",
  title_align_to = "plot_area",
  title_coordinates = NULL,
  legend_coordinates = NULL,
  grid_opacity = NULL,
  grid_style = NULL,
  axis_label_gap = 2 / 3,
  axis_name_gap = 0.625,
  axis_name_location = "middle",
  show_axis_lines = NULL,
  colorbar_font_size = NULL,
  legend_item_gap = NULL,
  a3 = NULL,
  echarts = NULL,
  color = NULL
) {
  if (!is.null(color)) {
    palette <- renamed_argument(color, "color", "palette", !missing(palette))
  }
  Theme(
    scheme = "dark",
    font_family = font_family,
    base_font_size = base_font_size,
    title_font_size = title_font_size,
    subtitle_font_size = subtitle_font_size,
    axis_label_font_size = axis_label_font_size,
    legend_font_size = legend_font_size,
    tooltip_font_size = tooltip_font_size,
    font_weight = font_weight,
    title_font_weight = title_font_weight,
    title_position = title_position,
    title_align_to = title_align_to,
    title_coordinates = title_coordinates,
    legend_coordinates = legend_coordinates,
    palette = palette,
    bg_color = bg_color,
    fg_color = fg_color,
    title_color = title_color,
    subtitle_color = subtitle_color,
    legend_color = legend_color,
    axis_color = axis_color,
    grid_color = grid_color,
    grid_opacity = grid_opacity,
    grid_style = grid_style,
    tooltip_bg = tooltip_bg,
    tooltip_border_color = tooltip_border_color,
    tooltip_color = tooltip_color,
    negative_color = negative_color,
    neutral_color = neutral_color,
    positive_color = positive_color,
    axis_label_gap = axis_label_gap,
    axis_name_gap = axis_name_gap,
    axis_name_location = axis_name_location,
    show_axis_lines = show_axis_lines,
    colorbar_font_size = colorbar_font_size,
    legend_item_gap = legend_item_gap,
    a3 = a3_theme_tokens("dark", a3),
    echarts = echarts,
    origin = theme_origin(match.call())
  )
} # /rtemis.draw::theme_dark
