# rtemis_color_system.R
# ::rtemis.draw::
# 2026- EDG rtemis.org

# The palette is defined in rtemis.core and re-exported here, so
# `rtemis.draw::rtemis_colors` and `rtemis.core::rtemis_colors` are one object:
# a second definition would mask core's for anyone loading both, and a
# positional lookup such as `rtemis_colors[[2L]]` would depend on which package
# resolved it.
#
# Index it by name (`rtemis_colors[["teal"]]`), never by position.

#' @importFrom rtemis.core rtemis_colors
#' @export
rtemis.core::rtemis_colors


# %% SIGN_COLORS ----
# The package default for a value's sign in every chart that colors by sign:
# significance plots, network edge weights, and the diverging and one-sided
# heatmap and spectrogram scales. Cool for negative, warm for positive, gray for
# neither. It reaches charts only through the theme: theme_light() and
# theme_dark() default to it, and theme_sign_colors() falls back to it, so the
# public way to read or replace the pair is a Theme.
#
# Both ends sit at OKLCH lightness 0.60 and chroma 0.147 (blue on the hue of
# `rtemis_colors[["blue"]]`, a red-shifted orange), so neither sign outweighs
# the other, both keep at least 3.9:1 contrast on light and dark backgrounds,
# and they stay apart from each other and from the gray under deuteranopia and
# protanopia. Remeasure all three, under both deficiencies, when changing
# either end.
SIGN_COLORS <- c(
  negative = "#2D83D3",
  neutral = "#808080",
  positive = "#C55E28"
)


# %% theme_sign_colors ----
#' Sign colors a theme supplies
#'
#' Charts that color by sign compute their colors before the widget exists, so
#' they read them from the theme here rather than in the browser. A [Theme]
#' supplies its own. `NULL` (light/dark auto-detection) reads the built-in
#' light theme: both built-in themes use the same pair, which keeps its
#' contrast on either background. `NA` and a deprecated ECharts theme list
#' carry none, and `SIGN_COLORS` apply.
#'
#' @param theme Optional [Theme], list, or `NA`: The theme, as passed to
#'   [draw()].
#'
#' @return Named character vector: `negative`, `neutral`, `positive`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
theme_sign_colors <- function(theme = NULL) {
  if (is.null(theme)) {
    theme <- theme_light()
  }
  if (!S7::S7_inherits(theme, Theme)) {
    return(SIGN_COLORS)
  }
  theme <- web_colors(theme)
  c(
    negative = theme@negative_color %||% SIGN_COLORS[["negative"]],
    neutral = theme@neutral_color %||% SIGN_COLORS[["neutral"]],
    positive = theme@positive_color %||% SIGN_COLORS[["positive"]]
  )
} # /rtemis.draw::theme_sign_colors


# %% theme_backgrounds ----
#' Backgrounds a color scale fades to
#'
#' Heatmap and spectrogram scales pin their neutral point to the chart
#' background, so a value of zero disappears into it. The browser chooses the
#' light or dark variant by the background it draws on; this supplies
#' the background each variant is built against. An explicit [Theme], or a
#' deprecated ECharts theme list with `backgroundColor`, gives its background
#' for both; otherwise they are the built-in light and dark themes'.
#'
#' @param theme Optional [Theme], list, or `NA`: The theme, as passed to
#'   [draw()].
#'
#' @return Named character vector: `light`, `dark`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
theme_backgrounds <- function(theme = NULL) {
  bg <- if (S7::S7_inherits(theme, Theme)) {
    theme@bg_color
  } else if (is.list(theme)) {
    theme[["backgroundColor"]]
  }
  if (is.character(bg) && length(bg) == 1L) {
    return(c(light = bg, dark = bg))
  }
  c(
    light = theme_light()@bg_color,
    dark = theme_dark()@bg_color
  )
} # /rtemis.draw::theme_backgrounds


# %% CSS_COLORS ----
# The CSS color names that R lacks, or holds with another color.
CSS_COLORS <- c(
  aqua = "#00FFFF",
  crimson = "#DC143C",
  fuchsia = "#FF00FF",
  gray = "#808080",
  green = "#008000",
  grey = "#808080",
  indigo = "#4B0082",
  lime = "#00FF00",
  maroon = "#800000",
  olive = "#808000",
  purple = "#800080",
  silver = "#C0C0C0",
  teal = "#008080"
)


# %% web_color ----
#' Colors as every browser backend reads them
#'
#' A color name or a short hex code becomes the `#rrggbb` code that a builder
#' reads to mix colors: the CSS color for a name of `CSS_COLORS`, else that of
#' [grDevices::colors()], of which a browser knows only some.
#'
#' @param x Character: Colors.
#'
#' @return Character: `x` with those colors replaced, and `NA` for a value that
#'   is no color.
#'
#' @author EDG
#' @keywords internal
#' @noRd
web_color <- function(x) {
  key <- tolower(gsub(" ", "", x, fixed = TRUE))
  text <- "^rgba?\\([0-9.]+(,[0-9.]+){2,3}\\)$"
  hex <- "^#([0-9a-f]{6}|[0-9a-f]{8})$"
  kept <- key == "transparent" | grepl(hex, key) | grepl(text, key)
  out <- ifelse(kept, x, NA_character_)
  css <- key %in% names(CSS_COLORS)
  out[css] <- CSS_COLORS[key[css]]
  short <- grepl("^#[0-9a-f]{3,4}$", key)
  known <- !css & (short | key %in% grDevices::colors())
  rgba <- grDevices::col2rgb(key[known], alpha = TRUE)
  code <- sprintf("#%02X%02X%02X", rgba[1L, ], rgba[2L, ], rgba[3L, ])
  alpha <- ifelse(rgba[4L, ] < 255, sprintf("%02X", rgba[4L, ]), "")
  out[known] <- paste0(code, alpha)
  names(out) <- names(x)
  out
} # /rtemis.draw::web_color


# %% color_values ----
#' The colors an object holds
#'
#' @param x S7 object: A [ChartConfig], layer, theme, or option.
#'
#' @return Named list of Character: The value of each color property that is
#'   set, without a scheme's name or a keyword, which name no color.
#'
#' @author EDG
#' @keywords internal
#' @noRd
color_values <- function(x) {
  names <- grep(
    "(^|_)(color|palette|bg)$|^colormap$|^residue_(fill|stroke)$",
    S7::prop_names(x),
    value = TRUE
  )
  if (S7::S7_inherits(x, ChartConfig)) {
    # A config's `color` names a column.
    names <- setdiff(names, "color")
  }
  values <- lapply(stats::setNames(nm = names), function(n) S7::prop(x, n))
  if (isTRUE(values[["link_color"]] %in% c("gradient", "source", "target"))) {
    values[["link_color"]] <- NULL
  }
  # The enumeration of a choropleth and `draw_spectrogram()` check their names.
  scheme <- values[["colormap"]]
  checked <- c("choropleth", "spectrogram")
  if (
    length(scheme) == 1L && (x@type %in% checked || scheme %in% COLORMAP_NAMES)
  ) {
    values[["colormap"]] <- NULL
  }
  values[lengths(values) > 0L]
} # /rtemis.draw::color_values


# %% color_issues ----
#' What is wrong with the colors of an object
#'
#' @param x S7 object, as `color_values()` takes it.
#'
#' @return Character: One message per property that holds a value that is no
#'   color, or a `colormap` of one color; `NULL` for none.
#'
#' @author EDG
#' @keywords internal
#' @noRd
color_issues <- function(x) {
  values <- color_values(x)
  unlist(lapply(names(values), function(name) {
    value <- values[[name]]
    scale <- name == "colormap"
    wrong <- value[is.na(web_color(value))]
    if (length(wrong) == 0L && !(scale && length(value) < 2L)) {
      return(NULL)
    }
    held <- c(wrong, value)[[1L]]
    known <- tolower(held) %in% tolower(grDevices::hcl.pals())
    paste0(
      "@",
      name,
      if (scale) {
        paste0(
          " must be one of ",
          paste(COLORMAP_NAMES, collapse = ", "),
          ", or hold two or more hex codes or color names, not '"
        )
      } else if (name == "palette") {
        " must hold hex codes or color names, not '"
      } else {
        " must be a hex code or a color name, not '"
      },
      held,
      "'.",
      if (known) {
        paste0(" Write a scheme as `hcl.colors(9, \"", held, "\")`.")
      }
    )
  }))
} # /rtemis.draw::color_issues


# %% web_colors ----
#' `x` with each color of `color_values()` as `web_color()` writes it
#'
#' @author EDG
#' @keywords internal
#' @noRd
web_colors <- function(x) {
  S7::props(x) <- lapply(color_values(x), web_color)
  x
} # /rtemis.draw::web_colors
