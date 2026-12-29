# config_spectrogram.R
# ::rtemis.draw::
# 2026- EDG rtemis.org

# The spectrogram's config. Bound data is a structure -- either a raw signal
# vector or a precomputed frequency-by-time matrix -- so it declares no column
# names.

# %% SpectrogramConfig ----
#' Spectrogram Configuration
#'
#' A serializable description of a spectrogram. Build one with
#' [setup_SpectrogramConfig()] rather than calling this constructor directly.
#'
#' The bound data is either a numeric signal vector, which is transformed with a
#' short-time Fourier transform, or a precomputed frequency-by-time matrix.
#'
#' @param sample_rate Optional Numeric `[0, Inf)`: Signal sample rate in Hz.
#' @param n_fft Integer `[2, Inf)`: FFT window length.
#' @param window Character: Window function.
#' @param overlap Optional Numeric `[0, 1)`: Fractional window overlap.
#' @param power Logical: Use the power spectrum rather than magnitude.
#' @param db Logical: Convert to decibels.
#' @param db_range Numeric `[0, Inf)`: Dynamic range in dB below the peak.
#' @param freq_scale Character \{"linear", "log", "mel"\}: Frequency axis scale.
#' @param freq_range,time_range Optional Numeric: Axis limits, length 2.
#' @param freq_unit,time_unit Character: Axis units, for the labels.
#' @param colormap Character: Continuous color scheme, or two or more hex
#'   colors defining one.
#' @param reverse_colormap Logical: Reverse the color scheme.
#' @param n_colors Integer `[2, Inf)`: Number of discrete colors.
#' @param value_limits Optional Numeric: Color-scale limits, length 2.
#' @param show_colorbar Logical: Draw the color bar.
#' @param colorbar_title Optional Character: Color bar title.
#' @param xlab,ylab Optional Character: Axis labels.
#' @param margin_top,margin_right,margin_bottom,margin_left Optional Integer
#'   `[0, Inf)`: Override the auto-computed margins, per side.
#' @inheritParams draw_line caption legend_position legend_placement legend_orientation legend_title
#' @inheritParams ChartConfig
#'
#' @return `SpectrogramConfig` object.
#'
#' @author EDG
#' @export
#'
#' @examples
#' setup_SpectrogramConfig(n_fft = 512L)@type
SpectrogramConfig <- new_class(
  name = "SpectrogramConfig",
  parent = ChartConfig,
  package = "rtemis.draw",
  properties = c(
    legend_properties("right"),
    caption_properties(),
    list(
      type = prop_chart_type("spectrogram"),
      # -- semantics: the transform ------------------------------------------
      sample_rate = prop_number(
        NULL,
        min = 0,
        nullable = TRUE,
        description = "Signal sample rate in Hz."
      ),
      n_fft = prop_integer(256L, min = 2L, description = "FFT window length."),
      window = prop_string("hanning", description = "Window function."),
      overlap = prop_number(
        NULL,
        min = 0,
        exclusive_max = 1,
        nullable = TRUE,
        description = "Fractional window overlap. Unset is half a window."
      ),
      power = prop_boolean(
        TRUE,
        description = "Use the power spectrum rather than magnitude."
      ),
      db = prop_boolean(TRUE, description = "Convert to decibels."),
      db_range = prop_number(
        80,
        min = 0,
        description = "Dynamic range in dB below the peak."
      ),
      freq_scale = prop_string(
        "linear",
        enum = c("linear", "log", "mel"),
        description = "Frequency axis scale."
      ),
      freq_range = prop_array(
        prop_number(),
        nullable = TRUE,
        min_items = 2L,
        max_items = 2L,
        description = paste(
          "Frequencies to draw, lowest and highest, in Hz. Unset draws every",
          "one."
        )
      ),
      time_range = prop_array(
        prop_number(),
        nullable = TRUE,
        min_items = 2L,
        max_items = 2L,
        description = "Times to draw, first and last, in seconds. Unset draws every one."
      ),
      # -- appearance --------------------------------------------------------
      freq_unit = prop_string(
        "Hz",
        enum = c("Hz", "kHz"),
        description = "Frequency axis unit."
      ),
      time_unit = prop_string(
        "s",
        enum = c("s", "ms"),
        description = "Time axis unit."
      ),
      colormap = prop_array(
        prop_string(),
        default = "magma",
        description = "Continuous color scheme, or two or more hex colors defining one."
      ),
      reverse_colormap = prop_boolean(
        FALSE,
        description = "Reverse the color scheme."
      ),
      n_colors = prop_integer(
        256L,
        min = 2L,
        description = "Number of discrete colors."
      ),
      value_limits = prop_array(
        prop_number(),
        nullable = TRUE,
        min_items = 2L,
        max_items = 2L,
        description = "Limits of the color scale. Unset spans the values drawn."
      ),
      show_colorbar = prop_boolean(TRUE, description = "Draw the color bar."),
      colorbar_title = prop_string(
        NULL,
        nullable = TRUE,
        description = paste(
          "Title of the color scale. Unset names what it measures: dB, Power,",
          "or Amplitude."
        )
      ),
      xlab = prop_string(
        NULL,
        nullable = TRUE,
        description = "X axis label. Unset writes Time and its unit."
      ),
      ylab = prop_string(
        NULL,
        nullable = TRUE,
        description = "Y axis label. Unset writes Frequency and its unit."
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
) # /rtemis.draw::SpectrogramConfig


# %% SPECTROGRAM_ORIGIN_NAMES ----
SPECTROGRAM_ORIGIN_NAMES <- setdiff(
  names(SpectrogramConfig@properties),
  c("type", PROVENANCE_PROPS)
)


# %% setup_SpectrogramConfig ----
#' Set up a Spectrogram Configuration
#'
#' The seam between convenient input and a complete, validated object. **Every
#' argument is optional**, which is what lets the published schema require
#' nothing.
#'
#' @inheritParams SpectrogramConfig
#' @param origin Optional Named character: Where each value came from. Normally
#'   computed from which arguments were supplied; pass it only when restoring a
#'   config that already carries provenance.
#' @param writer Optional Named character: Which interface wrote the config.
#' @param colormap_reverse Deprecated Logical: Old name of `reverse_colormap`,
#'   which the next release removes. The next release also removes `"diverging"`,
#'   the old name of the colormap `"theme"`.
#' @param zlim Deprecated Numeric: Old name of `value_limits`, which the next
#'   release removes.
#'
#' @return [SpectrogramConfig] object.
#'
#' @author EDG
#' @export
#'
#' @examples
#' # Synthetic power of a tone rising in frequency: 64 frequency bins (rows)
#' # by 20 time frames (columns).
#' power <- outer(1:64, 1:20, function(f, t) exp(-(f - (8 + 2.5 * t))^2 / 18))
#' draw(setup_SpectrogramConfig(), data = power + 0.01)
setup_SpectrogramConfig <- function(
  sample_rate = NULL,
  n_fft = 256L,
  window = "hanning",
  overlap = NULL,
  power = TRUE,
  db = TRUE,
  db_range = 80,
  freq_scale = "linear",
  freq_range = NULL,
  time_range = NULL,
  freq_unit = "Hz",
  time_unit = "s",
  colormap = "magma",
  reverse_colormap = FALSE,
  n_colors = 256L,
  value_limits = NULL,
  show_colorbar = TRUE,
  colorbar_title = NULL,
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
  legend_position = "right",
  legend_placement = "outside",
  legend_orientation = NULL,
  legend_title = NULL,
  caption = NULL,
  colormap_reverse = NULL,
  zlim = NULL
) {
  clean_integer_args(SpectrogramConfig)
  if (!is.null(colormap_reverse)) {
    reverse_colormap <- renamed_argument(
      colormap_reverse,
      "colormap_reverse",
      "reverse_colormap",
      !missing(reverse_colormap)
    )
  }
  if (!is.null(zlim)) {
    value_limits <- renamed_argument(
      zlim,
      "zlim",
      "value_limits",
      !missing(value_limits)
    )
  }
  colormap <- renamed_diverging(colormap)
  origin <- origin %||% chart_origin(match.call(), SPECTROGRAM_ORIGIN_NAMES)
  SpectrogramConfig(
    sample_rate = sample_rate,
    n_fft = n_fft,
    window = window,
    overlap = overlap,
    power = power,
    db = db,
    db_range = db_range,
    freq_scale = freq_scale,
    freq_range = freq_range,
    time_range = time_range,
    freq_unit = freq_unit,
    time_unit = time_unit,
    colormap = colormap,
    reverse_colormap = reverse_colormap,
    n_colors = n_colors,
    value_limits = value_limits,
    show_colorbar = show_colorbar,
    colorbar_title = colorbar_title,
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
    origin = origin,
    writer = writer
  )
} # /rtemis.draw::setup_SpectrogramConfig


# %% resolve.SpectrogramConfig ----
# Nothing to derive: the axes are computed by the transform, and their labels
# are built by the builder from the units.
method(resolve, SpectrogramConfig) <- function(config, data = NULL, ...) {
  config
}


# %% compile.SpectrogramConfig ----
# The request for the spectrogram builder:
# R computes the spectrum, and the builder draws it.
method(compile, SpectrogramConfig) <- function(
  config,
  data = NULL,
  theme = NULL,
  ...
) {
  spectrogram_request(config, data, theme = theme)
}


# %% render_meta.SpectrogramConfig ----
# The widget places the color scale as the legend, and reserves 54 pixels for
# it at the right when the right margin is not set.
method(render_meta, SpectrogramConfig) <- function(config, option) {
  list(
    legendTarget = "visualMap",
    legendReserveRight = if (is.null(config@margin_right)) 54 else 0
  )
}
