# timeseries.R
# Observation-window summaries are materialized before native rendering.

#' Time Series Configuration
#'
#' Numeric or date-time observations with optional rolling summaries and a
#' secondary value axis. The option is built by @rtemis/draw's time series
#' builder, which rtemislive's Time series chart also uses, from
#' LineSeriesOption and CartesianAxisOption in ECharts src/chart/line and
#' src/coord/cartesian. Rolling windows count sorted
#' observations, not elapsed time. A window summarizes the values present in
#' it when they number at least `min_obs`; a position beyond either end of the
#' series counts as missing. Even centered windows favor following values,
#' matching data.table's centered alignment used by rtemis.
#' @param x,y Optional Character: Time and value column bindings. Multiple y
#'   columns share x; group splits a single y column.
#' @param group Optional Character: Group column binding. It splits every `y`
#'   and `y2` column; with several columns bound, a series is named
#'   "column / level".
#' @param x2,y2 Optional Character: Secondary time/value bindings. Unset x2 uses x.
#' @param window Integer `[1, Inf)`: Number of observations per rolling window.
#' @param roll_fn Character `{"none", "mean", "median", "min", "max", "sum"}`: Summary.
#'   `draw_ts()` draws a rolling mean by default; a [TimeSeriesConfig], which
#'   [draw_xt()] uses as well, draws none.
#' @param align Character `{"center", "left", "right"}`: Window alignment.
#' @param min_obs Optional Integer `[1, window]`: Fewest values present a window
#'   needs for a summary; with fewer it is missing. `NULL` requires a majority
#'   of the window (`window %/% 2 + 1`), and the complete window for `"sum"`,
#'   since a sum over fewer values is smaller by construction.
#' @param roll_width Numeric `(0, Inf)`: Rolling line width in pixels.
#' @param roll_color Optional Character: Rolling line color; unset uses the group color.
#' @param raw_opacity Numeric `[0, 1]`: Raw observation opacity.
#' @param points Logical: Show raw points; FALSE draws raw lines.
#' @param zt,shade_bin Optional Character: Columns of zeitgeber labels and zero/one shading flags.
#' @param show_zt_every Integer `[1, Inf)`: Zeitgeber label stride; phase zero remains visible.
#' @param y2lab Optional Character: Right axis label. `NULL` names it after the
#'   `y2` column where there is one alone. `""` draws no label.
#' @param xlim,ylim Optional Numeric: Limits of the time axis and of the left
#'   axis, length 2. What lies beyond them is cut off. `NULL` derives them from
#'   the data, and an end of `NA`, as in `c(0, NA)`, that end. [setup_TimeSeriesConfig()] takes `xlim` as dates or date-times as
#'   well; a config holds epoch milliseconds.
#' @inheritParams LineConfig
#' @return TimeSeriesConfig: Validated portable settings.
#' @export
#' @examples
#' setup_TimeSeriesConfig(x = "day", y = "value", window = 3L)
TimeSeriesConfig <- new_class(
  "TimeSeriesConfig",
  parent = ChartConfig,
  package = "rtemis.draw",
  properties = c(
    legend_properties(),
    gridline_properties(),
    limit_properties(is_time = TRUE),
    LineConfig@properties[c(
      "margin_top",
      "margin_right",
      "margin_bottom",
      "margin_left",
      "x",
      "y",
      "group",
      "xlab",
      "ylab",
      "palette",
      "zoom"
    )],
    list(
      type = prop_chart_type("timeseries"),
      x2 = prop_string(
        NULL,
        nullable = TRUE,
        description = "Time column of the right axis's series. Unset uses x."
      ),
      zt = prop_string(
        NULL,
        nullable = TRUE,
        description = paste(
          "Column of zeitgeber labels, which replace the labels of the time",
          "axis."
        )
      ),
      shade_bin = prop_string(
        NULL,
        nullable = TRUE,
        description = "Column of zero/one flags. Runs of ones are shaded."
      ),
      show_zt_every = prop_integer(
        1L,
        min = 1L,
        description = paste(
          "Every how many times a zeitgeber label is written. Phase zero",
          "always is."
        )
      ),
      y2 = prop_array(
        prop_string(),
        nullable = TRUE,
        description = "Value columns on the right axis."
      ),
      y2lab = prop_string(
        NULL,
        min_length = 0L,
        nullable = TRUE,
        description = paste(
          "Name of the right axis. Unset uses the name of its column where it",
          "has one alone, and an empty string draws no name."
        )
      ),
      window = prop_integer(
        7L,
        min = 1L,
        description = "Observations per rolling window."
      ),
      roll_fn = prop_string(
        "mean",
        enum = c("none", "mean", "median", "min", "max", "sum"),
        description = "Rolling summary. none draws the observations alone."
      ),
      align = prop_string(
        "center",
        enum = c("center", "left", "right"),
        description = "Position of a summary in its window."
      ),
      min_obs = prop_integer(
        NULL,
        nullable = TRUE,
        min = 1L,
        description = paste(
          "Fewest values present that a window needs. Unset is a majority,",
          "and the whole window for sum."
        )
      ),
      roll_width = prop_number(
        2,
        exclusive_min = 0,
        description = "Rolling line width in pixels."
      ),
      roll_color = prop_string(
        NULL,
        nullable = TRUE,
        description = "Rolling line color. Unset uses the series' color."
      ),
      raw_opacity = prop_number(
        .5,
        min = 0,
        max = 1,
        description = "Opacity of the observations."
      ),
      points = prop_boolean(
        TRUE,
        description = "Draw the observations as points; false draws lines."
      )
    )
  ),
  validator = config_validator(
    list(),
    extra = config_ordered_limits
  )
)

#' Set Up a Time Series Configuration
#' @inheritParams TimeSeriesConfig
#' @inheritParams ChartConfig
#' @inheritParams draw_line legend_position legend_placement legend_orientation legend_title show_x_grid show_y_grid
#' @return TimeSeriesConfig: Validated settings.
#' @export
#' @examples
#' draw(setup_TimeSeriesConfig(x = "Time", y = "demand"), data = BOD)
setup_TimeSeriesConfig <- function(
  x = NULL,
  y = NULL,
  group = NULL,
  x2 = NULL,
  y2 = NULL,
  window = 7L,
  roll_fn = "mean",
  align = "center",
  min_obs = NULL,
  roll_width = 2,
  roll_color = NULL,
  raw_opacity = .5,
  points = TRUE,
  xlab = NULL,
  ylab = NULL,
  y2lab = NULL,
  palette = NULL,
  zoom = FALSE,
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
  zt = NULL,
  shade_bin = NULL,
  show_zt_every = 1L,
  xlim = NULL,
  ylim = NULL,
  margin_top = NULL,
  margin_right = NULL,
  margin_bottom = NULL,
  margin_left = NULL
) {
  clean_integer_args(TimeSeriesConfig)
  if (is_time_axis(xlim)) {
    xlim <- time_axis_ms(xlim)
  }
  check_integer_scalar(window)
  check_integer_scalar(show_zt_every)
  if (!is.null(min_obs)) {
    check_integer_scalar(min_obs)
    if (min_obs > window) {
      abort(
        "`min_obs` (",
        min_obs,
        ") cannot exceed `window` (",
        window,
        "): a window holds at most `window` values.",
        class = c("rtemis_value_error", "rtemis_input_error")
      )
    }
  }
  origin <- origin %||%
    chart_origin(
      match.call(),
      setdiff(names(TimeSeriesConfig@properties), c("type", PROVENANCE_PROPS))
    )
  TimeSeriesConfig(
    x = x,
    y = y,
    group = group,
    x2 = x2,
    y2 = y2,
    zt = zt,
    shade_bin = shade_bin,
    show_zt_every = clean_int(show_zt_every),
    window = as.integer(window),
    roll_fn = roll_fn,
    align = align,
    min_obs = if (!is.null(min_obs)) as.integer(min_obs),
    roll_width = roll_width,
    roll_color = roll_color,
    raw_opacity = raw_opacity,
    points = points,
    xlab = xlab,
    ylab = ylab,
    y2lab = y2lab,
    palette = palette,
    zoom = zoom,
    title = title,
    dat_path = dat_path,
    origin = origin,
    writer = writer,
    legend_position = legend_position,
    legend_placement = legend_placement,
    legend_orientation = legend_orientation,
    legend_title = legend_title,
    show_x_grid = show_x_grid,
    show_y_grid = show_y_grid,
    xlim = xlim,
    ylim = ylim,
    margin_top = margin_top,
    margin_right = margin_right,
    margin_bottom = margin_bottom,
    margin_left = margin_left
  )
}

# %% timeseries_table ----
#' The table of a time series drawn from vectors
#'
#' Validates the vector inputs of [draw_ts()] and [draw_xt()] and writes them
#' as one table the time series builder binds: with one shared time vector,
#' one row per time and one column per series; with a time vector per series,
#' the series stacked, named in a `.series` column, which the config groups
#' by. Secondary series with their own times take rows of their own, with
#' `.x2` as their time.
#'
#' @param x Numeric or temporal vector, or list of them: Times.
#' @param y Numeric vector or named list: Values.
#' @param group Optional vector: Groups of one value vector.
#' @param x2,y2 Optional: Secondary times and values.
#' @param zt,shade_bin Optional Numeric: Labels and flags aligned with `x`.
#'
#' @return Named list: `data` (data frame) and `bindings` (named list of
#'   config members naming its columns).
#'
#' @author EDG
#' @keywords internal
#' @noRd
timeseries_table <- function(
  x,
  y,
  group = NULL,
  x2 = NULL,
  y2 = NULL,
  zt = NULL,
  shade_bin = NULL
) {
  series_list <- function(values, prefix = "Series") {
    if (!is.list(values)) {
      values <- list(values)
    }
    labels <- names(values) %||% paste(prefix, seq_along(values))
    if (anyNA(labels) || any(!nzchar(labels)) || anyDuplicated(labels)) {
      abort(
        "Supply distinct nonempty time-series names.",
        class = c("rtemis_value_error", "rtemis_input_error")
      )
    }
    stats::setNames(values, labels)
  }
  check_pairs <- function(tx, ty) {
    if (is_time_axis(tx)) {
      tx <- time_axis_ms(tx)
    }
    if (
      !is.numeric(tx) ||
        !is.numeric(ty) ||
        is.complex(tx) ||
        is.complex(ty) ||
        !is.null(dim(tx)) ||
        !is.null(dim(ty)) ||
        length(tx) != length(ty) ||
        any(is.infinite(tx)) ||
        any(is.infinite(ty))
    ) {
      abort(
        "Supply equally sized finite numeric/time coordinates and numeric values, allowing NA.",
        class = c("rtemis_type_error", "rtemis_input_error")
      )
    }
  }
  if (!length(y) || (is.list(x) && length(x) != length(y))) {
    abort(
      "Supply one time vector per value vector, or one shared time vector.",
      class = c("rtemis_length_error", "rtemis_input_error")
    )
  }
  y <- series_list(y)
  if (!is.null(group) && length(y) != 1L) {
    abort(
      "Group one value vector, or supply named independent series.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  if (!is.null(y2)) {
    y2 <- series_list(y2)
    clash <- names(y2) %in% names(y)
    names(y2)[clash] <- paste0(names(y2)[clash], " (right)")
  } else if (!is.null(x2)) {
    abort(
      "Supply y2 with x2, or omit both secondary inputs.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  times <- c(if (is.list(x)) x else list(x), if (!is.null(x2)) list(x2))
  temporal <- vapply(times, is_time_axis, logical(1))
  if (length(unique(temporal)) != 1L) {
    abort(
      "Use numeric time throughout, or Date/POSIXct time throughout.",
      class = c("rtemis_type_error", "rtemis_input_error")
    )
  }
  if ((!is.null(zt) || !is.null(shade_bin)) && (is.list(x) || !is.null(x2))) {
    abort(
      "Use one shared x vector for shading flags or zeitgeber labels.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  # A column of a time type keeps its type when stacked.
  stack_times <- function(parts) {
    # `c()` takes the class of its first part, and a date has no time of day:
    # beside date-times, a date stands for its midnight in their time zone.
    # All are held as the clock reads, in UTC, since a zone that changes its
    # clock at midnight has days without one.
    dates <- vapply(parts, inherits, logical(1L), what = "Date")
    if (any(dates) && !all(dates)) {
      zone <- attr(as.POSIXct(parts[!dates][[1L]]), "tzone")[1L] %||% ""
      parts <- lapply(parts, function(part) {
        if (!inherits(part, "Date")) {
          part <- as.POSIXct(part)
          attr(part, "tzone") <- zone
        }
        as.POSIXct(time_axis_ms(part) / 1000, tz = "UTC")
      })
    }
    out <- do.call(c, unname(parts))
    if (inherits(parts[[1L]], "POSIXct")) {
      attr(out, "tzone") <- attr(parts[[1L]], "tzone")
    }
    out
  }
  missing_like <- function(v, n) rep(v[NA_integer_], n)
  # The columns that hold the roles beside the user's series.
  own <- vapply(
    c(
      x = ".x",
      x2 = ".x2",
      group = ".group",
      zt = ".zt",
      shade_bin = ".shade_bin"
    ),
    internal_name,
    character(1L),
    taken = c(names(y), names(y2))
  )

  if (is.list(x)) {
    for (i in seq_along(y)) {
      check_pairs(x[[i]], y[[i]])
    }
    sizes <- lengths(y)
    y_column <- internal_name(".y", names(y2))
    series <- internal_name(".series", names(y2))
    data <- data.frame(
      stack_times(x),
      unlist(y, use.names = FALSE),
      factor(rep(names(y), sizes), levels = names(y))
    )
    names(data) <- c(own[["x"]], y_column, series)
    bindings <- list(x = own[["x"]], y = y_column, group = series)
  } else {
    for (v in y) {
      check_pairs(x, v)
    }
    data <- stats::setNames(data.frame(x), own[["x"]])
    for (name in names(y)) {
      data[[name]] <- y[[name]]
    }
    bindings <- list(x = own[["x"]], y = names(y))
    if (!is.null(group)) {
      group <- group_values(group, length(y[[1L]]))
      data[[own[["group"]]]] <- group
      bindings[["group"]] <- own[["group"]]
    }
    if (!is.null(zt)) {
      data[[own[["zt"]]]] <- zt
      bindings[["zt"]] <- own[["zt"]]
    }
    if (!is.null(shade_bin)) {
      data[[own[["shade_bin"]]]] <- shade_bin
      bindings[["shade_bin"]] <- own[["shade_bin"]]
    }
  }
  if (is.null(y2)) {
    return(list(data = data, bindings = bindings))
  }
  shared <- is.null(x2) && !is.list(x) && all(lengths(y2) == nrow(data))
  if (shared) {
    for (v in y2) {
      check_pairs(x, v)
    }
    for (name in names(y2)) {
      data[[name]] <- y2[[name]]
    }
  } else {
    tx2 <- x2 %||% x
    if (is.list(tx2)) {
      abort(
        "Supply one shared time vector for the secondary series.",
        class = c("rtemis_length_error", "rtemis_input_error")
      )
    }
    for (v in y2) {
      check_pairs(tx2, v)
    }
    n1 <- nrow(data)
    n2 <- length(tx2)
    extra <- as.data.frame(
      lapply(data, function(col) missing_like(col, n2)),
      check.names = FALSE
    )
    data <- rbind(data, extra)
    data[[own[["x2"]]]] <- stack_times(list(missing_like(tx2, n1), tx2))
    for (name in names(y2)) {
      data[[name]] <- c(rep(NA_real_, n1), y2[[name]])
    }
    bindings[["x2"]] <- own[["x2"]]
  }
  bindings[["y2"]] <- names(y2)
  list(data = data, bindings = bindings)
} # /rtemis.draw::timeseries_table


# %% timeseries_request ----
#' The build request of a time series config and its data
#'
#' @param config [TimeSeriesConfig]: The chart configuration.
#' @param data Data frame: The data its columns name.
#'
#' @return [BuildRequest] of type `timeseries`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
timeseries_request <- function(config, data) {
  if (!length(config@y)) {
    abort(
      "Bind at least one value column in y.",
      class = c("rtemis_null_input", "rtemis_input_error")
    )
  }
  if (
    (!is.null(config@zt) || !is.null(config@shade_bin)) && !is.null(config@x2)
  ) {
    abort(
      "Use one shared x binding with zeitgeber labels or shading flags.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  if (!is.null(config@x2) && !length(config@y2)) {
    abort(
      "Supply y2 with x2, or omit both secondary bindings.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  roles <- c("x", "y", "group", "x2", "y2", "zt", "shade_bin")
  columns <- character(0)
  for (role in roles) {
    for (name in prop(config, role)) {
      config_column(data, name, role)
      columns <- c(columns, name)
    }
  }
  check_times(config, data)
  BuildRequest(
    type = "timeseries",
    data = tabular_json(data, unique(columns)),
    config = config_members(config),
    appearance = list()
  )
} # /rtemis.draw::timeseries_request


# The builder names the axes, so a time series chart has nothing to derive.
method(resolve, TimeSeriesConfig) <- function(config, data = NULL, ...) config

# The option is built in JavaScript by @rtemis/draw, so compiling a time
# series config gives the request the widget and SVG export pass to
# `RtemisDraw.builders.timeseries`: the bound columns and the config.
method(compile, TimeSeriesConfig) <- function(
  config,
  data = NULL,
  theme = NULL,
  ...
) {
  timeseries_request(config, data)
}

#' Draw Time Series with Rolling Summaries
#' @param x Numeric or named list: Observations.
#' @param time Numeric, Date, POSIXct, or list: Shared or per-series times.
#' @param group Optional vector: Group identities for one series, ordered by
#'   factor level, or by first appearance for other vectors.
#' @inheritParams TimeSeriesConfig
#' @param ... Additional settings passed to [setup_TimeSeriesConfig()].
#' @inheritParams draw_line theme width height element_id filename
#' @return htmlwidget: Raw observations and rolling curves with shared group legends.
#' @export
#' @examples
#' draw_ts(BOD$demand, BOD$Time, window = 3L)
draw_ts <- function(
  x,
  time,
  window = 7L,
  group = NULL,
  roll_fn = "mean",
  align = "center",
  ...,
  theme = NULL,
  width = NULL,
  height = NULL,
  element_id = NULL,
  filename = NULL
) {
  x <- as_doubles(x)
  time <- as_doubles(time)
  config <- setup_TimeSeriesConfig(
    window = window,
    roll_fn = roll_fn,
    align = align,
    ...
  )
  table <- timeseries_table(time, x, group = group)
  draw(
    timeseries_request(
      bound_config(config, table[["bindings"]]),
      table[["data"]]
    ),
    theme = theme,
    width = width,
    height = height,
    element_id = element_id,
    filename = filename,
    meta = legend_meta(
      config@legend_position,
      config@legend_placement,
      config@legend_orientation,
      config@legend_title
    )
  )
}

#' Draw Independent Time Series on Two Value Axes
#' @param x,y Numeric, temporal vector, or named list: Primary time/value records.
#' @param x2,y2 Optional vector or list: Secondary records, with independent times.
#'   When x2 is unset, secondary values share x.
#' @param zt Optional Numeric: Zeitgeber labels aligned with a single x vector.
#' @param show_zt_every Integer `[1, Inf)`: Keep every nth label, always including zero phase.
#' @param shade_bin Optional Numeric: Zero/one shading flags aligned with x.
#'   Mutually exclusive with shade_interval; contiguous runs span their first
#'   and last observation. A single observation has zero interval width.
#' @param shade_interval List: Increasing intervals on the x scale, in epoch
#'   milliseconds for Date/POSIXct axes. Applied using [draw_annotate()].
#' @param roll_fn Character `{"none", "mean", "median", "min", "max", "sum"}`:
#'   Rolling summary drawn over each series. `"none"` draws the records alone.
#' @param ... Additional settings passed to [setup_TimeSeriesConfig()].
#' @inheritParams draw_line theme width height element_id filename
#' @return htmlwidget: Independent series sharing the time axis.
#' @export
#' @examples
#' draw_xt(1:5, list(Temperature = 20:24), y2 = list(Pressure = 100:104))
draw_xt <- function(
  x,
  y,
  x2 = NULL,
  y2 = NULL,
  shade_interval = list(),
  shade_bin = NULL,
  zt = NULL,
  show_zt_every = 1L,
  roll_fn = "none",
  ...,
  theme = NULL,
  width = NULL,
  height = NULL,
  element_id = NULL,
  filename = NULL
) {
  x <- as_doubles(x)
  y <- as_doubles(y)
  if (!is.null(shade_bin) && length(shade_interval)) {
    abort(
      "Supply shade_bin or shade_interval, not both.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  config <- setup_TimeSeriesConfig(
    show_zt_every = show_zt_every,
    roll_fn = roll_fn,
    ...
  )
  table <- timeseries_table(
    x,
    y,
    x2 = x2,
    y2 = y2,
    zt = zt,
    shade_bin = shade_bin
  )
  plot <- draw(
    timeseries_request(
      bound_config(config, table[["bindings"]]),
      table[["data"]]
    ),
    theme = theme,
    width = width,
    height = height,
    element_id = element_id,
    meta = legend_meta(
      config@legend_position,
      config@legend_placement,
      config@legend_orientation,
      config@legend_title
    )
  )
  if (length(shade_interval)) {
    plot <- add_cartesian_layer(
      plot,
      list(to_list(AnnotationLayer(bands = shade_interval))),
      legend = NULL,
      x_axis = 0L,
      y_axis = 0L
    )
  }
  if (!is.null(filename)) {
    save_drawing(plot, filename)
  }
  plot
}

# %% bound_config ----
#' A time series config with its column bindings set
#'
#' The columns are those `timeseries_table()` makes of vectors, whose names the
#' builder would draw at the axes; an axis without a label takes none.
#'
#' @param config [TimeSeriesConfig]: The chart configuration.
#' @param bindings Named list: Members naming columns.
#'
#' @return [TimeSeriesConfig].
#'
#' @author EDG
#' @keywords internal
#' @noRd
bound_config <- function(config, bindings) {
  for (name in names(bindings)) {
    prop(config, name) <- bindings[[name]]
  }
  for (name in c("xlab", "ylab", "y2lab")) {
    prop(config, name) <- prop(config, name) %||% ""
  }
  config
} # /rtemis.draw::bound_config
