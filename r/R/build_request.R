# build_request.R
# ::rtemis.draw::
# 2026- EDG rtemis.org

# The render object of a chart whose ECharts option is built in JavaScript by
# the @rtemis/draw builders that rtemislive also uses. The builders ship as
# inst/htmlwidgets/lib/draw/rtemis-draw-builders.js, a build of the draw
# repository's typescript/ package.

# %% BUILDER_TYPES ----
# Chart types with a builder in the bundled @rtemis/draw.
BUILDER_TYPES <- c(
  "a3",
  "bar",
  "boxplot",
  "calibration",
  "confusion",
  "density",
  "funnel",
  "gantt",
  "heatmap",
  "histogram",
  "line",
  "pairs",
  "pie",
  "pr",
  "radar",
  "roc",
  "sankey",
  "scatter",
  "scatter3d",
  "significance",
  "spectrogram",
  "sunburst",
  "survival",
  "timeseries",
  "treemap"
)


# %% BuildRequest ----
#' Request for an ECharts Option Built by @rtemis/draw
#'
#' The object [compile()] returns for a chart whose ECharts option is built in
#' JavaScript by the `@rtemis/draw` builders, which rtemislive also uses.
#' [draw()] sends it to the widget, and [save_drawing()] sends it to Node.js;
#' each calls the builder for `type` with `data`, `config`, and `appearance`.
#'
#' @param type Character \{"a3", "bar", "boxplot", "calibration", "confusion",
#'   "density", "funnel", "gantt", "heatmap", "histogram", "line", "pairs",
#'   "pie", "pr", "radar", "roc", "sankey", "scatter", "scatter3d",
#'   "significance", "spectrogram", "sunburst", "survival", "timeseries",
#'   "treemap"\}: Chart type.
#' @param data Character: The chart data as JSON text.
#' @param config Named list: The chart config, an instance of the
#'   `chart/<type>/v1` schema.
#' @param appearance Named list: The builder's appearance input.
#'
#' @return `BuildRequest` object.
#'
#' @author EDG
#' @export
#'
#' @examples
#' if (requireNamespace("rtemis.a3", quietly = TRUE)) {
#'   a <- rtemis.a3::create_A3("MAEPRQEFEVMEDHAGTYGLGDRK")
#'   request <- compile(setup_A3Config(), data = a)
#'   request@type
#' }
BuildRequest <- S7::new_class(
  "BuildRequest",
  package = "rtemis.draw",
  properties = list(
    type = prop_string(enum = BUILDER_TYPES),
    data = prop_string(),
    config = S7::class_list,
    appearance = S7::class_list
  )
)


# %% draw.BuildRequest ----
S7::method(draw, BuildRequest) <- function(
  option,
  theme = NULL,
  width = NULL,
  height = NULL,
  element_id = NULL,
  filename = NULL,
  animation = NULL,
  ...,
  meta = list()
) {
  check_dots_empty(...)
  widget <- render_widget(
    "rtemis-draw",
    c(list(build = build_payload(option, animation)), meta),
    theme = theme,
    width = width,
    height = height,
    element_id = element_id
  )
  if (option@type == "scatter3d") {
    widget[["dependencies"]] <- c(
      widget[["dependencies"]],
      list(echarts_gl_dependency())
    )
  }
  if (!is.null(filename)) {
    save_drawing(widget, filename)
  }
  widget
}


# %% echarts_gl_dependency ----
#' The ECharts-GL script a 3D chart loads
#'
#' @return `html_dependency`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
echarts_gl_dependency <- function() {
  htmltools::htmlDependency(
    "echarts-gl",
    "2.1.0",
    src = system.file("htmlwidgets/lib/echarts-gl", package = "rtemis.draw"),
    script = "echarts-gl.min.js"
  )
}


# %% build_payload ----
#' The widget payload of a build request
#'
#' Empty lists serialize as JSON objects, which is what the builders take.
#'
#' @param request [BuildRequest].
#' @param animation Optional Logical: Render-time animation setting, which
#'   replaces the request's.
#'
#' @return Named list: `type`, `data`, `config`, and `appearance`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
build_payload <- function(request, animation = NULL) {
  appearance <- request@appearance
  if (!is.null(animation)) {
    appearance[["animation"]] <- animation
  }
  as_object <- function(x) {
    if (length(x) == 0L) stats::setNames(list(), character(0)) else x
  }
  list(
    type = request@type,
    data = request@data,
    config = as_object(request@config),
    appearance = as_object(appearance)
  )
}


# %% config_members ----
#' The schema members of a chart config, for a builder
#'
#' Every member except the provenance members (`origin`, `writer`) and
#' `dat_path`, which describe where a config and its data came from. A `NULL`
#' member is written as `NA`, which the widget and SVG serializers both write
#' as JSON `null`, so a builder reads it as set to nothing rather than unset. A
#' color is written as `web_color()` does.
#'
#' @param config [ChartConfig].
#'
#' @return Named list.
#'
#' @author EDG
#' @keywords internal
#' @noRd
config_members <- function(config) {
  config <- web_colors(config)
  names <- setdiff(
    names(S7::S7_class(config)@properties),
    c(PROVENANCE_PROPS, "dat_path")
  )
  stats::setNames(
    lapply(names, function(name) S7::prop(config, name) %||% NA),
    names
  )
}


# %% as_doubles ----
#' Convert 64-bit integers to doubles
#'
#' A `bit64::integer64` vector, which `data.table::fread()`, database drivers,
#' and arrow return, holds its integers in the bits of doubles: without bit64
#' loaded, R reads 10 as 4.9e-323. The bits are decoded here, so the value is
#' the integer, or the nearest double above 2^53, where a double holds not
#' every integer and a chart 15 digits; a message then says so.
#'
#' @param x Any: A vector, or a list or data frame whose elements are converted.
#'
#' @return `x`, with each `integer64` vector as Numeric.
#'
#' @author EDG
#' @keywords internal
#' @noRd
as_doubles <- function(x) {
  if (inherits(x, "integer64")) {
    words <- readBin(
      writeBin(as.double(unclass(x)), raw(), size = 8L, endian = "little"),
      "integer",
      n = 2L * length(x),
      size = 4L,
      endian = "little"
    )
    at <- 2L * seq_along(x)
    # `NA_integer_` is the bit pattern of -2^31, which both words can hold.
    word <- function(v) ifelse(is.na(v), -2^31, v)
    low <- word(words[at - 1L])
    low <- ifelse(low < 0, low + 2^32, low)
    high <- word(words[at]) * 2^32
    value <- high + low
    # The smallest 64-bit integer stands for a missing value.
    missing <- high == -2^63 & low == 0
    if (any(value[!missing] - high[!missing] != low[!missing])) {
      msg(
        "64-bit integers beyond 2^53 are drawn at 15 significant digits,",
        "so two that differ after them share one place."
      )
    }
    value[missing] <- NA_real_
    dim(value) <- dim(x)
    if (is.null(dim(x))) {
      names(value) <- names(x)
    } else {
      dimnames(value) <- dimnames(x)
    }
    return(value)
  }
  if (is.data.frame(x) || (is.list(x) && !is.object(x))) {
    wide <- vapply(x, inherits, logical(1L), what = "integer64")
    if (any(wide)) {
      # A data.table takes the columns by `[[<-`, as a data frame does.
      for (i in which(wide)) {
        x[[i]] <- as_doubles(x[[i]])
      }
    }
  }
  x
} # /rtemis.draw::as_doubles


# %% vector_columns ----
#' Read one-column matrices as vectors
#'
#' `scale()` returns a matrix of one column, which a data frame keeps as one:
#' written as a matrix, each of its values would be an array.
#'
#' @param data Any: A data frame or list of columns; any other value is
#'   returned as it is.
#'
#' @return `data`, with each one-column matrix as a vector.
#'
#' @author EDG
#' @keywords internal
#' @noRd
vector_columns <- function(data) {
  if (!is.data.frame(data) && (!is.list(data) || is.object(data))) {
    return(data)
  }
  for (i in seq_along(data)) {
    size <- dim(data[[i]])
    if (is.atomic(data[[i]]) && length(size) == 2L && size[[2L]] == 1L) {
      data[[i]] <- as.vector(data[[i]])
    }
  }
  data
} # /rtemis.draw::vector_columns


# %% number_column ----
#' Read a column of numbers
#'
#' A factor is an error: its numbers in R are the positions of its levels, so a
#' factor of "10", "20", and "5" would be drawn as 1, 2, and 3. An infinite
#' value has no width, color, or size, and stops the call.
#'
#' @param data Data frame: The chart data.
#' @param name Character: The column.
#' @param member Character: The argument that names the column, if any.
#'
#' @return Numeric.
#'
#' @author EDG
#' @keywords internal
#' @noRd
number_column <- function(data, name, member = NULL) {
  x <- as_doubles(data[[name]])
  if (is.factor(x)) {
    abort(
      if (!is.null(member)) {
        paste0("`", member, "` must name a column of numbers. ")
      },
      "Column '",
      name,
      "' must hold numbers, not a factor. Convert its labels with ",
      "`as.numeric(as.character())`.",
      class = c("rtemis_type_error", "rtemis_input_error")
    )
  }
  x <- as.numeric(x)
  infinite <- which(is.infinite(x))
  if (length(infinite)) {
    abort(
      "Column '",
      name,
      "' must hold finite or missing values. Row ",
      infinite[[1L]],
      " held ",
      x[[infinite[[1L]]]],
      ".",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  x
} # /rtemis.draw::number_column


# %% measure_columns ----
#' The data with its value columns as numbers
#'
#' A bar's length and a point's height are numbers: durations are taken in
#' their units, and `TRUE` and `FALSE` as 1 and 0. A column of anything else,
#' dates included, stops the call. An infinite value has no place on an axis and
#' is missing.
#'
#' @param data Data frame or Named list: The chart data.
#' @param columns Optional Character: Names of the value columns.
#' @param member Character: The config member that names them.
#' @param keep_infinite Logical: Whether infinite values stay, for a report that
#'   counts them.
#'
#' @return `data`, with each column of `columns` numeric.
#'
#' @author EDG
#' @keywords internal
#' @noRd
measure_columns <- function(
  data,
  columns,
  member = "y",
  keep_infinite = FALSE
) {
  for (name in intersect(columns, names(data))) {
    x <- vector_columns(list(as_doubles(data[[name]])))[[1L]]
    if (inherits(x, "difftime") || is.logical(x)) {
      x <- as.numeric(x)
    }
    if (!is.numeric(x)) {
      abort(
        "`",
        member,
        "` must hold numbers. Column '",
        name,
        "' held ",
        if (is.factor(x)) {
          "a factor"
        } else if (is_time_axis(x)) {
          "dates"
        } else if (is.character(x)) {
          "text"
        } else {
          paste0("values of class '", class(x)[[1L]], "'")
        },
        ". Convert its values to numbers before drawing.",
        class = c("rtemis_type_error", "rtemis_input_error")
      )
    }
    if (!keep_infinite && largest_size(x) == Inf) {
      x[is.infinite(x)] <- NA
    }
    data[[name]] <- x
  }
  data
} # /rtemis.draw::measure_columns


# %% internal_name ----
#' Name of an internal column that no column of the user takes
#'
#' @param name Character: The wanted name, such as `".x"`.
#' @param taken Character: Names of the user's series or columns.
#'
#' @return Character: `name`, with dots added in front until it is free.
#'
#' @author EDG
#' @keywords internal
#' @noRd
internal_name <- function(name, taken) {
  while (name %in% taken) {
    name <- paste0(".", name)
  }
  name
} # /rtemis.draw::internal_name


# %% tabular_json ----
#' A tabular chart's data, as @rtemis/draw's tabular builders take it
#'
#' The JSON text of `{columns, levels, types, frequency, fits, surfaces}`: `columns` maps each
#' named column to an array of values, `levels` maps each factor column to its
#' level order, `types` marks each date or date-time column `"time"`, and
#' `frequency` names the column of row counts, or is `null`; `fits`, present
#' when given, lists the fitted curves, and `surfaces` the fitted surfaces of
#' a 3D chart. Numbers are written as the chart holds them (`chart_numbers()`)
#' and missing values as `null`. A factor is written as its
#' labels. A date or date-time is written as epoch milliseconds of its
#' wall-clock reading in UTC (`time_axis_ms()`), which the builders place and
#' label in UTC. Any other value is written as text.
#'
#' @param data Data frame or list: The chart data.
#' @param columns Character: Columns to include.
#' @param frequency Optional Character: Column holding the number of rows each
#'   row stands for, written with the columns and named as `frequency`.
#' @param fits Optional List: Fitted curves from `fit_curves()`, written as
#'   `fits`.
#' @param surfaces Optional List: Surfaces, each a list of `name`, the grid
#'   coordinates `x` and `y`, and the matrix `z` with one row per `x`, written
#'   as `surfaces`, `z` as an array of rows.
#' @param group Optional Character: Column of the groups that `fits` and
#'   `surfaces` name.
#'
#' @return Character: JSON text.
#'
#' @author EDG
#' @keywords internal
#' @noRd
tabular_json <- function(
  data,
  columns,
  frequency = NULL,
  fits = NULL,
  surfaces = NULL,
  group = NULL
) {
  columns <- unique(c(columns, frequency))
  data <- vector_columns(data)
  as_values <- function(x) {
    x <- as_doubles(x)
    if (is.factor(x)) {
      return(as.character(x))
    }
    if (is_time_axis(x)) {
      return(time_axis_ms(x))
    }
    if (is.numeric(x) || is.logical(x) || is.character(x)) {
      return(chart_numbers(unclass(x)))
    }
    as.character(x)
  }
  values <- stats::setNames(
    lapply(columns, function(name) as_values(data[[name]])),
    columns
  )
  factors <- Filter(function(name) is.factor(data[[name]]), columns)
  levels <- stats::setNames(
    lapply(factors, function(name) levels(data[[name]])),
    factors
  )
  times <- Filter(function(name) is_time_axis(data[[name]]), columns)
  as_object <- function(x) {
    if (length(x)) x else stats::setNames(list(), character(0))
  }
  # A column takes 16 digits only where it holds a longer whole number: they
  # take jsonlite twice the time, and write 7e-11 as 6.999999999999999e-11. A
  # fit names its group with the digits of the group's column.
  as_json <- function(v, column = v) {
    long <- is.double(column) && largest_size(column) >= 1e15
    jsonlite::toJSON(v, na = "null", digits = if (long) JSON_DIGITS else NA)
  }
  as_group <- function(v) {
    if (!is.null(v)) {
      as_json(jsonlite::unbox(v), if (!is.null(group)) values[[group]] else v)
    }
  }
  as.character(jsonlite::toJSON(
    c(
      list(
        columns = lapply(values, as_json),
        levels = as_object(levels),
        types = as_object(stats::setNames(
          lapply(times, function(name) jsonlite::unbox("time")),
          times
        )),
        frequency = if (!is.null(frequency)) jsonlite::unbox(frequency)
      ),
      if (!is.null(fits)) list(fits = lapply(fits, fit_json, as_group)),
      if (!is.null(surfaces)) {
        list(
          surfaces = lapply(surfaces, function(surface) {
            list(
              name = as_group(surface[["name"]]),
              x = surface[["x"]],
              y = surface[["y"]],
              z = surface[["z"]]
            )
          })
        )
      }
    ),
    auto_unbox = FALSE,
    na = "null",
    null = "null",
    digits = NA,
    json_verbatim = TRUE
  ))
}


# %% fit_json ----
#' One fitted curve as the builders take it
#'
#' @param curve Named list: A curve from `fit_curves()`.
#' @param as_group Function: Writes a group as the JSON of its column does.
#'
#' @return Named list for `jsonlite::toJSON(auto_unbox = FALSE)`: the column
#'   and group as scalars, the coordinates as arrays.
#'
#' @author EDG
#' @keywords internal
#' @noRd
fit_json <- function(curve, as_group) {
  c(
    list(
      y = jsonlite::unbox(curve[["y"]]),
      group = as_group(curve[["group"]]),
      x = curve[["x"]],
      fitted = curve[["fitted"]],
      lower = curve[["lower"]],
      upper = curve[["upper"]]
    ),
    # A fit without an R-squared states none, where `null` is an undefined one.
    if (!is.null(curve[["rsq"]])) list(rsq = jsonlite::unbox(curve[["rsq"]]))
  )
} # /rtemis.draw::fit_json
