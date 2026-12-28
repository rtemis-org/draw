# chart_config.R
# ::rtemis.draw::
# 2026- EDG rtemis.org

# The config layer. A `ChartConfig` says what a chart *is* -- which columns it
# binds, its semantics, its appearance -- in a form that serializes to JSON and
# validates against a published schema. `compile()` turns one into the render IR
# (`EChartsOption` / `SigmaOption` / `MapLibreOption`), which `draw()` then
# renders.
#
#   draw_scatter(x, y, ...)  --------------------------------> option -> widget
#   draw(ScatterConfig, data = df) --compile()--> option -> widget
#
# Two rules decide what is a property here and what is not:
#
# 1. **A config never carries data.** It carries column *names*, plus an
#    optional `dat_path` read at draw time. In-memory data is passed to
#    `draw()`, which is why there is one class per chart rather than a
#    parallel "live" hierarchy.
# 2. **A config carries only what the author supplies.** What the *interface*
#    supplies -- `theme`, `width`, `height`, `element_id`, `filename` -- are
#    arguments to `draw()`. That is what lets one document render correctly in
#    an IDE pane and a web app, adapting its presentation while keeping its
#    meaning. A written record states the theme it was drawn with, as
#    provenance: `theme` is a provenance property, never an authored one.

# %% PROVENANCE_PROPS ----
# The properties that describe the *document* rather than the chart. They are
# not `setup_*()` values and carry no origin of their own: `origin` and
# `writer`, which a complete document must state, and `theme`, the resolved
# theme a record was drawn with -- so every place that has to treat them apart
# from the chart's own properties reads them from here.
PROVENANCE_PROPS <- c("origin", "writer", "theme")


# %% ChartConfig ----
#' Chart Configuration Base Class
#'
#' Abstract base for every chart config. Subclasses override `type` with a
#' constant, which is the discriminator the published schema dispatches on.
#'
#' @param type Character: Chart type. Set by each subclass, not by the user.
#' @param dat_path Optional Character: Path to the data, read at draw time. The
#'   serializable alternative to passing `data` to [draw()].
#' @param title Optional Character: Chart title. Declared here because it is the
#'   one property every chart type has; `palette` is not (four take a `colormap`
#'   instead), and axis labels and margins are cartesian-only.
#' @param origin Optional Named character \{"user", "default", "derived"\}: Where
#'   each value came from, one entry per settable property. Absent on an
#'   authored config; written by the interface that resolved it.
#' @param writer Optional Named character: Which interface wrote the config, as
#'   `name` and `version`. Absent on an authored config.
#' @param theme Optional [Theme]: The theme a chart record was drawn with, set
#'   by [read_chart_config()]. [draw()] uses it when the caller passes no
#'   theme. Absent on an authored config.
#'
#' @return `ChartConfig` object.
#'
#' @author EDG
#' @export
#'
#' @examples
#' # ChartConfig is abstract: build one of its subclasses.
#' config <- setup_ScatterConfig(x = "wt", y = "mpg")
#' S7::S7_inherits(config, ChartConfig)
ChartConfig <- new_class(
  name = "ChartConfig",
  package = "rtemis.draw",
  abstract = TRUE,
  properties = list(
    type = prop_string(
      NULL,
      nullable = TRUE,
      description = "Chart type; the schema discriminator."
    ),
    dat_path = prop_string(
      NULL,
      nullable = TRUE,
      description = paste(
        "Path to the data to plot, read at draw time. Unset means the data is",
        "supplied to draw() instead."
      )
    ),
    title = prop_string(
      NULL,
      nullable = TRUE,
      description = "Chart title. Unset draws none."
    ),
    # Provenance. Absent on an authored config, present on one an interface
    # wrote out -- and a complete `origin` map is what makes "this document is
    # complete" checkable rather than self-reported, since it needs an entry
    # per property.
    origin = prop_map(
      prop_string(enum = ORIGIN_VALUES),
      nullable = TRUE,
      description = paste(
        "Where each value came from: 'user' if the author set it, 'default'",
        "if the interface filled it in, 'derived' if it was computed from the",
        "data. Carried through a re-write, never recomputed: a value the",
        "author chose must stay honored, while a defaulted one may be",
        "re-resolved for a different display."
      )
    ),
    writer = prop_map(
      prop_string(),
      nullable = TRUE,
      description = paste(
        "Which interface wrote this document, as `name` and `version`.",
        "Absent on an authored config."
      )
    ),
    theme = prop_instance(
      Theme,
      nullable = TRUE,
      description = "The theme a chart record was drawn with."
    )
  ),
  # The published schema states both maps as closed objects, so the class holds
  # to the same shape: an origin naming a property the chart does not have, or a
  # writer with a key that is not `name` or `version`, is a mistake worth
  # catching where it is made rather than at the far end of a round trip.
  validator = function(self) {
    origin_extra <- setdiff(names(self@origin), settable_props(self))
    writer_extra <- setdiff(names(self@writer), c("name", "version"))
    c(
      color_issues(self),
      if (length(origin_extra) > 0L) {
        paste0(
          "@origin names properties this chart does not have: ",
          paste(origin_extra, collapse = ", "),
          "."
        )
      },
      if (
        !is.null(self@writer) &&
          !all(c("name", "version") %in% names(self@writer))
      ) {
        "Supply both name and version in writer, or leave writer NULL."
      },
      if (!is.null(self@writer) && length(writer_extra) > 0L) {
        paste0(
          "@writer takes `name` and `version`; got: ",
          paste(writer_extra, collapse = ", "),
          "."
        )
      }
    )
  }
) # /rtemis.draw::ChartConfig


# %% prop_chart_type ----
#' Constant chart-type discriminator
#'
#' Each subclass overrides the inherited `type` with a constant, which is its own
#' default and the only value the property admits. `chart_type_of()` reads it
#' from the declaration, and the schema emits it as `const`.
#'
#' @param type Character: The chart type.
#'
#' @return S7 property.
#'
#' @author EDG
#' @keywords internal
#' @noRd
prop_chart_type <- function(type) {
  prop_string(
    const = type,
    description = "Chart type; the schema discriminator."
  )
} # /rtemis.draw::prop_chart_type


# %% compile ----
#' Compile a chart config into a render option
#'
#' Turns a [ChartConfig] into the object [draw()] renders: a [BuildRequest]
#' for a chart whose ECharts option the `@rtemis/draw` builders build, and a
#' [SigmaOption], [MapLibreOption], or [PeleOption] for a network,
#' choropleth, or Mermaid diagram. This is where a config's column names are
#' resolved against actual data.
#'
#' @details
#' The generic does the two steps every chart needs before its own translation
#' can start, so that no method can forget one: it materializes the data (from
#' `data`, or from the config's `dat_path`) and [resolve()]s the config against
#' it. Methods therefore always receive a **resolved** config and **non-NULL**
#' data, and are pure translation.
#'
#' @param config [ChartConfig]: The chart configuration.
#' @param data Optional Data frame or named list: The data to plot. When `NULL`,
#'   the config's `dat_path` is read instead.
#' @param theme Optional [Theme], list, or `NA`: The theme the option will be
#'   drawn with, as in [draw()]. Charts that compute colors before the widget
#'   exists read them from it: sign colors a config leaves unset, and the
#'   background a color scale fades to. `NULL` uses the built-in light and dark
#'   themes.
#' @param ... Passed to methods.
#'
#' @return [BuildRequest], [SigmaOption], [MapLibreOption], or [PeleOption].
#'
#' @author EDG
#' @export
#'
#' @examples
#' config <- setup_ScatterConfig(x = "wt", y = "mpg")
#' request <- compile(config, data = mtcars)
#' request@type
#' request@config[["xlab"]]
compile <- new_generic(
  "compile",
  "config",
  function(config, data = NULL, theme = NULL, ...) {
    # Rebinding before S7_dispatch() is what makes "resolved config, real data"
    # an invariant of the generic rather than a convention each method has to
    # remember. `resolve()` is idempotent, so a builder shared with draw() may
    # resolve again without consequence.
    data <- config_data(config, data)
    config <- resolve(config, data = data)
    S7_dispatch()
  }
)


# %% config_data ----
#' Resolve a chart config's data
#'
#' A config names its columns; the values come from the caller at draw time or
#' from `dat_path`. This resolves the two into one table.
#'
#' @param config [ChartConfig]: The chart configuration.
#' @param data Optional Data frame or named list: Data supplied by the caller.
#' @param required Logical: If TRUE, having no data at all is an error. FALSE
#'   returns `NULL` instead, which is what [resolve()] wants: a config with no
#'   data can still derive labels from the column names it states.
#'
#' @return Data frame, matrix, or other object read from `dat_path`; `NULL` when
#'   there is no data and `required` is FALSE.
#'
#' @author EDG
#' @keywords internal
#' @noRd
config_data <- function(config, data = NULL, required = TRUE) {
  if (!is.null(data)) {
    return(data)
  }
  path <- config@dat_path
  if (is.null(path)) {
    if (!required) {
      return(NULL)
    }
    abort(
      "No data: pass `data` to draw(), or set `dat_path` on the config.",
      class = c("rtemis_null_input", "rtemis_input_error")
    )
  }
  read_dat(path)
} # /rtemis.draw::config_data


# %% read_dat ----
#' Read a config's data file
#'
#' Dispatches on the file extension, because a config's binding is not always a
#' table: a heatmap binds a matrix, a network an adjacency matrix, an annotated
#' protein diagram an `A3` object. CSV covers the tabular charts; RDS covers
#' every one of them, since it round-trips any R object exactly. A `.mmd` or
#' `.mermaid` file is Mermaid diagram text, read as a character vector with one
#' element per line.
#'
#' CSV is read with `check.names = FALSE`. R's default would rewrite
#' `"Bill Length"` to `"Bill.Length"`, and a config names its columns as they
#' are written -- so the default would make a config unable to find the column
#' it names.
#'
#' @param path Character: Path to the data file.
#'
#' @return The object read from `path`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
read_dat <- function(path) {
  if (!file.exists(path)) {
    abort(
      "`dat_path` does not exist: ",
      path,
      ".",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  switch(
    tolower(tools::file_ext(path)),
    csv = utils::read.csv(
      path,
      check.names = FALSE,
      stringsAsFactors = FALSE
    ),
    rds = readRDS(path),
    mmd = ,
    mermaid = readLines(path, warn = FALSE, encoding = "UTF-8"),
    abort(
      "`dat_path` must name a .csv, .rds, .mmd, or .mermaid file; got '",
      basename(path),
      "'. Use .rds for data that is not a table, such as a heatmap matrix or ",
      "a network adjacency matrix, and .mmd for Mermaid diagram text.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  )
} # /rtemis.draw::read_dat


# %% column_property ----
#' Property that names a column of the data
#'
#' Marks the declaration of a member whose value is the name of a column, or an
#' array of names. The published schema and the options of `@rtemis/draw` hold
#' the marks under `x-rtemis`, where a host reads which members to compare with
#' the names of a table before it draws.
#'
#' @param property S7 property: The declaration, a string or an array of strings.
#' @param required_to_draw Logical: Whether the chart is drawn only with a
#'   column here. A document without one is valid.
#'
#' @return `property` with its marks.
#'
#' @author EDG
#' @keywords internal
#' @noRd
column_property <- function(property, required_to_draw = FALSE) {
  prop_extend(
    property,
    "rtemis.draw",
    c(
      list(data_bound = "column_names"),
      if (required_to_draw) list(required_to_draw = TRUE)
    )
  )
} # /rtemis.draw::column_property


# %% config_column ----
#' Pull one named column out of a config's data
#'
#' Column names are the config's half of the data binding, so a name that is not
#' in the data is a config error and is reported as one, naming both the missing
#' column and what is available.
#'
#' @param data Optional Data frame or named list: The resolved data. `NULL`
#'   returns `NULL`, which is what [resolve()] wants: with no data there are no
#'   values to derive from, and that is not an error. `compile()` guarantees its
#'   methods non-NULL data, so the lookup below is never skipped where a missing
#'   column would matter.
#' @param column Optional Character: Column name; `NULL` returns `NULL`.
#' @param argument Character: The config property being resolved, for the error
#'   message.
#'
#' @return Vector, or `NULL`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
config_column <- function(data, column, argument) {
  if (is.null(column) || is.null(data)) {
    return(NULL)
  }
  if (!column %in% names(data)) {
    abort(
      "`",
      argument,
      "` names column '",
      column,
      "', which is not in the data. Available: ",
      paste(names(data), collapse = ", "),
      ".",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  vector_columns(list(as_doubles(data[[column]])))[[1L]]
} # /rtemis.draw::config_column


# %% bound_columns ----
#' The columns that members of a config name
#'
#' Stops at a name that is not in the data, with the member that holds it.
#'
#' @inheritParams config_column
#' @param config [ChartConfig]: The chart configuration.
#' @param roles Character: Names of the members, each unset or holding one or
#'   more column names.
#'
#' @return Character: The distinct names, in the order of `roles`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
bound_columns <- function(config, data, roles) {
  for (role in roles) {
    for (name in prop(config, role)) {
      config_column(data, name, role)
    }
  }
  as.character(unique(unlist(lapply(roles, prop, object = config))))
} # /rtemis.draw::bound_columns


# %% config_margins ----
#' Assemble a margins vector from a config's per-side properties
#'
#' `draw_*()` takes `margins` as one named vector because that is convenient to
#' type. A config declares four scalars instead, because that is what states
#' cleanly in a schema. This converts, dropping unset sides so the chart's own
#' auto-layout still applies to them.
#'
#' @param config [ChartConfig]: The chart configuration.
#'
#' @return Named numeric vector, or `NULL` when no side is set.
#'
#' @author EDG
#' @keywords internal
#' @noRd
config_margins <- function(config) {
  sides <- c("top", "right", "bottom", "left")
  values <- vapply(
    sides,
    function(side) {
      v <- prop(config, paste0("margin_", side))
      if (is.null(v)) NA_real_ else as.numeric(v)
    },
    numeric(1L)
  )
  if (all(is.na(values))) {
    return(NULL)
  }
  values[!is.na(values)]
} # /rtemis.draw::config_margins


# %% resolve ----
#' Resolve a partial chart config into a complete one
#'
#' The middle step of the pipeline: **partial config -> complete config ->
#' render**. Fills in every value that can be derived from the data, and stamps
#' each one `"derived"` in the config's `origin` map.
#'
#' @details
#' Resolution is its own step rather than a set of fallbacks inside the option
#' builders, and that is what makes an output config honest. A value derived
#' during rendering would have to be *reconstructed* to write it down; a value
#' derived here is part of the document that then gets rendered. Reading
#' a complete config and rendering it become the same operation.
#'
#' Three kinds of value stay unresolved:
#'
#' - **Anything describing the display surface** -- width, height, aspect ratio,
#'   container geometry. Those belong to the interface, are recomputed by each
#'   one, and are never written into a document: a height computed for an IDE
#'   pane is wrong in a large web canvas.
#' - **Anything the chart's builder names.** An unset `xlab` or `ylab` of a bar,
#'   line, scatter, time series, boxplot, histogram, or density chart stays
#'   `NULL`, and the chart draws the name of the column, or of what the axis
#'   shows, such as "Count".
#' - **Anything with nothing to derive from.** A config that names no columns
#'   gets no axis limits.
#'
#' Resolving is **idempotent** and never overwrites a value that is already
#' set, so resolving twice is the same as resolving once. [compile()] relies on
#' that: it resolves up front, and a builder it shares with [draw()] may resolve
#' again without changing the result.
#'
#' Data is optional. With none available, the values that need it stay unset,
#' and the ones that come from the config alone are still derived. That makes
#' `resolve()` total -- it has no failing input -- so a caller can always ask
#' for the most complete config obtainable from what it has.
#'
#' @param config [ChartConfig]: The chart configuration.
#' @param data Optional Data frame or named list: The data to plot. When `NULL`,
#'   the config's `dat_path` is read if it has one.
#' @param ... Passed to methods.
#'
#' @return [ChartConfig] subclass object, with every derivable value filled in.
#'
#' @author EDG
#' @export
#'
#' @examples
#' # The axis limits come from the data.
#' resolve(setup_ScatterConfig(x = "wt", y = "mpg"), data = mtcars)@xlim
resolve <- new_generic(
  "resolve",
  "config",
  function(config, data = NULL, ...) {
    # Materialized once here so that no method has to, and `required = FALSE`
    # so that having no data is a smaller resolution rather than an error.
    data <- config_data(config, data, required = FALSE)
    S7_dispatch()
  }
)


# %% config_derive ----
#' Fill in unset config properties and mark them derived
#'
#' Sets each named property only if it is currently unset, so an author's
#' choice is never overwritten, and records `"derived"` for the ones it fills.
#' Values that resolve to NULL are left alone: there was nothing to derive
#' from, which is not the same as having derived a null.
#'
#' The limits of an axis with an open end, `NA`, take the filled limits and keep
#' their origin: the author stated them.
#'
#' @param config [ChartConfig]: The chart configuration.
#' @param values Named list: Candidate values, one per property name.
#'
#' @return [ChartConfig], updated.
#'
#' @author EDG
#' @keywords internal
#' @noRd
config_derive <- function(config, values) {
  origin <- config@origin
  for (nm in names(values)) {
    given <- prop(config, nm)
    is_open <- is.numeric(given) && anyNA(given)
    if (is.null(values[[nm]]) || !(is.null(given) || is_open)) {
      next
    }
    prop(config, nm) <- values[[nm]]
    if (is_open) {
      next
    }
    # A config built by its bare constructor carries no origin map -- provenance
    # is what `setup_*()` adds -- so there is nothing to stamp.
    if (!is.null(origin) && nm %in% names(origin)) {
      origin[[nm]] <- "derived"
    }
  }
  config@origin <- origin
  config
} # /rtemis.draw::config_derive


# %% render_meta ----
#' Render hints a config's chart needs but its document does not carry
#'
#' Some charts need the browser to solve part of their geometry, because it
#' depends on the container width and nothing on this side knows that. Those
#' hints are derived from the compiled option at draw time and passed as `meta`;
#' they are never written into a document, because a box solved for an IDE pane
#' is the wrong box for a large web canvas.
#'
#' Most charts have none, so the base method returns nothing and a chart type
#' opts in by overriding.
#'
#' @param config [ChartConfig]: The chart configuration.
#' @param option The compiled render option.
#'
#' @return Named list, empty when the chart needs no hints.
#'
#' @author EDG
#' @keywords internal
#' @noRd
render_meta <- new_generic(
  "render_meta",
  "config",
  function(config, option) {
    meta <- S7_dispatch()
    # Only configurations with ECharts legends opt into this contract.
    # MapLibre and Sigma do not accept ECharts rendering hints.
    if ("legend_placement" %in% names(S7_class(config)@properties)) {
      meta <- c(
        legend_meta(
          config@legend_position,
          config@legend_placement,
          config@legend_orientation,
          config@legend_title
        ),
        meta
      )
    }
    meta
  }
)

method(render_meta, ChartConfig) <- function(config, option) {
  list()
}


# %% render_height ----
#' The widget height a config's chart takes when the caller sets none
#'
#' @param config [ChartConfig]: The chart configuration.
#' @param data Optional Data frame or named list: The resolved data.
#'
#' @return Numeric height in pixels, or `NULL` for the widget's default.
#'
#' @author EDG
#' @keywords internal
#' @noRd
render_height <- new_generic(
  "render_height",
  "config",
  function(config, data = NULL) {
    data <- config_data(config, data, required = FALSE)
    S7_dispatch()
  }
)

method(render_height, ChartConfig) <- function(config, data = NULL) {
  NULL
}


# %% draw.ChartConfig ----
# Every config renders the same way: compile to the backend option, then draw
# it. The render targets are arguments here, never properties of the config.
method(draw, ChartConfig) <- function(
  option,
  theme = NULL,
  width = NULL,
  height = NULL,
  element_id = NULL,
  filename = NULL,
  animation = NULL,
  ...,
  data = NULL
) {
  # Before any method reads a column: the bits of a 64-bit integer pass
  # `is.numeric()` as a double of another value.
  data <- vector_columns(as_doubles(data))
  # A config read from a chart record draws with the record's theme unless
  # the caller passes one.
  theme <- theme %||% option@theme
  built <- compile(option, data = data, theme = theme)
  meta <- render_meta(option, built)
  height <- height %||% render_height(option, data)
  # `meta` is the ECharts binding's channel; the Sigma and MapLibre methods have
  # no formal for it. Forwarding an empty one anyway would make draw() an error
  # on every config those backends serve -- while forwarding a *non-empty* one
  # to a backend that cannot carry it is exactly that error, rather than hints
  # silently going nowhere. So it travels only when there is something to send.
  if (length(meta) > 0L) {
    return(draw(
      built,
      theme = theme,
      width = width,
      height = height,
      element_id = element_id,
      filename = filename,
      animation = animation,
      meta = meta,
      ...
    ))
  }
  draw(
    built,
    theme = theme,
    width = width,
    height = height,
    element_id = element_id,
    filename = filename,
    animation = animation,
    ...
  )
}
