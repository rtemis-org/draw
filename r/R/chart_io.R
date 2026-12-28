# chart_io.R
# ::rtemis.draw::
# 2026- EDG rtemis.org

# Reading and writing chart configs as JSON. This is the point of the schema:
# write a config in one interface, recreate the chart in another.
#
# The model:
#
# - An **input config** is what an author writes: a subset of the properties,
#   with no `origin` and no `writer`. This is what `write_chart_config()`
#   produces by default.
# - An **output config** is what an interface writes back: every property,
#   present even where its value is null, plus an `origin` map saying where each
#   came from and a `writer` saying who produced it. This is
#   `write_chart_config(complete = TRUE)`.
#
# Both are the same kind of document and differ only in how much is filled in;
# they validate against the registry's `schema.json` and `record.json`, which is
# the name every rtemis family uses for a document whose values are all resolved
# and annotated with where each came from. Reading is `do.call(setup_*, x)`, so a
# document from any source arrives fully resolved through the same seam a
# hand-written call goes through.

# %% chart_registry ----
#' Chart type registry
#'
#' Maps each chart `type` to the class that models it and the `setup_*` that
#' builds one. Read at run time by [read_chart_config()], and at generation time
#' by `data-raw/generate_schemas.R`, so the two cannot disagree about which
#' chart types exist.
#'
#' @return Named list, one entry per chart type, each with `cls` and `setup`.
#'
#' @author EDG
#' @export
#'
#' @examples
#' names(chart_registry())
chart_registry <- function() {
  list(
    scatter3d = list(cls = Scatter3DConfig, setup = "setup_Scatter3DConfig"),
    timeseries = list(cls = TimeSeriesConfig, setup = "setup_TimeSeriesConfig"),
    survival = list(cls = SurvivalConfig, setup = "setup_SurvivalConfig"),
    calibration = list(
      cls = CalibrationConfig,
      setup = "setup_CalibrationConfig"
    ),
    roc = list(cls = ROCConfig, setup = "setup_ROCConfig"),
    pr = list(cls = PRConfig, setup = "setup_PRConfig"),
    scatter = list(cls = ScatterConfig, setup = "setup_ScatterConfig"),
    confusion = list(cls = ConfusionConfig, setup = "setup_ConfusionConfig"),
    significance = list(
      cls = SignificanceConfig,
      setup = "setup_SignificanceConfig"
    ),
    bar = list(cls = BarConfig, setup = "setup_BarConfig"),
    density = list(cls = DensityConfig, setup = "setup_DensityConfig"),
    histogram = list(cls = HistogramConfig, setup = "setup_HistogramConfig"),
    line = list(cls = LineConfig, setup = "setup_LineConfig"),
    pairs = list(cls = PairsConfig, setup = "setup_PairsConfig"),
    pie = list(cls = PieConfig, setup = "setup_PieConfig"),
    funnel = list(cls = FunnelConfig, setup = "setup_FunnelConfig"),
    radar = list(cls = RadarConfig, setup = "setup_RadarConfig"),
    treemap = list(cls = TreemapConfig, setup = "setup_TreemapConfig"),
    sunburst = list(cls = SunburstConfig, setup = "setup_SunburstConfig"),
    boxplot = list(cls = BoxplotConfig, setup = "setup_BoxplotConfig"),
    sankey = list(cls = SankeyConfig, setup = "setup_SankeyConfig"),
    gantt = list(cls = GanttConfig, setup = "setup_GanttConfig"),
    network = list(cls = NetworkConfig, setup = "setup_NetworkConfig"),
    choropleth = list(cls = ChoroplethConfig, setup = "setup_ChoroplethConfig"),
    mermaid = list(cls = MermaidConfig, setup = "setup_MermaidConfig"),
    heatmap = list(cls = HeatmapConfig, setup = "setup_HeatmapConfig"),
    spectrogram = list(
      cls = SpectrogramConfig,
      setup = "setup_SpectrogramConfig"
    ),
    a3 = list(cls = A3Config, setup = "setup_A3Config")
  )
} # /rtemis.draw::chart_registry


# %% chart_origin ----
#' Record where each of a setup function's values came from
#'
#' Called by every `setup_*`: the arguments the caller named are `"user"`, the
#' rest are `"default"`. Values a run computes from the data are marked
#' `"derived"` later, when they are resolved.
#'
#' @details
#' The distinction is what lets a document survive moving between interfaces
#' with its intent intact. A margin the author set must be honored anywhere; a
#' margin an IDE pane defaulted may be re-resolved for a large web canvas.
#' Without origins a resolved document cannot tell the two apart, and every
#' default hardens into a choice the moment it is written.
#'
#' @param call Call: The `setup_*` call, from `match.call()`.
#' @param names Character: Every property the config declares an origin for.
#' @param also Optional Character: Properties that the call sets through another
#'   argument.
#'
#' @return Named character vector, one entry per element of `names`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
chart_origin <- function(call, names, also = NULL) {
  supplied <- setdiff(names(as.list(call))[-1L], "")
  supplied <- c(supplied, also, RENAMED_MEMBERS[supplied])
  stats::setNames(
    ifelse(names %in% supplied, "user", "default"),
    names
  )
} # /rtemis.draw::chart_origin


# %% chart_writer ----
#' Identify this package as the writer of a config
#'
#' Stamped onto every complete document by [write_chart_config()], overwriting
#' any writer already there: the interface that wrote *this* file is the one
#' that produced it, whoever produced the one it was read from.
#'
#' @return Named character vector: `name` and `version`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
chart_writer <- function() {
  c(
    name = "rtemis.draw",
    version = as.character(utils::packageVersion("rtemis.draw"))
  )
} # /rtemis.draw::chart_writer


# %% settable_props ----
#' The properties a config's author and interface set
#'
#' Everything except the discriminator, which is a class constant, and the two
#' provenance maps, which describe the document rather than the chart.
#'
#' @param config [ChartConfig]: The chart configuration.
#'
#' @return Character: Property names.
#'
#' @author EDG
#' @keywords internal
#' @noRd
settable_props <- function(config) {
  setdiff(
    names(S7::S7_class(config)@properties),
    c("type", PROVENANCE_PROPS)
  )
} # /rtemis.draw::settable_props


# %% as_output_config ----
#' Turn a config into the output config a complete document records
#'
#' Stamps this package as the writer and checks that the config can honestly
#' claim to be complete.
#'
#' The check is on `origin`: a complete document has to say where every one of
#' its values came from, and only `setup_*()` builds a map that covers every
#' property. A config from a bare constructor has none, and one from another
#' writer may cover fewer properties than the class declares; in both cases
#' writing it as complete would assert a provenance nobody established.
#'
#' @param config [ChartConfig]: The chart configuration.
#'
#' @return [ChartConfig], with `writer` set.
#'
#' @author EDG
#' @keywords internal
#' @noRd
as_output_config <- function(config) {
  absent <- setdiff(settable_props(config), names(config@origin))
  if (length(absent) > 0L) {
    abort(
      "A complete config needs an `origin` entry for every property; ",
      length(absent),
      " are missing: ",
      paste(absent, collapse = ", "),
      ". Build the config with setup_",
      S7::S7_class(config)@name,
      "(), which records one per property.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  config@writer <- chart_writer()
  config
} # /rtemis.draw::as_output_config


# %% chart_config_to_list ----
#' Convert a chart config to a plain list
#'
#' @details
#' Two forms, matching the two the schema publishes:
#'
#' - `complete = FALSE` (default) drops unset properties, so an authored config
#'   stays as small as it was authored. `type` is always kept: it carries the
#'   document's shape and is the one key the schema requires.
#' - `complete = TRUE` keeps every property, unset ones included, so they
#'   serialize as explicit nulls -- and stamps the `writer`. A consumer of such
#'   a document can read every key directly instead of reproducing this
#'   package's defaults. Requires a full `origin` map; see [write_chart_config()].
#'
#' @param config [ChartConfig]: The chart configuration.
#' @param complete Logical: If TRUE, emit the output-config form: every
#'   property, plus provenance.
#'
#' @return Named list, ready for [rtemis.core::to_JSON()].
#'
#' @author EDG
#' @export
#'
#' @examples
#' chart_config_to_list(setup_ScatterConfig(x = "wt", y = "mpg"))
chart_config_to_list <- function(config, complete = FALSE) {
  if (!S7_inherits(config, ChartConfig)) {
    abort(
      "`config` must be a ChartConfig.",
      class = c("rtemis_type_error", "rtemis_input_error")
    )
  }
  check_logical_scalar(complete)
  if (complete) {
    config <- as_output_config(config)
  }
  values <- S7::props(web_colors(config))
  # A record states the resolved theme it was drawn with: the config's, else the
  # automatic one (`theme_record()`). An input config states none.
  values[["theme"]] <- if (complete) theme_record(config@theme) else NULL
  if (!complete) {
    values <- values[!vapply(values, is.null, logical(1L))]
  }
  # Each value takes the JSON form of its declaration: a map is an object, and an
  # array stays an array at length 1. `lapply()` keeps an unset property as a
  # `NULL` element, which is written as an explicit null. `theme_record()` has
  # already encoded the theme.
  properties <- S7::S7_class(config)@properties
  shaped <- setdiff(names(values), "theme")
  values[shaped] <- lapply(shaped, function(nm) {
    prop_encode(properties[[nm]], values[[nm]])
  })
  values
} # /rtemis.draw::chart_config_to_list


# %% write_chart_config ----
#' Write a chart config to a JSON file
#'
#' @details
#' `complete = FALSE` (default) writes an **input config**: only the properties
#' that are set. It validates against the chart's `schema.json`.
#'
#' `complete = TRUE` writes an **output config**: every property, unset ones as
#' explicit nulls, with this package stamped as the `writer`. It validates
#' against `record.json`, and is what an interface hands to another interface
#' -- nothing is left for the reader to infer. Resolve the config first, so that
#' the values the data determines are written as the derived facts they are:
#'
#' ```r
#' write_chart_config(resolve(config, data), path, complete = TRUE)
#' ```
#'
#' @param config [ChartConfig]: The chart configuration.
#' @param path Character: Destination file.
#' @param complete Logical: If TRUE, write the output-config form.
#'
#' @return `path`, invisibly.
#'
#' @author EDG
#' @export
#'
#' @examples
#' path <- tempfile(fileext = ".json")
#' write_chart_config(setup_ScatterConfig(x = "wt", y = "mpg"), path)
#'
#' # An output config: resolved against the data, then written in full.
#' cfg <- resolve(setup_ScatterConfig(x = "wt", y = "mpg"), data = mtcars)
#' write_chart_config(cfg, path, complete = TRUE)
#' unlink(path)
write_chart_config <- function(config, path, complete = FALSE) {
  check_character_scalar(path)
  # `to_JSON()` writes each double in the shortest form that reads back
  # identical, so a document draws the chart that was written.
  writeLines(
    to_JSON(chart_config_to_list(config, complete = complete), pretty = TRUE),
    path
  )
  invisible(path)
} # /rtemis.draw::write_chart_config


# %% read_chart_config ----
#' Read a chart config from JSON
#'
#' Reconstructs through the chart's `setup_*` function rather than its
#' constructor, so a document from any source -- another interface, a hand-written
#' file, a language model -- arrives resolved through the same seam a direct call
#' goes through.
#'
#' @details
#' Each value is read by its property's declaration, so a value whose JSON type
#' differs from the published schema's is an error: an integer property takes a
#' whole number, and a property the chart does not have is refused. One value
#' for an array property, such as `"y": "mpg"`, is read as an array of it.
#'
#' @param x Character: Path to a JSON file, or a JSON string.
#'
#' @return [ChartConfig] subclass object.
#'
#' @author EDG
#' @export
#'
#' @examples
#' path <- tempfile(fileext = ".json")
#' write_chart_config(setup_ScatterConfig(x = "wt", y = "mpg", fit = "glm"), path)
#' read_chart_config(path)@fit
#' unlink(path)
read_chart_config <- function(x) {
  check_character_scalar(x)
  parsed <- jsonlite::fromJSON(x, simplifyVector = FALSE)
  if (!is.list(parsed) || is.null(parsed[["type"]])) {
    abort(
      "Not a chart config: no `type` key. Every chart document names its ",
      "type, which is what selects the schema that applies.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  type <- parsed[["type"]]
  registry <- chart_registry()
  entry <- registry[[type]]
  if (is.null(entry)) {
    abort(
      "Unknown chart type '",
      type,
      "'. Known types: ",
      paste(names(registry), collapse = ", "),
      ".",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  setup <- get(entry[["setup"]], envir = asNamespace("rtemis.draw"))
  # `type` is a constant on the class, and `origin` / `writer` are provenance a
  # reader restores rather than re-resolves, so none is a setup_* argument.
  args <- parsed[setdiff(names(parsed), c("type", PROVENANCE_PROPS))]
  config <- do.call(setup, decode_members(entry[["cls"]], args))
  provenance <- decode_members(
    entry[["cls"]],
    parsed[intersect(names(parsed), c("origin", "writer"))]
  )
  for (nm in names(drop_nulls(provenance))) {
    prop(config, nm) <- provenance[[nm]]
  }
  # The theme a record was drawn with, which draw() uses unless the caller
  # passes one. A light theme with no token the author set is the automatic
  # light/dark theme, recorded as light, and stays automatic.
  recorded <- parsed[["theme"]]
  if (!is.null(recorded)) {
    origins <- unlist(recorded[["origin"]])
    automatic <- identical(recorded[["scheme"]], "light") &&
      !any(origins == "user")
    if (!automatic) {
      config@theme <- theme_from_list(recorded)
    }
  }
  config
} # /rtemis.draw::read_chart_config


# %% decode_members ----
#' Read the members of a parsed document by a class's declarations
#'
#' A scalar given for an array property is read as an array of one element, the
#' form of documents written while the property held one value, such as the `y`
#' of a [ScatterConfig].
#'
#' A map of undeclared values, such as `fit_params`, holds R arguments, so its
#' arrays of scalars are read as vectors.
#'
#' @param cls S7 class: The class the document serializes.
#' @param x Named list: Members parsed by
#'   `jsonlite::fromJSON(simplifyVector = FALSE)`.
#'
#' @return Named list of R values, `NULL` for a null member.
#'
#' @author EDG
#' @keywords internal
#' @noRd
decode_members <- function(cls, x) {
  properties <- cls@properties
  unknown <- setdiff(names(x), names(properties))
  if (length(unknown) > 0L) {
    abort(
      cls@name,
      " has no property ",
      paste0("`", unknown, "`", collapse = ", "),
      ".",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  lapply(stats::setNames(nm = names(x)), function(nm) {
    parsed <- x[[nm]]
    if (
      identical(
        prop_declaration(properties[[nm]])[["factory"]],
        "prop_array"
      ) &&
        is.atomic(parsed) &&
        length(parsed) == 1L
    ) {
      parsed <- list(parsed)
    }
    value <- tryCatch(
      prop_decode(properties[[nm]], parsed),
      rtemis_input_error = function(e) {
        abort(
          "Cannot read `",
          nm,
          "` of ",
          cls@name,
          ": ",
          conditionMessage(e),
          class = c("rtemis_value_error", "rtemis_input_error")
        )
      }
    )
    if (is.list(value)) {
      value <- jsonlite::fromJSON(to_JSON(value), simplifyVector = TRUE)
    }
    value
  })
} # /rtemis.draw::decode_members


# %% theme_from_list ----
#' Rebuild a Theme from a parsed theme document or record
#'
#' @param x Named list: A parsed `theme/v1` document.
#' @return `Theme` object, with the document's origin and writer.
#' @keywords internal
#' @noRd
theme_from_list <- function(x) {
  members <- drop_nulls(x[intersect(names(x), names(Theme@properties))])
  # An unset `a3` member takes the default of `A3Theme()`.
  if (!is.null(members[["a3"]])) {
    members[["a3"]] <- drop_nulls(members[["a3"]])
  }
  members <- decode_members(Theme, members)
  theme <- do.call(Theme, members[intersect(names(members), THEME_TOKENS)])
  for (nm in intersect(names(members), c("origin", "writer"))) {
    prop(theme, nm) <- members[[nm]]
  }
  theme
} # /rtemis.draw::theme_from_list
