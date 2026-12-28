# export.R
# Offline export of draw widgets to static image files.
#
# Currently supports SVG via a small Node.js SSR script that loads the
# same bundled echarts.min.js used by the htmlwidget and calls
# `chart.renderToSVGString()`. PNG / PDF / WEBP formats are planned
# via a chromote fallback.

# Oldest Node.js release the bundled SVG renderers run on; matches
# SystemRequirements in DESCRIPTION.
NODE_MIN_VERSION <- "18"


# %% save_drawing ----
#' Save a Draw Widget to a File
#'
#' Exports a widget created by [draw()] (or any of the `draw_*`
#' functions) to a static file. Supports `.svg` for ECharts, Sigma networks,
#' MapLibre maps, and Pele diagrams via Node.js server-side rendering, including
#' complete [draw_panels()] figures. Requires
#' a Node.js (>= 18) `node` binary on `PATH`.
#'
#' Zoom controls (sliders and inside zoom) and toolbox buttons are omitted, and
#' the band reserved for a zoom slider returns to the plot; the export shows the
#' full data range. Callbacks under tooltips and axis pointers are omitted.
#' Other JavaScript callbacks are rejected because discarding them
#' could change visible content. Built-in Gantt, dendrogram, and boxplot point renderers are
#' shared with the browser widget and use JSON parameters. Networks share their
#' deterministic layout and styles with the interactive widget. Maps share
#' geometry, location joins, and color scales and use a Mercator projection.
#' Exports show the initial configured view; browser camera changes and hover
#' states are not stored in the R widget. SVG text remains editable. Network
#' labels are fitted to the page and suppressed when they overlap. Diagrams
#' export at their natural size, so `width` and `height` do not apply to them;
#' their colors are written as literal values. Diagram labels are measured in
#' the first installed font of the theme's font stack, read with the
#' 'systemfonts' package, and the file names that font followed by Helvetica.
#' When the stack reaches a generic family such as `system-ui` first, or
#' 'systemfonts' is not installed, labels are measured and written in Helvetica
#' or a font with the same metrics.
#'
#' @param widget htmlwidget: A widget returned by [draw()] or a `draw_*` function.
#' @param filename Character scalar: Nonempty output path with an extension.
#' @param width Optional Numeric scalar `(0, Inf)`: Finite image width in pixels.
#'   Unset uses the widget's numeric width, then the export size declared by
#'   charts that follow their container, then 800.
#' @param height Optional Numeric scalar `(0, Inf)`: Finite image height in pixels.
#'   Unset uses the widget's numeric height, then the export size declared by
#'   charts that follow their container, then 600.
#' @return The `filename`, invisibly.
#' @export
#'
#' @examples
#' chart <- draw_bar(x = c("A", "B", "C"), y = c(3, 7, 2))
#' path <- file.path(tempdir(), "chart.svg")
#' # SVG export shells out to Node.js; report instead of failing without it.
#' tryCatch(
#'   save_drawing(chart, path),
#'   rtemis_export_error = function(e) message(conditionMessage(e))
#' )
#' unlink(path)
save_drawing <- function(widget, filename, width = NULL, height = NULL) {
  height_given <- !is.null(height)
  if (!inherits(widget, "htmlwidget")) {
    abort(
      "`widget` must be an htmlwidget returned by draw().",
      class = c("rtemis_type_error", "rtemis_input_error")
    )
  }
  # Retain numeric widget dimensions for complete panel compositions. Relative
  # CSS dimensions have no standalone pixel size, so they use the widget's
  # declared export size, then the fallback.
  export_size <- widget[["x"]][["exportSize"]]
  width <- width %||%
    if (is.numeric(widget[["width"]])) {
      widget[["width"]]
    } else {
      export_size[["width"]] %||% 800
    }
  height <- height %||%
    if (is.numeric(widget[["height"]])) {
      widget[["height"]]
    } else {
      export_size[["height"]] %||% 600
    }
  if (
    !is.character(filename) ||
      length(filename) != 1L ||
      is.na(filename) ||
      !nzchar(filename)
  ) {
    abort(
      "Supply one nonempty `filename` with an extension.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  for (name in c("width", "height")) {
    value <- if (name == "width") width else height
    if (
      !is.numeric(value) ||
        is.complex(value) ||
        length(value) != 1L ||
        !is.finite(value) ||
        value <= 0
    ) {
      abort(
        "Supply a finite positive numeric scalar for `",
        name,
        "`.",
        class = c("rtemis_value_error", "rtemis_input_error")
      )
    }
  }

  ext <- tolower(tools::file_ext(filename))
  if (!nzchar(ext)) {
    abort(
      "`filename` must include a file extension (e.g. .svg).",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  if (ext != "svg") {
    abort(
      "save_drawing() currently only supports .svg (got .",
      ext,
      "). ",
      "PNG/PDF/WEBP support is planned.",
      class = c("rtemis_export_error", "rtemis_input_error")
    )
  }

  if (
    !inherits(
      widget,
      c(
        "rtemis-draw",
        "rtemis-panels",
        "rtemis-graph",
        "rtemis-map",
        "rtemis-diagram"
      )
    )
  ) {
    abort(
      "SVG export supports rtemis.draw ECharts, network, map, and diagram ",
      "widgets only.",
      class = c("rtemis_export_error", "rtemis_input_error")
    )
  }
  payload <- widget[["x"]]
  if (inherits(widget, c("rtemis-graph", "rtemis-map", "rtemis-diagram"))) {
    backend <- if (inherits(widget, "rtemis-graph")) {
      "graph"
    } else if (inherits(widget, "rtemis-map")) {
      "map"
    } else {
      "diagram"
    }
    theme <- strip_js(payload[["theme"]], path = "theme")
    scene <- strip_js(payload, path = "scene")
    if (backend == "diagram") {
      scene[["fontMetrics"]] <- font_metrics(
        font_stack(theme[["font_family"]]),
        scene[["source"]]
      )
    }
    save_svg_ssr(
      NULL,
      theme,
      filename,
      width,
      height,
      backend = backend,
      scene = scene
    )
    return(invisible(filename))
  }
  if (inherits(widget, "rtemis-panels")) {
    panels <- lapply(seq_along(payload[["panels"]]), function(i) {
      panel <- strip_js(
        payload[["panels"]][[i]],
        path = paste0("panels[", i, "]")
      )
      panel[["option"]] <- static_controls(panel[["option"]])
      panel
    })
    save_svg_ssr(
      NULL,
      NULL,
      filename,
      width,
      height,
      panels = panels,
      layout = payload[["layout"]]
    )
    return(invisible(filename))
  }
  # A build request reaches Node unbuilt; render_svg.js builds it with the
  # bundled @rtemis/draw. An A3 height the caller left unset is the builder's.
  if (!is.null(payload[["build"]])) {
    option <- NULL
    if (!is.null(payload[["a3"]])) {
      payload[["a3"]][["exportAutoHeight"]] <- !height_given &&
        isTRUE(payload[["a3"]][["autoHeight"]])
    }
  } else {
    option <- static_controls(strip_js(payload[["option"]], path = "option"))
    option <- static_aspect(option, payload[["aspect"]], width, height)
  }
  # Automatic themes resolve to light for offline export. An explicit theme
  # remains the export theme; static output does not query OS preferences.
  theme <- strip_js(payload[["theme"]], path = "theme")
  save_svg_ssr(
    option,
    theme,
    filename,
    width,
    height,
    aspect = payload[["aspect"]],
    legend_position = payload[["legendPosition"]],
    legend_placement = payload[["legendPlacement"]],
    legend_orientation = payload[["legendOrientation"]],
    confusion = payload[["confusion"]],
    meta = payload[intersect(
      names(payload),
      c(
        "a3",
        "build",
        "squareCells",
        "nRows",
        "nCols",
        "leftPx",
        "rightPx",
        "topPx",
        "botPx",
        "legendTarget",
        "legendTitle",
        "legendTitleAbove",
        "legendReserveRight"
      )
    )]
  )

  invisible(filename)
}

#' Character widths of a theme font for server-side text measurement
#'
#' Pele measures text with a canvas in the browser. In Node.js it has no canvas
#' and uses a table of Helvetica widths, so SVG export supplies the widths of
#' the theme font instead. The measured font is the first family of the stack
#' that is installed, found with `systemfonts::system_fonts()`. The table holds
#' printable ASCII, the ellipsis, and every character of `text`, in four faces:
#' regular, bold, italic, and bold italic. A face the family lacks takes the
#' widths of its regular face.
#'
#' @param font_family Optional Character scalar: CSS font stack of the theme.
#' @param text Optional Character: Text whose characters the table covers.
#' @param fonts Optional data frame: Installed fonts, with the columns of
#'   `systemfonts::system_fonts()`. `NULL` reads them with 'systemfonts'.
#' @return List with `family` (Character scalar: the measured family), `chars`
#'   (Character scalar: the covered characters), and `widths` (list of four
#'   numeric vectors in em/1000, one per face, aligned with `chars`), or `NULL`
#'   when the stack reaches a generic family before an installed one, or when
#'   'systemfonts' is not installed.
#' @keywords internal
#' @noRd
font_metrics <- function(font_family, text = NULL, fonts = NULL) {
  if (is.null(font_family)) {
    return(NULL)
  }
  if (is.null(fonts)) {
    if (!requireNamespace("systemfonts", quietly = TRUE)) {
      return(NULL)
    }
    fonts <- systemfonts::system_fonts()
  }
  for (family in font_stack_entries(font_family)) {
    if (tolower(family) %in% GENERIC_FONT_FAMILIES) {
      return(NULL)
    }
    faces <- fonts[
      tolower(fonts[["family"]]) == tolower(family),
      ,
      drop = FALSE
    ]
    if (nrow(faces) > 0L) {
      break
    }
  }
  if (nrow(faces) == 0L) {
    return(NULL)
  }
  chars <- c(
    intToUtf8(32:126, multiple = TRUE),
    "\u2026",
    unlist(strsplit(paste(text, collapse = "\n"), "", fixed = TRUE))
  )
  chars <- unique(chars[first_code_point(chars) >= 32L])
  face <- function(weight, italic) {
    hit <- faces[
      faces[["weight"]] == weight & faces[["italic"]] == italic,
      ,
      drop = FALSE
    ]
    # Static faces first: the widths of a variable font are those of its
    # default instance, whatever weight its row names.
    hit <- hit[order(hit[["variable"]] %||% logical(nrow(hit))), , drop = FALSE]
    if (nrow(hit) == 0L) {
      return(if (weight == "normal" && !italic) faces[1L, ] else NULL)
    }
    hit[1L, ]
  }
  regular <- face("normal", FALSE)
  widths <- lapply(
    list(
      c("normal", FALSE),
      c("bold", FALSE),
      c("normal", TRUE),
      c("bold", TRUE)
    ),
    function(spec) {
      row <- face(spec[[1L]], as.logical(spec[[2L]])) %||% regular
      as.numeric(systemfonts::string_width(
        chars,
        path = row[["path"]],
        index = row[["index"]],
        size = 1000
      ))
    }
  )
  list(family = family, chars = paste(chars, collapse = ""), widths = widths)
}

#' First code point of each string
#'
#' @param x Character: Strings of one character each.
#' @return Integer: The code point of each string's first character.
#' @keywords internal
#' @noRd
first_code_point <- function(x) {
  vapply(x, function(ch) utf8ToInt(ch)[[1L]], integer(1), USE.NAMES = FALSE)
}

#' Fit a fixed-aspect plotting grid into a static image
#'
#' Reserves a centered outer box within both requested canvas dimensions.
#' ECharts first measures axis labels within this box; the shared JavaScript
#' layout then enforces the exact ratio on the remaining plotting area.
#' @param x List: Compiled ECharts option.
#' @param aspect Optional List: Ratio and pixel margins from render_meta().
#' @param width,height Numeric: Validated canvas dimensions.
#' @return List containing the resolved plotting-grid dimensions.
#' @keywords internal
#' @noRd
static_aspect <- new_generic("static_aspect", "x")
method(static_aspect, class_list) <- function(x, aspect, width, height) {
  if (is.null(aspect)) {
    return(x)
  }
  grid <- x[["grid"]]
  if (is.null(grid) || is.null(names(grid))) {
    abort(
      "Fixed-aspect SVG export requires one named plotting grid.",
      class = c("rtemis_export_error", "rtemis_input_error")
    )
  }
  fields <- c("ratio", "leftPx", "rightPx", "topPx", "botPx")
  if (
    !all(vapply(
      aspect[fields],
      function(v) {
        is.numeric(v) &&
          length(v) == 1L &&
          is.finite(v)
      },
      logical(1)
    )) ||
      aspect[["ratio"]] <= 0 ||
      any(unlist(aspect[fields[-1L]]) < 0)
  ) {
    abort(
      "Supply a positive aspect ratio and finite nonnegative pixel margins.",
      class = c("rtemis_export_error", "rtemis_input_error")
    )
  }
  available <- min(
    width - aspect[["leftPx"]] - aspect[["rightPx"]],
    (height - aspect[["topPx"]] - aspect[["botPx"]]) / aspect[["ratio"]]
  )
  preferred <- aspect[["widthPx"]] %||% available
  if (
    !is.numeric(preferred) ||
      length(preferred) != 1L ||
      !is.finite(preferred) ||
      preferred <= 0 ||
      available <= 0
  ) {
    abort(
      "Increase the SVG dimensions to leave room for the plotting grid and margins.",
      class = c("rtemis_export_error", "rtemis_input_error")
    )
  }
  grid[["width"]] <- min(preferred, available)
  grid[["height"]] <- grid[["width"]] * aspect[["ratio"]]
  grid[["left"]] <- aspect[["leftPx"]] +
    (width - aspect[["leftPx"]] - aspect[["rightPx"]] - grid[["width"]]) / 2
  grid[["top"]] <- aspect[["topPx"]] +
    (height - aspect[["topPx"]] - aspect[["botPx"]] - grid[["height"]]) / 2
  # Preserve native label containment until it has been measured.
  # Disabling it here clips axis names and lets tick labels overlap the legend.
  x[["grid"]] <- grid
  x
}

#' Prepare an option subtree for static rendering
#'
#' Remove interaction-only callbacks; reject callbacks affecting static content.
#' Preserve positional NULLs in data arrays, including missing heatmap cells.
#'
#' @param x Any: Value in a compiled ECharts option or theme.
#' @param path Character scalar: Diagnostic location in the payload.
#' @param interactive Logical scalar: Whether this subtree only affects interaction.
#' @return The subtree without interaction callbacks.
#' @keywords internal
#' @noRd
strip_js <- new_generic("strip_js", "x")

method(strip_js, class_any) <- function(
  x,
  path = "option",
  interactive = FALSE
) {
  if (inherits(x, "JS_EVAL")) {
    if (interactive) {
      return(NULL)
    }
    abort(
      "SVG export cannot preserve the JavaScript callback at `",
      path,
      "`. Use materialized values or a built-in named renderer.",
      class = c("rtemis_export_error", "rtemis_input_error")
    )
  }
  if (is.list(x)) {
    keys <- names(x)
    for (i in seq_along(x)) {
      key <- if (is.null(keys)) paste0("[", i, "]") else keys[[i]]
      # Single-bracket assignment retains NULL slots in arrays. Dropping a
      # missing coordinate would shift the remaining dimensions of a datum.
      x[i] <- list(strip_js(
        x[[i]],
        path = paste0(path, if (is.null(keys)) "" else ".", key),
        interactive = interactive ||
          key %in% c("tooltip", "axisPointer", "toolbox")
      ))
    }
    if (!is.null(keys)) {
      x <- x[!vapply(x, is.null, logical(1))]
    }
  }
  x
}

#' Render a static ECharts SVG using Node.js
#'
#' Render to a temporary file before replacing the caller's destination.
#'
#' @param option List: Prepared ECharts option.
#' @param theme Optional List: Prepared ECharts theme.
#' @param filename Character scalar: Destination path.
#' @param width,height Numeric scalars: Finite positive image dimensions.
#' @param panels,layout Optional List: Child payloads and resolved panel layout.
#' @param aspect Optional List: Fixed-ratio render metadata for a single chart.
#' @param legend_position Optional Character: Legend edge or corner.
#' @param legend_placement Optional Character: Outside or inside placement.
#' @param legend_orientation Optional Character: Entries in rows or in a column.
#' @param confusion Optional List: Theme and square-cell constraints for confusion plots.
#' @param meta Optional List: Declarative heatmap geometry and palette hints shared
#'   with the browser renderer.
#' @param backend Optional Character: Non-ECharts backend identifier.
#' @param scene Optional List: Portable network or map widget payload.
#' @return Logical, invisibly, indicating successful file copy.
#' @keywords internal
#' @noRd
save_svg_ssr <- function(
  option,
  theme,
  filename,
  width,
  height,
  panels = NULL,
  layout = NULL,
  aspect = NULL,
  legend_position = NULL,
  legend_placement = NULL,
  legend_orientation = NULL,
  confusion = NULL,
  meta = NULL,
  backend = NULL,
  scene = NULL
) {
  node <- find_node()

  script <- system.file("node", "render_svg.js", package = "rtemis.draw")
  if (!nzchar(script)) {
    abort(
      "Could not locate render_svg.js in the installed package. ",
      "Reinstall rtemis.draw.",
      class = "rtemis_export_error"
    )
  }

  payload <- c(
    meta,
    list(
      option = option,
      backend = backend,
      scene = scene,
      panels = panels,
      layout = layout,
      aspect = aspect,
      legendPosition = legend_position,
      legendPlacement = legend_placement,
      legendOrientation = legend_orientation,
      confusion = confusion,
      theme = theme,
      width = width,
      height = height,
      creator = paste0(
        "rtemis.draw ",
        utils::packageVersion("rtemis.draw")
      )
    )
  )
  json <- jsonlite::toJSON(
    payload,
    auto_unbox = TRUE,
    null = "null",
    na = "null",
    digits = JSON_DIGITS,
    force = TRUE,
    # A graph's tables are JSON text already; see graph_json().
    json_verbatim = TRUE
  )

  tmp_in <- tempfile(fileext = ".json")
  on.exit(unlink(tmp_in), add = TRUE)
  writeLines(json, tmp_in)

  err_file <- tempfile(fileext = ".err")
  on.exit(unlink(err_file), add = TRUE)

  # Render into a temp file and move it into place only once node has exited
  # cleanly: a failed export must not leave an empty or truncated file behind
  # at the caller's path.
  tmp_out <- tempfile(fileext = ".svg")
  on.exit(unlink(tmp_out), add = TRUE)

  status <- system2(
    node,
    args = shQuote(script),
    stdin = tmp_in,
    stdout = tmp_out,
    stderr = err_file
  )

  if (!identical(status, 0L)) {
    err <- tryCatch(readLines(err_file, warn = FALSE), error = function(e) {
      character()
    })
    abort(
      "SVG export failed (node exit status ",
      status,
      ").",
      if (length(err)) paste0("\n", paste(err, collapse = "\n")) else "",
      class = "rtemis_export_error"
    )
  }

  # file.copy rather than file.rename: the temp directory and the destination
  # may sit on different filesystems, where a rename fails.
  if (!file.copy(tmp_out, filename, overwrite = TRUE)) {
    abort(
      "Could not write the SVG to '",
      filename,
      "'. Check the output directory.",
      class = "rtemis_export_error"
    )
  }
  invisible(TRUE)
}


# %% find_node ----
#' Locate a Node.js binary that can run the SVG renderer
#'
#' The bundled renderers use `node:` module specifiers and other syntax that
#' older releases reject, so an old `node` on `PATH` fails with a clear
#' message here instead of a stack trace from inside the renderer.
#'
#' @param node Character scalar: Path to the `node` binary, or `""` when none
#'   was found.
#' @param version Optional `numeric_version`: Version of `node`; `NA` when it
#'   could not be read.
#' @param purpose Character: What needs Node.js, for the error message.
#' @return Character scalar: Path to a `node` binary of at least
#'   `NODE_MIN_VERSION`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
find_node <- function(
  node = Sys.which("node"),
  version = node_version(node),
  purpose = "SVG export"
) {
  if (!nzchar(node)) {
    abort(
      purpose,
      " requires Node.js (>= ",
      NODE_MIN_VERSION,
      "). Install it from https://nodejs.org ",
      "or via your package manager (e.g. `brew install node`).",
      class = "rtemis_export_error"
    )
  }
  if (is.na(version) || version < NODE_MIN_VERSION) {
    abort(
      purpose,
      " requires Node.js (>= ",
      NODE_MIN_VERSION,
      "), but '",
      node,
      "' reports ",
      if (is.na(version)) {
        "no readable version"
      } else {
        paste0("version ", version)
      },
      ". Upgrade Node.js from https://nodejs.org or via your package manager.",
      class = "rtemis_export_error"
    )
  }
  unname(node)
} # /rtemis.draw::find_node


# %% node_version ----
#' Read the version of a Node.js binary
#'
#' @param node Character scalar: Path to a `node` binary.
#' @return `numeric_version` scalar, `NA` when `node --version` fails or prints
#'   something other than a version.
#'
#' @author EDG
#' @keywords internal
#' @noRd
node_version <- function(node) {
  out <- tryCatch(
    suppressWarnings(system2(node, "--version", stdout = TRUE, stderr = FALSE)),
    error = function(e) character()
  )
  # `node --version` prints e.g. "v24.1.0".
  numeric_version(sub("^v", "", trimws(out[1L])), strict = FALSE)
} # /rtemis.draw::node_version


# %% echarts_option ----
#' ECharts Option of a Drawing
#'
#' The option a drawing renders. A chart whose option `@rtemis/draw` builds
#' carries a build request, which this builds in Node.js with the bundled
#' builders, as the widget does; any other drawing carries its option, which
#' is returned as it is. Use it to inspect or test what a drawing draws.
#'
#' @param x htmlwidget, [BuildRequest], or list: A drawing, a build request,
#'   or a widget payload (one entry of a panel drawing's `panels`).
#' @param dark Logical: Build in the dark color scheme.
#' @param simplify Logical: Read JSON arrays as vectors where their elements
#'   share a type; `FALSE` keeps every array a list, as an option built in R
#'   holds it.
#'
#' @return Named list: The ECharts option. Formatter functions, which JSON
#'   cannot hold, are absent.
#'
#' @author EDG
#' @export
#'
#' @examples
#' # An option built in R is returned as it is
#' option <- EChartsOption(series = list(PieSeries(data = list(
#'   list(name = "A", value = 3), list(name = "B", value = 7)
#' ))))
#' names(echarts_option(draw(option)))
#'
#' # A chart that `@rtemis/draw` builds needs 'Node.js'
#' \dontrun{
#' option <- echarts_option(draw_bar(c("A", "B"), c(3, 7)))
#' option$xAxis$data
#' }
echarts_option <- function(x, dark = FALSE, simplify = TRUE) {
  check_logical_scalar(dark)
  check_logical_scalar(simplify)
  payload <- if (S7::S7_inherits(x, BuildRequest)) {
    list(build = build_payload(x))
  } else if (inherits(x, "htmlwidget")) {
    x[["x"]]
  } else if (is.list(x)) {
    x
  } else {
    abort(
      "Supply a drawing, a BuildRequest, or a widget payload.",
      class = c("rtemis_type_error", "rtemis_input_error")
    )
  }
  if (is.null(payload[["build"]])) {
    return(payload[["option"]])
  }
  node_build(payload[["build"]], dark = dark, simplify = simplify)
} # /rtemis.draw::echarts_option


# %% node_build ----
#' Build a request in Node.js
#'
#' @param build Named list: A build request payload (`build_payload()`).
#' @param dark Logical: Build in the dark color scheme.
#' @param simplify Logical: As in [echarts_option()].
#' @param what Character \{"option", "aspect", "hints"\}: The option, the
#'   fixed-aspect box hint the widget derives from it.
#'
#' @return Named list, or `NULL` for an absent aspect hint.
#'
#' @author EDG
#' @keywords internal
#' @noRd
node_build <- function(build, dark = FALSE, simplify = TRUE, what = "option") {
  node <- find_node(purpose = "Building an ECharts option")
  input <- tempfile(fileext = ".json")
  on.exit(unlink(input), add = TRUE)
  jsonlite::write_json(
    list(build = build, dark = dark, what = what),
    input,
    auto_unbox = TRUE,
    null = "null",
    na = "null",
    digits = JSON_DIGITS
  )
  out <- suppressWarnings(system2(
    node,
    c(
      shQuote(system.file("node", "build_option.js", package = "rtemis.draw")),
      shQuote(input)
    ),
    stdout = TRUE,
    stderr = TRUE
  ))
  if (!is.null(attr(out, "status"))) {
    abort(
      paste(out, collapse = "\n"),
      class = c("rtemis_build_error", "rtemis_error")
    )
  }
  jsonlite::fromJSON(
    paste(out, collapse = ""),
    simplifyVector = simplify,
    simplifyDataFrame = FALSE,
    simplifyMatrix = FALSE
  )
} # /rtemis.draw::node_build
