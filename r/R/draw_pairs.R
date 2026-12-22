# draw_pairs.R
# ::rtemis.draw::
# 2026- EDG rtemis.org

# Scatterplots, densities, and correlations of every pair of variables, drawn
# by the @rtemis/draw pairs builder. The densities and the correlations are
# computed here.
# spec: draw/pairs

# %% pairs_columns ----
#' Validate the variables of a pairs chart
#'
#' @param x Named list: Columns.
#'
#' @return Named list of plain numeric vectors.
#'
#' @author EDG
#' @keywords internal
#' @noRd
pairs_columns <- function(x) {
  names <- names(x)
  if (length(x) < 2L) {
    abort(
      "A pairs chart needs two or more variables.",
      class = c("rtemis_dim_error", "rtemis_input_error")
    )
  }
  if (is.null(names) || anyNA(names) || !all(nzchar(names))) {
    abort(
      "Name every column of `x`.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  if (anyDuplicated(names)) {
    abort(
      "The columns of `x` need distinct names; '",
      names[anyDuplicated(names)],
      "' repeats.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  for (name in names) {
    value <- x[[name]]
    # An all-NA column read from a file is logical.
    if (is.logical(value) && all(is.na(value))) {
      value <- as.numeric(value)
    }
    # `is.numeric()` is FALSE for factors, dates, and difftimes.
    if (!is.numeric(value) || !is.null(dim(value))) {
      abort(
        "`draw_pairs()` draws numeric columns; '",
        name,
        "' is of class '",
        class(value)[1L],
        "'.",
        class = c("rtemis_type_error", "rtemis_input_error")
      )
    }
    if (any(is.infinite(value))) {
      abort(
        "Column '",
        name,
        "' holds infinite values; supply finite values or NA.",
        class = c("rtemis_value_error", "rtemis_input_error")
      )
    }
    x[[name]] <- as.numeric(value)
  }
  x
} # /rtemis.draw::pairs_columns


# %% pairs_correlation ----
#' Correlate two variables over the rows that hold both
#'
#' @param x,y Numeric: Values, with missing values allowed.
#' @param method Character \{"pearson", "spearman", "kendall"\}: Coefficient.
#'
#' @return List: `value`, which is `NA` where the correlation is undefined
#'   (fewer than two rows, or a constant variable), and `n`, the rows used.
#'
#' @author EDG
#' @keywords internal
#' @noRd
pairs_correlation <- function(x, y, method) {
  keep <- !is.na(x) & !is.na(y)
  x <- x[keep]
  y <- y[keep]
  defined <- length(unique(x)) > 1L && length(unique(y)) > 1L
  list(
    value = if (defined) stats::cor(x, y, method = method) else NA_real_,
    n = length(x)
  )
} # /rtemis.draw::pairs_correlation


# %% pairs_densities ----
#' Density curves of each variable, one per group
#'
#' A sample without two distinct values has no density estimate, so it draws
#' no curve.
#'
#' @param x Named list of Numeric: Variables.
#' @param rows Named list of Integer: Rows of each group.
#' @param grouped Logical: Whether the samples are named by group.
#'
#' @return List, one element per variable: `variable` and `samples`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
pairs_densities <- function(x, rows, grouped) {
  settings <- setup_DensityConfig(n = 256L)
  lapply(names(x), function(variable) {
    samples <- lapply(names(rows), function(name) {
      values <- x[[variable]][rows[[name]]]
      values <- values[!is.na(values)]
      if (length(unique(values)) < 2L) {
        return(NULL)
      }
      estimate <- distribution_density(values, settings)
      list(
        name = if (grouped) jsonlite::unbox(name),
        n = jsonlite::unbox(length(values)),
        x = I(estimate[["x"]]),
        y = I(estimate[["y"]])
      )
    })
    list(
      variable = jsonlite::unbox(variable),
      samples = Filter(Negate(is.null), samples)
    )
  })
} # /rtemis.draw::pairs_densities


# %% pairs_associations ----
#' Correlations of every pair of variables over all rows and within groups
#'
#' @inheritParams pairs_densities
#' @param method Character: Correlation coefficient.
#'
#' @return List, one element per pair of variables in column order.
#'
#' @author EDG
#' @keywords internal
#' @noRd
pairs_associations <- function(x, rows, grouped, method) {
  drawn <- unlist(rows, use.names = FALSE)
  value <- function(pair, rows) {
    result <- pairs_correlation(
      x[[pair[[1L]]]][rows],
      x[[pair[[2L]]]][rows],
      method
    )
    lapply(result, jsonlite::unbox)
  }
  lapply(utils::combn(names(x), 2L, simplify = FALSE), function(pair) {
    c(
      list(variables = pair, statistic = jsonlite::unbox(method)),
      value(pair, drawn),
      if (grouped) {
        list(
          groups = lapply(names(rows), function(name) {
            c(list(name = jsonlite::unbox(name)), value(pair, rows[[name]]))
          })
        )
      }
    )
  })
} # /rtemis.draw::pairs_associations


# %% pairs_request ----
#' Build the request of a pairs chart
#'
#' @param x Named list or data frame: One column per variable.
#' @param group Optional Atomic vector: Group of each row. A row without a
#'   group is left out of every cell.
#' @param config PairsConfig: Settings; `variables` and `group` are bound here.
#'
#' @return [BuildRequest] of type `"pairs"`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
pairs_request <- function(x, group, config) {
  x <- pairs_columns(as.list(x))
  n <- length(x[[1L]])
  group <- group_values(group, n)
  grouped <- !is.null(group)
  rows <- if (grouped) {
    levels <- as.character(group_levels(group))
    label <- as.character(group)
    stats::setNames(
      lapply(levels, function(level) which(label == level)),
      levels
    )
  } else {
    list(all = seq_len(n))
  }
  if (!sum(lengths(rows)) || all(vapply(x, function(v) all(is.na(v)), NA))) {
    abort(
      "Supply at least one row with a value",
      if (grouped) " and a group",
      ".",
      class = c("rtemis_null_input", "rtemis_input_error")
    )
  }
  config@variables <- names(x)
  columns <- lapply(x, I)
  if (grouped) {
    # A name no variable has, so a variable may share the group's name.
    key <- config@group %||% "group"
    key <- utils::tail(make.unique(c(names(x), key)), 1L)
    config@group <- key
    columns[[key]] <- I(as.character(group))
  }
  data <- list(
    columns = columns,
    levels = if (grouped) stats::setNames(list(I(names(rows))), key),
    densities = pairs_densities(x, rows, grouped),
    associations = if (config@upper_panel == "association") {
      pairs_associations(x, rows, grouped, config@cor_method)
    }
  )
  BuildRequest(
    type = "pairs",
    data = as.character(jsonlite::toJSON(
      Filter(Negate(is.null), data),
      auto_unbox = FALSE,
      na = "null",
      null = "null",
      digits = NA
    )),
    config = config_members(config),
    appearance = list()
  )
} # /rtemis.draw::pairs_request


# %% pairs_height ----
#' Default height of a pairs chart
#'
#' @param n_variables Integer: Number of variables.
#'
#' @return Numeric scalar: 130 pixels per variable, at least 400.
#'
#' @author EDG
#' @keywords internal
#' @noRd
pairs_height <- function(n_variables) {
  max(400, 130 * n_variables)
} # /rtemis.draw::pairs_height


# %% draw_pairs ----
#' Draw Every Pair of Variables
#'
#' Draws a grid with one row and one column per variable: a scatterplot of each
#' pair below the diagonal, the density of each variable on it, and the
#' correlation of each pair above it.
#'
#' @details
#' The cells of a column share the x axis of its variable, and the scatterplots
#' of a row share the y axis. Missing values are removed for each cell: a row
#' is drawn in the cells of the variables it has a value of.
#'
#' With `group`, each group has its own color, density curves, and
#' correlations. The first line of a correlation cell is the correlation over
#' every row with a group, and the lines below it are the correlations within
#' each group. A row with a missing group is left out.
#'
#' A correlation carries the symbol of its coefficient: r for Pearson, \eqn{\rho}
#' for Spearman, and \eqn{\tau} for Kendall. The correlation of a constant
#' variable is undefined and reads `NA`. Densities are estimated with
#' [stats::density()] at its default bandwidth, and a variable without two
#' distinct values has none.
#'
#' @param x Data frame or matrix: Two or more numeric columns, one per
#'   variable, with distinct names. The columns of a matrix without column
#'   names are named V1, V2, and so on.
#' @param group Optional Atomic vector or single-column data frame: Group of
#'   each row. Colors and legend entries follow factor level order, or first
#'   appearance for other vectors.
#' @param ... Must be empty. The arguments after it are matched by their full
#'   names.
#' @param upper_panel Character \{"association", "mirror"\}: Cells above the
#'   diagonal: the correlation of the two variables, or the scatterplots below
#'   the diagonal mirrored.
#' @param cor_method Character \{"pearson", "spearman", "kendall"\}:
#'   Correlation coefficient.
#' @param point_size Numeric `(0, Inf)`: Symbol diameter in pixels.
#' @param point_alpha Optional Numeric `[0, 1]`: Point opacity. `NULL` sets it
#'   from the number of rows drawn: 0.75 at 10 rows, 0.45 at 1,000, and 0.3 at
#'   10,000, within `[0.15, 0.9]`.
#' @param palette Optional Character: Group colors, one per group in order,
#'   overriding the theme palette for this chart.
#' @param pad Numeric `[0, Inf)`: Fraction of the data range to extend each axis
#'   by.
#' @param title Optional Character: Chart title.
#' @param theme Optional [Theme]: Theme override.
#' @param margins Optional Named numeric vector or named list: Plot margins in
#'   pixels for any of `"top"`, `"right"`, `"bottom"`, `"left"`.
#' @param width Optional Character or Numeric: Widget width.
#' @param height Optional Character or Numeric: Widget height. `NULL` takes 130
#'   pixels per variable, at least 400.
#' @param element_id Optional Character: HTML element ID.
#' @param filename Optional Character: Path to save the drawing to.
#' @inheritParams draw_line legend_position legend_placement legend_title
#'
#' @return An `htmlwidget` object.
#'
#' @author EDG
#' @export
#'
#' @examples
#' draw_pairs(iris[, 1:4], group = iris[["Species"]])
#' draw_pairs(mtcars[, c("mpg", "hp", "wt")], cor_method = "spearman")
draw_pairs <- function(
  x,
  group = NULL,
  ...,
  upper_panel = "association",
  cor_method = "pearson",
  point_size = 3,
  point_alpha = NULL,
  palette = NULL,
  pad = DEFAULT_PAD,
  title = NULL,
  theme = NULL,
  margins = DEFAULT_MARGINS,
  width = NULL,
  height = NULL,
  element_id = NULL,
  filename = NULL,
  legend_position = "top",
  legend_placement = "outside",
  legend_title = NULL
) {
  check_dots_empty(...)
  if (is.matrix(x)) {
    x <- as.data.frame(x)
  }
  if (!is.data.frame(x)) {
    abort(
      "`x` must be a data frame or a matrix, not an object of class '",
      class(x)[1L],
      "'.",
      class = c("rtemis_type_error", "rtemis_input_error")
    )
  }
  margin <- pixel_margins(margins)
  config <- setup_PairsConfig(
    upper_panel = upper_panel,
    cor_method = cor_method,
    point_size = point_size,
    point_alpha = point_alpha,
    palette = palette,
    pad = pad,
    title = title,
    margin_top = margin[["top"]],
    margin_right = margin[["right"]],
    margin_bottom = margin[["bottom"]],
    margin_left = margin[["left"]],
    legend_position = legend_position,
    legend_placement = legend_placement,
    legend_title = legend_title
  )
  draw(
    pairs_request(x, group, config),
    theme = theme,
    width = width,
    height = height %||% pairs_height(ncol(x)),
    element_id = element_id,
    filename = filename,
    meta = legend_meta(legend_position, legend_placement, legend_title)
  )
} # /rtemis.draw::draw_pairs
