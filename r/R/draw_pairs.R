# draw_pairs.R
# ::rtemis.draw::
# 2026- EDG rtemis.org

# Every pair of variables of a data frame, drawn by the @rtemis/draw pairs
# builder, which computes the boxplots and the counts. The densities and the
# associations are computed here.

# %% PAIRS_MAX_CATEGORIES ----
# Largest number of categories a cell of the default size shows legibly.
PAIRS_MAX_CATEGORIES <- 20L

# %% PAIRS_MAX_VARIABLES ----
# Largest number of rows and columns of cells.
PAIRS_MAX_VARIABLES <- 15L

# %% PAIRS_MAX_POINTS ----
# Largest number of points over every scatterplot, which bounds the size of the
# SVG and the time to draw it.
PAIRS_MAX_POINTS <- 1e6


# %% pairs_columns ----
#' Validate the variables of a pairs chart
#'
#' @param x Named list: Columns.
#'
#' A factor, logical, or character column is a categorical variable, unless
#' every value is missing. Its categories follow factor level order, `FALSE`
#' before `TRUE`, or first appearance, and those without a row are left out.
#'
#' @return Named list of plain numeric vectors, and factors for the categorical
#'   variables.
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
  if (length(x) > PAIRS_MAX_VARIABLES) {
    abort(
      "`x` has ",
      length(x),
      " variables; `draw_pairs()` draws at most ",
      PAIRS_MAX_VARIABLES,
      ". Select fewer columns.",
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
    if (is.factor(value) || is.logical(value) || is.character(value)) {
      if (!all(is.na(value)) && is.null(dim(value))) {
        x[[name]] <- pairs_categories(value, name)
        next
      }
      # An all-NA column read from a file is logical.
      value <- rep(NA_real_, length(value))
    }
    # `is.numeric()` is FALSE for factors, dates, and difftimes.
    if (!is.numeric(value) || !is.null(dim(value))) {
      abort(
        "`draw_pairs()` draws numeric, factor, logical, and character columns; '",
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


# %% pairs_categories ----
#' Categories of a categorical variable
#'
#' @param value Factor, Logical, or Character: Values, not all missing.
#' @param name Character: Name of the variable.
#'
#' @return Factor whose levels are the categories present.
#'
#' @author EDG
#' @keywords internal
#' @noRd
pairs_categories <- function(value, name) {
  if (is.logical(value)) {
    value <- factor(value)
  }
  levels <- group_levels(value)
  if (length(levels) > PAIRS_MAX_CATEGORIES) {
    abort(
      "Column '",
      name,
      "' has ",
      length(levels),
      " categories; `draw_pairs()` draws at most ",
      PAIRS_MAX_CATEGORIES,
      ". Leave the column out, or combine its categories.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  factor(as.character(value), levels = levels)
} # /rtemis.draw::pairs_categories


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


# %% pairs_correlation_ratio ----
#' Correlation ratio of a categorical and a numeric variable
#'
#' \eqn{\eta} is the square root of the between-category sum of squares over the
#' total sum of squares.
#'
#' @param category Factor: Categories, with missing values allowed.
#' @param value Numeric: Values, with missing values allowed.
#'
#' @return List: `value`, which is `NA` for a constant variable, and `n`, the
#'   rows used.
#'
#' @author EDG
#' @keywords internal
#' @noRd
pairs_correlation_ratio <- function(category, value) {
  keep <- !is.na(category) & !is.na(value)
  category <- droplevels(category[keep])
  value <- value[keep]
  eta <- if (nlevels(category) > 1L && length(unique(value)) > 1L) {
    deviation <- value - mean(value)
    between <- stats::ave(deviation, category)
    # Rounding can take the ratio of two equal sums past 1.
    min(1, sqrt(sum(between^2) / sum(deviation^2)))
  } else {
    NA_real_
  }
  list(value = eta, n = length(value))
} # /rtemis.draw::pairs_correlation_ratio


# %% pairs_cramer ----
#' Cramér's V of two categorical variables
#'
#' V is the square root of \eqn{\chi^2 / (n \min(r - 1, c - 1))}, without a
#' continuity or bias correction.
#'
#' @param x,y Factor: Categories, with missing values allowed.
#'
#' @return List: `value`, which is `NA` for a constant variable, and `n`, the
#'   rows used.
#'
#' @author EDG
#' @keywords internal
#' @noRd
pairs_cramer <- function(x, y) {
  keep <- !is.na(x) & !is.na(y)
  counts <- unclass(table(droplevels(x[keep]), droplevels(y[keep])))
  n <- sum(keep)
  least <- min(dim(counts)) - 1L
  v <- if (least > 0L) {
    expected <- outer(rowSums(counts), colSums(counts)) / n
    min(1, sqrt(sum((counts - expected)^2 / expected) / (n * least)))
  } else {
    NA_real_
  }
  list(value = v, n = n)
} # /rtemis.draw::pairs_cramer


# %% pairs_densities ----
#' Density curves of each numeric variable, one per group
#'
#' A sample without two distinct values has no density estimate, so it draws
#' no curve.
#'
#' @param x Named list of Numeric: Variables.
#' @param rows Named list of Integer: Rows of each group.
#' @param grouped Logical: Whether the samples are named by group.
#'
#' @return List, one element per numeric variable: `variable` and `samples`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
pairs_densities <- function(x, rows, grouped) {
  settings <- setup_DensityConfig(n = 256L)
  numeric <- names(x)[!vapply(x, is.factor, NA)]
  lapply(numeric, function(variable) {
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
#' Association of every pair of variables
#'
#' Two numeric variables have a correlation over the rows of every group, and
#' one within each group. A pair that holds a categorical variable has one
#' value, which uses the rows without a group too: the correlation ratio with a
#' numeric variable, and Cramér's V with a categorical one.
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
    categorical <- vapply(x[pair], is.factor, NA)
    if (any(categorical)) {
      both <- all(categorical)
      result <- if (both) {
        pairs_cramer(x[[pair[[1L]]]], x[[pair[[2L]]]])
      } else {
        pairs_correlation_ratio(
          x[[pair[categorical]]],
          x[[pair[!categorical]]]
        )
      }
      return(c(
        list(
          variables = pair,
          statistic = jsonlite::unbox(if (both) "cramer" else "eta")
        ),
        lapply(result, jsonlite::unbox)
      ))
    }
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


# %% check_pairs_points ----
#' Bound the points of a pairs chart
#'
#' Each row is a point of every scatterplot, one per pair of numeric variables,
#' and two with the upper panel mirrored.
#'
#' @param x Named list: Variables that `pairs_columns()` returns.
#' @param n Integer: Rows drawn.
#' @param mirror Logical: Whether the upper panel mirrors the lower.
#'
#' @return `NULL`, invisibly. Called for its error.
#'
#' @author EDG
#' @keywords internal
#' @noRd
check_pairs_points <- function(x, n, mirror) {
  numeric <- sum(!vapply(x, is.factor, NA))
  points <- n * choose(numeric, 2L) * (if (mirror) 2 else 1)
  if (points > PAIRS_MAX_POINTS) {
    count <- function(v) format(v, big.mark = ",", scientific = FALSE)
    abort(
      "The scatterplots hold ",
      count(points),
      " points (",
      count(n),
      " rows in each); `draw_pairs()` draws at most ",
      count(PAIRS_MAX_POINTS),
      ". Select fewer columns, or draw a sample of the rows.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  invisible(NULL)
} # /rtemis.draw::check_pairs_points


# %% pairs_request ----
#' Build the request of a pairs chart
#'
#' @param x Named list or data frame: One column per variable.
#' @param group Optional Atomic vector: Group of each row. A row without a
#'   group is left out of the scatterplots, densities, and correlations.
#' @param config PairsConfig: Settings; `variables` and `group` are bound here.
#'
#' @return [BuildRequest] of type `"pairs"`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
pairs_request <- function(x, group, config) {
  x <- pairs_columns(as_doubles(as.list(x)))
  n <- length(x[[1L]])
  group <- group_values(group, n)
  grouped <- !is.null(group)
  rows <- if (grouped) {
    names <- as.character(group_levels(group))
    label <- chart_text(group)
    stats::setNames(
      lapply(names, function(name) which(label == name)),
      names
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
  check_pairs_points(x, sum(lengths(rows)), config@upper_panel == "mirror")
  config@variables <- names(x)
  categorical <- vapply(x, is.factor, NA)
  levels <- lapply(x[categorical], function(v) I(levels(v)))
  columns <- lapply(x, function(v) I(if (is.factor(v)) as.character(v) else v))
  if (grouped) {
    # A name no variable has, so a variable may share the group's name.
    key <- config@group %||% "group"
    key <- utils::tail(make.unique(c(names(x), key)), 1L)
    config@group <- key
    columns[[key]] <- I(chart_text(group))
    levels[[key]] <- I(names(rows))
  }
  data <- list(
    columns = columns,
    levels = if (length(levels)) levels,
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
      digits = JSON_DIGITS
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
#' Draws a grid with one row and one column per variable, numeric or
#' categorical. The type of the two variables sets the cell.
#'
#' @details
#' | Pair | Below the diagonal | On the diagonal | Above the diagonal |
#' |---|---|---|---|
#' | Numeric, numeric | Scatterplot | Density | Correlation |
#' | Categorical, numeric | Boxplot per category | | Correlation ratio |
#' | Categorical, categorical | Table of counts | Bar plot of frequencies | Cramér's V |
#'
#' A numeric column is a numeric variable, integer codes included. A factor,
#' logical, or character column is a categorical variable of at most 20
#' categories, which follow factor level order, `FALSE` before `TRUE`, or first
#' appearance; a factor level without a row is left out.
#'
#' The cells of a column share the x axis of its variable, and the cells of a
#' row other than the diagonal share the y axis. Missing values are removed for
#' each cell: a row is drawn in the cells of the variables it has a value of.
#'
#' With `group`, each group has its own color, density curves, and
#' correlations. The first line of a correlation cell is the correlation over
#' every row with a group, and the lines below it are the correlations within
#' each group. A row with a missing group is left out of the scatterplots,
#' densities, and correlations. The cells of a categorical variable show every
#' row, in the neutral color of the theme.
#'
#' Each association carries its symbol. A correlation is r for Pearson,
#' \eqn{\rho} for Spearman, and \eqn{\tau} for Kendall. The correlation ratio
#' \eqn{\eta} is the square root of the between-category sum of squares over the
#' total sum of squares. Cramér's V is the square root of
#' \eqn{\chi^2 / (n \min(r - 1, c - 1))} for a table of r rows and c columns,
#' without a continuity or bias correction. Both lie between 0 and 1. The
#' association of a constant variable is undefined and reads `NA`.
#'
#' Densities are estimated with [stats::density()] at its default bandwidth, and
#' a variable without two distinct values has none. The boxes span the
#' quartiles, and the whiskers reach the furthest value within 1.5 times the
#' interquartile range.
#'
#' A chart has at most 15 variables and 1,000,000 points, counting each row once
#' in every scatterplot; more of either is an error. Above 20,000 points, each
#' group of a scatterplot is drawn as one shape of square points, which
#' reduces the drawing time and the file size. In a saved SVG, the overlapping points of a group are
#' then no darker than single ones.
#'
#' @param x Data frame or matrix: Two to 15 numeric, factor, logical, or
#'   character columns, one per variable, with distinct names. The columns of a
#'   matrix without column names are named V1, V2, and so on.
#' @param group Optional Atomic vector or single-column data frame: Group of
#'   each row. Colors and legend entries follow factor level order, or first
#'   appearance for other vectors.
#' @param ... Must be empty. The arguments after it are matched by their full
#'   names.
#' @param upper_panel Character \{"association", "mirror"\}: Cells above the
#'   diagonal: the association of the two variables, or the cells below the
#'   diagonal mirrored.
#' @param cor_method Character \{"pearson", "spearman", "kendall"\}:
#'   Correlation coefficient of two numeric variables.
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
#'   pixels for any of `"top"`, `"right"`, `"bottom"`, `"left"`. See
#'   [draw_line()].
#' @param width Optional Character or Numeric: Widget width.
#' @param height Optional Character or Numeric: Widget height. `NULL` takes 130
#'   pixels per variable, at least 400.
#' @param element_id Optional Character: HTML element ID.
#' @param filename Optional Character: Path to save the drawing to.
#' @inheritParams draw_line legend_position legend_placement legend_orientation legend_title show_x_grid show_y_grid
#'
#' @return An `htmlwidget` object.
#'
#' @author EDG
#' @export
#'
#' @examples
#' draw_pairs(iris)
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
  margins = NULL,
  width = NULL,
  height = NULL,
  element_id = NULL,
  filename = NULL,
  legend_position = "top-right",
  legend_placement = "outside",
  legend_orientation = NULL,
  legend_title = NULL,
  show_x_grid = NULL,
  show_y_grid = NULL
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
    legend_orientation = legend_orientation,
    legend_title = legend_title,
    show_x_grid = show_x_grid,
    show_y_grid = show_y_grid
  )
  draw(
    pairs_request(x, group, config),
    theme = theme,
    width = width,
    height = height %||% pairs_height(ncol(x)),
    element_id = element_id,
    filename = filename,
    meta = legend_meta(
      legend_position,
      legend_placement,
      legend_orientation,
      legend_title
    )
  )
} # /rtemis.draw::draw_pairs
