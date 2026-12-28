# distribution.R

#' Validate and split numeric distribution observations
#' @param x Numeric or List: Vectors to summarize.
#' @inheritParams draw_density
#' @return Named list: Samples in variable/first-appearance group order.
#' @keywords internal
#' @noRd
distribution_samples <- new_generic("distribution_samples", "x")
method(distribution_samples, class_any) <- function(
  x,
  group = NULL,
  na_rm = TRUE,
  verbosity = 1L
) {
  check_integer_scalar(verbosity)
  if (verbosity < 0) {
    abort(
      "Set `verbosity` to a nonnegative integer.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  was_list <- is.list(x)
  if (!was_list) {
    x <- list(x)
  }
  if (!length(x)) {
    abort(
      "Supply at least one numeric distribution sample.",
      class = c("rtemis_null_input", "rtemis_input_error")
    )
  }
  labels <- names(x)
  if (is.null(labels) || anyNA(labels) || any(!nzchar(labels))) {
    labels <- paste("Series", seq_along(x))
  }
  for (i in seq_along(x)) {
    if (is.logical(x[[i]]) && all(is.na(x[[i]]))) {
      x[[i]] <- as.numeric(x[[i]])
    }
    if (
      !is.numeric(x[[i]]) ||
        is.complex(x[[i]]) ||
        !is.null(dim(x[[i]]))
    ) {
      abort(
        "`x` must hold numeric vectors.",
        class = c("rtemis_type_error", "rtemis_input_error")
      )
    }
    if (!na_rm && !all(is.finite(x[[i]]))) {
      abort(
        "Remove missing observations or set `na_rm = TRUE`.",
        class = c("rtemis_value_error", "rtemis_input_error")
      )
    }
  }
  group <- group_values(group, lengths(x))
  levels <- if (is.null(group)) {
    NULL
  } else {
    group_levels(group)
  }
  result <- list()
  for (i in seq_along(x)) {
    values <- x[[i]]
    # An infinite value has no place on an axis: it counts as a missing one.
    infinite <- any(is.infinite(values))
    values[is.infinite(values)] <- NA
    missing <- sum(is.na(values))
    if (missing) {
      msg(
        "Removed",
        missing,
        if (infinite) "NA or infinite" else "NA",
        ngettext(missing, "value", "values"),
        "from",
        if (was_list) labels[[i]] else "x",
        verbosity = verbosity
      )
    }
    if (is.null(group)) {
      result[[labels[[i]]]] <- values[!is.na(values)]
    } else {
      for (level in levels) {
        name <- if (was_list) paste(labels[[i]], level, sep = " - ") else level
        if (name %in% names(result)) {
          abort(
            "Use distinct distribution sample names.",
            class = c("rtemis_value_error", "rtemis_input_error")
          )
        }
        result[[name]] <- values[which(
          !is.na(group) & chart_text(group) == level & !is.na(values)
        )]
      }
    }
  }
  if (anyDuplicated(labels)) {
    abort(
      "Use distinct distribution sample names.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  if (!sum(lengths(result))) {
    abort(
      "Supply at least one available observation with a nonmissing group.",
      class = c("rtemis_null_input", "rtemis_input_error")
    )
  }
  result
}

#' Estimate a density using explicit shared smoothing settings
#' @param x Numeric: Finite observations without missing entries.
#' @param config DensityConfig or HistogramConfig: Validated smoothing settings.
#' @return List: Density coordinates; empty samples retain empty coordinates.
#' @keywords internal
#' @noRd
distribution_density <- new_generic("distribution_density", "x")
method(distribution_density, class_numeric) <- function(x, config) {
  if (!length(x)) {
    return(list(x = numeric(), y = numeric()))
  }
  if (is.null(config@bandwidth) && (length(x) < 2L || length(unique(x)) < 2L)) {
    abort(
      "Supply an explicit `bandwidth` for singleton or constant density samples.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  estimate <- tryCatch(
    stats::density(
      x,
      bw = config@bandwidth %||% config@bw,
      adjust = config@adjust,
      kernel = config@kernel,
      n = config@n
    ),
    error = function(error) {
      abort(
        "Choose a suitable numeric `bandwidth` or another bandwidth selector: ",
        conditionMessage(error),
        class = c("rtemis_value_error", "rtemis_input_error")
      )
    }
  )
  if (any(!is.finite(c(estimate[["x"]], estimate[["y"]])))) {
    abort(
      "Rescale the observations or choose a finite density bandwidth.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  estimate[c("x", "y")]
}

#' Estimate density curves and build their request
#'
#' Estimates each sample's density with `stats::density()`
#' (`distribution_density()`); `@rtemis/draw`'s density builder draws the
#' curves and lays out `mode`.
#' @inheritParams draw_density
#' @param columns Optional Character: The names of the columns of `x`, after
#'   which the builder names the axes. `NULL` for vectors.
#' @return [BuildRequest] of type `"density"`.
#' @keywords internal
#' @noRd
density_option <- new_generic("density_option", "x")
method(density_option, class_any) <- function(
  x,
  columns = NULL,
  group = NULL,
  n = 512,
  bw = "nrd0",
  na_rm = TRUE,
  palette = NULL,
  xlab = NULL,
  ylab = NULL,
  title = NULL,
  margins = NULL,
  verbosity = 1L,
  bandwidth = NULL,
  kernel = "gaussian",
  adjust = 1,
  fill_alpha = .25,
  mode = "overlap",
  order = "input",
  zoom = FALSE,
  legend_position = "top-right",
  legend_placement = "outside",
  legend_orientation = NULL,
  legend_title = NULL,
  show_x_grid = NULL,
  show_y_grid = NULL,
  caption = NULL,
  xlim = NULL,
  ylim = NULL
) {
  check_zoom_flag(zoom)
  margin <- pixel_margins(margins)
  config <- setup_DensityConfig(
    x = columns,
    mode = mode,
    order = order,
    n = n,
    bw = bw,
    bandwidth = bandwidth,
    kernel = kernel,
    adjust = adjust,
    fill_alpha = fill_alpha,
    na_rm = na_rm,
    palette = palette,
    xlab = xlab,
    ylab = ylab,
    title = title,
    caption = caption,
    xlim = xlim,
    ylim = ylim,
    zoom = zoom,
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
  samples <- distribution_order(
    distribution_samples(x, group, na_rm, verbosity),
    order
  )
  data <- list(
    samples = lapply(names(samples), function(name) {
      estimate <- distribution_density(samples[[name]], config)
      list(
        name = jsonlite::unbox(name),
        n = jsonlite::unbox(length(samples[[name]])),
        x = I(estimate[["x"]]),
        y = I(estimate[["y"]])
      )
    })
  )
  drawn <- function(axis) unlist(lapply(data[["samples"]], `[[`, axis))
  check_open_limits(xlim, drawn("x"), "xlim", pad = 0)
  check_open_limits(ylim, drawn("y"), "ylim", pad = 0, from_zero = TRUE)
  BuildRequest(
    type = "density",
    data = as.character(jsonlite::toJSON(
      data,
      auto_unbox = FALSE,
      na = "null",
      null = "null",
      digits = JSON_DIGITS
    )),
    config = config_members(config),
    appearance = list()
  )
}

#' Default histogram bar opacity
#'
#' Bars are more translucent where they can overlap: overlaid bars of more
#' than one nonempty sample. Dodged, stacked, ridge, and single-sample bars
#' never cover one another and are drawn more solidly.
#'
#' @param samples List: Samples as returned by `distribution_samples()`.
#' @param bar_mode Character \{"overlay", "group", "stack"\}: Histogram group
#'   layout.
#' @param mode Character \{"overlap", "ridge"\}: Distribution layout.
#' @return Numeric scalar: 0.5 when bars overlap, 0.75 otherwise.
#'
#' @author EDG
#' @keywords internal
#' @noRd
histogram_fill_alpha <- function(samples, bar_mode, mode) {
  overlap <- bar_mode == "overlay" &&
    mode == "overlap" &&
    sum(lengths(samples) > 0L) > 1L
  if (overlap) 0.5 else 0.75
} # /rtemis.draw::histogram_fill_alpha


#' Bin histogram samples and build their request
#'
#' Bins every sample on one set of edges (intervals `[left, right)`), and
#' computes each sample's bin statistic and
#' density curve; `@rtemis/draw`'s histogram builder applies
#' the normalization and lays out the bars.
#' @inheritParams draw_histogram
#' @param is_whole Logical: Whether the columns hold whole numbers, whose
#'   default bins are at least 1 wide.
#' @param columns Optional Character: The names of the columns of `x`, after
#'   which the builder names the axes. `NULL` for vectors.
#' @return [BuildRequest] of type `"histogram"`.
#' @keywords internal
#' @noRd
histogram_option <- new_generic("histogram_option", "x")
method(histogram_option, class_any) <- function(
  x,
  columns = NULL,
  group = NULL,
  breaks = NULL,
  palette = NULL,
  xlab = NULL,
  ylab = NULL,
  title = NULL,
  margins = NULL,
  bins = NULL,
  bin_edges = NULL,
  normalization = "count",
  density = FALSE,
  n = 512L,
  bw = "nrd0",
  bandwidth = NULL,
  kernel = "gaussian",
  adjust = 1,
  fill_alpha = NULL,
  border_alpha = 1,
  na_rm = TRUE,
  verbosity = 1L,
  mode = "overlap",
  order = "input",
  bin_stat = "count",
  bar_mode = "overlay",
  zoom = FALSE,
  legend_position = "top-right",
  legend_placement = "outside",
  legend_orientation = NULL,
  legend_title = NULL,
  show_x_grid = NULL,
  show_y_grid = NULL,
  is_whole = holds_whole_numbers(x),
  caption = NULL,
  xlim = NULL,
  ylim = NULL
) {
  check_zoom_flag(zoom)
  margin <- pixel_margins(margins)
  config <- setup_HistogramConfig(
    x = columns,
    bin_stat = bin_stat,
    bar_mode = bar_mode,
    mode = mode,
    order = order,
    breaks = breaks,
    bins = bins,
    bin_edges = bin_edges,
    normalization = normalization,
    density = density,
    n = n,
    bw = bw,
    bandwidth = bandwidth,
    kernel = kernel,
    adjust = adjust,
    fill_alpha = fill_alpha,
    border_alpha = border_alpha,
    na_rm = na_rm,
    palette = palette,
    xlab = xlab,
    ylab = ylab,
    title = title,
    caption = caption,
    xlim = xlim,
    ylim = ylim,
    zoom = zoom,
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
  samples <- distribution_order(
    distribution_samples(x, group, na_rm, verbosity),
    order
  )
  values <- unlist(samples, use.names = FALSE)
  edges <- config@bin_edges
  if (
    !is.null(edges) && (min(values) < min(edges) || max(values) > max(edges))
  ) {
    abort(
      "Supply `bin_edges` spanning every retained observation.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  if (is.null(edges)) {
    edges <- if (is.null(config@bins) && !is.null(config@breaks)) {
      rule_edges(values, config@breaks)
    } else {
      decimal_edges(
        length(values),
        min(values),
        max(values),
        is_whole,
        config@bins
      )
    }
  }
  check_open_limits(xlim, edges, "xlim", pad = 0)
  widths <- diff(edges)
  equal_width <- max(abs(widths / widths[[1L]] - 1)) < 1e-7
  if (
    config@bin_stat == "count" &&
      !equal_width &&
      !config@normalization %in% c("density", "count_density")
  ) {
    abort(
      "Use `normalization = \"density\"` or `\"count_density\"` for unequal-width bins.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  data <- list(
    edges = I(edges),
    samples = lapply(names(samples), function(name) {
      sample <- samples[[name]]
      size <- length(sample)
      counts <- tabulate(bin_of(sample, edges), length(widths))
      out <- list(
        name = jsonlite::unbox(name),
        n = jsonlite::unbox(size),
        counts = I(counts)
      )
      if (config@bin_stat != "count") {
        out[["values"]] <- I(histogram_stat(sample, edges, config@bin_stat))
      }
      if (config@density && size) {
        estimate <- distribution_density(sample, config)
        out[["density"]] <- list(x = I(estimate[["x"]]), y = I(estimate[["y"]]))
      }
      out
    })
  )
  BuildRequest(
    type = "histogram",
    data = as.character(jsonlite::toJSON(
      data,
      auto_unbox = FALSE,
      na = "null",
      null = "null",
      digits = JSON_DIGITS
    )),
    config = config_members(config),
    appearance = list()
  )
}


#' Order complete samples without separating their observations
#' @param x Named list: Validated numeric samples.
#' @param order Character: Input order or decreasing mean/median.
#' @return List: Ordered samples, with empty samples last for summary ordering.
#' @keywords internal
#' @noRd
distribution_order <- new_generic("distribution_order", "x")
method(distribution_order, class_list) <- function(x, order) {
  if (order == "input") {
    return(x)
  }
  summary <- if (order == "mean") mean else stats::median
  scores <- vapply(
    x,
    function(values) {
      if (length(values)) summary(values) else NA_real_
    },
    numeric(1)
  )
  x[base::order(scores, decreasing = TRUE, na.last = TRUE)]
}

#' Whether every column of a histogram holds whole numbers by its type
#'
#' @param x Numeric or List: Columns as given, before `as_doubles()`, which
#'   makes doubles of 64-bit integers.
#' @return Logical: `TRUE` for integers and 64-bit integers.
#' @keywords internal
#' @noRd
holds_whole_numbers <- function(x) {
  columns <- if (is.list(x)) x else list(x)
  all(vapply(
    columns,
    function(column) is.integer(column) || inherits(column, "integer64"),
    logical(1)
  ))
}

#' Edges of a class-count rule
#'
#' `graphics::hist()` adds steps, which gives an edge of 0.30000000000000004
#' and puts 0.3 into the bin below it. Each edge is rounded to the double
#' nearest its decimal. Where the largest value stands on the last edge, one
#' more bin opens there, since a bin does not hold its upper edge. Equal values
#' so take the one bin that begins at or below them.
#'
#' @param values Numeric: Observations without missing entries.
#' @param rule Character: Rule name, as `graphics::hist()` takes it.
#' @return Numeric: Increasing edges.
#' @keywords internal
#' @noRd
rule_edges <- function(values, rule) {
  # The rules of Scott and of Freedman and Diaconis read a spread, which one
  # value does not have; every rule gives one value one bin.
  if (length(values) == 1L) {
    rule <- "Sturges"
  }
  edges <- graphics::hist(values, breaks = rule, plot = FALSE)[["breaks"]]
  width <- edges[[2L]] - edges[[1L]]
  digits <- 1 - floor(log10(width))
  edges <- round(edges, digits)
  last <- edges[[length(edges)]]
  if (max(values) >= last) {
    edges <- c(edges, round(last + width, digits))
  }
  if (edges[[2L]] <= min(values)) {
    edges <- edges[-1L]
  }
  # A round edge can lie above the smallest value by the rounding tolerance.
  edges[[1L]] <- min(edges[[1L]], values)
  edges
}

#' Edges at multiples of a round decimal width
#'
#' The width is the smallest of 1, 2, or 5 times a power of ten that gives at
#' most `bins` bins, by default twice the square root of `n`, between 5 and 20,
#' and at least 1 for whole numbers. The largest value lies below the last edge, since a bin does
#' not hold its upper edge. Where all values are equal, the width is the power
#' of ten of the value: 5.3 lies in the bin from 5 to 6.
#'
#' `decimalEdges()` of `@rtemis/draw` gives the same edges.
#'
#' @param n Integer: Number of values.
#' @param lo,hi Numeric: Smallest and largest value.
#' @param is_whole Logical: Whether the column holds whole numbers.
#' @param bins Optional Integer `[2, Inf)`: Most bins. Numbers on both sides of
#'   0 have an edge between them at every width, so one bin cannot hold them.
#' @return Numeric: Increasing edges.
#' @keywords internal
#' @noRd
decimal_edges <- function(n, lo, hi, is_whole = FALSE, bins = NULL) {
  most <- bins %||% min(20, max(5, floor(sqrt(4 * n))))
  least <- if (is_whole) 0 else -324
  if (lo == hi && !is_whole) {
    # The exponent of the shortest decimal that reads back as the value.
    texts <- sprintf("%.*e", c(14L, 15L, 16L), lo)
    text <- texts[[which(decimal_numbers(texts) == lo)[[1L]]]]
    # 1e-323 is the smallest power of ten that a double holds.
    exponent <- max(as.numeric(sub(".*e", "", text)), -323)
    edges <- edges_of_width(lo, hi, most, 1, exponent)
    if (!is.null(edges)) {
      return(edges)
    }
  }
  # A power of ten below the width that divides the range into the most bins.
  exponent <- max(floor(log10(hi / most - lo / most)) - 1, least)
  repeat {
    for (digit in c(1, 2, 5)) {
      edges <- edges_of_width(lo, hi, most, digit, exponent)
      if (!is.null(edges)) {
        return(edges)
      }
    }
    exponent <- exponent + 1
  }
}

#' Edges at the multiples of one width
#'
#' @inheritParams decimal_edges
#' @param most Numeric: Most bins.
#' @param digit,exponent Numeric: The width, `digit * 10^exponent`.
#' @return Optional Numeric: Increasing edges of the bins that hold `lo` to
#'   `hi`, or `NULL` where they are more than `most` bins or two of them are one
#'   double.
#' @keywords internal
#' @noRd
edges_of_width <- function(lo, hi, most, digit, exponent) {
  width <- decimal_numbers(sprintf(
    "%de%d",
    as.integer(digit),
    as.integer(exponent)
  ))
  # The halves keep the difference of two numbers near the largest double finite.
  bins <- (hi / 2 - lo / 2) / width * 2
  if (width == 0 || bins > 2 * most) {
    return(NULL)
  }
  # An edge is `k` widths from 0, where `k` can exceed the integers that a
  # double holds. It is counted in millions and a rest, and written as text.
  millions <- floor(lo / width / 1e6)
  edge <- function(rest) {
    whole <- digit * (millions * 1e6 + rest)
    if (max(abs(whole)) <= 2^53 && abs(exponent) <= 22) {
      # A double holds both numbers, so one operation gives the nearest double.
      return(
        if (exponent < 0) whole / 10^-exponent else whole * 10^exponent
      )
    }
    units <- digit * rest
    high <- digit * millions + units %/% 1e6
    low <- units %% 1e6
    is_negative <- high < 0
    high <- ifelse(is_negative, -high - (low > 0), high)
    low <- ifelse(is_negative, (1e6 - low) %% 1e6, low)
    digits <- sub("^0+(?=.)", "", sprintf("%.0f%06.0f", high, low), perl = TRUE)
    decimal_numbers(paste0(ifelse(is_negative, "-", ""), digits, "e", exponent))
  }
  first <- floor(lo / width - millions * 1e6)
  # The quotient is rounded, so the comparison with the edges decides.
  while (edge(first) > lo) {
    first <- first - 1
  }
  while (edge(first + 1) <= lo) {
    first <- first + 1
  }
  edges <- edge(first + 0:min(most + 1, ceiling(bins) + 3))
  last <- which(edges > hi)[1L]
  if (is.na(last) || last > most + 1) {
    return(NULL)
  }
  edges <- edges[seq_len(last)]
  if (any(diff(edges) <= 0)) NULL else edges
}

#' The doubles nearest decimal texts
#'
#' `as.numeric()` computes with a power of ten, which can give the neighbor of
#' the nearest double. The JSON parser reads a number by C's `strtod()`.
#'
#' @param x Character: Numbers as JSON writes them.
#' @return Numeric: One number for each text.
#' @keywords internal
#' @noRd
decimal_numbers <- function(x) {
  as.numeric(jsonlite::fromJSON(paste0("[", paste(x, collapse = ","), "]")))
}

#' The bin of each observation
#'
#' A bin holds its lower edge and not its upper one. A value on the last of the
#' edges that the user gives is in the last bin. A value is placed by comparison with the edges: a division by
#' the width puts 0.3 into the bin that ends at 0.3.
#'
#' @param x Numeric: Observations between the first edge and the last.
#' @param edges Numeric: Increasing edges.
#' @return Integer: Index of the bin.
#' @keywords internal
#' @noRd
bin_of <- function(x, edges) {
  findInterval(x, edges, all.inside = TRUE)
}

#' Aggregate the observations of each histogram bin
#' @param x Numeric: Complete sample observations.
#' @param edges Numeric: Increasing histogram boundaries.
#' @param statistic Character: Sum, mean, minimum, or maximum.
#' @return Numeric: One height per bin, zero for empty bins.
#' @keywords internal
#' @noRd
histogram_stat <- new_generic("histogram_stat", "x")
method(histogram_stat, class_numeric) <- function(x, edges, statistic) {
  widths <- diff(edges)
  if (!length(x)) {
    return(rep(0, length(widths)))
  }
  bins <- bin_of(x, edges)
  fn <- switch(statistic, sum = sum, mean = mean, min = min, max = max)
  values <- vapply(
    seq_along(widths),
    function(i) {
      selected <- x[bins == i]
      if (length(selected)) fn(selected) else 0
    },
    numeric(1)
  )
  if (any(!is.finite(values))) {
    abort(
      "Rescale observations to keep bin statistics finite.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  values
}
