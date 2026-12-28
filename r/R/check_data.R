# check_data.R
# ::rtemis.draw::
# 2026- EDG rtemis.org

# What a chart requires of its data beyond the columns' presence. The
# @rtemis/draw builders refuse the same data when the chart renders, for hosts
# other than R; `compile()` calls these checks, so an R call stops with the
# argument and the row that the builder cannot name.

# %% abort_data ----
#' Stop for a value the data must not hold
#'
#' @param ... Character: The parts of the message.
#'
#' @return Nothing: the call stops.
#'
#' @author EDG
#' @keywords internal
#' @noRd
abort_data <- function(...) {
  abort(..., class = c("rtemis_value_error", "rtemis_input_error"))
} # /rtemis.draw::abort_data


# %% value_held ----
#' One value as a message shows it
#'
#' @param v Vector: One value.
#'
#' @return Character: Text in quotes, a missing value as "a missing value".
#'
#' @author EDG
#' @keywords internal
#' @noRd
value_held <- function(v) {
  if (is.na(v)) {
    "a missing value"
  } else if (is.character(v) || is.factor(v)) {
    paste0("'", as.character(v), "'")
  } else if (is.numeric(v) && !is.object(v)) {
    chart_text(v)
  } else {
    format(v)
  }
} # /rtemis.draw::value_held


# %% type_held ----
#' What a column holds, as a message names it
#'
#' @param v Vector: The column.
#'
#' @return Character.
#'
#' @author EDG
#' @keywords internal
#' @noRd
type_held <- function(v) {
  if (is_time_axis(v)) {
    "dates or times"
  } else if (is.numeric(v)) {
    "numbers"
  } else if (is.factor(v)) {
    "a factor"
  } else if (is.logical(v)) {
    "TRUE and FALSE"
  } else {
    "text"
  }
} # /rtemis.draw::type_held


# %% held_in ----
#' The sentence that names the column and the row of a wrong value
#'
#' A `draw_*()` function names the columns of its vectors itself, with a leading
#' dot (".zt"); the sentence then names the row alone.
#'
#' @param v Vector: The column's values.
#' @param row Integer: The row.
#' @param column Character: The column's name.
#'
#' @return Character.
#'
#' @author EDG
#' @keywords internal
#' @noRd
held_in <- function(v, row, column) {
  held <- value_held(v[row])
  if (startsWith(column, ".")) {
    paste0(" It held ", held, " in row ", row, ".")
  } else {
    paste0(" Column '", column, "' held ", held, " in row ", row, ".")
  }
} # /rtemis.draw::held_in


# %% check_numbers ----
#' Stop where a column holds anything but the numbers a chart needs
#'
#' @param data Optional Data frame or Named list: The chart data.
#' @param column Optional Character: The column.
#' @param argument Character: The argument that names it.
#' @param what Character: What each row must hold.
#' @param ok Function: Tells which finite numbers the chart takes.
#' @param rows Logical: The rows that are drawn.
#' @param missing Logical: Whether a missing value is allowed.
#' @param advice Character: The sentences after the message.
#'
#' @return `NULL`, invisibly.
#'
#' @author EDG
#' @keywords internal
#' @noRd
check_numbers <- function(
  data,
  column,
  argument,
  what = "a finite number",
  ok = function(v) TRUE,
  rows = TRUE,
  missing = FALSE,
  advice = ""
) {
  v <- config_column(data, column, argument)
  if (is.null(v)) {
    return(invisible())
  }
  right <- if (is.numeric(v)) is.finite(v) & ok(v) else FALSE
  if (missing) {
    right <- right | is.na(v)
  }
  wrong <- which(rep_len(rows & !right, length(v)))
  if (length(wrong)) {
    abort_data(
      "`",
      argument,
      "` must hold ",
      what,
      if (missing) " or a missing value",
      " in every row.",
      held_in(v, wrong[[1L]], column),
      advice
    )
  }
  invisible()
} # /rtemis.draw::check_numbers


# %% check_named ----
#' Stop where a column that names the parts of a chart misses a name
#'
#' @inheritParams check_numbers
#' @param what Character: What each row must name.
#'
#' @return `NULL`, invisibly.
#'
#' @author EDG
#' @keywords internal
#' @noRd
check_named <- function(data, column, argument, what) {
  v <- config_column(data, column, argument)
  if (anyNA(v)) {
    abort_data(
      "`",
      argument,
      "` must name ",
      what,
      " in every row.",
      held_in(v, which(is.na(v))[[1L]], column)
    )
  }
  invisible()
} # /rtemis.draw::check_named


# %% check_parts ----
#' Stop where the values of a whole's parts have no positive sum
#'
#' A pie, a funnel, a treemap, and a sunburst draw each value as its share of
#' the sum.
#'
#' @inheritParams check_numbers
#'
#' @return `NULL`, invisibly.
#'
#' @author EDG
#' @keywords internal
#' @noRd
check_parts <- function(data, column, argument) {
  check_numbers(
    data,
    column,
    argument,
    "a finite number of 0 or more",
    ok = function(v) v >= 0
  )
  v <- config_column(data, column, argument)
  if (!is.null(v) && !any(v > 0)) {
    abort_data(
      "`",
      argument,
      "` must hold at least one number above 0. ",
      if (length(v)) "Every value was 0." else "It was empty."
    )
  }
  invisible()
} # /rtemis.draw::check_parts


# %% check_one_row ----
#' Stop where two rows of a line or a set of bars share one place
#'
#' A line joins one value for each x, and a bar has one length.
#'
#' @param config [LineConfig] or [BarConfig].
#' @param data Data frame or Named list: The rows to draw, after `aggregate`.
#'
#' @return `NULL`, invisibly.
#'
#' @author EDG
#' @keywords internal
#' @noRd
check_one_row <- function(config, data) {
  x <- config_column(data, config@x, "x")
  if (is.null(x)) {
    return(invisible())
  }
  key <- if (is_time_axis(x)) time_axis_ms(x) else chart_numbers(x)
  # Increasing values, the common case, hold none twice.
  if (is.numeric(key) && isFALSE(is.unsorted(key, strictly = TRUE))) {
    return(invisible())
  }
  key <- match(key, key)
  placed <- !is.na(x) & !is.infinite(if (is.numeric(x)) x else 0)
  group <- config_column(data, config@group, "group")
  if (!is.null(group)) {
    g <- chart_numbers(group)
    placed <- placed & !is.na(group)
    # One number for each pair of a group and an x.
    key <- (match(g, g) - 1) * length(x) + key
  }
  key <- key[placed]
  again <- anyDuplicated(key)
  if (!again) {
    return(invisible())
  }
  at <- which(placed)[c(match(key[[again]], key), again)]
  line <- S7::S7_inherits(config, LineConfig)
  # `aggregate` keeps one row for each band beside each x.
  if (line && config@aggregate != "none") {
    abort_data(
      "`blocks` must hold one value for each `x`, since it shades bands along ",
      "`x`. At `x` = ",
      value_held(x[at[[1L]]]),
      " it held ",
      value_held(data[[config@blocks]][at[[1L]]]),
      " and ",
      value_held(data[[config@blocks]][at[[2L]]]),
      "."
    )
  }
  abort_data(
    "`x` must hold each value once",
    if (!is.null(group)) " in a group",
    if (line) {
      ", since a line has one point for each `x`. "
    } else {
      ", since each value has one bar. "
    },
    value_held(x[at[[1L]]]),
    " was in rows ",
    at[[1L]],
    " and ",
    at[[2L]],
    if (!is.null(group)) {
      paste0(" of group ", value_held(group[at[[1L]]]))
    },
    ". Combine such rows with `aggregate`, for example `aggregate = \"mean\"`",
    if (is.null(group)) ", or set `group`",
    "."
  )
} # /rtemis.draw::check_one_row


# %% check_aspect ----
#' Stop where an axis has no units to compare with those of the other
#'
#' `equal_axes` compares the units of the two axes, which a date and a category
#' do not share with a number. `square` takes axes of any type.
#'
#' @param config [LineConfig] or [ScatterConfig].
#' @param x Optional Vector: The x column.
#'
#' @return `NULL`, invisibly.
#'
#' @author EDG
#' @keywords internal
#' @noRd
check_aspect <- function(config, x) {
  if (is.null(x) || is.numeric(x)) {
    return(invisible())
  }
  if (config@equal_axes) {
    abort_data(
      "`x` must hold numbers with `equal_axes = TRUE`. It held ",
      type_held(x),
      ". Leave `equal_axes` out."
    )
  }
  invisible()
} # /rtemis.draw::check_aspect


# %% check_scale ----
#' Stop where a column has no place on a scale of numbers or times
#'
#' @inheritParams check_numbers
#'
#' @return `NULL`, invisibly.
#'
#' @author EDG
#' @keywords internal
#' @noRd
check_scale <- function(data, column, argument) {
  v <- config_column(data, column, argument)
  if (!is.null(v) && !is.numeric(v) && !is_time_axis(v)) {
    abort_data(
      "`",
      argument,
      "` must hold numbers, dates, or times. It held ",
      type_held(v),
      "."
    )
  }
  invisible()
} # /rtemis.draw::check_scale


# %% check_open_limits ----
#' Stop where limits with an open end leave no axis
#'
#' @param limits Optional Numeric: Limits of an axis, of which one may be `NA`.
#' @param values Optional Vector: The numbers or times that the axis shows.
#' @param argument Character: The argument that holds the limits.
#' @param pad Numeric `[0, Inf)`: Share of the range on each side of the values.
#' @param from_zero Logical: Whether the axis holds zero.
#'
#' @return `NULL`, invisibly.
#'
#' @author EDG
#' @keywords internal
#' @noRd
check_open_limits <- function(
  limits,
  values,
  argument,
  pad = DEFAULT_PAD,
  from_zero = FALSE
) {
  if (is.null(limits) || !anyNA(limits)) {
    return(invisible())
  }
  if (is_time_axis(values)) {
    values <- time_axis_ms(values)
  }
  values <- values[is.finite(values)]
  if (length(values)) {
    derive <- if (from_zero) calc_limits_from_zero else calc_limits
    fill_limits(limits, derive(values, pad), argument)
  }
  invisible()
} # /rtemis.draw::check_open_limits


# %% check_points ----
#' Stop where the columns of a scatter chart do not fit its scales
#'
#' @param config [ScatterConfig].
#' @param data Optional Data frame or Named list: The chart data.
#'
#' @return `NULL`, invisibly.
#'
#' @author EDG
#' @keywords internal
#' @noRd
check_points <- function(config, data) {
  for (argument in c("x", "size", "color")) {
    check_scale(data, prop(config, argument), argument)
  }
  check_aspect(config, config_column(data, config@x, "x"))
  # A fit extends the axes to its curves, which the builder alone knows.
  if (is.null(config@fit) && !(config@square && config@equal_axes)) {
    check_open_limits(
      config@xlim,
      config_column(data, config@x, "x"),
      "xlim",
      config@pad
    )
    check_open_limits(
      config@ylim,
      unlist(data[config@y], use.names = FALSE),
      "ylim",
      config@pad
    )
  }
  size <- config_column(data, config@size, "size")
  negative <- which(size < 0)
  if (length(negative)) {
    abort_data(
      "`size` must hold numbers of 0 or more: the area of a point shows it.",
      held_in(size, negative[[1L]], config@size)
    )
  }
  invisible()
} # /rtemis.draw::check_points


# %% check_line ----
#' Stop where the members of a line chart do not fit its x and its bands
#'
#' @param config [LineConfig].
#' @param rows Data frame: The rows of `line_rows()`.
#'
#' @return `NULL`, invisibly.
#'
#' @author EDG
#' @keywords internal
#' @noRd
check_line <- function(config, rows) {
  x <- config_column(rows, config@x, "x")
  if (is.null(x)) {
    return(invisible())
  }
  if (!is.null(config@xlim) && !is.numeric(x) && !is_time_axis(x)) {
    abort_data(
      "`x` must hold numbers, dates, or times with `xlim`. It held ",
      type_held(x),
      ". Leave `xlim` out."
    )
  }
  check_aspect(config, x)
  check_one_row(config, rows)
  if (!(config@square && config@equal_axes)) {
    check_open_limits(config@xlim, x, "xlim", config@pad)
    # The builder knows the sums of a stack and the curves of a fit.
    if (is.null(config@fit) && !config@stack) {
      check_open_limits(
        config@ylim,
        unlist(rows[config@y], use.names = FALSE),
        "ylim",
        config@pad,
        from_zero = config@area
      )
    }
  }
  blocks <- config_column(rows, config@blocks, "blocks")
  if (!is.null(blocks)) {
    n <- length(unique(chart_text(blocks[!is.na(blocks)])))
    if (length(config@block_color) != n) {
      abort_data(
        "`block_color` must hold one color for each value of `blocks`, ",
        n,
        " in all, not ",
        length(config@block_color),
        "."
      )
    }
  }
  invisible()
} # /rtemis.draw::check_line


# %% check_polygons ----
#' Stop where a group of a radar chart is not one polygon
#'
#' @param config [RadarConfig].
#' @param data Data frame or Named list: The chart data.
#'
#' @return `NULL`, invisibly.
#'
#' @author EDG
#' @keywords internal
#' @noRd
check_polygons <- function(config, data) {
  group <- config_column(data, config@group, "group")
  first <- config_column(data, config@indicators[[1L]], "indicators")
  if (is.null(first)) {
    return(invisible())
  }
  of <- if (is.null(group)) rep("", length(first)) else chart_text(group)
  drawn <- !is.na(of)
  one <- config@aggregate == "none"
  again <- anyDuplicated(of[drawn])
  if (one && again) {
    rows <- which(drawn)[c(match(of[drawn][[again]], of[drawn]), again)]
    abort_data(
      if (is.null(group)) {
        "Without `group`, a radar chart must have one row of data. It had "
      } else {
        "`group` must name each group in one row. "
      },
      if (is.null(group)) {
        paste0(length(first), ". Set `group`, or combine")
      } else {
        paste0(
          value_held(group[rows[[1L]]]),
          " was in rows ",
          rows[[1L]],
          " and ",
          rows[[2L]],
          ". Combine"
        )
      },
      " the rows with `aggregate`, for example `aggregate = \"mean\"`."
    )
  }
  for (name in config@indicators) {
    check_numbers(
      data,
      name,
      "indicators",
      rows = drawn,
      missing = !one
    )
    v <- config_column(data, name, "indicators")
    empty <- setdiff(of[drawn], of[drawn & is.finite(v)])
    if (length(empty)) {
      abort_data(
        "`indicators` must hold a finite number for each group. Column '",
        name,
        "' held none",
        if (!is.null(group)) paste0(" for group '", empty[[1L]], "'"),
        "."
      )
    }
  }
  invisible()
} # /rtemis.draw::check_polygons


# %% check_links ----
#' Stop where a table of links draws no Sankey diagram
#'
#' A diagram has a direction, so its links form no cycle.
#'
#' @param config [SankeyConfig].
#' @param data Optional Data frame or Named list: The table of links.
#'
#' @return `NULL`, invisibly.
#'
#' @author EDG
#' @keywords internal
#' @noRd
check_links <- function(config, data) {
  from <- config_column(data, config@source, "source")
  to <- config_column(data, config@target, "target")
  if (is.null(from) || is.null(to)) {
    return(invisible())
  }
  if (!length(from)) {
    abort_data("The table of links must have at least one row. It was empty.")
  }
  check_named(data, config@source, "source", "a node")
  check_named(data, config@target, "target", "a node")
  check_numbers(
    data,
    config@value,
    "value",
    "a finite number of 0 or more",
    ok = function(v) v >= 0
  )
  cycle <- link_cycle(chart_text(from), chart_text(to))
  if (!is.null(cycle)) {
    abort_data(
      "The links must not lead from a node back to itself. They held ",
      paste0("'", cycle, "'", collapse = " to "),
      "."
    )
  }
  invisible()
} # /rtemis.draw::check_links


# %% link_cycle ----
#' A cycle among links
#'
#' Nodes that no link enters are removed until none is left or each node left
#' has a link from another one left; following those back finds a cycle.
#'
#' @param from Character: The node each link leaves.
#' @param to Character: The node it enters.
#'
#' @return Character: The nodes of a cycle in the direction of its links, the
#'   first repeated at the end; `NULL` without one.
#'
#' @author EDG
#' @keywords internal
#' @noRd
link_cycle <- function(from, to) {
  repeat {
    kept <- from %in% to
    if (all(kept)) {
      break
    }
    from <- from[kept]
    to <- to[kept]
  }
  if (!length(from)) {
    return(NULL)
  }
  path <- from[[1L]]
  repeat {
    before <- from[[match(path[[1L]], to)]]
    path <- c(before, path)
    end <- match(before, path[-1L])
    if (!is.na(end)) {
      return(path[seq_len(end + 1L)])
    }
  }
} # /rtemis.draw::link_cycle


# %% check_hierarchy ----
#' Stop where a table forms no tree
#'
#' Each row's path is its values of `levels` up to the first missing one. The
#' value of a node with children is their sum, so no row ends at such a node.
#'
#' @param config [TreemapConfig] or [SunburstConfig].
#' @param data Optional Data frame or Named list: The table.
#'
#' @return `NULL`, invisibly.
#'
#' @author EDG
#' @keywords internal
#' @noRd
check_hierarchy <- function(config, data) {
  names <- config@levels
  check_named(data, names[[1L]], "levels", "a node of the first level")
  first <- config_column(data, names[[1L]], "levels")
  if (is.null(first)) {
    return(invisible())
  }
  if (!length(first)) {
    abort_data("The table must have at least one row. It was empty.")
  }
  check_parts(data, config@value, "value")
  node <- match(chart_text(first), chart_text(first))
  live <- rep(TRUE, length(first))
  for (name in names[-1L]) {
    text <- chart_text(config_column(data, name, "levels"))
    deeper <- live & !is.na(text)
    ended <- which(live & !deeper & node %in% node[deeper])
    if (length(ended)) {
      row <- ended[[1L]]
      child <- which(deeper & node == node[[row]])[[1L]]
      abort_data(
        "`levels` must lead each row to a node without children. Row ",
        row,
        " held a missing value in column '",
        name,
        "', but its node had the child '",
        text[[child]],
        "' in row ",
        child,
        ". Give row ",
        row,
        " a value in that column, such as \"Other\", or leave the row out."
      )
    }
    live <- deeper
    path <- paste(node, text)
    path[!live] <- NA
    node <- match(path, path)
  }
  invisible()
} # /rtemis.draw::check_hierarchy


# %% check_tree_cut ----
#' Stop where a heatmap colors the clusters of a tree it does not draw
#'
#' @param config [HeatmapConfig].
#' @param data Named list: The data of `heatmap_data()`.
#'
#' @return `NULL`, invisibly.
#'
#' @author EDG
#' @keywords internal
#' @noRd
check_tree_cut <- function(config, data) {
  for (side in c("row", "col")) {
    argument <- paste0(side, "_cut")
    cut <- prop(config, argument)
    if (is.null(cut)) {
      next
    }
    tree <- data[[paste0(side, "_tree")]]
    if (is.null(tree) || !prop(config, paste0("show_", side, "_dendro"))) {
      abort_data(
        "`",
        argument,
        "` must be left out of a heatmap without a ",
        if (side == "row") "row" else "column",
        " tree, whose branches it colors. Set `cluster_",
        side,
        "s = TRUE`",
        if (!is.null(tree)) paste0(" and `show_", side, "_dendro = TRUE`"),
        "."
      )
    }
    n <- length(tree[["order"]])
    if (cut > n) {
      abort_data(
        "`",
        argument,
        "` must be a number of clusters from 1 to ",
        n,
        ", the number of ",
        if (side == "row") "rows" else "columns",
        " clustered, not ",
        cut,
        "."
      )
    }
  }
  invisible()
} # /rtemis.draw::check_tree_cut


# %% check_times ----
#' Stop where a time series chart has nothing to draw or a wrong flag
#'
#' @param config [TimeSeriesConfig].
#' @param data Optional Data frame or Named list: The chart data.
#'
#' @return `NULL`, invisibly.
#'
#' @author EDG
#' @keywords internal
#' @noRd
check_times <- function(config, data) {
  x <- config_column(data, config@x, "x")
  if (is.null(x)) {
    return(invisible())
  }
  second <- config_column(data, config@x2, "x2")
  for (name in c("x", if (!is.null(second)) "x2")) {
    check_scale(data, prop(config, name), name)
  }
  if (!is.null(second) && is_time_axis(x) != is_time_axis(second)) {
    abort_data(
      "`x2` must hold ",
      type_held(x),
      ", as `x` does. It held ",
      type_held(second),
      "."
    )
  }
  group <- config_column(data, config@group, "group")
  drawn <- FALSE
  for (argument in c("y", "y2")) {
    at <- if (argument == "y2" && !is.null(second)) second else x
    placed <- !is.na(at) & (is.null(group) | !is.na(group %||% at))
    for (name in prop(config, argument)) {
      check_numbers(data, name, argument, missing = TRUE)
      drawn <- drawn || any(placed & !is.na(data[[name]]))
    }
  }
  if (!drawn) {
    abort_data(
      "`x` and `y` must hold a value in at least one common row. Every row ",
      "missed one of them",
      if (!is.null(group)) " or its group",
      "."
    )
  }
  check_open_limits(config@xlim, x, "xlim")
  check_open_limits(
    config@ylim,
    unlist(data[config@y], use.names = FALSE),
    "ylim"
  )
  check_numbers(data, config@zt, "zt")
  check_numbers(
    data,
    config@shade_bin,
    "shade_bin",
    "0 or 1",
    ok = function(v) v %in% c(0, 1)
  )
  invisible()
} # /rtemis.draw::check_times
