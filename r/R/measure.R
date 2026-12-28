# measure.R
# ::rtemis.draw::
# 2026- EDG rtemis.org

# What a value axis measures: the rows a host combines before an
# @rtemis/draw builder draws them, and the axis name of the measure.

# %% aggregate_rows ----
#' Combine the rows that share their key columns
#'
#' One row per distinct combination of the key columns, in order of first
#' appearance, with each value column summarized by `fn`. Missing values are
#' left out of each summary, and a combination without a value has none, its sum
#' included: a sum of 0 would read as a measured zero. Factor key columns keep
#' their levels, and a missing key is a key of its own, apart from the text
#' "NA". Numbers are compared as the chart holds them (`chart_numbers()`).
#'
#' @param data Data frame: The chart data.
#' @param keys Character: Key columns: a bar's category and group, or a
#'   line's x and group.
#' @param values Character: Value columns.
#' @param fn Optional Character \{"sum", "mean", "median"\}: Summary of the
#'   value columns.
#' @param count Optional Character: Name of a column to hold each
#'   combination's number of rows.
#'
#' @return Data frame: The key and value columns, one row per combination.
#'
#' @author EDG
#' @keywords internal
#' @noRd
aggregate_rows <- function(data, keys, values, fn = NULL, count = NULL) {
  summary <- if (length(values) > 0L) {
    switch(
      fn,
      sum = function(v) if (all(is.na(v))) NA_real_ else sum(v, na.rm = TRUE),
      mean = function(v) {
        if (all(is.na(v))) NA_real_ else mean(v, na.rm = TRUE)
      },
      median = function(v) {
        if (all(is.na(v))) NA_real_ else stats::median(v, na.rm = TRUE)
      }
    )
  }
  columns <- lapply(keys, function(k) chart_numbers(as_doubles(data[[k]])))
  at <- lapply(columns, function(v) match(v, v))
  key <- do.call(paste, at)
  first <- !duplicated(key)
  out <- lapply(seq_along(keys), function(i) {
    columns[[i]][at[[i]]][first]
  })
  names(out) <- keys
  index <- match(key, key[first])
  for (v in values) {
    out[[v]] <- vapply(
      split(data[[v]], factor(index, levels = seq_len(sum(first)))),
      summary,
      numeric(1)
    )
  }
  if (!is.null(count)) {
    out[[count]] <- tabulate(index, nbins = sum(first))
  }
  as.data.frame(out, stringsAsFactors = FALSE, optional = TRUE)
} # /rtemis.draw::aggregate_rows


# %% report_left_out ----
#' Report the rows a chart leaves out for a missing value
#'
#' An infinite position, size, or color has no place either.
#'
#' @param columns Named list: The values of each argument that places a row,
#'   such as `x` and `group`; `NULL` for one that is unset.
#'
#' @return `NULL`, invisibly.
#'
#' @author EDG
#' @keywords internal
#' @noRd
report_left_out <- function(columns) {
  columns <- drop_nulls(columns)
  infinite <- vapply(
    columns,
    function(v) {
      if (is.numeric(v) && !is.object(v)) {
        largest_size(v) == Inf
      } else {
        any(is.infinite(v))
      }
    },
    logical(1L)
  )
  columns <- columns[infinite | vapply(columns, anyNA, logical(1L))]
  if (length(columns)) {
    missing <- lapply(columns, function(v) is.na(v) | is.infinite(v))
    n <- sum(Reduce(`|`, missing))
    msg(
      "Left out",
      n,
      ngettext(n, "row", "rows"),
      if (any(infinite)) "without a finite value of" else "without a value of",
      paste0(paste0("`", names(missing), "`", collapse = " or "), ".")
    )
  }
  invisible()
} # /rtemis.draw::report_left_out


# %% report_infinite ----
#' Report the infinite values a chart takes as missing
#'
#' @param data Data frame or Named list: The chart data as given.
#' @param columns Optional Character: Names of the value columns.
#'
#' @return `NULL`, invisibly.
#'
#' @author EDG
#' @keywords internal
#' @noRd
report_infinite <- function(data, columns) {
  given <- measure_columns(data, columns, keep_infinite = TRUE)
  for (name in intersect(columns, names(data))) {
    x <- given[[name]]
    if (largest_size(x) == Inf) {
      n <- sum(is.infinite(x))
      msg(
        "Took",
        n,
        ngettext(n, "infinite value", "infinite values"),
        "of",
        paste0("'", name, "'"),
        "as missing."
      )
    }
  }
  invisible()
} # /rtemis.draw::report_infinite
