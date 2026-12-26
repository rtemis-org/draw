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
#' included: a sum of 0 would read as a measured zero. Factor key columns keep their levels, and a missing
#' key is a key of its own, apart from the text "NA". Numbers that agree in
#' 15 significant digits, such as 0.3 and 0.1 + 0.2, are one key.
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
  at <- lapply(keys, function(k) {
    v <- data[[k]]
    if (is.double(v) && !is.object(v)) {
      # Whole numbers, such as IDs, keep every digit.
      v <- sprintf("%.*g", ifelse(is.finite(v) & v == round(v), 16L, 15L), v)
    }
    match(v, v)
  })
  key <- do.call(paste, at)
  first <- !duplicated(key)
  out <- lapply(seq_along(keys), function(i) {
    data[[keys[[i]]]][at[[i]]][first]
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
#' Report the rows a chart leaves out for a missing category or position
#'
#' @param data Data frame: The chart data.
#' @param columns Named list: The column of each config member that places a
#'   row, such as `x` and `group`; `NULL` for one that is unset.
#'
#' @return `NULL`, invisibly.
#'
#' @author EDG
#' @keywords internal
#' @noRd
report_left_out <- function(data, columns) {
  missing <- lapply(drop_nulls(columns), function(name) is.na(data[[name]]))
  missing <- Filter(any, missing)
  if (length(missing)) {
    n <- sum(Reduce(`|`, missing))
    msg(
      "Left out",
      n,
      ngettext(n, "row", "rows"),
      "without a value of",
      paste0(paste0("`", names(missing), "`", collapse = " or "), ".")
    )
  }
  invisible()
} # /rtemis.draw::report_left_out


# %% value_label ----
#' Label for a chart's value axis
#'
#' The measure a chart shows, as `@rtemis/draw`'s `valueLabel()` names it:
#' "Count" with `y` unset; one `y` column gives its name, prefixed by the
#' aggregate ("Mean X", "Median X", "Sum of X"); several give the aggregate
#' alone, or none without one, since the series legend names each.
#'
#' @param config [BarConfig] or [LineConfig]: A config with `y` and
#'   `aggregate`.
#'
#' @return Character, or `NULL`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
value_label <- function(config) {
  if (is.null(config@y)) {
    return("Count")
  }
  only <- if (length(config@y) == 1L) config@y
  switch(
    config@aggregate,
    mean = paste(c("Mean", only), collapse = " "),
    median = paste(c("Median", only), collapse = " "),
    sum = if (is.null(only)) "Sum" else paste("Sum of", only),
    only
  )
} # /rtemis.draw::value_label


# %% histogram_value_label ----
#' Label for a histogram's value axis
#'
#' What a bar's height is, as `@rtemis/draw`'s `histogramValueLabel()` names
#' it: the normalization ("Count", "Probability", "Percent", "Density",
#' "Count density"), or the statistic of the x values in a bin, with the
#' column when `x` is one column ("Sum of X", "Mean X", "Minimum X",
#' "Maximum X").
#'
#' @param config [HistogramConfig]: The histogram config.
#'
#' @return Character.
#'
#' @author EDG
#' @keywords internal
#' @noRd
histogram_value_label <- function(config) {
  only <- if (length(config@x) == 1L) config@x
  switch(
    config@bin_stat,
    sum = if (is.null(only)) "Sum" else paste("Sum of", only),
    mean = paste(c("Mean", only), collapse = " "),
    min = paste(c("Minimum", only), collapse = " "),
    max = paste(c("Maximum", only), collapse = " "),
    switch(
      config@normalization,
      count = "Count",
      probability = "Probability",
      percent = "Percent",
      density = "Density",
      count_density = "Count density"
    )
  )
} # /rtemis.draw::histogram_value_label
