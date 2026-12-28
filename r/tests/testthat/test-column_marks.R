# test-column_marks.R
# The marks of the members that name a column of the data.

# One small table for every chart that binds one, and the columns of each chart.
column_table <- data.frame(
  key = c("CA", "NY", "TX"),
  name = c("a", "b", "c"),
  other = c("b", "c", "d"),
  n = c(1, 2, 3),
  share = c(0.2, 0.5, 0.9),
  rate = c(0, 0.5, 1),
  outcome = c(0, 1, 1),
  flag = c(0, 1, 0),
  whole = c(3L, 2L, 1L),
  none = c(0, 0, 0),
  first = as.Date("2026-01-01") + 0:2,
  last = as.Date("2026-01-03") + 0:2,
  fixed = c(0.5, 0.5, 0.5),
  one = c("u", "u", "u"),
  pooled = c("aggregate", "aggregate", "aggregate")
)
column_charts <- list(
  bar = list(x = "name", y = "n", group = "one"),
  boxplot = list(x = "n", group = "one", observation = "name"),
  calibration = list(
    observed = "outcome",
    probability = "share",
    group = "one"
  ),
  choropleth = list(location = "key", value = "n", tooltip = "name"),
  confusion = list(
    reference = "name",
    predicted = "name",
    count = "whole",
    panel = "one"
  ),
  density = list(x = "n", group = "one"),
  funnel = list(values = "n", labels = "name"),
  gantt = list(
    label = "name",
    start = "first",
    end = "last",
    group = "one",
    tooltip = "name",
    border = "flag"
  ),
  histogram = list(x = "n", group = "one"),
  line = list(x = "n", y = "share", group = "one", blocks = "one"),
  pairs = list(variables = c("n", "share"), group = "one"),
  pie = list(values = "n", labels = "name"),
  pr = list(
    recall = "rate",
    precision = "share",
    ap = "fixed",
    prevalence = "fixed",
    class_label = "one",
    split = "one",
    fold = "pooled",
    omitted = "none"
  ),
  radar = list(indicators = c("n", "share"), group = "name"),
  roc = list(
    fpr = "rate",
    tpr = "rate",
    auc = "fixed",
    class_label = "one",
    split = "one",
    fold = "pooled",
    omitted = "none"
  ),
  sankey = list(source = "name", target = "other", value = "n"),
  scatter = list(
    x = "n",
    y = "share",
    size = "n",
    group = "one",
    color = "n",
    hover = "name"
  ),
  scatter3d = list(x = "n", y = "share", z = "outcome", group = "one"),
  significance = list(
    estimate = "n",
    p_value = "share",
    label = "name",
    group = "one"
  ),
  sunburst = list(levels = c("one", "name"), value = "n"),
  survival = list(
    time = "n",
    survival = "fixed",
    group = "one",
    lower = "fixed",
    upper = "fixed",
    n_censor = "none",
    n_risk = "whole"
  ),
  timeseries = list(
    x = "n",
    y = "share",
    group = "one",
    x2 = "n",
    zt = "n",
    shade_bin = "flag",
    y2 = "share"
  ),
  treemap = list(levels = c("one", "name"), value = "n")
)
# The columns beside a member that the chart does not take with all the others.
column_partners <- list(
  line = list(blocks = c("x", "y")),
  scatter = list(color = c("x", "y", "size")),
  timeseries = list(
    group = c("x", "y"),
    x2 = c("x", "y", "y2"),
    y2 = c("x", "y")
  )
)
# What else a chart of these columns needs.
column_settings <- list(
  line = list(block_color = "#dddddd"),
  radar = list(aggregate = "mean")
)

column_marks <- function(type) {
  cls <- chart_registry()[[type]][["cls"]]
  marks <- lapply(cls@properties, prop_extension, "rtemis.draw")
  marks[!vapply(marks, is.null, logical(1L))]
}
# The request for the chart, with one member set to `value` beside the others.
request_with <- function(type, member, value) {
  columns <- column_charts[[type]]
  partners <- column_partners[[type]]
  columns <- columns[
    partners[[member]] %||% setdiff(names(columns), names(partners))
  ]
  columns[[member]] <- value
  # The bounds of a survival curve come in pairs.
  if (is.null(value) && member %in% c("lower", "upper")) {
    columns[c("lower", "upper")] <- NULL
  }
  config <- do.call(
    chart_registry()[[type]][["setup"]],
    c(columns, column_settings[[type]])
  )
  # A pairs chart without `variables` draws every column, and takes no dates.
  dates <- if (type == "pairs") c("first", "last")
  draw(config, data = column_table[setdiff(names(column_table), dates)])
}

test_that("every chart of a table marks the members that name its columns", {
  bound <- Filter(
    function(type) length(column_marks(type)) > 0L,
    names(chart_registry())
  )
  expect_setequal(bound, names(column_charts))
  for (type in bound) {
    marks <- column_marks(type)
    expect_setequal(names(marks), names(column_charts[[!!type]]))
    for (mark in marks) {
      expect_identical(mark[["data_bound"]], "column_names")
    }
  }
})

test_that("a marked member takes a column of the table alone", {
  for (type in names(column_charts)) {
    for (member in names(column_charts[[type]])) {
      value <- column_charts[[type]][[member]]
      info <- paste(type, member)
      expect_no_error(request_with(type, member, value))
      expect_error(
        request_with(type, member, replace(value, length(value), "absent")),
        "names column 'absent'",
        info = info
      )
    }
  }
})

test_that("a chart is drawn without the members it does not require alone", {
  for (type in names(column_charts)) {
    marks <- column_marks(type)
    members <- chart_registry()[[type]][["cls"]]@properties
    for (member in names(marks)) {
      info <- paste(type, member)
      is_required <- isTRUE(marks[[member]][["required_to_draw"]])
      if (!prop_declaration(members[[member]])[["arguments"]][["nullable"]]) {
        expect_true(is_required, info = info)
      } else if (is_required) {
        expect_error(request_with(type, member, NULL), info = info)
      } else {
        expect_no_error(request_with(type, member, NULL))
      }
    }
  }
})

test_that("the published schema holds the marks of a column on its member", {
  members <- chart_schema(
    ScatterConfig,
    id = "scatter",
    title = "scatter",
    description = "scatter"
  )[["properties"]]
  required <- list(data_bound = "column_names", required_to_draw = TRUE)
  expect_identical(members[["x"]][["x-rtemis"]], required)
  expect_identical(members[["y"]][["x-rtemis"]], required)
  expect_null(members[["y"]][["items"]][["x-rtemis"]])
  expect_identical(
    members[["group"]][["x-rtemis"]],
    list(data_bound = "column_names")
  )
  expect_null(members[["title"]][["x-rtemis"]])
  expect_identical(members[["type"]][["x-rtemis"]][["role"]], "constant")
})
