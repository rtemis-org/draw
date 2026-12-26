# charts.R
# ::rtemis.draw::
# 2026- EDG rtemis.org

# Times every chart type at small, usual, and large sizes of research data in
# R, and writes the page of each case for `bench/charts.mjs`, which times the
# builder and the drawing in a headless browser.
#
# Run on a quiet computer, with the package to measure on the library path:
#   Rscript bench/charts.R <output directory> [pattern of case names]
#   node bench/charts.mjs <output directory> [another output directory ...]
#
# Writes `<output directory>/r.csv`, one row per case:
#   draw_s      the draw_*() call: the checks, the statistics, the data as JSON
#   html_s      the widget written as an HTML page
#   peak_mb     the highest R memory during the call, above the memory before it
#   data_mb     the chart's data as JSON
#   html_mb     the saved page, without the shared JavaScript libraries
#
# Each time is the median of three runs, or one run where a run takes over 5 s.

library(rtemis.draw)

args <- commandArgs(trailingOnly = TRUE)
stopifnot("Name an output directory." = length(args) >= 1L)
dir.create(args[[1L]], recursive = TRUE, showWarnings = FALSE)
out <- normalizePath(args[[1L]])
pattern <- if (length(args) > 1L) args[[2L]] else "."

# %% data ----
# Each generator starts from one seed, so every library draws the same data.
groups <- function(n, k = 3L) {
  factor(rep_len(sprintf("Group %02d", seq_len(k)), n))
}
normal <- function(n) {
  set.seed(2026)
  stats::rnorm(n)
}
points <- function(n) {
  x <- normal(n)
  list(x = x, y = 0.6 * x + stats::rnorm(n))
}
matrix_of <- function(k) {
  x <- matrix(normal(k * k), k)
  dimnames(x) <- list(paste0("Row", seq_len(k)), paste0("Col", seq_len(k)))
  x
}
genes <- function(n) {
  estimate <- normal(n)
  list(
    x = estimate,
    p = 2 * stats::pnorm(-abs(estimate * 3 + stats::rnorm(n))),
    names = paste0("Gene", seq_len(n))
  )
}
# Follow-up in days, censored at a uniform time; `whole` rounds up to days, as
# a registry records them.
patients <- function(n, whole) {
  set.seed(2026)
  arm <- groups(n, 2L)
  event <- stats::rexp(n, ifelse(arm == "Group 01", 1 / 900, 1 / 1400))
  censor <- stats::runif(n, 0, 3650)
  time <- pmin(event, censor)
  data.frame(
    time = if (whole) ceiling(time) else time,
    status = as.integer(event <= censor),
    arm = arm
  )
}
survfit_of <- function(n, whole = TRUE) {
  data <- patients(n, whole)
  survival::survfit(survival::Surv(time, status) ~ arm, data = data)
}
classifier <- function(n) {
  set.seed(2026)
  y <- factor(sample(c("control", "case"), n, TRUE))
  list(y = y, p = stats::plogis(stats::rnorm(n, ifelse(y == "case", 1, -1))))
}
signal <- function(n, rate = 1000) {
  t <- seq_len(n) / rate
  sin(2 * pi * 50 * t) + 0.3 * normal(n)
}
network_edges <- function(n) {
  set.seed(2026)
  data.frame(
    source = paste0("N", sample.int(n, 2L * n, TRUE)),
    target = paste0("N", sample.int(n, 2L * n, TRUE))
  ) |>
    unique() |>
    subset(source != target)
}
tasks <- function(n) {
  data.frame(
    label = paste("Task", seq_len(n)),
    start = seq_len(n),
    end = seq_len(n) + 5
  )
}
hierarchy <- function(k) {
  data.frame(
    level = rep(paste("Class", seq_len(k)), each = k),
    item = paste("Item", seq_len(k * k)),
    value = seq_len(k * k)
  )
}
flows <- function(n) {
  pairs <- expand.grid(source = seq_len(n), target = seq_len(n))
  data.frame(
    source = paste("From", pairs[["source"]]),
    target = paste("To", pairs[["target"]]),
    value = seq_len(n * n)
  )
}
sequence_of <- function(n) {
  set.seed(2026)
  paste(
    sample(strsplit("ACDEFGHIKLMNPQRSTVWY", "")[[1L]], n, TRUE),
    collapse = ""
  )
}

# %% cases ----
# A case is a function that returns a call: the data is made outside the
# measured time.
cases <- list()
add <- function(name, sizes, prepare, draw) {
  for (size in sizes) {
    local({
      n <- size
      id <- paste(name, format(n, scientific = FALSE, trim = TRUE), sep = "-")
      cases[[id]] <<- function() {
        data <- prepare(n)
        function() draw(data)
      }
    })
  }
}

add(
  "scatter",
  c(3e3, 1e5, 1e6),
  points,
  function(d) draw_scatter(d[["x"]], d[["y"]])
)
add(
  "scatter_groups",
  c(1e3, 1e5, 1e6),
  function(n) c(points(n), list(g = groups(n))),
  function(d) draw_scatter(d[["x"]], d[["y"]], group = d[["g"]])
)
add(
  "scatter_groups50",
  1e5,
  function(n) c(points(n), list(g = groups(n, 50L))),
  function(d) draw_scatter(d[["x"]], d[["y"]], group = d[["g"]])
)
add(
  "scatter_size",
  c(1e3, 1e5),
  function(n) c(points(n), list(s = stats::runif(n))),
  function(d) draw_scatter(d[["x"]], d[["y"]], size = d[["s"]])
)
add(
  "scatter_rug",
  c(1e3, 1e5),
  points,
  function(d) draw_scatter(d[["x"]], d[["y"]], rug = TRUE)
)
add(
  "scatter_fit",
  c(1e3, 1e5),
  points,
  function(d) draw_scatter(d[["x"]], d[["y"]], fit = "gam", se = TRUE)
)
add(
  "line",
  c(1e3, 1e5, 1e6),
  function(n) list(x = seq_len(n), y = cumsum(normal(n))),
  function(d) draw_line(d[["x"]], d[["y"]])
)
add(
  "bar",
  c(10, 50, 1000),
  function(n) list(x = paste("Class", seq_len(n)), y = abs(normal(n))),
  function(d) draw_bar(d[["x"]], d[["y"]])
)
add(
  "boxplot_groups50",
  c(1e3, 1e5, 1e6),
  function(n) split(normal(n), groups(n, 50L)),
  function(d) draw_boxplot(d)
)
add(
  "boxplot_points",
  c(1e3, 1e5),
  function(n) split(normal(n), groups(n)),
  function(d) draw_boxplot(d, boxpoints = "all")
)
add(
  "violin",
  c(1e3, 1e5, 1e6),
  function(n) split(normal(n), groups(n)),
  function(d) draw_violin(d)
)
add(
  "histogram",
  c(1e3, 1e5, 1e6),
  normal,
  function(d) draw_histogram(d)
)
add(
  "density",
  c(1e3, 1e5, 1e6),
  normal,
  function(d) draw_density(d)
)
add(
  "heatmap",
  c(50, 300, 1000),
  matrix_of,
  function(d) draw_heatmap(d, cluster_rows = FALSE, cluster_cols = FALSE)
)
add(
  "heatmap_clustered",
  c(50, 300, 1000),
  matrix_of,
  function(d) draw_heatmap(d)
)
add(
  "spectrogram",
  c(1e4, 1e5, 1e6),
  signal,
  function(d) draw_spectrogram(d, sample_rate = 1000)
)
add(
  "volcano",
  c(1e3, 3e4, 1e5),
  genes,
  function(d) draw_volcano(d[["x"]], d[["p"]], d[["names"]])
)
add(
  "manhattan",
  c(1e3, 3e4),
  genes,
  function(d) draw_manhattan(d[["x"]], d[["p"]], d[["names"]])
)
add(
  "pairs_5",
  c(150, 1e4, 1e5),
  function(n) as.data.frame(matrix(normal(n * 5), n)),
  function(d) draw_pairs(d)
)
add(
  "survival_days",
  c(1e3, 1e4, 1e5),
  survfit_of,
  function(d) draw_survfit(d)
)
add(
  "survival_continuous",
  c(1e3, 1e4, 1e5),
  function(n) survfit_of(n, FALSE),
  function(d) draw_survfit(d)
)
add(
  "roc",
  c(1e3, 1e5, 1e6),
  classifier,
  function(d) draw_roc(d[["y"]], d[["p"]], positive = "case")
)
add(
  "pr",
  c(1e3, 1e5, 1e6),
  classifier,
  function(d) draw_pr(d[["y"]], d[["p"]], positive = "case")
)
add(
  "calibration",
  c(1e3, 1e5, 1e6),
  classifier,
  function(d) draw_calibration(d[["y"]], d[["p"]], positive = "case")
)
add(
  "timeseries",
  c(1e3, 1e5, 1e6),
  function(n) {
    list(
      x = cumsum(normal(n)),
      t = as.POSIXct("2024-01-01", "UTC") + seq_len(n)
    )
  },
  function(d) draw_ts(d[["x"]], d[["t"]])
)
add(
  "scatter3d",
  c(1e3, 1e5),
  function(n) c(points(n), list(z = stats::rnorm(n))),
  function(d) draw_scatter3d(d[["x"]], d[["y"]], d[["z"]])
)
add(
  "network",
  c(100, 1000, 5000),
  network_edges,
  function(d) draw_network(d)
)
add("gantt", c(20, 1000), tasks, function(d) draw_gantt(d))
add("treemap", c(5, 50), hierarchy, function(d) {
  draw_treemap(d, levels = c("level", "item"), value = "value")
})
add("sunburst", c(5, 50), hierarchy, function(d) {
  draw_sunburst(d, levels = c("level", "item"), value = "value")
})
add(
  "pie",
  c(5, 50),
  function(n) list(v = seq_len(n), l = paste("Class", seq_len(n))),
  function(d) draw_pie(d[["v"]], d[["l"]])
)
add(
  "funnel",
  c(5, 50),
  function(n) list(v = seq_len(n), l = paste("Class", seq_len(n))),
  function(d) draw_funnel(d[["v"]], d[["l"]])
)
add(
  "radar",
  c(1e3, 1e5),
  function(n) data.frame(matrix(abs(normal(n * 5)), n), g = groups(n)),
  function(d) {
    draw_radar(d, indicators = names(d)[1:5], group = "g", aggregate = "mean")
  }
)
add("sankey", c(5, 30), flows, function(d) draw_sankey(d))
add(
  "confusion",
  c(1e3, 1e5),
  function(n) {
    set.seed(2026)
    list(
      y = factor(sample(sprintf("Class %02d", 1:10), n, TRUE)),
      p = factor(sample(sprintf("Class %02d", 1:10), n, TRUE))
    )
  },
  function(d) draw_confusion(d[["y"]], d[["p"]])
)
add(
  "choropleth",
  3,
  function(n) {
    data.frame(id = c("USA", "CAN", "MEX")[seq_len(n)], value = seq_len(n))
  },
  function(d) draw_choropleth(d, location = "id", value = "value")
)
add("protein", c(100, 2000), sequence_of, function(d) draw_protein(d))


# %% measure ----
seconds <- function(expr) system.time(expr)[["elapsed"]]

# The median of three runs; a run over 5 s is taken once.
repeated <- function(run) {
  first <- seconds(run())
  if (first > 5) {
    return(first)
  }
  stats::median(c(first, seconds(run()), seconds(run())))
}

# Bytes of the data the page receives: the build request's JSON text, or, for a
# network or a map, whose widget takes a scene, the scene as JSON.
data_size <- function(x) {
  data <- x[["build"]][["data"]]
  if (is.null(data)) {
    data <- jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", force = TRUE)
  }
  nchar(data, "bytes")
}

measure <- function(id) {
  run <- cases[[id]]()
  invisible(gc(reset = TRUE))
  before <- sum(gc()[, 2L])
  widget <- run()
  # The last column of gc() is the highest memory in MB since the reset.
  used <- gc()
  peak <- sum(used[, ncol(used)]) - before
  draw_s <- repeated(run)
  widget[["sizingPolicy"]][["padding"]] <- 0
  widget[["width"]] <- widget[["width"]] %||% 900
  page <- file.path(out, paste0(id, ".html"))
  html_s <- seconds(htmlwidgets::saveWidget(
    widget,
    page,
    selfcontained = FALSE,
    libdir = "lib"
  ))
  row <- data.frame(
    case = id,
    draw_s = draw_s,
    html_s = html_s,
    peak_mb = peak,
    data_mb = data_size(widget[["x"]]) / 1e6,
    html_mb = file.size(page) / 1e6
  )
  print(row, digits = 3L, row.names = FALSE)
  row
} # /measure


ids <- grep(pattern, names(cases), value = TRUE)
# The first draw loads the namespaces a chart needs.
invisible(draw_scatter(1:3, 1:3))
failed <- function(id) {
  function(e) {
    message(id, ": ", conditionMessage(e))
    data.frame(
      case = id,
      draw_s = NA,
      html_s = NA,
      peak_mb = NA,
      data_mb = NA,
      html_mb = NA
    )
  }
}
rows <- lapply(ids, function(id) tryCatch(measure(id), error = failed(id)))
utils::write.csv(
  do.call(rbind, rows),
  file.path(out, "r.csv"),
  row.names = FALSE
)
