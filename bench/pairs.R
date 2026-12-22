# pairs.R
# ::rtemis.draw::
# 2026- EDG rtemis.org

# Times of `draw_pairs()` by number of variables and rows, for the bounds on
# both. Each case is grouped, with three groups.
#
# Run on a quiet computer, with the package to measure on the library path:
#   Rscript bench/pairs.R [path to a Chrome or Chromium binary]
#
# Columns: `request`, the statistics and the JSON in R; `payload_mb`, the JSON
# sent to the page; `svg`, the export through Node.js, start of Node.js
# included; `svg_mb`; `browser`, from the start of the widget's render to the
# first frame drawn on the canvas. Times are in seconds, sizes in MB.
# spec: draw/pairs#rendering

library(rtemis.draw)

args <- commandArgs(trailingOnly = TRUE)
chrome <- if (length(args)) {
  args[[1L]]
} else {
  found <- Sys.glob(
    "/Applications/Google Chrome*.app/Contents/MacOS/Google Chrome*"
  )
  if (length(found)) found[[1L]] else ""
}
out <- tempfile("pairs-bench-")
dir.create(out)

seconds <- function(expr) system.time(expr)[["elapsed"]]

# %% browser_seconds ----
# `HTMLWidgets.staticRender()` runs at DOMContentLoaded, and the first script
# of the page listens before it does. `flush()` paints the canvas at once, so
# the measured time ends before the load event, after which Chrome writes the
# page out.
browser_seconds <- function(widget, name) {
  if (!nzchar(chrome)) {
    return(NA_real_)
  }
  widget <- htmlwidgets::prependContent(
    widget,
    htmltools::tags$head(htmltools::tags$script(htmltools::HTML(
      "document.addEventListener('DOMContentLoaded', () => { window.benchStart = performance.now(); }, true);"
    )))
  )
  widget <- htmlwidgets::onRender(
    widget,
    "function(el) {
      const node = el.matches('[_echarts_instance_]') ? el : el.querySelector('[_echarts_instance_]');
      if (!node) return;
      echarts.getInstanceByDom(node).getZr().flush();
      document.documentElement.setAttribute('data-bench', performance.now() - window.benchStart);
    }"
  )
  page <- file.path(out, paste0(name, ".html"))
  htmlwidgets::saveWidget(widget, page, selfcontained = FALSE)
  dom <- system2(
    chrome,
    c(
      "--headless=new",
      paste0("--user-data-dir=", shQuote(file.path(out, "chrome"))),
      "--window-size=1200,1600",
      "--dump-dom",
      shQuote(paste0("file://", page))
    ),
    stdout = TRUE,
    stderr = FALSE,
    timeout = 60
  )
  value <- regmatches(dom, regexpr('data-bench="[0-9.]+"', dom))
  if (!length(value)) {
    return(NA_real_)
  }
  as.numeric(gsub("[^0-9.]", "", value[[1L]])) / 1000
} # /browser_seconds


# %% measure ----
measure <- function(k, n, method = "pearson") {
  set.seed(2026)
  shared <- stats::rnorm(n)
  x <- as.data.frame(matrix(stats::rnorm(n * k), n) + shared)
  group <- rep_len(c("a", "b", "c"), n)
  request <- seconds(
    widget <- draw_pairs(x, group = group, cor_method = method)
  )
  name <- paste(method, k, n, sep = "-")
  svg <- file.path(out, paste0(name, ".svg"))
  export <- seconds(
    save_drawing(widget, svg, width = 1200, height = 130 * k)
  )
  row <- data.frame(
    method = method,
    variables = k,
    rows = n,
    request = request,
    payload_mb = nchar(widget[["x"]][["build"]][["data"]], "bytes") / 1e6,
    svg = export,
    svg_mb = file.size(svg) / 1e6,
    browser = browser_seconds(widget, name)
  )
  unlink(svg)
  print(row, digits = 3L, row.names = FALSE)
  row
} # /measure


# The first export and the first page load warm the file cache.
invisible(measure(2L, 50L))
cat("--- measured cases\n")
cases <- expand.grid(k = c(5L, 10L, 15L), n = c(150L, 1000L, 10000L))
results <- do.call(rbind, Map(measure, cases[["k"]], cases[["n"]]))
# The cost of Kendall's coefficient grows with the square of the rows.
results <- rbind(
  results,
  measure(5L, 1000L, "kendall"),
  measure(15L, 1000L, "kendall"),
  measure(5L, 10000L, "kendall")
)
cat("--- summary\n")
print(results, digits = 3L, row.names = FALSE)
unlink(out, recursive = TRUE)
