# test-network.R
# Tests for GraphNode, GraphEdge, GraphModel, the model builders
# (graph_from_matrix / graph_from_edge_list), draw_graph(), and draw_network().

# -- GraphNode ------------------------------------------------------------------

test_that("GraphNode requires an id and serializes camelCase-free fields", {
  n <- GraphNode(id = "a", label = "Node A", value = 3, group = "g1")
  expect_true(S7::S7_inherits(n, GraphNode))
  out <- to_list(n)
  expect_equal(out[["id"]], "a")
  expect_equal(out[["label"]], "Node A")
  expect_equal(out[["value"]], 3)
  expect_equal(out[["group"]], "g1")
})

test_that("GraphNode drops NULL fields", {
  out <- to_list(GraphNode(id = "x"))
  expect_equal(names(out), "id")
})

test_that("GraphNode rejects a missing / non-scalar id", {
  expect_error(GraphNode())
  expect_error(GraphNode(id = c("a", "b")))
})

# -- GraphEdge ------------------------------------------------------------------

test_that("GraphEdge serializes source/target/weight/sign", {
  e <- GraphEdge(source = "a", target = "b", weight = 0.8, sign = -1)
  out <- to_list(e)
  expect_equal(out[["source"]], "a")
  expect_equal(out[["target"]], "b")
  expect_equal(out[["weight"]], 0.8)
  expect_equal(out[["sign"]], -1)
})

test_that("GraphEdge rejects an invalid sign", {
  expect_error(GraphEdge(source = "a", target = "b", sign = 2))
  expect_error(GraphEdge(source = "a", target = "b", sign = 0))
})

# -- GraphModel -----------------------------------------------------------------

test_that("GraphModel assembles nodes, edges, directed", {
  m <- GraphModel(
    nodes = list(GraphNode(id = "a"), GraphNode(id = "b")),
    edges = list(GraphEdge(source = "a", target = "b")),
    directed = TRUE
  )
  out <- to_list(m)
  expect_length(out[["nodes"]], 2L)
  expect_length(out[["edges"]], 1L)
  expect_true(out[["directed"]])
  # nodes/edges must serialize as unnamed arrays
  expect_null(names(out[["nodes"]]))
  expect_equal(out[["nodes"]][[1L]][["id"]], "a")
})

test_that("GraphModel rejects non-GraphNode nodes", {
  expect_error(GraphModel(nodes = list(list(id = "a"))))
})

# -- graph_from_matrix ----------------------------------------------------------

test_that("graph_from_matrix builds an undirected graph from the upper triangle", {
  m <- matrix(c(0, 1, 2, 1, 0, 0, 2, 0, 0), nrow = 3)
  rownames(m) <- colnames(m) <- c("a", "b", "c")
  out <- graph_from_matrix(m)
  expect_false(out[["directed"]])
  # upper triangle non-zero entries: (a,b)=1, (a,c)=2 -> 2 edges
  expect_identical(out[["edges"]][["source"]], c("a", "a"))
  expect_identical(out[["edges"]][["target"]], c("b", "c"))
  # node value defaults to weighted degree: a connects to b(1)+c(2)=3
  expect_identical(out[["nodes"]][["id"]], c("a", "b", "c"))
  expect_equal(out[["nodes"]][["value"]], c(3, 1, 2))
})

test_that("graph_from_matrix encodes sign and respects threshold", {
  m <- matrix(c(0, -0.9, 0.2, -0.9, 0, 0, 0.2, 0, 0), nrow = 3)
  rownames(m) <- colnames(m) <- c("a", "b", "c")
  edges <- graph_from_matrix(m, threshold = 0.5)[["edges"]]
  # only |w| >= 0.5 kept -> the (a,b) = -0.9 edge
  expect_equal(edges[["sign"]], -1)
  expect_equal(edges[["weight"]], 0.9)
})

test_that("graph_from_matrix directed reads all off-diagonal entries", {
  m <- matrix(c(0, 1, 0, 2, 0, 3, 0, 0, 0), nrow = 3)
  out <- graph_from_matrix(m, directed = TRUE)
  expect_true(out[["directed"]])
  # off-diagonal non-zero by row: [1,2]=2, [2,1]=1, [3,2]=3
  expect_identical(out[["edges"]][["source"]], c("1", "2", "3"))
  expect_identical(out[["edges"]][["target"]], c("2", "1", "2"))
  expect_equal(out[["edges"]][["weight"]], c(2, 1, 3))
})

test_that("a self-loop is kept on request and counts once in the degree", {
  m <- matrix(c(2, 1, 1, 0), nrow = 2)
  expect_equal(nrow(graph_from_matrix(m)[["edges"]]), 1L)
  out <- graph_from_matrix(m, self_loops = TRUE)
  expect_identical(out[["edges"]][["target"]], c("1", "2"))
  expect_equal(out[["nodes"]][["value"]], c(3, 1))
})

test_that("a drawing takes the same records from tables and from objects", {
  m <- matrix(c(0, 1, -2, 1, 0, 0, -2, 0, 0), nrow = 3)
  rownames(m) <- colnames(m) <- c("a", "b", "c")
  tables <- graph_from_matrix(m)
  objects <- GraphModel(
    nodes = lapply(seq_len(nrow(tables[["nodes"]])), function(i) {
      do.call(GraphNode, as.list(tables[["nodes"]][i, ]))
    }),
    edges = lapply(seq_len(nrow(tables[["edges"]])), function(i) {
      do.call(GraphEdge, as.list(tables[["edges"]][i, ]))
    }),
    directed = FALSE
  )
  written <- function(model) {
    text <- jsonlite::toJSON(
      to_list(SigmaOption(model = model))[["model"]],
      auto_unbox = TRUE,
      json_verbatim = TRUE
    )
    jsonlite::fromJSON(text, simplifyVector = FALSE)
  }
  expect_identical(written(tables), written(objects))
})

test_that("a network of many edges is prepared in the time of its size", {
  skip_on_cran()
  set.seed(1)
  m <- stats::cor(matrix(stats::rnorm(300L * 50L), 50L))
  expect_lt(system.time(draw_network(m))[["elapsed"]], 2)
})

test_that("each node needs a name of its own, and each edge its two nodes", {
  m <- matrix(1, 2L, 2L, dimnames = list(c("a", "a"), c("a", "a")))
  expect_error(draw_network(m), "must name each node once; 'a' names 2")
  edges <- data.frame(source = c("a", NA), target = c("b", "c"))
  expect_error(draw_network(edges), "source node; row 2 is missing")
  signs <- data.frame(source = "a", target = "b", sign = 2)
  expect_error(draw_network(signs), "must hold -1, 1, or a missing value")
})

test_that("graph_from_matrix rejects a non-square matrix", {
  expect_error(graph_from_matrix(matrix(1:6, nrow = 2)), "square")
})

# -- graph_from_edge_list -------------------------------------------------------

test_that("graph_from_edge_list reads named columns", {
  edges <- data.frame(
    source = c("a", "a", "b"),
    target = c("b", "c", "c"),
    weight = c(1, 2, 0.5),
    stringsAsFactors = FALSE
  )
  out <- graph_from_edge_list(edges)
  expect_equal(nrow(out[["edges"]]), 3L)
  # three distinct node ids discovered from the edges
  expect_identical(out[["nodes"]][["id"]], c("a", "b", "c"))
  expect_equal(out[["nodes"]][["value"]], c(3, 1.5, 2.5))
})

test_that("an edge list without signs takes them from negative weights", {
  edges <- data.frame(source = "a", target = c("b", "c"), weight = c(-0.9, 0.9))
  expect_identical(graph_from_edge_list(edges)[["edges"]][["sign"]], c(-1, 1))
  edges[["weight"]] <- c(0.1, 0.9)
  expect_null(graph_from_edge_list(edges)[["edges"]][["sign"]])
  edges[["weight"]] <- c(-0.9, 0.9)
  edges[["sign"]] <- c(1, 1)
  expect_identical(graph_from_edge_list(edges)[["edges"]][["sign"]], c(1, 1))
})

test_that("graph_from_edge_list falls back to positional columns", {
  edges <- data.frame(from = c("a"), to = c("b"), stringsAsFactors = FALSE)
  out <- graph_from_edge_list(edges)
  expect_equal(out[["edges"]][["source"]], "a")
  expect_equal(out[["edges"]][["target"]], "b")
})

test_that("graph_from_edge_list adds edge-referenced nodes missing from node table", {
  edges <- data.frame(
    source = "a",
    target = "z",
    stringsAsFactors = FALSE
  )
  nodes <- data.frame(id = "a", group = "g1", stringsAsFactors = FALSE)
  out <- graph_from_edge_list(edges, nodes = nodes)
  expect_identical(out[["nodes"]][["id"]], c("a", "z"))
  expect_identical(out[["nodes"]][["group"]], c("g1", NA))
})

# -- draw_graph / draw_network --------------------------------------------------

test_that("draw_network returns an htmlwidget for matrix input", {
  m <- matrix(c(0, 0.8, 0.8, 0), nrow = 2)
  rownames(m) <- colnames(m) <- c("a", "b")
  w <- draw_network(m)
  expect_s3_class(w, "htmlwidget")
  expect_equal(attr(w, "package"), "rtemis.draw")
  # The payload carries the model and the chart/network/v1 config.
  expect_equal(nrow(jsonlite::fromJSON(w$x$model$nodes)), 2L)
  expect_equal(w$x$config$layout, "force")
  expect_identical(w$x$config$seed, 1L)
})

test_that("draw_network returns an htmlwidget for edge-list input", {
  edges <- data.frame(
    source = c("a", "b"),
    target = c("b", "c"),
    stringsAsFactors = FALSE
  )
  w <- draw_network(edges, layout = "circular", color_by_group = TRUE)
  expect_s3_class(w, "htmlwidget")
  expect_equal(w$x$config$layout, "circular")
  expect_true(w$x$config$color_by_group)
})

test_that("draw_network and the network config pass the seed", {
  m <- matrix(
    c(0, 1, 1, 0),
    nrow = 2,
    dimnames = list(c("a", "b"), c("a", "b"))
  )
  expect_identical(draw_network(m, seed = 42)$x$config$seed, 42L)
  w <- draw(setup_NetworkConfig(seed = 3L), data = m)
  expect_identical(w$x$config$seed, 3L)
  expect_error(
    SigmaOption(model = graph_from_matrix(m), seed = 1.5),
    "whole number"
  )
  expect_error(setup_NetworkConfig(seed = -1L))
  expect_error(setup_NetworkConfig(layout = "spiral"))
})

test_that("draw_network rejects unsupported input types", {
  expect_error(draw_network(1:10), "matrix")
  expect_error(draw_network("nope"), "matrix")
})

test_that("draw_graph auto-theme payload carries light and dark themes", {
  m <- matrix(c(0, 1, 1, 0), nrow = 2)
  w <- draw_graph(graph_from_matrix(m))
  expect_true(w$x$autoTheme)
  expect_false(is.null(w$x$theme))
  expect_false(is.null(w$x$themeDark))
})

# -- SigmaOption ----------------------------------------------------------------

test_that("SigmaOption applies sensible style defaults", {
  m <- GraphModel(
    nodes = list(GraphNode(id = "a"), GraphNode(id = "b")),
    edges = list(GraphEdge(source = "a", target = "b")),
    directed = FALSE
  )
  opt <- SigmaOption(model = m)
  expect_true(S7::S7_inherits(opt, SigmaOption))
  expect_equal(opt@layout, "force")
  expect_equal(opt@node_size, 10)
  expect_equal(opt@node_opacity, 0.95)
  expect_true(opt@scale_by_degree)
  expect_false(opt@color_by_group)
  expect_equal(opt@node_color, rtemis_colors[["teal"]])
  expect_equal(opt@negative_color, SIGN_COLORS[["negative"]])
})

test_that("SigmaOption to_list produces the {model, config} payload shape", {
  m <- GraphModel(
    nodes = list(GraphNode(id = "a"), GraphNode(id = "b")),
    edges = list(GraphEdge(source = "a", target = "b", weight = 0.5)),
    directed = FALSE
  )
  out <- to_list(SigmaOption(
    model = m,
    layout = "circular",
    node_size = 20,
    seed = 7,
    resolution = 2
  ))
  expect_named(out, c("model", "config"))
  expect_length(out$model$nodes, 2L)
  # config members take the chart/network/v1 names
  expect_equal(out$config$layout, "circular")
  expect_equal(out$config$node_size, 20)
  expect_identical(out$config$seed, 7L)
  expect_equal(out$config$cluster_resolution, 2)
  expect_true(out$config$scale_by_degree)
  # title omitted when NULL
  expect_false("title" %in% names(out))
})

test_that("SigmaOption serializes a title when present", {
  m <- GraphModel(
    nodes = list(GraphNode(id = "a")),
    edges = list(),
    directed = FALSE
  )
  out <- to_list(SigmaOption(model = m, title = "My Network"))
  expect_equal(out$title, "My Network")
})

test_that("SigmaOption accepts a plain list model but rejects a model without nodes", {
  expect_no_error(SigmaOption(model = list(nodes = list(), edges = list())))
  expect_error(SigmaOption(model = list(edges = list())), "nodes")
  expect_error(SigmaOption(model = 42), "GraphModel")
})

test_that("SigmaOption rejects an invalid layout", {
  m <- GraphModel(
    nodes = list(GraphNode(id = "a")),
    edges = list(),
    directed = FALSE
  )
  expect_error(SigmaOption(model = m, layout = "spiral"))
})

# -- draw() generic dispatch ----------------------------------------------------

test_that("draw() dispatches a SigmaOption to the rtemis-graph backend", {
  m <- GraphModel(
    nodes = list(GraphNode(id = "a"), GraphNode(id = "b")),
    edges = list(GraphEdge(source = "a", target = "b")),
    directed = FALSE
  )
  w <- draw(SigmaOption(model = m))
  expect_s3_class(w, "htmlwidget")
  # Sigma payload shape (model/config), not the ECharts shape (option)
  expect_false(is.null(w$x$model))
  expect_false(is.null(w$x$config))
  expect_null(w$x$option)
  # theme resolved uniformly by draw(), not carried on the option
  expect_true(w$x$autoTheme)
})

test_that("draw(SigmaOption) honours an explicit theme and NA (no theme)", {
  m <- GraphModel(
    nodes = list(GraphNode(id = "a")),
    edges = list(),
    directed = FALSE
  )
  wt <- draw(SigmaOption(model = m), theme = theme_dark())
  expect_false(is.null(wt$x$theme))
  expect_null(wt$x$autoTheme)

  wna <- draw(SigmaOption(model = m), theme = NA)
  expect_null(wna$x$theme)
  expect_null(wna$x$autoTheme)
})

test_that("draw(SigmaOption) exports network SVG", {
  skip_if_no_node()
  path <- tempfile(fileext = ".svg")
  on.exit(unlink(path), add = TRUE)
  m <- GraphModel(
    nodes = list(GraphNode(id = "a")),
    edges = list(),
    directed = FALSE
  )
  w <- draw(SigmaOption(model = m), filename = path)
  expect_s3_class(w, "htmlwidget")
  expect_true(file.exists(path))
  expect_match(paste(readLines(path, warn = FALSE), collapse = ""), "<svg")
})

test_that("draw() still renders an EChartsOption and a bare list", {
  we <- draw(EChartsOption(series = LineSeries(data = list(1, 2, 3))))
  expect_s3_class(we, "htmlwidget")
  expect_false(is.null(we$x$option))
  expect_equal(we$x$renderer, "canvas")

  wl <- draw(list(series = list(list(type = "line", data = list(1, 2, 3)))))
  expect_s3_class(wl, "htmlwidget")
  expect_false(is.null(wl$x$option))
})

test_that("graph_from_edge_list assigns 0 (not NA) to isolated nodes", {
  # "iso" appears in the node table but in no edge: its weighted degree is
  # absent from the degree vector, which must coalesce to 0 rather than NA.
  edges <- data.frame(source = "a", target = "b", weight = 2)
  nodes <- data.frame(id = c("a", "b", "iso"))
  m <- graph_from_edge_list(edges, nodes = nodes)
  expect_equal(m[["nodes"]][["value"]], c(2, 2, 0))
})

test_that("SigmaOption strips names from color scalars when serializing", {
  m <- GraphModel(
    nodes = list(GraphNode(id = "a")),
    edges = list(),
    directed = FALSE
  )
  opt <- SigmaOption(model = m, node_color = c(primary = "#6CA3A0"))
  lst <- to_list(opt)
  expect_null(names(lst$config$node_color))
  expect_identical(lst$config$node_color, "#6CA3A0")
})
test_that("graph builders reject malformed matrices and edge tables", {
  expect_error(
    graph_from_matrix(matrix("a", 2L, 2L)),
    "numeric",
    class = "rtemis_type_error"
  )
  expect_error(
    graph_from_edge_list(list()),
    "data frame",
    class = "rtemis_type_error"
  )
  expect_error(
    graph_from_edge_list(data.frame(source = "A")),
    "at least 2",
    class = "rtemis_dim_error"
  )
  expect_error(
    graph_from_edge_list(
      data.frame(source = "A", target = "B"),
      nodes = list()
    ),
    "nodes.*data frame"
  )
})

test_that("graph node tables preserve labels, values and isolated nodes", {
  edges <- data.frame(source = "A", target = "B")
  nodes <- data.frame(
    name = c("A", "isolated"),
    label = c("Alpha", "Alone"),
    value = c(5, 0)
  )
  graph <- graph_from_edge_list(edges, nodes)[["nodes"]]
  expect_equal(graph[["id"]], c("A", "isolated", "B"))
  expect_equal(graph[["label"]], c("Alpha", "Alone", "B"))
  expect_equal(graph[["value"]], c(5, 0, 1))
  fallback <- graph_from_edge_list(
    edges,
    data.frame(key = c("A", "isolated"))
  )[["nodes"]]
  expect_equal(fallback[["label"]], c("A", "isolated", "B"))
  expect_equal(fallback[["value"]], c(1, 0, 1))
})

test_that("an infinite weight or value stops and names its place", {
  edges <- data.frame(source = c("a", "b"), target = c("b", "c"))
  edges[["weight"]] <- c(1, Inf)
  expect_error(draw_network(edges), "Column 'weight' must hold finite .* Row 2")
  x <- matrix(0, 3L, 3L)
  x[2L, 3L] <- -Inf
  expect_error(draw_network(x), "Row 2, column 3 held -Inf")
  # An entry that is no edge is not read: the diagonal of inverse distances.
  near <- 1 / as.matrix(stats::dist(1:4))
  expect_identical(nrow(graph_from_matrix(near)[["edges"]]), 6L)
  expect_error(graph_from_matrix(near, self_loops = TRUE), "Row 1, column 1")
  near[3L, 1L] <- Inf
  expect_error(graph_from_matrix(near), "Row 3, column 1 held Inf")
  expect_error(GraphEdge("a", "b", weight = Inf), "finite or missing, not Inf")
  expect_error(GraphNode("a", value = -Inf), "finite or missing, not -Inf")
})

test_that("an undirected matrix is read whole", {
  lower <- matrix(c(0, 1, 1, 0, 0, 1, 0, 0, 0), 3L)
  out <- graph_from_matrix(lower)
  expect_identical(out[["edges"]][["source"]], c("1", "1", "2"))
  expect_equal(out[["nodes"]][["value"]], c(2, 2, 2))
  # Rounding beside a zero is no edge, and an absent entry is.
  lower[2L, 1L] <- 1e-17
  expect_identical(nrow(graph_from_matrix(lower)[["edges"]]), 2L)
  lower[1L, 3L] <- NA
  expect_identical(nrow(graph_from_matrix(lower)[["edges"]]), 2L)
  two <- matrix(c(0, 0.9, 0.5, 0), 2L)
  expect_error(
    draw_network(two),
    "symmetric. Row 1, column 2 held 0.5, and row 2, column 1 held 0.9"
  )
  expect_identical(nrow(graph_from_matrix(two, directed = TRUE)$edges), 2L)
  # Counts are equal or two.
  counts <- matrix(c(0, 1, 1e12, 2, 0, 0, 1e12, 0, 0), 3L)
  expect_error(graph_from_matrix(counts), "Row 1, column 2 held 2")
})

test_that("the rounding of a computed matrix leaves it symmetric", {
  set.seed(3)
  scaled <- function(m) -m / sqrt(outer(diag(m), diag(m)))
  x <- matrix(rnorm(4000), 200L) %*% matrix(rnorm(400), 20L)
  affinity <- abs(cor(matrix(rnorm(2000), 100L)))
  root <- diag(1 / sqrt(rowSums(affinity)))
  computed <- list(
    scaled(solve(cov(x))),
    scaled(solve(cov(mtcars))),
    cov2cor(solve(cor(mtcars))),
    root %*% affinity %*% root
  )
  for (m in computed) {
    n <- nrow(m)
    dimnames(m) <- NULL
    expect_identical(nrow(graph_from_matrix(m)$edges), as.integer(choose(n, 2)))
    m[2L, 1L] <- m[2L, 1L] + 1e-6 * max(abs(m))
    expect_error(graph_from_matrix(m), "must be symmetric")
  }
})

test_that("the rows and columns of a matrix name the same nodes", {
  expect_error(
    draw_network(cor(mtcars[1:4], mtcars[5:8])),
    "Row 1 is 'mpg' and column 1 is 'drat'.*draw_heatmap"
  )
  m <- matrix(c(0, 1, 1, 0), 2L, dimnames = list(NULL, c("a", "b")))
  expect_identical(graph_from_matrix(m)[["nodes"]][["id"]], c("a", "b"))
})

test_that("a threshold keeps a weight equal to it but for rounding", {
  m <- matrix(c(0, 0.7 - 0.4, 0.7 - 0.4, 0), 2L)
  expect_identical(nrow(graph_from_matrix(m, threshold = 0.3)$edges), 1L)
})

test_that("a self-loop of an edge list counts once in the degree", {
  edges <- data.frame(
    source = c("a", "a"),
    target = c("a", "b"),
    weight = c(2, 1)
  )
  expect_equal(graph_from_edge_list(edges)[["nodes"]][["value"]], c(3, 1))
})

test_that("rows of one pair are one edge, or stop where they differ", {
  edges <- data.frame(
    source = c("a", "b", "b"),
    target = c("b", "a", "c"),
    weight = c(2, 2, 1)
  )
  model <- graph_from_edge_list(edges)
  expect_identical(model[["edges"]][["target"]], c("b", "c"))
  # The repeated edge counts once in the size of its nodes.
  expect_equal(model[["nodes"]][["value"]], c(2, 3, 1))
  expect_identical(nrow(graph_from_edge_list(edges, directed = TRUE)$edges), 3L)
  edges[["weight"]] <- c(2, 3, 1)
  expect_error(
    draw_network(edges),
    "Rows 1 and 2 join 'b' and 'a' with different"
  )
  expect_s3_class(draw_network(edges, directed = TRUE), "htmlwidget")
  # Weights that differ by rounding are one weight, and whole numbers are one
  # only where they are equal.
  edges[["weight"]] <- c(0.3, 0.3 + 1e-12, 1)
  expect_identical(nrow(graph_from_edge_list(edges)[["edges"]]), 2L)
  edges[["weight"]] <- c(1e15 + 1, 1e15 + 2, 1)
  expect_error(graph_from_edge_list(edges), "Rows 1 and 2")
  edges[["weight"]] <- c(2, NA, 1)
  expect_error(draw_network(edges), "Rows 1 and 2")
  edges[["weight"]] <- NULL
  expect_s3_class(draw_network(edges), "htmlwidget")
})

test_that("communities take the theme's palette where none is given", {
  skip_if_no_node()
  # Two triangles without an edge between them are two communities.
  edges <- data.frame(
    source = c("a", "b", "c", "d", "e", "f"),
    target = c("b", "c", "a", "e", "f", "d")
  )
  colors <- c("#112233", "#445566")
  theme <- theme_light(palette = colors)
  config <- setup_NetworkConfig(color_by_group = TRUE)
  fills <- function(widget) {
    path <- tempfile(fileext = ".svg")
    on.exit(unlink(path), add = TRUE)
    save_drawing(widget, path)
    svg <- paste(readLines(path, warn = FALSE), collapse = "\n")
    vapply(c(colors, "#abcdef"), grepl, logical(1L), svg, fixed = TRUE)
  }
  drawn <- draw_network(edges, color_by_group = TRUE, theme = theme)
  expect_identical(unname(fills(drawn)), c(TRUE, TRUE, FALSE))
  drawn <- draw(config, data = edges, theme = theme)
  expect_identical(unname(fills(drawn)), c(TRUE, TRUE, FALSE))
  drawn <- draw_network(
    edges,
    color_by_group = TRUE,
    palette = "#abcdef",
    theme = theme
  )
  expect_identical(unname(fills(drawn)), c(FALSE, FALSE, TRUE))
})
