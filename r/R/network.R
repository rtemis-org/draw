# network.R
# Network / graph plots rendered with Sigma.js (not ECharts).
#
# This is the first non-ECharts rendering surface in rtemis.draw. It mirrors
# rtemislive's GraphCanvas, which consumes a renderer-agnostic graph model (nodes + edges + directed) and
# manages the sigma instance lifecycle. The S7 classes below are the R analog of
# its TypeScript interfaces GraphNode / GraphEdge / GraphModel.
#
# Pipeline:
#   draw_network(x)               # matrix or edge list
#     -> graph_from_matrix() / graph_from_edge_list()  # tables of nodes, edges
#     -> draw_graph(model)        # tables or GraphModel -> htmlwidget ("rtemis-graph")
#     -> rtemis-graph.js          # graphology + sigma render in the browser

# -- GraphNode ------------------------------------------------------------------

#' Graph Node
#'
#' One node (vertex) in a network. The R analog of the `GraphNode` TypeScript
#' interface in rtemislive.
#'
#' @param id Character: Unique node identifier. Edges reference nodes by this id.
#' @param label Optional Character: Display label. Defaults to `id` in the
#'   renderer when absent.
#' @param value Optional Numeric: Drives node size when `scale_by_degree` is
#'   enabled (e.g. weighted degree).
#' @param group Optional Character: Categorical key for node color.
#'
#' @return `GraphNode` object.
#'
#' @export
#'
#' @examples
#' GraphNode(id = "a", label = "Node A", group = "g1")
GraphNode <- S7::new_class(
  "GraphNode",
  properties = list(
    id = prop_string(),
    label = prop_string(nullable = TRUE),
    value = numeric_or_null_property(finite = TRUE),
    group = prop_string(nullable = TRUE)
  )
)

S7::method(to_list, GraphNode) <- function(x, ...) {
  props_to_list(x)
}

# -- GraphEdge ------------------------------------------------------------------

#' Graph Edge
#'
#' One edge (link) in a network. The R analog of the `GraphEdge` TypeScript
#' interface in rtemislive.
#'
#' @param source Character: Source node id.
#' @param target Character: Target node id.
#' @param weight Optional Numeric: Edge magnitude; drives thickness. For a
#'   correlation graph, the absolute value of `r`.
#' @param sign Optional Numeric \{-1, 1\}: Sign of the underlying value (e.g.
#'   correlation): `1` positive, `-1` negative. Drives edge color when present.
#'
#' @return `GraphEdge` object.
#'
#' @export
#'
#' @examples
#' GraphEdge(source = "a", target = "b", weight = 0.8)
GraphEdge <- S7::new_class(
  "GraphEdge",
  properties = list(
    source = prop_string(),
    target = prop_string(),
    weight = numeric_or_null_property(finite = TRUE),
    sign = S7::new_property(
      class = S7::class_any,
      default = NULL,
      validator = function(value) {
        if (is.null(value)) {
          return(NULL)
        }
        if (!is.numeric(value) || length(value) != 1L || !value %in% c(-1, 1)) {
          return("must be -1, 1, or NULL")
        }
        NULL
      }
    )
  )
)

S7::method(to_list, GraphEdge) <- function(x, ...) {
  props_to_list(x)
}

# -- GraphModel -----------------------------------------------------------------

#' Graph Model
#'
#' A complete, renderer-agnostic network: a list of [GraphNode] objects, a list
#' of [GraphEdge] objects, and a directedness flag. The R analog of the
#' `GraphModel` TypeScript interface in rtemislive, consumed by the
#' `rtemis-graph` htmlwidget.
#'
#' Most users build this implicitly through [draw_network()]; the constructor is
#' exported for power users who assemble nodes and edges directly.
#'
#' @param nodes List: List of [GraphNode] objects.
#' @param edges List: List of [GraphEdge] objects.
#' @param directed Logical: Whether edges are directed.
#'
#' @return `GraphModel` object.
#'
#' @export
#'
#' @examples
#' GraphModel(
#'   nodes = list(GraphNode(id = "a"), GraphNode(id = "b")),
#'   edges = list(GraphEdge(source = "a", target = "b")),
#'   directed = FALSE
#' )
GraphModel <- S7::new_class(
  "GraphModel",
  properties = list(
    nodes = S7::new_property(class = S7::class_list, default = list()),
    edges = S7::new_property(class = S7::class_list, default = list()),
    directed = prop_boolean(default = NULL)
  ),
  validator = function(self) {
    if (
      length(self@nodes) > 0L &&
        !all(vapply(
          self@nodes,
          function(n) {
            S7::S7_inherits(n, GraphNode)
          },
          logical(1)
        ))
    ) {
      return("`nodes` must be a list of GraphNode objects")
    }
    if (
      length(self@edges) > 0L &&
        !all(vapply(
          self@edges,
          function(e) {
            S7::S7_inherits(e, GraphEdge)
          },
          logical(1)
        ))
    ) {
      return("`edges` must be a list of GraphEdge objects")
    }
    NULL
  }
)

S7::method(to_list, GraphModel) <- function(x, ...) {
  list(
    nodes = unname(lapply(x@nodes, to_list)),
    edges = unname(lapply(x@edges, to_list)),
    directed = x@directed
  )
}

# -- SigmaOption ----------------------------------------------------------------

#' Sigma.js Render Option
#'
#' The complete, validated render spec for a Sigma.js network: a [GraphModel]
#' (the data) plus all visual styling and an optional title. This is the Sigma
#' analog of [EChartsOption] -- the single object [draw()] dispatches on to emit
#' a `rtemis-graph` widget. Theme is *not* a property here; like every backend,
#' theming is supplied to [draw()] and resolved uniformly.
#'
#' Most users never touch this directly -- [draw_network()] and [draw_graph()]
#' build it -- but power users can construct it for full control:
#' `draw(SigmaOption(model = GraphModel(...), layout = "circular"))`.
#'
#' Its [to_list()] produces the `{ model, config, title }` payload consumed by
#' the `rtemis-graph` htmlwidget binding, `config` holding the
#' `chart/network/v1` members that `@rtemis/draw`'s `buildNetworkGraph()` and
#' `networkReducers()` read.
#'
#' @param model [GraphModel] or named list: The graph to render (a list must
#'   contain a `nodes` element).
#' @param layout Character \{"force", "circular", "circlepack", "random"\}:
#'   Layout algorithm. `"force"` is ForceAtlas2.
#' @param seed Integer \[0, Inf): Seed of the random number generator behind
#'   community detection, the force layout's starting positions, and the random
#'   layout.
#' @param node_size Numeric \[0, Inf): Base node radius in screen pixels.
#' @param edge_scale Numeric \[0, Inf): Multiplier mapping normalized edge weight
#'   to stroke width.
#' @param node_opacity Numeric \[0, 1\]: Node fill opacity.
#' @param edge_opacity Numeric \[0, 1\]: Edge stroke opacity.
#' @param show_labels Logical: Whether to render node labels.
#' @param scale_by_degree Logical: Scale each node's radius by its `value`
#'   (weighted degree); when `FALSE` all nodes use the base size.
#' @param color_by_group Logical: Color nodes by detected community (Louvain)
#'   instead of a single hue.
#' @param resolution Numeric \[0, Inf): Louvain resolution; higher yields more,
#'   smaller communities.
#' @param blend_edges Logical: Color each edge as the blend of its two endpoint
#'   node colors instead of by sign.
#' @param palette Optional Character: Categorical colors for communities. `NULL`
#'   uses the theme's palette.
#' @param node_color Optional Character: Single node color used when
#'   `color_by_group` is `FALSE`. `NULL` uses the first color of `palette`.
#' @param positive_color Character: Edge color for positive-sign edges.
#' @param negative_color Character: Edge color for negative-sign edges.
#' @param title Optional Character: Title shown above the network.
#'
#' @return `SigmaOption` object.
#'
#' @export
#'
#' @examples
#' model <- GraphModel(
#'   nodes = list(GraphNode(id = "a"), GraphNode(id = "b")),
#'   edges = list(GraphEdge(source = "a", target = "b")),
#'   directed = FALSE
#' )
#' SigmaOption(model = model, layout = "force")
SigmaOption <- S7::new_class(
  "SigmaOption",
  properties = list(
    # model: a GraphModel, or a plain list of {nodes, edges, directed}, whose
    # nodes and edges are lists of records or data frames.
    model = S7::new_property(
      class = S7::class_any,
      validator = function(value) {
        if (S7::S7_inherits(value, GraphModel)) {
          return(NULL)
        }
        if (is.list(value) && !is.null(value[["nodes"]])) {
          return(NULL)
        }
        "must be a GraphModel or a list with a `nodes` element"
      }
    ),
    layout = S7::new_property(
      S7::class_character,
      default = "force",
      validator = function(value) {
        if (
          length(value) != 1L ||
            !value %in% c("force", "circular", "circlepack", "random")
        ) {
          return(
            "must be one of \"force\", \"circular\", \"circlepack\", \"random\""
          )
        }
        NULL
      }
    ),
    seed = S7::new_property(
      S7::class_numeric,
      default = 1L,
      validator = function(value) {
        if (
          length(value) != 1L ||
            is.na(value) ||
            value < 0 ||
            value != round(value)
        ) {
          return("must be a single nonnegative whole number")
        }
        NULL
      }
    ),
    node_size = nonneg_numeric_default(10),
    edge_scale = nonneg_numeric_default(3),
    node_opacity = prob_default(0.95),
    edge_opacity = prob_default(0.4),
    show_labels = logical_default(TRUE),
    scale_by_degree = logical_default(TRUE),
    color_by_group = logical_default(FALSE),
    resolution = nonneg_numeric_default(1),
    blend_edges = logical_default(FALSE),
    palette = S7::new_property(
      S7::new_union(NULL, S7::class_character),
      validator = function(value) {
        if (!is.null(value) && length(value) == 0L) {
          return("must be a non-empty character vector of colors, or NULL")
        }
        NULL
      }
    ),
    node_color = S7::new_property(S7::new_union(NULL, S7::class_character)),
    positive_color = S7::new_property(
      S7::class_character,
      default = SIGN_COLORS[["positive"]]
    ),
    negative_color = S7::new_property(
      S7::class_character,
      default = SIGN_COLORS[["negative"]]
    ),
    title = prop_string(nullable = TRUE)
  ),
  validator = function(self) color_issues(self)
)

S7::method(to_list, SigmaOption) <- function(x, ...) {
  x <- web_colors(x)
  model <- x@model
  model_list <- if (S7::S7_inherits(model)) {
    to_list(model)
  } else {
    graph_json(model)
  }
  out <- list(
    model = model_list,
    # The chart/network/v1 members @rtemis/draw's network functions read.
    config = list(
      layout = x@layout,
      seed = as.integer(x@seed),
      cluster_resolution = x@resolution,
      scale_by_degree = x@scale_by_degree,
      color_by_group = x@color_by_group,
      blend_edges = x@blend_edges,
      show_labels = x@show_labels,
      node_size = x@node_size,
      edge_scale = x@edge_scale,
      node_opacity = x@node_opacity,
      edge_opacity = x@edge_opacity,
      palette = if (!is.null(x@palette)) I(x@palette),
      node_color = if (!is.null(x@node_color)) unname(x@node_color),
      positive_color = unname(as.character(x@positive_color)),
      negative_color = unname(as.character(x@negative_color))
    )
  )
  if (!is.null(x@title)) {
    out[["title"]] <- x@title
  }
  out
}

# -- draw() method: Sigma.js backend --------------------------------------------

# Sigma.js backend: render the network spec as a `rtemis-graph` widget.
S7::method(draw, SigmaOption) <- function(
  option,
  theme = NULL,
  width = NULL,
  height = NULL,
  element_id = NULL,
  filename = NULL,
  # Accepted to match the draw() generic; this backend has no ECharts
  # animation to disable.
  animation = NULL,
  ...
) {
  check_dots_empty(...)

  widget <- render_widget(
    "rtemis-graph",
    to_list(option),
    theme = theme,
    width = width,
    height = height,
    element_id = element_id
  )
  if (!is.null(filename)) {
    save_drawing(widget, filename, width, height)
  }
  widget
}

# -- Model builders -------------------------------------------------------------

#' Build the tables of a graph from a square weight / adjacency matrix
#'
#' Interprets a square numeric matrix as a weighted graph: entry `[i, j]` is the
#' edge weight between node `i` and node `j`. Node ids come from the matrix
#' dimnames (row names preferred, then column names, else `"1"`, `"2"`, ...).
#' Zero (and `NA`) entries produce no edge. The absolute value drives edge
#' thickness and the sign drives edge color, so a correlation matrix renders
#' directly.
#'
#' @param x Numeric matrix \[square\]: Weight / adjacency matrix.
#' @param directed Logical: When `FALSE` (default) one undirected edge is emitted
#'   per pair, by `upper_edges()`; when `TRUE` every off-diagonal entry becomes a
#'   directed edge.
#' @param self_loops Logical: Whether to keep the diagonal (self-edges).
#' @param threshold Optional Numeric \[0, Inf): Drop edges whose absolute weight
#'   is below this value. `NULL` keeps every non-zero edge.
#' @return Named list: The `graph_tables()` of the matrix.
#' @keywords internal
#' @noRd
graph_from_matrix <- function(
  x,
  directed = FALSE,
  self_loops = FALSE,
  threshold = NULL
) {
  if (!is.matrix(x) || nrow(x) != ncol(x)) {
    abort(
      "Matrix input to `draw_network()` must be square; got ",
      nrow(x),
      "x",
      ncol(x),
      ".",
      class = c("rtemis_dim_error", "rtemis_input_error")
    )
  }
  if (!is.numeric(x)) {
    abort(
      "Matrix input to `draw_network()` must be numeric.",
      class = c("rtemis_type_error", "rtemis_input_error")
    )
  }

  n <- nrow(x)
  rows <- rownames(x) %||% colnames(x) %||% as.character(seq_len(n))
  columns <- colnames(x) %||% rows
  odd <- which(rows != columns)
  if (length(odd)) {
    abort(
      "The rows and the columns of a matrix must name the same nodes in the ",
      "same order. Row ",
      odd[[1L]],
      " is '",
      rows[[odd[[1L]]]],
      "' and column ",
      odd[[1L]],
      " is '",
      columns[[odd[[1L]]]],
      "'. Draw a table of two sets of variables with `draw_heatmap()`.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  ids <- rows
  check_node_ids(ids, "The matrix's dimension names")
  # An infinite entry that is no edge, such as the diagonal of 1 / distance,
  # is not read.
  infinite <- which(is.infinite(x) & (self_loops | row(x) != col(x)))
  if (length(infinite)) {
    at <- infinite[[1L]]
    abort(
      "The edge weights of a matrix must be finite or missing. ",
      "Row ",
      row(x)[[at]],
      ", column ",
      col(x)[[at]],
      " held ",
      x[[at]],
      ".",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  if (!directed) {
    x <- upper_edges(x)
  }

  # Entries by row, as the transpose holds them by column. Undirected reads the
  # upper triangle, which holds the edges of both, and the diagonal.
  w <- t(x)
  keep <- !is.na(w) & w != 0
  if (!directed) {
    keep <- keep & row(w) >= col(w)
  }
  if (!self_loops) {
    keep <- keep & row(w) != col(w)
  }
  if (!is.null(threshold)) {
    keep <- keep & chart_numbers(abs(w)) >= chart_numbers(threshold)
  }
  at <- which(keep)
  from <- col(w)[at]
  to <- row(w)[at]
  weight <- abs(w[at])

  # The weighted degree is the default node `value`, which drives node size when
  # `scale_by_degree` is on. A self-loop counts once.
  other <- from != to
  graph_tables(
    nodes = data.frame(
      id = ids,
      label = ids,
      value = sum_by(
        c(weight, weight[other]),
        c(from, to[other]),
        n
      )
    ),
    edges = data.frame(
      source = ids[from],
      target = ids[to],
      weight = weight,
      sign = ifelse(w[at] > 0, 1, -1)
    ),
    directed = directed
  )
} # /rtemis.draw::graph_from_matrix


# %% same_weights ----
#' Whether two weights of one pair of nodes are the same
#'
#' The rounding of a computed matrix, such as one of partial correlations, is
#' relative to its largest entry, so weights are the same where they differ by at
#' most 1e-9 of the largest, which no edge's width shows. Two whole numbers, such
#' as counts, are the same only where they are equal.
#'
#' @param a,b Numeric: The weights, pair by pair.
#' @param largest Numeric: The largest absolute weight of the graph.
#'
#' @return Logical: One value per pair; two missing weights are the same.
#'
#' @author EDG
#' @keywords internal
#' @noRd
same_weights <- function(a, b, largest) {
  whole <- function(v) v == round(v) & abs(v) <= 2^53
  near <- abs(as.numeric(a) - b) <= 1e-9 * largest & !(whole(a) & whole(b))
  ifelse(is.na(a) | is.na(b), is.na(a) & is.na(b), a == b | near)
} # /rtemis.draw::same_weights


# %% largest_weight ----
#' The largest finite absolute weight
#'
#' @param weight Numeric: Weights.
#'
#' @return Numeric: 0 without a finite weight.
#'
#' @author EDG
#' @keywords internal
#' @noRd
largest_weight <- function(weight) {
  max(0, abs(weight[is.finite(weight)]))
} # /rtemis.draw::largest_weight


# %% upper_edges ----
#' A matrix of an undirected graph with every edge in its upper triangle
#'
#' An edge that one triangle alone holds is taken from there; an entry of the
#' lower triangle that `same_weights()` holds for 0 is rounding and no edge. Two
#' entries of one pair are one edge where `same_weights()` says so, and stop the
#' call where they differ.
#'
#' @param x Numeric matrix \[square\]: Weights, 0 or `NA` for no edge.
#'
#' @return Numeric matrix.
#'
#' @author EDG
#' @keywords internal
#' @noRd
upper_edges <- function(x) {
  back <- t(x)
  upper <- row(x) < col(x)
  edge <- !is.na(x) & x != 0
  pairs <- which(upper & edge & t(edge))
  odd <- pairs[!same_weights(x[pairs], back[pairs], largest_weight(x))]
  if (length(odd)) {
    i <- row(x)[[odd[[1L]]]]
    j <- col(x)[[odd[[1L]]]]
    abort(
      "The matrix of an undirected network must be symmetric. Row ",
      i,
      ", column ",
      j,
      " held ",
      x[[i, j]],
      ", and row ",
      j,
      ", column ",
      i,
      " held ",
      x[[j, i]],
      ". Set `directed = TRUE`, or combine the two, such as by ",
      "`(x + t(x)) / 2`.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  lower_only <- which(upper & !edge & t(edge))
  lower_only <- lower_only[
    !same_weights(0, back[lower_only], largest_weight(x))
  ]
  x[lower_only] <- back[lower_only]
  x
} # /rtemis.draw::upper_edges


# %% edge_rows ----
#' The rows of an edge list that hold an edge of their own
#'
#' An edge joins one pair of nodes, in either order in an undirected graph. Rows
#' that repeat an edge with its weight (`same_weights()`) and its sign are that
#' edge; rows of one pair that differ in either stop the call, since the chart
#' draws one edge. A weight too small to show has no sign.
#'
#' @param source,target Character: The nodes of each row.
#' @param weight,sign Optional Numeric: The attributes of each row.
#' @param directed Logical: Whether edges are directed.
#'
#' @return Integer: The first row of each edge.
#'
#' @author EDG
#' @keywords internal
#' @noRd
edge_rows <- function(source, target, weight, sign, directed) {
  ids <- unique(c(source, target))
  from <- match(source, ids)
  to <- match(target, ids)
  pair <- if (directed) {
    paste(from, to)
  } else {
    paste(pmin(from, to), pmax(from, to))
  }
  first <- match(pair, pair)
  again <- which(first != seq_along(first))
  one <- first[again]
  odd <- rep(FALSE, length(again))
  if (!is.null(weight)) {
    largest <- largest_weight(weight)
    odd <- !same_weights(weight[again], weight[one], largest)
  }
  if (!is.null(sign)) {
    shown <- if (is.null(weight)) {
      TRUE
    } else {
      is.na(weight[again]) | abs(weight[again]) > 1e-9 * largest
    }
    odd <- odd | (shown & match(sign[again], sign) != match(sign[one], sign))
  }
  odd <- again[odd]
  if (length(odd)) {
    abort(
      "Each pair of nodes must have one edge. Rows ",
      first[[odd[[1L]]]],
      " and ",
      odd[[1L]],
      " join '",
      source[[odd[[1L]]]],
      "' and '",
      target[[odd[[1L]]]],
      "' with different weights or signs. Combine the rows of each pair ",
      "before drawing, such as by the sum or the mean of their weights.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  which(first == seq_along(first))
} # /rtemis.draw::edge_rows


# %% graph_tables ----
#' A graph as one table of nodes and one of edges
#'
#' The model a drawing takes from a matrix or an edge list: `SigmaOption` writes
#' a table to JSON as a whole, one record per row, where a [GraphModel] holds an
#' object per node and edge.
#'
#' @param nodes Data frame: `id`, and optionally `label`, `value`, and `group`.
#' @param edges Data frame: `source` and `target`, and optionally `weight` and
#'   `sign`. A record leaves out a missing value.
#' @param directed Logical: Whether edges are directed.
#'
#' @return Named list of `nodes`, `edges`, and `directed`.
#'
#' @author EDG
#' @keywords internal
#' @noRd
graph_tables <- function(nodes, edges, directed) {
  list(nodes = nodes, edges = edges, directed = directed)
} # /rtemis.draw::graph_tables


# %% graph_json ----
#' The nodes and edges of a graph as JSON records
#'
#' @param model Named list: `nodes`, `edges`, and `directed`. A data frame is
#'   written as JSON; a list of records stays as it is.
#'
#' @return `model`, each table as JSON text of class `"json"`, which
#'   `jsonlite::toJSON(json_verbatim = TRUE)` writes as it is.
#'
#' @author EDG
#' @keywords internal
#' @noRd
graph_json <- function(model) {
  for (name in c("nodes", "edges")) {
    if (is.data.frame(model[[name]])) {
      model[[name]] <- jsonlite::toJSON(
        model[[name]],
        dataframe = "rows",
        digits = 16L,
        use_signif = TRUE,
        rownames = FALSE
      )
    }
  }
  model
} # /rtemis.draw::graph_json


# %% sum_by ----
#' Sum values by position
#'
#' @param values Numeric: The values.
#' @param at Integer: The position each value adds to, from 1 to `n`.
#' @param n Integer: Number of positions.
#'
#' @return Numeric of length `n`, 0 where no value adds.
#'
#' @author EDG
#' @keywords internal
#' @noRd
sum_by <- function(values, at, n) {
  as.numeric(vapply(
    split(values, factor(at, levels = seq_len(n))),
    sum,
    numeric(1L)
  ))
} # /rtemis.draw::sum_by


# %% check_node_ids ----
#' Check that each node has a name of its own
#'
#' @param ids Character: The node names.
#' @param what Character: What holds the names, as the error's subject.
#'
#' @return `ids`, invisibly.
#'
#' @author EDG
#' @keywords internal
#' @noRd
check_node_ids <- function(ids, what) {
  empty <- which(is.na(ids) | !nzchar(ids))
  if (length(empty)) {
    abort(
      what,
      " must name each node; position ",
      empty[[1L]],
      " is missing.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  repeated <- anyDuplicated(ids)
  if (repeated) {
    abort(
      what,
      " must name each node once; '",
      ids[[repeated]],
      "' names ",
      sum(ids == ids[[repeated]]),
      " of them.",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  invisible(ids)
} # /rtemis.draw::check_node_ids


#' Build the tables of a graph from an edge-list (and optional node) data frame
#'
#' @param edges Data frame: One row per edge. Recognized columns: `source` and
#'   `target` (required; the first two columns are used if these names are
#'   absent), `weight` (optional), and `sign` (optional, in \{-1, 1\}; unset,
#'   the signs of the weights where one is negative).
#' @param nodes Optional Data frame: One row per node. Recognized columns: `id`
#'   (or `name`; the first column if neither is present), `label`, `value`,
#'   `group`. Nodes referenced by edges but absent here are added automatically.
#' @param directed Logical: Whether edges are directed.
#' @return Named list: The `graph_tables()` of the edge list.
#' @keywords internal
#' @noRd
graph_from_edge_list <- function(edges, nodes = NULL, directed = FALSE) {
  edges <- as_doubles(edges)
  nodes <- as_doubles(nodes)
  if (!is.data.frame(edges)) {
    abort(
      "Edge-list input to `draw_network()` must be a data frame.",
      class = c("rtemis_type_error", "rtemis_input_error")
    )
  }
  if (ncol(edges) < 2L) {
    abort(
      "Edge-list data frame must have at least 2 columns (source, target).",
      class = c("rtemis_dim_error", "rtemis_input_error")
    )
  }

  # Resolve source/target columns by name, falling back to position.
  src <- if ("source" %in% names(edges)) edges[["source"]] else edges[[1L]]
  tgt <- if ("target" %in% names(edges)) edges[["target"]] else edges[[2L]]
  src <- chart_text(src)
  tgt <- chart_text(tgt)
  wgt <- if ("weight" %in% names(edges)) number_column(edges, "weight")
  sgn <- if ("sign" %in% names(edges)) {
    number_column(edges, "sign")
  } else if (any(wgt < 0, na.rm = TRUE)) {
    # Weights of both signs, such as correlations, carry their signs, as the
    # entries of a matrix do.
    ifelse(wgt < 0, -1, 1)
  }

  for (end in list(list("source", src), list("target", tgt))) {
    empty <- which(is.na(end[[2L]]) | !nzchar(end[[2L]]))
    if (length(empty)) {
      abort(
        "Each edge must name its ",
        end[[1L]],
        " node; row ",
        empty[[1L]],
        " is missing.",
        class = c("rtemis_value_error", "rtemis_input_error")
      )
    }
  }
  odd <- which(!is.na(sgn) & !sgn %in% c(-1, 1))
  if (length(odd)) {
    abort(
      "Column 'sign' must hold -1, 1, or a missing value; row ",
      odd[[1L]],
      " holds ",
      sgn[[odd[[1L]]]],
      ".",
      class = c("rtemis_value_error", "rtemis_input_error")
    )
  }
  kept <- edge_rows(src, tgt, wgt, sgn, directed)
  src <- src[kept]
  tgt <- tgt[kept]
  wgt <- wgt[kept]
  sgn <- sgn[kept]
  edge_table <- data.frame(source = src, target = tgt)
  edge_table[["weight"]] <- wgt
  edge_table[["sign"]] <- sgn

  # Weighted degree per node: each edge adds its absolute weight to both of its
  # nodes, a self-loop once to its one, and an edge without a weight adds 1.
  edge_ids <- unique(c(src, tgt))
  weights <- if (is.null(wgt)) rep(1, length(src)) else abs(wgt)
  weights[is.na(weights)] <- 1
  other <- src != tgt
  degree <- sum_by(
    c(weights, weights[other]),
    match(c(src, tgt[other]), edge_ids),
    length(edge_ids)
  )

  if (is.null(nodes)) {
    node_table <- data.frame(id = edge_ids, label = edge_ids, value = degree)
    return(graph_tables(node_table, edge_table, directed))
  }
  if (!is.data.frame(nodes)) {
    abort(
      "`nodes` must be a data frame or NULL.",
      class = c("rtemis_type_error", "rtemis_input_error")
    )
  }
  id_col <- if ("id" %in% names(nodes)) {
    "id"
  } else if ("name" %in% names(nodes)) {
    "name"
  } else {
    names(nodes)[1L]
  }
  node_ids <- chart_text(nodes[[id_col]])
  check_node_ids(node_ids, paste0("Column '", id_col, "' of `nodes`"))
  # The nodes that only an edge names follow those of the table.
  added <- setdiff(edge_ids, node_ids)
  ids <- c(node_ids, added)
  own <- seq_along(node_ids)
  # A node in no edge has a degree of 0.
  value <- degree[match(ids, edge_ids)]
  value[is.na(value)] <- 0
  if ("value" %in% names(nodes)) {
    value[own] <- number_column(nodes, "value")
  }
  label <- ids
  if ("label" %in% names(nodes)) {
    label[own] <- chart_text(nodes[["label"]])
  }
  node_table <- data.frame(id = ids, label = label, value = value)
  if ("group" %in% names(nodes)) {
    node_table[["group"]] <- c(
      chart_text(nodes[["group"]]),
      rep(NA_character_, length(added))
    )
  }
  graph_tables(node_table, edge_table, directed)
} # /rtemis.draw::graph_from_edge_list

# -- Widget factory -------------------------------------------------------------

#' Build the render option for network graph
#'
#' The single implementation shared by [draw_graph()], which resolves its arguments
#' directly, and `compile()` on the corresponding [ChartConfig], which resolves
#' them from a config. The render targets stay with the caller.
#'
#' @inheritParams draw_graph
#'
#' @return [SigmaOption]: The option object, with the edge colors resolved.
#'
#' @author EDG
#' @keywords internal
#' @noRd
graph_option <- function(
  model,
  layout = "force",
  seed = 1L,
  node_size = 10,
  edge_scale = 3,
  node_opacity = 0.95,
  edge_opacity = 0.4,
  show_labels = TRUE,
  scale_by_degree = TRUE,
  color_by_group = FALSE,
  resolution = 1,
  blend_edges = FALSE,
  palette = NULL,
  node_color = NULL,
  positive_color = NULL,
  negative_color = NULL,
  title = NULL,
  theme = NULL
) {
  layout <- match.arg(layout, c("force", "circular", "circlepack", "random"))
  # Edge colors are baked into the option, so unset ones come from the theme
  # here; the rest of the theme is applied by draw()/render_widget().
  sign <- theme_sign_colors(theme)

  option <- SigmaOption(
    model = model,
    layout = layout,
    seed = seed,
    node_size = node_size,
    edge_scale = edge_scale,
    node_opacity = node_opacity,
    edge_opacity = edge_opacity,
    show_labels = show_labels,
    scale_by_degree = scale_by_degree,
    color_by_group = color_by_group,
    resolution = resolution,
    blend_edges = blend_edges,
    palette = if (!is.null(palette)) as.character(palette),
    node_color = node_color,
    positive_color = positive_color %||% sign[["positive"]],
    negative_color = negative_color %||% sign[["negative"]],
    title = title
  )

  option
} # /rtemis.draw::graph_option


#' Render a GraphModel as a Sigma.js htmlwidget
#'
#' Low-level renderer: takes a [GraphModel] (or a plain list with `nodes`,
#' `edges`, `directed`) and produces an interactive network htmlwidget backed by
#' Sigma.js + graphology. Most users call [draw_network()] instead.
#'
#' @param model [GraphModel] or named list: The graph to render.
#' @param layout Character \{"force", "circular", "circlepack", "random"\}:
#'   Layout algorithm. `"force"` is ForceAtlas2.
#' @param seed Integer \[0, Inf): Seed of the random number generator behind
#'   community detection, the force layout's starting positions, and the random
#'   layout. The same graph, layout, and seed give the same drawing.
#' @param node_size Numeric \[0, Inf): Base node radius in screen pixels.
#' @param edge_scale Numeric \[0, Inf): Multiplier mapping normalized edge weight
#'   to stroke width.
#' @param node_opacity Numeric \[0, 1\]: Node fill opacity.
#' @param edge_opacity Numeric \[0, 1\]: Edge stroke opacity.
#' @param show_labels Logical: Whether to render node labels.
#' @param scale_by_degree Logical: Scale each node's radius by its `value`
#'   (weighted degree); when `FALSE` all nodes use the base size.
#' @param color_by_group Logical: Color nodes by detected community (Louvain)
#'   instead of a single hue.
#' @param resolution Numeric \[0, Inf): Louvain resolution; higher yields more,
#'   smaller communities.
#' @param blend_edges Logical: Color each edge as the blend of its two endpoint
#'   node colors instead of by sign.
#' @param palette Optional Character: Categorical colors for communities. `NULL`
#'   uses the theme's palette.
#' @param node_color Optional Character: Single node color used when
#'   `color_by_group` is `FALSE`. `NULL` uses the first color of `palette`.
#' @param positive_color Optional Character: Edge color for positive-sign
#'   edges. `NULL` uses the theme's positive color.
#' @param negative_color Optional Character: Edge color for negative-sign
#'   edges. `NULL` uses the theme's negative color.
#' @param title Optional Character: Title shown above the network.
#' @param theme Optional [Theme], list, or `NA`: Theme override. `NULL` enables
#'   light/dark auto-detection (matching [draw()]).
#' @param width Optional Character or Numeric: Widget width.
#' @param height Optional Character or Numeric: Widget height.
#' @param element_id Optional Character: Explicit element ID.
#' @param filename Optional Character: If provided, save the widget to this file
#'   via [save_drawing()].
#' @return htmlwidget.
#' @export
#'
#' @examples
#' model <- GraphModel(
#'   nodes = list(GraphNode(id = "a"), GraphNode(id = "b")),
#'   edges = list(GraphEdge(source = "a", target = "b")),
#'   directed = FALSE
#' )
#' draw_graph(model)
draw_graph <- function(
  model,
  layout = "force",
  seed = 1L,
  node_size = 10,
  edge_scale = 3,
  node_opacity = 0.95,
  edge_opacity = 0.4,
  show_labels = TRUE,
  scale_by_degree = TRUE,
  color_by_group = FALSE,
  resolution = 1,
  blend_edges = FALSE,
  palette = NULL,
  node_color = NULL,
  positive_color = NULL,
  negative_color = NULL,
  title = NULL,
  theme = NULL,
  width = NULL,
  height = NULL,
  element_id = NULL,
  filename = NULL
) {
  option <- graph_option(
    model = model,
    layout = layout,
    seed = seed,
    node_size = node_size,
    edge_scale = edge_scale,
    node_opacity = node_opacity,
    edge_opacity = edge_opacity,
    show_labels = show_labels,
    scale_by_degree = scale_by_degree,
    color_by_group = color_by_group,
    resolution = resolution,
    blend_edges = blend_edges,
    palette = palette,
    node_color = node_color,
    positive_color = positive_color,
    negative_color = negative_color,
    title = title,
    theme = theme
  )

  draw(
    option,
    theme = theme,
    width = width,
    height = height,
    element_id = element_id,
    filename = filename
  )
}

# -- Tier 1: draw_network -------------------------------------------------------

#' Draw a Network / Graph
#'
#' Render a network with Sigma.js. Accepts either a square weight / adjacency
#' matrix (e.g. a correlation matrix) or an edge-list data frame, dispatching on
#' the type of `x`. Communities are detected with Louvain and laid out with
#' ForceAtlas2 by default.
#'
#' @param x Numeric matrix or data.frame: A square weight / adjacency matrix, or
#'   an edge-list data frame with `source` / `target` columns (and optional
#'   `weight`, `sign`). For a matrix, dimnames supply node ids, the same for
#'   rows and columns, and `[i, j]` is the edge weight (zero / `NA` entries
#'   produce no edge); the absolute value drives thickness and the sign drives
#'   color. An undirected graph takes an edge from either triangle, and stops
#'   the call where both hold one with different weights. For an edge list,
#'   `source` and `target` name the endpoints (the first two columns if those
#'   names are absent), with optional `weight` and `sign` columns. Without
#'   `sign`, an edge list with a negative weight takes the signs of its weights.
#'   Rows of one pair of nodes, in either order in an undirected graph, are one
#'   edge where their weights and signs agree, and stop the call where they
#'   differ. Weights agree within 1e-9 of the largest, the rounding of a
#'   computed matrix; two different whole numbers differ.
#' @param nodes Optional Data frame: Node attributes (`id`/`name`, `label`,
#'   `value`, `group`). Used only with edge-list input; ignored for matrix
#'   input.
#' @param directed Logical: Whether the graph is directed.
#' @param threshold Optional Numeric \[0, Inf): For matrix input, drop edges
#'   whose absolute weight is below this value.
#' @param self_loops Logical: For matrix input, whether to keep diagonal
#'   self-edges.
#' @inheritParams draw_graph
#' @return htmlwidget.
#' @examples
#' # Correlation matrix
#' draw_network(cor(mtcars), threshold = 0.5)
#'
#' # Edge list
#' edges <- data.frame(
#'   source = c("a", "a", "b"),
#'   target = c("b", "c", "c"),
#'   weight = c(1, 2, 0.5)
#' )
#' draw_network(edges)
#' @export
draw_network <- function(
  x,
  nodes = NULL,
  directed = FALSE,
  threshold = NULL,
  self_loops = FALSE,
  layout = "force",
  seed = 1L,
  node_size = 10,
  edge_scale = 3,
  node_opacity = 0.95,
  edge_opacity = 0.4,
  show_labels = TRUE,
  scale_by_degree = TRUE,
  color_by_group = FALSE,
  resolution = 1,
  blend_edges = FALSE,
  palette = NULL,
  node_color = NULL,
  positive_color = NULL,
  negative_color = NULL,
  title = NULL,
  theme = NULL,
  width = NULL,
  height = NULL,
  element_id = NULL,
  filename = NULL
) {
  if (is.matrix(x)) {
    model <- graph_from_matrix(
      x,
      directed = directed,
      self_loops = self_loops,
      threshold = threshold
    )
  } else if (is.data.frame(x)) {
    model <- graph_from_edge_list(x, nodes = nodes, directed = directed)
  } else {
    abort(
      "`x` must be a square numeric matrix or an edge-list data frame; got ",
      paste(class(x), collapse = "/"),
      ".",
      class = c("rtemis_type_error", "rtemis_input_error")
    )
  }

  draw_graph(
    model,
    layout = layout,
    seed = seed,
    node_size = node_size,
    edge_scale = edge_scale,
    node_opacity = node_opacity,
    edge_opacity = edge_opacity,
    show_labels = show_labels,
    scale_by_degree = scale_by_degree,
    color_by_group = color_by_group,
    resolution = resolution,
    blend_edges = blend_edges,
    palette = palette,
    node_color = node_color,
    positive_color = positive_color,
    negative_color = negative_color,
    title = title,
    theme = theme,
    width = width,
    height = height,
    element_id = element_id,
    filename = filename
  )
}
