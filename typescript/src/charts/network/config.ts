import { NETWORK_DEFAULTS } from "../../options/defaults.ts";
import { membersOf } from "../../options/members.ts";
import { channelsOf } from "../../shared/color.ts";
import { asArray, type ColumnNames, isWhole } from "../../shared/source.ts";
import { RTEMIS_PALETTE, SIGN_COLORS } from "../../theme/tokens.ts";

/** A network layout: ForceAtlas2, a ring ordered by community, nested community circles, or random. */
export type NetworkLayout = "force" | "circular" | "circlepack" | "random";

/**
 * An instance of the `chart/network/v1` schema, written by rtemis.draw's
 * `NetworkConfig` class. Every member is optional. `directed`, `threshold`,
 * and `self_loops` describe the graph the host builds from its data; the
 * other members describe its layout and its look.
 */
export interface NetworkChartConfig {
  readonly type?: "network";
  readonly title?: string | null;
  readonly directed?: boolean;
  readonly threshold?: number | null;
  readonly self_loops?: boolean;
  /** Default `"force"`. */
  readonly layout?: NetworkLayout;
  /**
   * Seed of the random number generator behind community detection, the
   * force layout's starting positions, and the random layout. Default 1.
   */
  readonly seed?: number;
  /** Louvain resolution: higher values find more, smaller communities. Default 1. */
  readonly cluster_resolution?: number;
  /** Size each node by its value, the weighted degree. Default `true`. */
  readonly scale_by_degree?: boolean;
  /** Color each node by its community. Default `false`. */
  readonly color_by_group?: boolean;
  /** Color each edge as the mean of its two nodes' colors. Default `false`. */
  readonly blend_edges?: boolean;
  /** Draw node labels. Default `true`. */
  readonly show_labels?: boolean;
  /** Base node radius in screen pixels. Default 10. */
  readonly node_size?: number;
  /** Edge width at the largest weight, in pixels. Default 3. */
  readonly edge_scale?: number;
  /** Default 0.95. */
  readonly node_opacity?: number;
  /** Default 0.4. */
  readonly edge_opacity?: number;
  /** Community colors; unset uses the host's palette. */
  readonly palette?: ColumnNames | null;
  /** Node color when nodes are not colored by community; unset uses the palette's first color. */
  readonly node_color?: string | null;
  /** Color of an edge of positive sign; unset uses the host's positive color. */
  readonly positive_color?: string | null;
  /** Color of an edge of negative sign; unset uses the host's negative color. */
  readonly negative_color?: string | null;
}

/** Every member of {@link NetworkChartConfig}, checked against `chart/network/v1`. */
export const NETWORK_CHART_CONFIG_MEMBERS = /* @__PURE__ */ membersOf(NETWORK_DEFAULTS);

/** One node of a network. */
export interface GraphNode {
  readonly id: string;
  /** Display label; unset uses the id. */
  readonly label?: string | null;
  /** Size weight. Where no node has one, each node's is its weighted degree. */
  readonly value?: number | null;
  /** Categorical key carried on the node. */
  readonly group?: string | null;
}

/** One edge of a network. */
export interface GraphEdge {
  readonly source: string;
  readonly target: string;
  /** Edge magnitude, which sets its width; unset counts as 1. */
  readonly weight?: number | null;
  /**
   * Sign of the underlying value, such as a correlation's, which sets its
   * color. Where no edge has one and a weight is negative, each edge takes its
   * weight's.
   */
  readonly sign?: 1 | -1 | null;
}

/**
 * A network as the host builds it from its data. An edge list is a model of
 * `edges` alone.
 */
export interface GraphModel {
  /** Unset, the nodes are those that the edges name: the sources, then the targets. */
  readonly nodes?: readonly GraphNode[] | null;
  readonly edges: readonly GraphEdge[];
  readonly directed?: boolean | null;
}

/** The attributes {@link buildNetworkGraph} gives each node. */
export interface NetworkNodeAttributes {
  label: string;
  x: number;
  y: number;
  value: number;
  /** The node's value over the largest value, or over 1 when every value is below 1. */
  valueNorm: number;
  group: string | null;
  community: number;
}

/** The attributes {@link buildNetworkGraph} gives each edge. */
export interface NetworkEdgeAttributes {
  /** The edge's absolute weight over the largest absolute weight. */
  weightNorm: number;
  sign: number;
  /** The weight Louvain uses: `weightNorm`, or 0 for an edge of negative sign. */
  louvainWeight: number;
}

/** The members of a Graphology graph the network functions use. */
export interface NetworkGraph {
  readonly order: number;
  readonly size: number;
  addNode(node: string, attributes: NetworkNodeAttributes): unknown;
  addEdgeWithKey(
    edge: string,
    source: string,
    target: string,
    attributes: NetworkEdgeAttributes,
  ): unknown;
  hasNode(node: string): boolean;
  hasEdge(source: string, target: string): boolean;
  nodes(): string[];
  getNodeAttributes(node: string): object;
  getEdgeAttributes(edge: string): object;
  setNodeAttribute(node: string, name: "x" | "y", value: number): unknown;
  extremities(edge: string): [string, string];
  areNeighbors(node: string, neighbor: string): boolean;
}

/**
 * The Graphology constructor and algorithms the network functions run, as
 * the host loads them: `graphology`, `graphology-communities-louvain`,
 * `graphology-layout-forceatlas2`, and `circlepack` and `random` from
 * `graphology-layout`. The package ships none of them.
 */
export interface NetworkLibraries<G extends NetworkGraph = NetworkGraph> {
  readonly Graph: new (options: { type: "directed" | "undirected" }) => G;
  readonly louvain: {
    assign(
      graph: G,
      options: {
        nodeCommunityAttribute: string;
        getEdgeWeight: string;
        resolution: number;
        rng: () => number;
      },
    ): void;
  };
  readonly forceAtlas2: {
    assign(graph: G, options: { iterations: number; settings: object }): void;
    inferSettings(graph: G): object;
  };
  readonly circlepack: {
    assign(graph: G, options: { hierarchyAttributes: string[]; rng: () => number }): void;
  };
  readonly random: { assign(graph: G, options: { rng: () => number }): void };
}

/** A linear congruential generator of numbers in [0, 1) from an integer seed. */
function seededRandom(start: number): () => number {
  let seed = Math.trunc(start) >>> 0;
  return () => {
    seed = (Math.imul(1664525, seed) + 1013904223) >>> 0;
    return seed / 4294967296;
  };
}

/** The weight of an edge, or `null` where it has none. */
const weightOf = (e: GraphEdge) =>
  e.weight === undefined || Number.isNaN(e.weight) ? null : e.weight;

const absWeight = (e: GraphEdge) => Math.abs(weightOf(e) ?? 1);

/**
 * Whether two weights of one pair of nodes are the same: they differ by at most
 * 1e-9 of the largest weight of the network, the rounding of a computed matrix,
 * or, for two whole numbers up to 2^53, they are equal.
 */
function sameWeight(a: number | null, b: number | null, largest: number): boolean {
  if (a === null || b === null || a === b) return a === b;
  return !(isWhole(a) && isWhole(b)) && Math.abs(a - b) <= 1e-9 * largest;
}

/** The nodes that the edges name, in order of first appearance: the sources, then the targets. */
const namedNodes = (edges: readonly GraphEdge[]): GraphNode[] =>
  [...new Set([...edges.map((e) => e.source), ...edges.map((e) => e.target)])].map((id) => ({
    id,
  }));

/**
 * The edges with their signs: as given, or, where no edge has a sign and a
 * weight is negative, each weight's.
 */
function signedEdges(edges: readonly GraphEdge[]): readonly GraphEdge[] {
  if (edges.some((e) => e.sign) || !edges.some((e) => (weightOf(e) ?? 0) < 0)) return edges;
  return edges.map((e) => {
    const weight = weightOf(e);
    return weight === null ? e : { ...e, sign: weight < 0 ? -1 : 1 };
  });
}

/**
 * The weighted degree of each node in an edge: the sum of the absolute weights
 * of its edges, where an edge without a weight adds 1 and a self-loop counts
 * once.
 */
function weightedDegree(edges: readonly GraphEdge[]): Map<string, number> {
  const degree = new Map<string, number>();
  const add = (id: string, weight: number) => degree.set(id, (degree.get(id) ?? 0) + weight);
  for (const e of edges) {
    add(e.source, absWeight(e));
    if (e.target !== e.source) add(e.target, absWeight(e));
  }
  return degree;
}

/**
 * The Graphology graph of a network, laid out: nodes in model order, or those
 * that the edges name, with their label, value, and normalized value, the
 * value being the weighted degree where no node has one; one edge of each node
 * pair, in model order, keyed by its index, skipping an edge whose node is
 * missing, with its absolute weight over the largest among the edges kept and
 * its sign ({@link signedEdges}). Edges of one
 * pair are one edge where their weights ({@link sameWeight}) and signs agree,
 * and an error where they differ; a weight too small to show has no sign. An
 * infinite weight is an error;
 * Louvain communities at `cluster_resolution`, with edges of
 * negative sign weighted 0; and node positions from `layout`, ForceAtlas2
 * running 200 iterations from random starting positions. One generator,
 * seeded by `seed`, drives Louvain, the starting positions, and the
 * circlepack and random layouts, so the same model and config give the same
 * graph.
 */
export function buildNetworkGraph<G extends NetworkGraph>(
  model: GraphModel,
  config: NetworkChartConfig,
  libraries: NetworkLibraries<G>,
): G {
  const { Graph, louvain, forceAtlas2, circlepack, random } = libraries;
  const rng = seededRandom(config.seed ?? NETWORK_DEFAULTS.seed);
  const graph = new Graph({ type: model.directed ? "directed" : "undirected" });
  const edges = signedEdges(model.edges);
  const nodes = model.nodes ?? namedNodes(edges);
  const ids = new Set(nodes.map((n) => n.id));
  const kept: GraphEdge[] = [];
  const pairs = new Map<string, GraphEdge>();
  let largest = 0;
  for (const e of edges) {
    const weight = Math.abs(weightOf(e) ?? 0);
    if (weight === Infinity) {
      throw new Error(
        `The weight of an edge must be finite or missing. The edge from '${e.source}' to '${e.target}' held ${e.weight}.`,
      );
    }
    largest = Math.max(largest, weight);
  }
  for (const e of edges) {
    if (!ids.has(e.source) || !ids.has(e.target)) continue;
    const pair = JSON.stringify(
      model.directed || e.source <= e.target ? [e.source, e.target] : [e.target, e.source],
    );
    const drawn = pairs.get(pair);
    if (drawn) {
      const weight = weightOf(e);
      const unsigned = weight !== null && Math.abs(weight) <= 1e-9 * largest;
      if (
        sameWeight(weightOf(drawn), weight, largest) &&
        (unsigned || (drawn.sign ?? null) === (e.sign ?? null))
      ) {
        continue;
      }
      throw new Error(
        `Each pair of nodes must have one edge. Two edges join '${e.source}' and '${e.target}' with different weights or signs. Combine them before building.`,
      );
    }
    pairs.set(pair, e);
    kept.push(e);
  }
  const degree = nodes.some((n) => typeof n.value === "number") ? null : weightedDegree(kept);
  const sizeWeight = (n: GraphNode) => (degree ? degree.get(n.id) : n.value) ?? 0;
  const maxValue = nodes.reduce((m, n) => Math.max(m, sizeWeight(n)), 1);
  nodes.forEach((node, i) => {
    const angle = (2 * Math.PI * i) / nodes.length;
    graph.addNode(node.id, {
      label: node.label ?? node.id,
      x: Math.cos(angle),
      y: Math.sin(angle),
      value: sizeWeight(node),
      valueNorm: sizeWeight(node) / maxValue,
      group: node.group ?? null,
      community: 0,
    });
  });
  const maxWeight = kept.reduce((m, e) => Math.max(m, absWeight(e)), 1e-9);
  for (const e of kept) {
    const sign = e.sign ?? 0;
    const weightNorm = absWeight(e) / maxWeight;
    // Louvain takes nonnegative weights; an edge of negative sign weighs 0 so
    // that it does not pull its nodes into one community.
    graph.addEdgeWithKey(String(graph.size), e.source, e.target, {
      weightNorm,
      sign,
      louvainWeight: sign < 0 ? 0 : weightNorm,
    });
  }
  if (graph.size > 0) {
    louvain.assign(graph, {
      nodeCommunityAttribute: "community",
      getEdgeWeight: "louvainWeight",
      resolution: config.cluster_resolution ?? NETWORK_DEFAULTS.cluster_resolution,
      rng,
    });
  }
  const layout = config.layout ?? NETWORK_DEFAULTS.layout;
  if (layout === "circular") {
    const community = (id: string) => nodeAttributes(graph, id).community;
    const ids = graph.nodes().sort((a, b) => community(a) - community(b));
    ids.forEach((id, i) => {
      const angle = (2 * Math.PI * i) / ids.length;
      graph.setNodeAttribute(id, "x", Math.cos(angle));
      graph.setNodeAttribute(id, "y", Math.sin(angle));
    });
  } else if (layout === "circlepack") {
    circlepack.assign(graph, { hierarchyAttributes: ["community"], rng });
  } else if (layout === "random") {
    random.assign(graph, { rng });
  } else if (graph.order > 0) {
    // ForceAtlas2 is deterministic; the seed sets where it starts.
    for (const id of graph.nodes()) {
      graph.setNodeAttribute(id, "x", 2 * rng() - 1);
      graph.setNodeAttribute(id, "y", 2 * rng() - 1);
    }
    forceAtlas2.assign(graph, {
      iterations: 200,
      settings: { ...forceAtlas2.inferSettings(graph), scalingRatio: 10 },
    });
  }
  return graph;
}

const nodeAttributes = (graph: NetworkGraph, id: string) =>
  graph.getNodeAttributes(id) as NetworkNodeAttributes;
const edgeAttributes = (graph: NetworkGraph, id: string) =>
  graph.getEdgeAttributes(id) as NetworkEdgeAttributes;

/** Theme values the network reducers need. */
export interface NetworkAppearance {
  /** The host's categorical palette; unset uses rtemis' palette. */
  readonly palette?: readonly string[];
  /** Colors of edges of positive and negative sign; unset uses the sign colors. */
  readonly positive_color?: string;
  readonly negative_color?: string;
  /** Label color; unset follows the scheme. */
  readonly label_color?: string;
  readonly font_family?: string;
  /** Default `"light"`. */
  readonly scheme?: "light" | "dark";
}

/** Alpha channel, of 255, of a node outside the hovered node's neighborhood: 30% of its color. */
const FADED_ALPHA = 77;

/** Color of an edge of neither sign. */
export const NEUTRAL_EDGE_COLOR = "#9aa0a6";

/** Channels in [0, 255] as a hex color. */
const hexOf = (channels: readonly number[]) =>
  `#${channels.map((v) => Math.round(v).toString(16).padStart(2, "0")).join("")}`;

/** An opaque color with an alpha channel of 0 to 255; another color unchanged. */
function withAlpha(color: string, alpha: number): string {
  const c = channelsOf(color);
  if (c?.[3] !== 1) return color;
  return hexOf([...c.slice(0, 3), Math.max(0, Math.min(255, alpha))]);
}

/** The channel-wise mean of two colors; the first color when either cannot be read. */
function blendColors(a: string, b: string): string {
  const pa = channelsOf(a);
  const pb = channelsOf(b);
  if (!pa || !pb) return a;
  return hexOf([0, 1, 2].map((i) => Math.floor(((pa[i] as number) + (pb[i] as number)) / 2)));
}

/** Edge size that Sigma draws one pixel wide: a node's size is its radius, and an edge's is twice its width. */
const EDGE_SIZE_PER_PIXEL = 2;

/** The least width of an edge, in pixels. */
const MIN_EDGE_WIDTH = 0.5;

/** The most nodes of a network whose labels are drawn close together. */
const CLOSE_LABEL_NODES = 100;

/**
 * The side in pixels of the squares in which Sigma draws one label. In squares
 * of 50 pixels, networks of 10 to 100 nodes show most of the labels that overlap
 * no other; in larger networks most labels would overlap.
 */
const CLOSE_LABELS = 50;
const SPARSE_LABELS = 100;

/** The Sigma settings under which the sizes of {@link networkReducers} are pixels. */
export interface NetworkSettings {
  readonly itemSizesReference: "screen";
  readonly minEdgeThickness: number;
  readonly renderLabels: boolean;
  readonly renderEdgeLabels: false;
  readonly labelGridCellSize: number;
  readonly labelRenderedSizeThreshold: 0;
}

/**
 * The Sigma settings of a network, which a host passes as `settings` with its
 * own: sizes in pixels at any scale of the layout, edges of at least 0.5
 * pixels, node labels by `show_labels`, and no edge labels. Of the nodes that
 * stand close to each other the largest has its label, in squares of 50 pixels
 * up to 100 nodes and of 100 pixels in larger networks; a node of any size can
 * have one, and zooming in shows more.
 */
export function networkSettings(graph: NetworkGraph, config: NetworkChartConfig): NetworkSettings {
  return {
    itemSizesReference: "screen",
    minEdgeThickness: MIN_EDGE_WIDTH * EDGE_SIZE_PER_PIXEL,
    renderLabels: config.show_labels ?? NETWORK_DEFAULTS.show_labels,
    renderEdgeLabels: false,
    labelGridCellSize: graph.order > CLOSE_LABEL_NODES ? SPARSE_LABELS : CLOSE_LABELS,
    labelRenderedSizeThreshold: 0,
  };
}

/** Sigma node and edge reducers: the display attributes of each node and edge. */
export interface NetworkReducers {
  nodeReducer(node: string, data: object): Record<string, unknown>;
  edgeReducer(edge: string, data: object): Record<string, unknown>;
}

/**
 * The display attributes of a laid-out network, as Sigma reducers that the
 * SVG export also calls. A node's radius is `node_size`, scaled by
 * 0.5 plus its normalized value when `scale_by_degree` is set; its color is
 * its community's palette color or `node_color`; its label faces the
 * graph's center. An edge's width is its normalized weight times
 * `edge_scale`, at least 0.5 pixels, and its `size` twice that width, as Sigma
 * reads it; its color is the mean of its nodes'
 * colors when `blend_edges` is set, else its sign's color. While `hovered()`
 * names a node, the node shows its label on a backdrop, every node outside
 * its neighborhood keeps 30% of its color without a label, and every edge
 * not touching it fades.
 */
export function networkReducers(
  graph: NetworkGraph,
  config: NetworkChartConfig,
  appearance: NetworkAppearance = {},
  hovered: () => string | null = () => null,
): NetworkReducers {
  const memberPalette = asArray(config.palette);
  const palette =
    memberPalette.length > 0
      ? memberPalette
      : appearance.palette && appearance.palette.length > 0
        ? appearance.palette
        : RTEMIS_PALETTE;
  const nodeColor = config.node_color ?? (palette[0] as string);
  const byGroup = config.color_by_group ?? NETWORK_DEFAULTS.color_by_group;
  const colorOf = (community: number) =>
    byGroup
      ? (palette[((community % palette.length) + palette.length) % palette.length] as string)
      : nodeColor;
  const positive = config.positive_color ?? appearance.positive_color ?? SIGN_COLORS.positive;
  const negative = config.negative_color ?? appearance.negative_color ?? SIGN_COLORS.negative;
  const dark = appearance.scheme === "dark";
  const labelColor = appearance.label_color ?? (dark ? "#e6e6e6" : "#1a1a1a");
  const nodeSize = config.node_size ?? NETWORK_DEFAULTS.node_size;
  const byDegree = config.scale_by_degree ?? NETWORK_DEFAULTS.scale_by_degree;
  const nodeOpacity = config.node_opacity ?? NETWORK_DEFAULTS.node_opacity;
  const edgeScale = config.edge_scale ?? NETWORK_DEFAULTS.edge_scale;
  const edgeOpacity = config.edge_opacity ?? NETWORK_DEFAULTS.edge_opacity;
  let minX = Number.POSITIVE_INFINITY;
  let maxX = Number.NEGATIVE_INFINITY;
  for (const id of graph.nodes()) {
    const x = nodeAttributes(graph, id).x;
    minX = Math.min(minX, x);
    maxX = Math.max(maxX, x);
  }
  const centerX = graph.order > 0 ? (minX + maxX) / 2 : 0;
  return {
    nodeReducer(node, data) {
      const attrs = nodeAttributes(graph, node);
      const out: Record<string, unknown> = {
        ...data,
        size: byDegree ? Math.max(1, nodeSize * (0.5 + (attrs.valueNorm || 0))) : nodeSize,
        color: colorOf(attrs.community || 0),
        opacity: nodeOpacity,
        labelPosition: attrs.x > centerX ? "left" : "right",
        labelColor,
        ...(appearance.font_family ? { labelFont: appearance.font_family } : {}),
        backdropVisibility: "hidden",
      };
      const over = hovered();
      if (over === node) {
        out.backdropVisibility = "visible";
        out.backdropColor = dark ? "#505050" : "#cbcbcb";
        out.backdropShadowColor = "transparent";
        out.backdropShadowBlur = 0;
      } else if (over && !graph.areNeighbors(over, node)) {
        out.color = withAlpha(out.color as string, FADED_ALPHA);
        out.opacity = FADED_ALPHA / 255;
        out.label = "";
      }
      return out;
    },
    edgeReducer(edge, data) {
      const attrs = edgeAttributes(graph, edge);
      const [source, target] = graph.extremities(edge);
      const color =
        (config.blend_edges ?? NETWORK_DEFAULTS.blend_edges)
          ? blendColors(
              colorOf(nodeAttributes(graph, source).community),
              colorOf(nodeAttributes(graph, target).community),
            )
          : attrs.sign > 0
            ? positive
            : attrs.sign < 0
              ? negative
              : NEUTRAL_EDGE_COLOR;
      const over = hovered();
      return {
        ...data,
        size: EDGE_SIZE_PER_PIXEL * Math.max(MIN_EDGE_WIDTH, (attrs.weightNorm ?? 0.5) * edgeScale),
        color,
        opacity:
          over && source !== over && target !== over ? Math.min(edgeOpacity, 0.06) : edgeOpacity,
      };
    },
  };
}
