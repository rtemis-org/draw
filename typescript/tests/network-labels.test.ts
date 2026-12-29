import { describe, expect, it } from "vitest";
import type { NetworkGraph } from "../src/charts/network/config.ts";
import { networkReducers } from "../src/charts/network/config.ts";
import {
  attachNetworkLabels,
  type NetworkRenderer,
  type NetworkRendererEvent,
  networkLabels,
} from "../src/charts/network/labels.ts";

interface Node {
  readonly id: string;
  readonly at: readonly [number, number];
  readonly degree: number;
  readonly label?: string;
}

const graphOf = (nodes: readonly Node[]) => {
  const byId = new Map(nodes.map((n) => [n.id, n]));
  return {
    order: nodes.length,
    nodes: () => nodes.map((n) => n.id),
    degree: (id: string) => byId.get(id)?.degree ?? 0,
    getNodeAttributes: (id: string) => {
      const n = byId.get(id) as Node;
      return { label: n.label ?? id, x: n.at[0], y: n.at[1], valueNorm: 0, community: 0 };
    },
    areNeighbors: () => false,
  } as unknown as NetworkGraph;
};

/**
 * A Sigma renderer without a page: letters of 10 pixels, frames that run on
 * `tick()`, and a zoom by which the pixel of a node is its position over the
 * ratio of the camera.
 */
function rendererOf(nodes: readonly Node[]) {
  const graph = graphOf(nodes);
  const listeners = new Map<string, Set<() => void>>();
  const emit = (event: string) => {
    for (const listener of [...(listeners.get(event) ?? [])]) listener();
  };
  const fonts = new Set<() => void>();
  let frames: (() => void)[] = [];
  const state = {
    hovered: null as string | null,
    ratio: 1,
    width: 500,
    letter: 10,
    isAnimated: false,
    renderLabels: true,
    refreshed: [] as (string[] | "all")[],
    frames: () => frames.length,
    listeners: () => [...listeners.values()].reduce((n, l) => n + l.size, fonts.size),
  };
  const data = new Map<string, Record<string, unknown>>();
  const reducers = networkReducers(graph, {}, { font_family: "Inter" }, () => state.hovered);
  const reduce = (ids: readonly string[]) => {
    for (const id of ids) data.set(id, reducers.nodeReducer(id, graph.getNodeAttributes(id)));
  };
  const render = () => emit("afterRender");
  const pen = { font: "", measureText: (text: string) => ({ width: state.letter * text.length }) };
  const page = {
    defaultView: {
      requestAnimationFrame: (run: () => void) => frames.push(run),
      cancelAnimationFrame: () => {
        frames = [];
      },
    },
    createElement: () => ({ getContext: () => pen }),
    fonts: {
      addEventListener: (_: string, run: () => void) => fonts.add(run),
      removeEventListener: (_: string, run: () => void) => fonts.delete(run),
    },
  };
  const renderer: NetworkRenderer = {
    getGraph: () => graph,
    getContainer: () => ({ ownerDocument: page }) as unknown as HTMLElement,
    getDimensions: () => ({ width: state.width, height: 400 }),
    getCamera: () => ({
      getState: () => ({ ratio: state.ratio, angle: 0 }),
      isAnimated: () => state.isAnimated,
    }),
    getSetting: () => state.renderLabels,
    getNodeDisplayData: (id) => data.get(id),
    framedGraphToViewport: ({ x, y }) => ({ x: x / state.ratio, y: y / state.ratio }),
    scaleSize: (size) => size,
    refresh(options) {
      const ids = options?.partialGraph.nodes ?? graph.nodes();
      state.refreshed.push(options ? ids : "all");
      reduce(ids);
      if (!options) emit("afterProcess");
      render();
    },
    on: (event: NetworkRendererEvent, run) => {
      listeners.set(event, (listeners.get(event) ?? new Set()).add(run));
    },
    off: (event: NetworkRendererEvent, run) => listeners.get(event)?.delete(run),
  };
  reduce(graph.nodes());
  return Object.assign(state, {
    renderer,
    emit,
    render,
    loadFont: () => {
      for (const run of [...fonts]) run();
    },
    tick: () => {
      const due = frames;
      frames = [];
      for (const run of due) run();
    },
    fontOf: (id: string) => data.get(id)?.labelFont,
    shown: () => graph.nodes().filter((id) => data.get(id)?.labelVisibility === "visible"),
  });
}

/** Two nodes whose labels overlap at a ratio of 1 and are apart at 0.5, and one far from both. */
const CLOSE: Node[] = [
  { id: "low", at: [100, 100], degree: 1 },
  { id: "high", at: [100, 108], degree: 4 },
  { id: "far", at: [400, 300], degree: 1 },
];

describe("networkLabels", () => {
  const boxes: Record<string, [number, number]> = { a: [0, 0], b: [5, 5], c: [15, 13], d: [90, 0] };
  const boxOf = (id: string) => {
    const [x, y] = boxes[id] as [number, number];
    return { x, y, width: 10, height: 10 };
  };
  const at = [0, 0] as const;
  const four = (degrees: number[]) =>
    graphOf(["a", "b", "c", "d"].map((id, i) => ({ id, at, degree: degrees[i] as number })));

  it("keeps the labels of the nodes with the most edges, and of equal ones the first", () => {
    expect([...networkLabels(four([1, 3, 1, 1]), boxOf)]).toEqual(["b", "d"]);
    expect([...networkLabels(four([1, 1, 1, 1]), boxOf)]).toEqual(["a", "c", "d"]);
    const b = (id: string) => id === "b";
    expect([...networkLabels(four([9, 1, 9, 1]), boxOf, b)]).toEqual(["b", "d"]);
  });

  it("gives no place to a node without a label", () => {
    const some = (id: string) => (id === "b" ? null : boxOf(id));
    expect([...networkLabels(four([1, 9, 1, 1]), some)]).toEqual(["a", "c", "d"]);
  });

  it("keeps labels 4 pixels apart beside and 2 above each other, and drops none that has room", () => {
    let seed = 7;
    const next = () => {
      seed = (seed * 48271) % 2147483647;
      return seed / 2147483647;
    };
    const nodes = Array.from({ length: 400 }, (_, i) => ({
      id: `n${i}`,
      at: [0, 0] as const,
      degree: Math.floor(9 * next()),
    }));
    const placed = new Map(
      nodes.map((n) => [n.id, { x: 600 * next(), y: 400 * next() - 50, width: 50, height: 14 }]),
    );
    const box = (id: string) => placed.get(id) as { x: number; y: number };
    const kept = networkLabels(graphOf(nodes), (id) => placed.get(id) ?? null);
    const meet = (a: string, b: string) =>
      a !== b && Math.abs(box(a).x - box(b).x) < 54 && Math.abs(box(a).y - box(b).y) < 16;
    for (const { id } of nodes) {
      expect([...kept].some((other) => meet(id, other))).toBe(!kept.has(id));
    }
  });
});

describe("attachNetworkLabels", () => {
  it("hides the label that overlaps that of a node with more edges, at once", () => {
    const r = rendererOf(CLOSE);
    attachNetworkLabels(r.renderer);
    expect(r.shown()).toEqual(["high", "far"]);
    expect(r.frames()).toBe(0);
  });

  it("chooses again in the frame after a zoom has ended, and once", () => {
    const r = rendererOf(CLOSE);
    attachNetworkLabels(r.renderer);
    r.isAnimated = true;
    for (const ratio of [0.8, 0.6, 0.5]) {
      r.ratio = ratio;
      r.render();
      r.render();
      expect(r.frames()).toBe(1);
      r.tick();
      expect(r.shown()).toEqual(["high", "far"]);
    }
    r.isAnimated = false;
    r.tick();
    expect(r.shown()).toEqual(["low", "high", "far"]);
    expect(r.refreshed.at(-1)).toEqual(["low"]);
    expect(r.frames()).toBe(0);
    // A render of the same view, as of a pan, chooses nothing.
    r.render();
    expect(r.frames()).toBe(0);
  });

  it("chooses again after a resize, a change of the graph or a setting, and a drag", () => {
    const r = rendererOf(CLOSE);
    attachNetworkLabels(r.renderer);
    r.width = 300;
    r.render();
    expect(r.frames()).toBe(1);
    r.tick();
    r.renderer.refresh();
    expect(r.frames()).toBe(1);
    r.tick();
    r.emit("nodeDragStart");
    r.renderer.refresh();
    r.tick();
    expect(r.frames()).toBe(0);
    r.emit("nodeDragEnd");
    expect(r.frames()).toBe(1);
  });

  it("shows the label of the node under the pointer, and the others again after it", () => {
    const r = rendererOf(CLOSE);
    attachNetworkLabels(r.renderer);
    r.hovered = "low";
    r.renderer.refresh();
    expect(r.shown()).toContain("low");
    r.tick();
    expect(r.shown()).toEqual(["low", "far"]);
    r.hovered = null;
    r.renderer.refresh();
    r.tick();
    expect(r.shown()).toEqual(["high", "far"]);
  });

  it("chooses nothing without labels, and chooses once they are on", () => {
    const r = rendererOf(CLOSE);
    r.renderLabels = false;
    attachNetworkLabels(r.renderer);
    r.renderer.refresh();
    expect([r.shown(), r.frames()]).toEqual([[], 0]);
    r.renderLabels = true;
    r.renderer.refresh();
    r.tick();
    expect(r.shown()).toEqual(["high", "far"]);
  });

  it("draws and measures the labels again in a font that loads later", () => {
    const pair: Node[] = [
      { id: "wide", at: [100, 100], degree: 2 },
      { id: "next", at: [155, 100], degree: 1 },
      { id: "far", at: [400, 300], degree: 1 },
    ];
    const r = rendererOf(pair);
    attachNetworkLabels(r.renderer);
    expect(r.shown()).toEqual(["wide", "next", "far"]);
    r.loadFont();
    expect(r.frames()).toBe(0);
    r.letter = 15;
    r.loadFont();
    expect(r.refreshed.at(-1)).toBe("all");
    expect(r.fontOf("wide")).toBe("Inter, sans-serif");
    r.tick();
    expect(r.shown()).toEqual(["wide", "far"]);
  });

  it("ends with the renderer, also between a change and its frame", () => {
    const r = rendererOf(CLOSE);
    attachNetworkLabels(r.renderer);
    r.renderer.refresh();
    expect(r.frames()).toBe(1);
    const before = r.refreshed.length;
    r.emit("kill");
    r.tick();
    r.render();
    expect([r.frames(), r.listeners(), r.refreshed.length]).toEqual([0, 0, before]);
  });
});
