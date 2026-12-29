import type { LayoutRect } from "../../layout/measure.ts";
import type { NetworkGraph } from "./config.ts";

/** Height in pixels of the rows by which {@link networkLabels} finds the labels near another. */
const ROW = 16;

/** The least distance in pixels of two labels beside and above each other, by which they read as two. */
const APART = { x: 4, y: 2 };

/** Whether two labels overlap or stand closer than {@link APART}. */
const meet = (a: LayoutRect, b: LayoutRect) =>
  a.x < b.x + b.width + APART.x &&
  b.x < a.x + a.width + APART.x &&
  a.y < b.y + b.height + APART.y &&
  b.y < a.y + a.height + APART.y;

/**
 * The nodes of a network whose labels are drawn, so that no two labels
 * overlap. The nodes are taken by their number of edges, the most first, and
 * nodes of equal number in the order of the graph; a node keeps its label where
 * it overlaps none already kept. The nodes for which `isFirst()` holds come
 * before the others and always keep theirs. `boxOf()` gives the rectangle of a
 * node's label, or `null` where the node has none.
 */
export function networkLabels(
  graph: NetworkGraph,
  boxOf: (node: string) => LayoutRect | null,
  isFirst: (node: string) => boolean = () => false,
): Set<string> {
  const kept = new Set<string>();
  const rows = new Map<number, LayoutRect[]>();
  const nodes = graph
    .nodes()
    .map((node) => ({ node, first: isFirst(node), degree: graph.degree(node) }))
    .sort((a, b) => Number(b.first) - Number(a.first) || b.degree - a.degree);
  for (const { node, first } of nodes) {
    const box = boxOf(node);
    if (!box) continue;
    const near: LayoutRect[][] = [];
    const end = box.y + box.height + APART.y;
    for (let i = Math.floor(box.y / ROW); i * ROW < end; i++) {
      let row = rows.get(i);
      if (!row) {
        row = [];
        rows.set(i, row);
      }
      near.push(row);
    }
    if (!first && near.some((row) => row.some((other) => meet(box, other)))) continue;
    for (const row of near) row.push(box);
    kept.add(node);
  }
  return kept;
}

/** The members of a Sigma renderer that {@link attachNetworkLabels} uses. */
export interface NetworkRenderer {
  getGraph(): NetworkGraph;
  getContainer(): HTMLElement;
  getDimensions(): { width: number; height: number };
  getCamera(): {
    getState(): { ratio: number; angle: number };
    isAnimated(): boolean;
  };
  getSetting(key: "renderLabels"): boolean;
  getNodeDisplayData(node: string): object | undefined;
  framedGraphToViewport(at: { x: number; y: number }): { x: number; y: number };
  scaleSize(size: number): number;
  refresh(options?: { partialGraph: { nodes: string[] }; skipIndexation: boolean }): unknown;
  on(event: NetworkRendererEvent, listener: () => void): unknown;
  off(event: NetworkRendererEvent, listener: () => void): unknown;
}

/** The events of a Sigma renderer after which its labels can change. */
export type NetworkRendererEvent =
  | "afterProcess"
  | "afterRender"
  | "nodeDragStart"
  | "nodeDragEnd"
  | "kill";

/** What a renderer draws of the labels of a graph, which the node reducer reads. */
interface DrawnLabels {
  kept: ReadonlySet<string>;
  /** Fonts that loaded after Sigma had drawn a label in their place. */
  lateFonts: number;
}

const DRAWN = new WeakMap<object, DrawnLabels>();

/** Whether the renderer of a graph draws a node's label, or `null` before {@link attachNetworkLabels}. */
export const isLabelDrawn = (graph: object, node: string): boolean | null =>
  DRAWN.get(graph)?.kept.has(node) ?? null;

/**
 * The font family as Sigma receives it. Sigma keeps the letters that it has
 * drawn by the text of their family, so a family that loads later has a text of
 * its own, by a repeated generic family at its end, and its letters are drawn
 * again.
 */
export const labelFont = (graph: object, family: string): string =>
  family + ", sans-serif".repeat(DRAWN.get(graph)?.lateFonts ?? 0);

/** The display attributes of a node that place its label. */
interface PlacedLabel {
  readonly x: number;
  readonly y: number;
  readonly size: number;
  readonly visibility?: string;
  readonly highlighted?: boolean;
  readonly backdropVisibility?: string;
  readonly labelPosition?: string;
  readonly labelFont?: string;
  readonly labelSize?: number;
}

/** Sigma's size of a label, its gap from the node, and its family, where a node states none. */
const LABEL = { size: 14, gap: 5, family: "sans-serif" };

/**
 * Keeps the labels of a network apart: draws those of {@link networkLabels} and
 * hides the others, in a Sigma renderer whose nodes have the reducer of
 * `networkReducers()` and whose settings are those of `networkSettings()`. It
 * chooses the labels at once, and again in the frame after the graph, a
 * setting, the size of the renderer, or the zoom has changed, or a font has
 * loaded. While a zoom or the drag of a node lasts, the last choice stays. The
 * labels of the node under the pointer and of highlighted nodes always show.
 * Returns a function that ends it; the end of the renderer does so as well.
 */
export function attachNetworkLabels(renderer: NetworkRenderer): () => void {
  const graph = renderer.getGraph();
  const page = renderer.getContainer().ownerDocument;
  const view = page.defaultView as Window;
  const pen = page.createElement("canvas").getContext("2d") as CanvasRenderingContext2D;
  // Sigma adds up the widths of the letters.
  pen.fontKerning = "none";
  const drawn: DrawnLabels = { kept: new Set(), lateFonts: 0 };
  const widths = new Map<string, Map<string, number>>();
  /** The zoom and the size for which the labels were chosen last. */
  let chosenFor = "";
  let isStale = true;
  let isDragged = false;
  let frame: number | null = null;

  const measure = (font: string, text: string) => {
    pen.font = font;
    return pen.measureText(text).width;
  };
  const widthOf = (font: string, text: string) => {
    let known = widths.get(font);
    if (!known) {
      known = new Map();
      widths.set(font, known);
    }
    let width = known.get(text);
    if (width === undefined) {
      width = measure(font, text);
      known.set(text, width);
    }
    return width;
  };
  const place = (node: string) => renderer.getNodeDisplayData(node) as PlacedLabel | undefined;
  // The label of the graph: the reducer empties those far from the node under the pointer.
  const boxOf = (node: string): LayoutRect | null => {
    const { label } = graph.getNodeAttributes(node) as { label?: string };
    const at = place(node);
    if (!label || !at || at.visibility === "hidden") return null;
    const height = at.labelSize ?? LABEL.size;
    const width = widthOf(`${height}px ${at.labelFont ?? LABEL.family}`, label);
    const { x, y } = renderer.framedGraphToViewport(at);
    const gap = renderer.scaleSize(at.size) + LABEL.gap;
    return {
      x: at.labelPosition === "left" ? x - gap - width : x + gap,
      y: y - height / 2,
      width,
      height,
    };
  };
  const isFirst = (node: string) => {
    const at = place(node);
    return at?.highlighted === true || at?.backdropVisibility === "visible";
  };
  const viewed = () => {
    const { ratio, angle } = renderer.getCamera().getState();
    const { width, height } = renderer.getDimensions();
    return [ratio, angle, width, height].join();
  };

  const choose = () => {
    if (!renderer.getSetting("renderLabels")) return;
    chosenFor = viewed();
    isStale = false;
    const isNew = !DRAWN.has(graph);
    const before = drawn.kept;
    drawn.kept = networkLabels(graph, boxOf, isFirst);
    DRAWN.set(graph, drawn);
    const nodes = graph
      .nodes()
      .filter((node) => isNew || before.has(node) !== drawn.kept.has(node));
    if (nodes.length > 0) {
      renderer.refresh({ partialGraph: { nodes }, skipIndexation: true });
    }
  };
  const chooseNext = () => {
    if (frame !== null) return;
    const seen = viewed();
    frame = view.requestAnimationFrame(() => {
      frame = null;
      if (isDragged) return;
      if (renderer.getCamera().isAnimated() || viewed() !== seen) chooseNext();
      else choose();
    });
  };

  const onProcess = () => {
    isStale = true;
  };
  const onRender = () => {
    if (renderer.getSetting("renderLabels") && (isStale || viewed() !== chosenFor)) chooseNext();
  };
  const onDragStart = () => {
    isDragged = true;
  };
  const onDragEnd = () => {
    isDragged = false;
    onRender();
  };
  const onFonts = () => {
    const isLate = [...widths].some(([font, known]) =>
      [...known].some(([text, width]) => measure(font, text) !== width),
    );
    if (!isLate) return;
    widths.clear();
    drawn.lateFonts++;
    renderer.refresh();
  };
  const listeners = [
    ["afterProcess", onProcess],
    ["afterRender", onRender],
    ["nodeDragStart", onDragStart],
    ["nodeDragEnd", onDragEnd],
    ["kill", detach],
  ] as const;
  function detach() {
    if (frame !== null) view.cancelAnimationFrame(frame);
    frame = null;
    for (const [event, listener] of listeners) renderer.off(event, listener);
    page.fonts?.removeEventListener("loadingdone", onFonts);
    if (DRAWN.get(graph) === drawn) DRAWN.delete(graph);
  }
  for (const [event, listener] of listeners) renderer.on(event, listener);
  page.fonts?.addEventListener("loadingdone", onFonts);
  choose();
  return detach;
}
