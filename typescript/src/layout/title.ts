/**
 * The place of a chart's title across its surface: at the edges or in the middle
 * of the plotting area, or at the edges of everything that the chart draws, from
 * the name or the labels of its y axis to a legend beside the plot, or in the
 * middle of the surface.
 */
import { riskNamesEdge } from "../charts/survival/fit.ts";
import { CAPTION_ID, CAPTION_MARGIN } from "../shared/caption.ts";
import { HEADER_GAP } from "../shared/layout.ts";
import type { EChartsInstance, EChartsModule, LooseOption, OptionRecord } from "./instance.ts";
import { COLOR_KEY_TITLE_ID, SIZE_KEY_ID } from "./keys.ts";
import { LEGEND_TITLE_ID } from "./legend.ts";
import { type LayoutRect, paintedExtent } from "./measure.ts";
import { placeOf as cornerAt, titlePlace } from "./place.ts";

const list = (value: unknown) => ([value ?? []] as unknown[]).flat() as LooseOption[];

/** Components beside the plot. A radar chart draws its indicators as one as well. */
const BESIDE = ["legend", "visualMap", "radar"] as const;
/** The graphic elements of the keys; one of the host, such as a note, does not count. */
const KEYS = [SIZE_KEY_ID, COLOR_KEY_TITLE_ID, LEGEND_TITLE_ID] as const;

/**
 * Whether the layout alone places what the chart `type` draws, around its
 * plotting areas. Any other chart is measured by its series, once they are
 * drawn: one without a grid, and an A3 diagram, whose axes are hidden.
 */
export function hasPlotEdges(chart: EChartsInstance, type: string | null | undefined): boolean {
  return type !== "a3" && Boolean(chart.getModel?.().getComponent("grid"));
}

/** The boxes in pixels of what the chart draws, the labels of horizontal axes left out. */
function drawnBoxes(chart: EChartsInstance, byPlot: boolean): LayoutRect[] {
  const model = chart.getModel();
  const boxes: (LayoutRect | null)[] = [];
  const measure = (type: string, of: "all" | "text") =>
    model.eachComponent(type, (component: EChartsInstance) => {
      const view = chart.getViewOfComponentModel(component);
      if (view && component.get("show") !== false) boxes.push(paintedExtent(view.group, of));
    });
  for (const type of BESIDE) measure(type, "all");
  model.eachComponent("graphic", (graphic: EChartsInstance) => {
    const elements = chart.getViewOfComponentModel(graphic)?._elMap;
    for (const id of KEYS) {
      const element = elements?.get(id);
      if (element) boxes.push(paintedExtent(element));
    }
  });
  if (byPlot) {
    model.eachComponent("grid", (grid: EChartsInstance) => {
      boxes.push(grid.coordinateSystem?.getRect() ?? null);
    });
    // The grid lines of an axis run over the edges of the plot by half their width.
    measure("yAxis", "text");
  } else {
    boxes.push(...seriesBoxes(chart));
  }
  return boxes.filter((box): box is LayoutRect => box !== null && box.width > 0);
}

/**
 * The value that a running animation gives to a `member` of an element, or of
 * its `shape`, at its end, or undefined where none moves it.
 */
function endOf(el: EChartsInstance, of: "" | "shape", member: string): unknown {
  for (const animator of [...(el.animators ?? [])].reverse()) {
    if ((animator.targetName ?? "") !== of) continue;
    const end = animator.getTrack(member)?.keyframes.at(-1)?.value;
    if (end !== undefined) return end;
  }
}

/** The pixels that a running animation still moves an element along `axis`. */
function leftToGo(el: EChartsInstance, axis: "x" | "y"): number {
  const end = endOf(el, "", axis);
  return typeof end === "number" ? end - el[axis] : 0;
}

/** The members that place and size an element in its group. */
const PLACED = ["x", "y", "scaleX", "scaleY"] as const;

/** The box in pixels of what a series paints once its running animations have ended. */
function endExtent(series: EChartsInstance, group: EChartsInstance): LayoutRect | null {
  const moving: { el: EChartsInstance; now: LooseOption }[] = [];
  // The symbols of a line follow its path, without an animation of their place.
  const data = series.getData();
  const points: ArrayLike<number> | undefined = data.getLayout("points");
  for (let i = 0; points && i < data.count(); i++) {
    const [el, x, y] = [data.getItemGraphicEl(i), points[2 * i], points[2 * i + 1]];
    if (!el || (el.x === x && el.y === y)) continue;
    moving.push({ el, now: { x: el.x, y: el.y } });
    el.attr({ x, y });
  }
  group.traverse((el: EChartsInstance) => {
    if (!el.animators?.length) return;
    const now: LooseOption = {};
    const end: LooseOption = {};
    for (const member of PLACED) {
      now[member] = el[member];
      end[member] = endOf(el, "", member) ?? el[member];
    }
    if (el.shape) {
      now.shape = { ...el.shape };
      end.shape = { ...el.shape };
      for (const member of Object.keys(el.shape)) {
        end.shape[member] = endOf(el, "shape", member) ?? el.shape[member];
      }
    }
    moving.push({ el, now });
    el.attr(end);
  });
  const box = paintedExtent(group);
  for (const { el, now } of moving.reverse()) el.attr(now);
  return box;
}

/** The boxes in pixels of what each series draws, with its labels. */
function seriesBoxes(chart: EChartsInstance): (LayoutRect | null)[] {
  const boxes: (LayoutRect | null)[] = [];
  chart.getModel().eachSeries((series: EChartsInstance) => {
    const view = chart.getViewOfSeriesModel(series);
    if (!view) return;
    // Sectors that grow or move are measured by the circle that they end at.
    boxes.push(circleOf(series) ?? endExtent(series, view.group));
    view.group.traverse((el: EChartsInstance) => {
      const label = el.getTextContent?.();
      const box = label && !label.ignore ? paintedExtent(label) : null;
      if (box)
        boxes.push({ ...box, x: box.x + leftToGo(label, "x"), y: box.y + leftToGo(label, "y") });
    });
  });
  return boxes;
}

/** The box in pixels that a series fills, its labels left out, at the end of a running animation. */
export function seriesBox(chart: EChartsInstance, series: EChartsInstance): LayoutRect | null {
  // The tiles of a treemap grow to its box while the chart first draws.
  if (series.layoutInfo?.height > 0) return series.layoutInfo;
  const view = chart.getViewOfSeriesModel(series);
  return circleOf(series) ?? (view ? endExtent(series, view.group) : null);
}

/** The upper edge of what a chart without a plotting area draws: its series, or the axes of a radar. */
export function contentTop(chart: EChartsInstance): number {
  const boxes = seriesBoxes(chart);
  chart.getModel().eachComponent("radar", (radar: EChartsInstance) => {
    boxes.push(paintedExtent(chart.getViewOfComponentModel(radar).group));
  });
  chart.getModel().eachSeries((series: EChartsInstance) => {
    // The tiles of a treemap grow to this box while the chart first draws.
    if (series.layoutInfo?.height > 0) boxes.push(series.layoutInfo);
  });
  return Math.min(...boxes.filter((box) => box !== null).map((box) => box.y));
}

/** The circle of the sectors of a pie or a sunburst, which grow to it while the chart first draws. */
function circleOf(series: EChartsInstance): LayoutRect | null {
  const data = series.getData();
  let circle: LayoutRect | null = null;
  for (let i = 0; i < data.count(); i++) {
    const { cx, cy, r } = data.getItemLayout(i) ?? {};
    if (![cx, cy, r].every(Number.isFinite) || 2 * r <= (circle?.width ?? 0)) continue;
    circle = { x: cx - r, y: cy - r, width: 2 * r, height: 2 * r };
  }
  return circle;
}

/** The union of the plotting areas across the chart, or null for a chart without one. */
function plotSpan(chart: EChartsInstance): { from: number; to: number } | null {
  const span = { from: Infinity, to: -Infinity };
  chart.getModel().eachComponent("grid", (grid: EChartsInstance) => {
    const rect = grid.coordinateSystem?.getRect();
    if (!rect) return;
    span.from = Math.min(span.from, rect.x);
    span.to = Math.max(span.to, rect.x + rect.width);
  });
  return span.to > span.from ? span : null;
}

/** The sides that a title can take. */
type Side = "left" | "center" | "right";

/**
 * Aligns each title that stands at the `left`, in the `center`, or at the `right`,
 * by the option or by the theme, with the plotting area, or where
 * `title_align_to` of the theme is `chart`, with everything the chart draws: its
 * left edge, its right edge, and the center of the surface. A chart without a
 * plotting area takes `chart`. A title wider than the plotting area moves outward
 * to the edge of what the chart draws, and one that would leave the surface there
 * to its margin. The title of a 3D chart, whose contents the reader turns, stands
 * at the margins of the surface. A title at a place in pixels and the caption
 * stay. A theme with a free place puts the first title there, without a side.
 * Every pass starts from the built option, so repeated fits do not accumulate.
 */
export function fitTitle(
  echarts: EChartsModule,
  chart: EChartsInstance,
  { option, byPlot }: { readonly option: OptionRecord; readonly byPlot: boolean },
): void {
  const titles = list(option.title);
  if (titles.length === 0 || typeof chart.getViewOfComponentModel !== "function") return;
  const model = chart.getModel();
  const themed = model.getTheme?.().get(["title", "left"]);
  const sideOf = (title: LooseOption): Side | null => {
    const side = title.right == null && title.textAlign == null ? (title.left ?? themed) : null;
    const isAligned = title.id !== CAPTION_ID && Boolean(title.text || title.subtext);
    return isAligned && ["left", "center", "right"].includes(side) ? side : null;
  };
  if (!titles.some(sideOf)) return;
  const place = titlePlace(chart);
  if (place) {
    const free = titles.findIndex((title) => sideOf(title) !== null);
    placeTitle(chart, titles, free, place);
    return;
  }
  const surface = { x: CAPTION_MARGIN, width: chart.getWidth() - 2 * CAPTION_MARGIN };
  const drawn = option.grid3D ? [] : drawnBoxes(chart, byPlot);
  const boxes = drawn.length > 0 ? drawn : [surface];
  const names = byPlot ? riskNamesEdge(echarts, chart, option) : null;
  const west = Math.max(0, Math.min(...boxes.map((box) => box.x), names ?? Infinity));
  const east = Math.min(chart.getWidth(), Math.max(...boxes.map((box) => box.x + box.width)));
  const [first, last] = [CAPTION_MARGIN, chart.getWidth() - CAPTION_MARGIN];
  const plot = byPlot ? plotSpan(chart) : null;
  /** The left edge, the middle, or the right edge of a title of `width` pixels. */
  const placeOf = (side: Side, width: number, toPlot: boolean): number => {
    const isWithin = plot !== null && toPlot && width <= plot.to - plot.from;
    if (side === "left")
      return isWithin ? plot.from : Math.min(west, Math.max(first, last - width));
    if (side === "right") return isWithin ? plot.to : Math.max(east, first + width);
    const middle = toPlot && plot ? (plot.from + plot.to) / 2 : chart.getWidth() / 2;
    // A wide title keeps to the margins, and one wider than the surface to its middle.
    return width > last - first
      ? chart.getWidth() / 2
      : Math.min(last - width / 2, Math.max(first + width / 2, middle));
  };
  let isMoved = false;
  const update = titles.map((title, i): LooseOption => {
    const same = title.id === undefined ? {} : { id: title.id };
    const side = sideOf(title);
    const own = model.getComponent("title", i);
    // A title that the chart has yet to draw has no measures.
    if (!side || !own) return same;
    const width = paintedExtent(chart.getViewOfComponentModel(own).group)?.width ?? 0;
    // ECharts adds the left padding to the place of a title.
    const padding = own.get("padding");
    const inset = Array.isArray(padding) ? (padding[3] ?? padding[1] ?? padding[0]) : padding;
    const edge = placeOf(side, width, own.get("rtemisAlignTo") !== "chart");
    const left = edge - (inset ?? 0);
    if (Math.abs(own.get("left") - left) < 0.01 && own.get("textAlign") === side) return same;
    isMoved = true;
    return { ...same, left, textAlign: side };
  });
  if (isMoved) chart.setOption({ title: update });
}

/** Puts the title `index` of `titles` at a free place, by what it paints. */
function placeTitle(
  chart: EChartsInstance,
  titles: readonly LooseOption[],
  index: number,
  place: Parameters<typeof cornerAt>[0],
): void {
  const own = () => chart.getModel().getComponent("title", index);
  // The position aligns the lines of the title with one another.
  const textAlign = chart.getModel().getTheme().get(["title", "left"]) ?? "left";
  const move = (left: number, top: number) => {
    const at = {
      left,
      top,
      right: null,
      bottom: null,
      textAlign,
      textVerticalAlign: "top",
    };
    const update = titles.map(({ id }, i) => ({
      ...(id === undefined ? {} : { id }),
      ...(i === index ? at : {}),
    }));
    chart.setOption({ title: update });
  };
  if (!own()) return;
  if (own().get("textAlign") !== textAlign || typeof own().get("left") !== "number") move(0, 0);
  const box = paintedExtent(chart.getViewOfComponentModel(own()).group);
  if (!box) return;
  const at = cornerAt(place, box, { width: chart.getWidth(), height: chart.getHeight() });
  const [dx, dy] = [at.x - box.x, at.y - box.y];
  // Boxes are measured to a tenth of a pixel.
  if (Math.abs(dx) > 0.1 || Math.abs(dy) > 0.1) move(own().get("left") + dx, own().get("top") + dy);
}

/**
 * Moves a legend at the top that the first title meets below that title, for a
 * host that places the legend itself, by the legend's `top` in pixels.
 */
export function clearTitle(
  chart: EChartsInstance,
  { option }: { readonly option: OptionRecord },
): void {
  const top = list(option.legend)[0]?.top;
  const model = chart.getModel?.();
  const legend = model?.getComponent("legend");
  if (typeof top !== "number" || !legend || legend.get("show") === false) return;
  const extentOf = (component: EChartsInstance) => {
    const view = component && chart.getViewOfComponentModel(component);
    return view ? paintedExtent(view.group) : null;
  };
  const row = extentOf(legend);
  if (!row) return;
  const title =
    list(option.title)[0]?.text && !titlePlace(chart)
      ? extentOf(model.getComponent("title"))
      : null;
  // Where the legend stands by its own `top`.
  const y = row.y + top - legend.get("top");
  const below = title ? title.y + title.height + HEADER_GAP : 0;
  const isMet =
    title !== null &&
    title.x < row.x + row.width + HEADER_GAP &&
    row.x < title.x + title.width + HEADER_GAP &&
    title.y < y + row.height &&
    y < below;
  const place = isMet ? top + below - y : top;
  if (Math.abs(legend.get("top") - place) >= 0.01) chart.setOption({ legend: { top: place } });
}
