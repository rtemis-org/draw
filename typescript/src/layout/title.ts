/**
 * The place of a chart's title across its surface. A title at the left begins at
 * the left edge of the leftmost element that the chart draws, usually the name or
 * the labels of its y axis, and one at the right ends at the right edge of the
 * rightmost, usually the plot. A title in the middle is centered on the surface.
 */
import { riskNamesEdge } from "../charts/survival/fit.ts";
import { CAPTION_ID, CAPTION_MARGIN } from "../shared/caption.ts";
import type { EChartsInstance, EChartsModule, LooseOption, OptionRecord } from "./instance.ts";
import { COLOR_KEY_TITLE_ID, SIZE_KEY_ID } from "./keys.ts";
import { LEGEND_TITLE_ID } from "./legend.ts";
import { type LayoutRect, paintedExtent } from "./measure.ts";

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
    model.eachSeries((series: EChartsInstance) => {
      const view = chart.getViewOfSeriesModel(series);
      if (view) boxes.push(paintedExtent(view.group));
    });
  }
  return boxes.filter((box): box is LayoutRect => box !== null && box.width > 0);
}

/**
 * Aligns each title that stands at the `left` or the `right`, by the option or by
 * the theme, with what the chart draws there. A title that would leave the
 * surface moves back to its margin, and one wider than the surface begins at the
 * left margin. A title at a place in pixels, the caption, and the title of a 3D
 * chart, whose contents the reader turns, stay. Every pass starts from the built
 * option, so repeated fits do not accumulate.
 */
export function fitTitle(
  echarts: EChartsModule,
  chart: EChartsInstance,
  { option, byPlot }: { readonly option: OptionRecord; readonly byPlot: boolean },
): void {
  const titles = list(option.title);
  if (titles.length === 0 || option.grid3D || typeof chart.getViewOfComponentModel !== "function")
    return;
  const model = chart.getModel();
  const themed = model.getTheme?.().get(["title", "left"]);
  const sideOf = (title: LooseOption) =>
    title.right == null && title.textAlign == null ? (title.left ?? themed) : null;
  const isAligned = (title: LooseOption) =>
    title.id !== CAPTION_ID &&
    Boolean(title.text || title.subtext) &&
    ["left", "right"].includes(sideOf(title));
  if (!titles.some(isAligned)) return;
  const boxes = drawnBoxes(chart, byPlot);
  if (boxes.length === 0) return;
  const names = byPlot ? riskNamesEdge(echarts, chart, option) : null;
  const west = Math.max(0, Math.min(...boxes.map((box) => box.x), names ?? Infinity));
  const east = Math.min(chart.getWidth(), Math.max(...boxes.map((box) => box.x + box.width)));
  const last = chart.getWidth() - CAPTION_MARGIN;
  let isMoved = false;
  const update = titles.map((title, i): LooseOption => {
    const same = title.id === undefined ? {} : { id: title.id };
    if (!isAligned(title)) return same;
    const drawn = model.getComponent("title", i);
    const width = paintedExtent(chart.getViewOfComponentModel(drawn).group)?.width ?? 0;
    const side = sideOf(title);
    // The edge of the text: its left one, or its right one.
    const edge =
      side === "left"
        ? Math.min(west, Math.max(CAPTION_MARGIN, last - width))
        : Math.max(east, CAPTION_MARGIN + width);
    // ECharts adds the left padding to the place of a title.
    const padding = drawn.get("padding");
    const inset = Array.isArray(padding) ? (padding[3] ?? padding[1] ?? padding[0]) : padding;
    const left = edge - (inset ?? 0);
    if (Math.abs(drawn.get("left") - left) < 0.01 && drawn.get("textAlign") === side) return same;
    isMoved = true;
    return { ...same, left, textAlign: side };
  });
  if (isMoved) chart.setOption({ title: update });
}
