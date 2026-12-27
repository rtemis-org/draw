/**
 * The labels and values of a heatmap at the size of its surface: margins as
 * deep as the labels drawn, column labels level or turned, and the values of
 * the cells where each one fits its cell.
 */
import { CAPTION_ID } from "../shared/caption.ts";
import { CATEGORY_LABEL_ANGLE } from "../shared/category.ts";
import { measureLabels, placeLabels } from "./axes.ts";
import type { FitContext } from "./fit.ts";
import { resizeSurface } from "./hold.ts";
import type { EChartsInstance, EChartsModule, LooseOption } from "./instance.ts";

/** Pixels beside a label: ECharts' 8 to the cells, and 4 to the edge or the axis name. */
const LABEL_PAD = 12;
/** The most pixels a label takes from the cells, and the most of the surface's extent. */
const LABEL_ROOM = 200;
const LABEL_SHARE = 0.5;

const list = (value: unknown) => ([value ?? []] as unknown[]).flat() as LooseOption[];

/** The two steps of a heatmap's labels around the layout of its cells. */
export interface HeatmapLabels {
  /** Sets the margins of the labels; returns the context, and the height of an unbounded surface. */
  size(): { context: FitContext; height?: number };
  /**
   * Labels the cells that the layout placed. True where the column labels do
   * not fit level: the layout then runs again with room for turned ones.
   */
  place(): boolean;
}

/**
 * The label steps of a heatmap whose hints state the label margins, or `null`
 * for another chart. A margin that the config sets keeps its size. A label
 * wider than half of the surface, or than 200 pixels, ends with an ellipsis.
 * The column labels stand as `placeLabels()` places those of any category axis,
 * turned by the axis's `rtemisLabelAngle`, else by 90 degrees. The values are drawn where the widest
 * one fits its cell, and otherwise none is, since a cell without its value
 * reads as a missing one. On an unbounded surface, square cells span the width
 * and set the height. Each fit starts from the built option.
 */
export function heatmapLabels(
  echarts: EChartsModule,
  chart: EChartsInstance,
  context: FitContext,
): HeatmapLabels | null {
  const hints = context.hints?.heatmap;
  const { labelPx } = hints ?? {};
  if (!hints || !labelPx) return null;
  const option = context.option as LooseOption;
  const cells = () => {
    let model: EChartsInstance;
    chart.getModel().eachSeriesByType("heatmap", (series: EChartsInstance) => {
      model = series;
    });
    return model;
  };
  const axisOf = (dim: "x" | "y") => cells().coordinateSystem.getAxis(dim);
  const rows = measureLabels(echarts, axisOf("y").model);
  const columns = measureLabels(echarts, axisOf("x").model);
  const columnAxis = list(option.xAxis).at(-1) as LooseOption;
  const angle: number = columnAxis.rtemisLabelAngle ?? CATEGORY_LABEL_ANGLE;
  const [sin, cos] = [Math.sin((angle * Math.PI) / 180), Math.cos((angle * Math.PI) / 180)];
  const side = columnAxis.position === "top" ? "top" : "bottom";
  let turned = false;

  /** Merges `label` into the labels of the cells' axis, the last one of its kind. */
  const setLabel = (kind: "xAxis" | "yAxis", label: LooseOption) => {
    const model = axisOf(kind === "xAxis" ? "x" : "y").model;
    if (Object.keys(label).every((key) => model.get(["axisLabel", key]) === label[key])) return;
    const before = list(option[kind])
      .slice(1)
      .map(() => ({}));
    chart.setOption({ [kind]: [...before, { axisLabel: label }] });
  };

  const size = () => {
    const width: number = chart.getWidth();
    const isFree = context.bounded === false && hints.squareCells === true;
    const room = (extent: number) => Math.min(LABEL_ROOM, extent * LABEL_SHARE);
    const rowRoom = room(width);
    const columnRoom = room(isFree ? width : chart.getHeight());
    const depth = turned
      ? Math.min(columns.widest * sin + columns.height * cos, columnRoom)
      : columns.height;
    const grown = (fixed: number | null, label: number) =>
      fixed === null ? 0 : Math.ceil(label) + LABEL_PAD - fixed;
    const left = grown(labelPx.left, Math.min(rows.widest, rowRoom));
    const deep = grown(labelPx.bottom, depth);
    // A dendrogram's panel has a fixed width or height at the edge it stands on.
    const grids = list(option.grid).map((grid) => ({
      ...grid,
      ...(grid.width == null ? { left: grid.left + left } : {}),
      ...(grid.height == null ? { [side]: grid[side] + deep } : {}),
    }));
    const titles = list(option.title).map((title) =>
      title.id !== CAPTION_ID && typeof title.left === "number"
        ? { ...title, left: title.left + left }
        : title,
    );
    const key = side === "top" ? "topPx" : "botPx";
    const heatmap = {
      ...hints,
      leftPx: (hints.leftPx ?? 0) + left,
      [key]: (hints[key] ?? 0) + deep,
    } as typeof hints;
    if (labelPx.left !== null) setLabel("yAxis", { width: rowRoom, overflow: "truncate" });
    setLabel("xAxis", {
      rotate: turned ? angle : 0,
      ...(labelPx.bottom === null || !turned
        ? { width: null, overflow: null }
        : { width: (columnRoom - columns.height * cos) / sin, overflow: "truncate" }),
    });
    chart.setOption({
      grid: grids,
      ...(titles.length > 0
        ? { title: titles.map(({ id, left: at }) => ({ ...(id ? { id } : {}), left: at })) }
        : {}),
    });
    let height: number | undefined;
    const { leftPx = 0, rightPx = 0, topPx = 0, botPx = 0, nRows = 1, nCols = 1 } = heatmap;
    if (isFree && width > leftPx + rightPx) {
      height = Math.round((nRows * (width - leftPx - rightPx)) / nCols + topPx + botPx);
      if (height !== chart.getHeight()) resizeSurface(chart, { width, height });
    }
    const sized = {
      ...option,
      grid: grids,
      ...(titles.length > 0 ? { title: Array.isArray(option.title) ? titles : titles[0] } : {}),
    };
    return {
      context: { ...context, option: sized, hints: { ...context.hints, heatmap } },
      ...(height === undefined ? {} : { height }),
    };
  };

  /** Whether each value that the cells hold is at most as wide and as high as a cell. */
  const valuesFit = (model: EChartsInstance, data: LooseOption[], x: number, y: number) => {
    const font = model.getModel("label").getFont();
    // Digits share one width, so each pattern of digits and signs is measured once.
    const patterns = new Set(
      data.map((cell) => String(cell.label?.formatter ?? "").replace(/\d/g, "0")),
    );
    const { height } = echarts.format.getTextRect("0", font);
    const fits = (text: string) => echarts.format.getTextRect(text, font).width <= x;
    return height <= y && [...patterns].every(fits);
  };

  const place = () => {
    const [x, y]: [number, number] = [axisOf("x").getBandWidth(), axisOf("y").getBandWidth()];
    const { interval, rotate } = placeLabels(columns, x, angle);
    if (rotate > 0 && !turned) {
      turned = true;
      return true;
    }
    setLabel("xAxis", { interval });
    setLabel("yAxis", { interval: y >= rows.height ? 0 : "auto" });
    const series = list(option.series);
    const drawn = series.find((s) => s.type === "heatmap") as LooseOption;
    if (drawn.label?.show && !drawn.rtemisCellNotes) {
      const model = cells();
      const show = valuesFit(model, drawn.data, x, y);
      if (model.get(["label", "show"]) !== show) {
        chart.setOption({ series: series.map((s) => (s === drawn ? { label: { show } } : {})) });
      }
    }
    return false;
  };
  return { size, place };
}
