/**
 * The layout of a pairs chart: the plotting area, `grid[0]` after the legend
 * took its band, divided into equal cells inside the room of the outer tick
 * labels, and the text of the cells sized to them. Runs after the legend is
 * laid out. spec: draw/pairs#rendering
 */
import { fitEndpointLabels } from "../../layout/axes.ts";
import type {
  EChartsInstance,
  EChartsModule,
  LooseOption,
  OptionRecord,
} from "../../layout/instance.ts";
import {
  associationText,
  associationValue,
  PAIRS_ASSOCIATION_ID,
  PAIRS_CATEGORY_WIDTH,
  PAIRS_CELL_GAP,
  PAIRS_COUNTS_ID,
  PAIRS_NAME_ID,
  PAIRS_NAME_ROOM,
  type PairAssociation,
  tickText,
} from "./config.ts";

/** Smallest and largest font size of an association, in pixels. */
const TEXT_SIZE = [8, 14] as const;

/** Line height as a multiple of the font size. */
const LINE = 1.35;

/** Pixels kept free on each side of a cell's text. */
const TEXT_INSET = 6;

/** Smallest and largest font size of a count, in pixels. */
const COUNT_SIZE = [8, 12] as const;

/** Pixels kept free between the tick labels of two columns. */
const LABEL_GAP = 4;

/** Pixels above the density curves for the variable's name. */
const NAME_HEIGHT = 26;

export function fitPairs(
  echarts: EChartsModule,
  chart: EChartsInstance,
  context: { readonly option: OptionRecord },
): void {
  const source = context.option as LooseOption;
  const k = Math.round(Math.sqrt(source.grid.length - 1));
  const area = chart.getModel().getComponent("grid", 0).coordinateSystem.getRect();
  let cell = placeCells(echarts, chart, k, area, source);
  // The tick labels follow from the axis length, so a second pass measures
  // the labels of the placed cells.
  cell = placeCells(echarts, chart, k, area, source);
  fitCategoryLabels(echarts, chart);
  separateColumnLabels(echarts, chart);
  fitTexts(echarts, chart, source, cell);
}

interface Size {
  readonly width: number;
  readonly height: number;
}

function placeCells(
  echarts: EChartsModule,
  chart: EChartsInstance,
  k: number,
  area: Size & { readonly x: number; readonly y: number },
  option: LooseOption,
): Size {
  // An axis end off the ticks has no label, and its long decimal takes no room.
  fitEndpointLabels(chart, { option });
  fitCategoryLabels(echarts, chart);
  const room = labelRoom(echarts, chart);
  const width = Math.max(1, (area.width - room.left - room.right - (k - 1) * PAIRS_CELL_GAP) / k);
  const height = Math.max(1, (area.height - room.bottom - (k - 1) * PAIRS_CELL_GAP) / k);
  const grid: LooseOption[] = [{}];
  for (let r = 0; r < k; r++) {
    for (let c = 0; c < k; c++) {
      grid.push({
        left: area.x + room.left + c * (width + PAIRS_CELL_GAP),
        top: area.y + r * (height + PAIRS_CELL_GAP),
        width,
        height,
      });
    }
  }
  chart.setOption({ grid });
  return { width, height };
}

/**
 * Turns the category labels of an x axis upright where one is wider than its
 * band, and labels every category, or every second or later one where the bands
 * are narrower than a line of text. ECharts' own interval (`"auto"`) stays at a
 * value it computed before the labels turned.
 */
function fitCategoryLabels(echarts: EChartsModule, chart: EChartsInstance): void {
  const update: Record<string, LooseOption[]> = { xAxis: [], yAxis: [] };
  for (const type of ["xAxis", "yAxis"]) {
    chart.getModel().eachComponent(type, (model: EChartsInstance) => {
      const axis: LooseOption = {};
      if (model.get("type") === "category" && model.get(["axisLabel", "show"])) {
        const font = model.getModel("axisLabel").getFont();
        const boxes = (model.getCategories() as string[]).map((c) =>
          echarts.format.getTextRect(c, font),
        );
        const [start, end] = model.axis.getExtent();
        const band = Math.max(1, Math.abs(end - start) / boxes.length);
        const level = type === "xAxis" && boxes.every((box) => box.width <= band - 4);
        const line = Math.max(...boxes.map((box) => box.height));
        axis.axisLabel = {
          ...(type === "xAxis" ? { rotate: level ? 0 : 90 } : {}),
          interval: level ? 0 : Math.ceil(line / band) - 1,
        };
      }
      update[type]?.push(axis);
    });
  }
  chart.setOption(update);
}

/**
 * Leaves out the last tick label of a numeric column where it would touch the
 * first one of the next column.
 */
function separateColumnLabels(echarts: EChartsModule, chart: EChartsInstance): void {
  const columns: { index: number; last: number; left: number; right: number }[] = [];
  const xAxis: LooseOption[] = [];
  chart.getModel().eachComponent("xAxis", (model: EChartsInstance) => {
    const numeric = model.get("type") === "value" && model.get(["axisLabel", "show"]);
    const index = xAxis.length;
    xAxis.push(numeric ? { axisLabel: { formatter: tickText } } : {});
    if (!numeric) return;
    const labels: { tick: { value: number } }[] = model.axis.getViewLabels();
    if (model.get(["axisLabel", "showMaxLabel"]) === false) labels.pop();
    if (model.get(["axisLabel", "showMinLabel"]) === false) labels.shift();
    const first = labels[0];
    const last = labels[labels.length - 1];
    if (!first || !last) return;
    const font = model.getModel("axisLabel").getFont();
    const at = (value: number) => model.axis.toGlobalCoord(model.axis.dataToCoord(value));
    const half = (value: number) => echarts.format.getTextRect(tickText(value), font).width / 2;
    columns.push({
      index,
      last: last.tick.value,
      left: at(first.tick.value) - half(first.tick.value),
      right: at(last.tick.value) + half(last.tick.value),
    });
  });
  columns.forEach((column, i) => {
    const next = columns[i + 1];
    if (!next || next.index !== column.index + 1 || column.right + LABEL_GAP <= next.left) return;
    const formatter = (value: number) => (value === column.last ? "" : tickText(value));
    xAxis[column.index] = { axisLabel: { formatter } };
  });
  chart.setOption({ xAxis });
}

/** Pixels the tick labels of the outer axes take beside the cells. */
function labelRoom(
  echarts: EChartsModule,
  chart: EChartsInstance,
): { left: number; right: number; bottom: number } {
  const room = { left: 0, right: 0, bottom: 0 };
  for (const type of ["xAxis", "yAxis"]) {
    chart.getModel().eachComponent(type, (model: EChartsInstance) => {
      if (!model.get("show") || !model.get(["axisLabel", "show"])) return;
      const font = model.getModel("axisLabel").getFont();
      const gap = model.get(["axisLabel", "margin"]) ?? 8;
      // Every category counts, so the room is the same whichever are labeled.
      const categories: string[] | null =
        model.get("type") === "category" ? model.getCategories() : null;
      const labels: { formattedLabel: string }[] = categories
        ? categories.map((formattedLabel) => ({ formattedLabel }))
        : model.axis.getViewLabels();
      if (model.get(["axisLabel", "showMaxLabel"]) === false) labels.pop();
      if (model.get(["axisLabel", "showMinLabel"]) === false) labels.shift();
      for (const { formattedLabel } of labels) {
        const box = echarts.format.getTextRect(formattedLabel, font);
        const side = model.get("position") as keyof typeof room;
        const level = type === "xAxis" && model.get(["axisLabel", "rotate"]) !== 90;
        const length = categories ? Math.min(box.width, PAIRS_CATEGORY_WIDTH) : box.width;
        const extent = (level ? box.height : length) + gap;
        room[side] = Math.max(room[side], Math.ceil(extent));
      }
    });
  }
  return room;
}

/**
 * Sizes the text of every cell. Every association takes one layout and one
 * font size, those that fit the longest of them; the room above the density
 * curves holds the variable's name.
 */
function fitTexts(
  echarts: EChartsModule,
  chart: EChartsInstance,
  source: LooseOption,
  cell: Size,
): void {
  const text = chart.getModel().getModel("textStyle");
  const color: string = text.getShallow("color") || "#333";
  const family = text.getShallow("fontFamily") || "sans-serif";
  const room = { width: cell.width - 2 * TEXT_INSET, height: cell.height - 2 * TEXT_INSET };
  const width = (t: string, size: number) =>
    echarts.format.getTextRect(t, `${size}px ${family}`).width;
  // A group's scatterplots and curves share the color ECharts gave its name.
  const colors = new Map<string, string>();
  chart.getModel().eachSeries((model: EChartsInstance) => {
    if (!colors.has(model.name)) {
      colors.set(model.name, model.getData().getVisual("style")?.fill);
    }
  });
  const all = source.series as LooseOption[];
  const cells = all.filter((s) => String(s.id ?? "").startsWith(PAIRS_ASSOCIATION_ID));
  const layout = associationLayout(
    cells.map((s) => s.data[0].association as PairAssociation),
    room,
    width,
  );
  const series: LooseOption[] = cells.map((s) => ({
    id: s.id,
    label: associationLabel(s.data[0].association as PairAssociation, layout, color, colors),
  }));
  const yAxis: LooseOption[] = (source.yAxis as LooseOption[]).map(() => ({}));
  for (const s of all) {
    if (!String(s.id ?? "").startsWith(PAIRS_COUNTS_ID)) continue;
    const own = source.xAxis[s.xAxisIndex].data.length;
    const across = source.yAxis[s.yAxisIndex].data.length;
    const counts = s.data.map((d: LooseOption) => s.label.formatter({ value: d }) as string);
    const size = countSize(
      counts,
      { width: cell.width / own, height: cell.height / across },
      width,
    );
    series.push({ id: s.id, label: size === null ? { show: false } : { color, fontSize: size } });
  }
  const nameRoom = Math.min(NAME_HEIGHT, cell.height / 2);
  for (const s of all) {
    if (!String(s.id ?? "").startsWith(PAIRS_NAME_ID)) continue;
    const categories = source.xAxis[s.xAxisIndex].data as readonly string[] | undefined;
    const peak = source.yAxis[s.yAxisIndex].max / PAIRS_NAME_ROOM;
    const max = (peak * cell.height) / (cell.height - nameRoom);
    yAxis[s.yAxisIndex] = { max };
    series.push({
      id: s.id,
      data: [{ value: [s.data[0].value[0], max] }],
      label: {
        color,
        width: Math.max(1, room.width),
        overflow: "truncate",
        // The first category's point is at the middle of its band.
        ...(categories ? { position: [6 - cell.width / (2 * categories.length), 6] } : {}),
      },
    });
  }
  chart.setOption({ yAxis, series });
}

/** The font size that fits every count in its cell of the table, or `null` without one. */
function countSize(
  counts: readonly string[],
  cell: Size,
  measure: (text: string, size: number) => number,
): number | null {
  const [smallest, largest] = COUNT_SIZE;
  for (let size: number = largest; size >= smallest; size--) {
    if (size * 1.2 <= cell.height && counts.every((t) => measure(t, size) <= cell.width - 4)) {
      return size;
    }
  }
  return null;
}

/** What an association cell writes under the overall value, and its font size. */
interface AssociationLayout {
  readonly groups: "named" | "values" | "none";
  /** Whether the overall value carries its symbol. */
  readonly symbol: boolean;
  readonly size: number;
}

function overallText(association: PairAssociation, symbol: boolean): string {
  return symbol ? associationText(association) : associationValue(association.value);
}

function associationLines(
  association: PairAssociation,
  groups: AssociationLayout["groups"],
): string[] {
  if (groups === "none") return [];
  return (association.groups ?? []).map((g) =>
    groups === "named" ? `${g.name} ${associationValue(g.value)}` : associationValue(g.value),
  );
}

/**
 * The layout and font size that fit every association in its cell: one line
 * per group with its name, without the names where a line is wider than the
 * cell, the overall value alone where the lines do not fit the height at the
 * smallest font size, and without its symbol where that is wider than the
 * cell. The tooltip holds every value.
 */
function associationLayout(
  associations: readonly PairAssociation[],
  room: Size,
  measure: (text: string, size: number) => number,
): AssociationLayout {
  const [smallest, largest] = TEXT_SIZE;
  const layouts = [
    { groups: "named", symbol: true },
    { groups: "values", symbol: true },
    { groups: "none", symbol: true },
    { groups: "none", symbol: false },
  ] as const;
  for (const layout of layouts) {
    const cells = associations.map((a) => [
      overallText(a, layout.symbol),
      ...associationLines(a, layout.groups),
    ]);
    const height = LINE * Math.max(0, ...cells.map((lines) => lines.length));
    for (let size: number = largest; size >= smallest; size--) {
      if (
        height * size <= room.height &&
        cells.every((lines) => lines.every((line) => measure(line, size) <= room.width))
      ) {
        return { ...layout, size };
      }
    }
  }
  return { groups: "none", symbol: false, size: smallest };
}

function associationLabel(
  association: PairAssociation,
  layout: AssociationLayout,
  color: string,
  colors: ReadonlyMap<string, string>,
): LooseOption {
  const style = (fill: string) => ({
    color: fill,
    fontSize: layout.size,
    lineHeight: layout.size * LINE,
  });
  const rich: LooseOption = { overall: style(color) };
  // `}` closes a rich-text segment, so a name that holds one is written
  // without it.
  const segment = (name: string, t: string) => `{${name}|${t.replaceAll("}", "")}}`;
  const lines = associationLines(association, layout.groups).map((line, i) => {
    rich[`g${i}`] = style(colors.get(association.groups?.[i]?.name ?? "") ?? color);
    return segment(`g${i}`, line);
  });
  const text = [segment("overall", overallText(association, layout.symbol)), ...lines].join("\n");
  return { rich, formatter: () => text };
}
