/**
 * The end labels of value axes: an axis extent that is not a multiple of the
 * tick interval (a zoomed window, or limits at padded data values) would be
 * labeled 4.553 or 8.521968997863846, so an end carries a label only when it
 * falls on a tick, unless the option sets `showMinLabel` or `showMaxLabel`
 * itself. The tick interval depends on the axis length in pixels, so this
 * runs after every layout change and zoom. A histogram's ticks, which stand on
 * the edges of its bins, are set first.
 */
import { GANTT_BAR } from "../charts/gantt/renderers.ts";
import { fitBinTicks } from "../charts/histogram/fit.ts";
import { CATEGORY_LABEL_ANGLE } from "../shared/category.ts";
import type { EChartsInstance, EChartsModule, LooseOption, OptionRecord } from "./instance.ts";

/** Sets which value axes label their ends. Returns whether an axis changed. */
export function fitEndpointLabels(
  chart: EChartsInstance,
  context: { readonly option?: OptionRecord | null },
): boolean {
  const source = context?.option as LooseOption | null | undefined;
  // A chart stub without models, as some hosts' tests pass, has nothing to fit.
  if (typeof chart?.getModel !== "function" || !source) return false;
  fitBinTicks(chart, context);
  const update: LooseOption = {};
  for (const type of ["xAxis", "yAxis"]) {
    const defined: LooseOption[] = ([] as LooseOption[]).concat(source[type] ?? []);
    const axes: LooseOption[] = [];
    let changed = false;
    chart.getModel().eachComponent(type, (model: EChartsInstance) => {
      const label = defined[model.componentIndex]?.axisLabel || {};
      const scale = model.axis?.scale;
      const next: Record<string, boolean> = {};
      // ECharts 6.1 exposes the tick interval through getConfig().
      const interval = scale?.getConfig?.()?.interval ?? scale?.getInterval?.();
      if (model.axis?.type === "value" && Number.isFinite(interval)) {
        const extent = scale.getExtent();
        const onTick = (v: number) =>
          interval > 0 && Math.abs(v / interval - Math.round(v / interval)) < 1e-6;
        if (label.showMinLabel === undefined) next.showMinLabel = onTick(extent[0]);
        if (label.showMaxLabel === undefined) next.showMaxLabel = onTick(extent[1]);
        const current = model.get("axisLabel");
        if (Object.keys(next).some((k) => current?.[k] !== next[k])) changed = true;
      }
      axes[model.componentIndex] = Object.keys(next).length ? { axisLabel: next } : {};
    });
    if (changed) update[type] = axes;
  }
  const isChanged = Object.keys(update).length > 0;
  if (isChanged) chart.setOption(update);
  return isChanged;
}

/** Width in pixels each interval of a horizontal date axis takes at least. */
const TIME_INTERVAL_WIDTH = 60;
/** ECharts' `splitNumber` of a time axis. */
const TIME_SPLIT_NUMBER = 6;

/**
 * Gives the horizontal date axes as many tick intervals as the plot is wide
 * enough for, up to ECharts' six, unless the option sets `splitNumber`. A
 * narrow axis then has ticks of one step, such as every quarter with the year,
 * where hiding overlapping labels alone would leave out the year. A Gantt
 * chart's own fit sets its ticks.
 */
export function fitTimeTicks(
  chart: EChartsInstance,
  context: { readonly option?: OptionRecord | null },
): void {
  const source = context?.option as LooseOption | null | undefined;
  if (typeof chart?.getModel !== "function" || !source) return;
  const series: LooseOption[] = ([] as LooseOption[]).concat(source.series ?? []);
  if (series.some((s) => s?.renderItem === GANTT_BAR)) return;
  const defined: LooseOption[] = ([] as LooseOption[]).concat(source.xAxis ?? []);
  const axes: LooseOption[] = [];
  let changed = false;
  chart.getModel().eachComponent("xAxis", (model: EChartsInstance) => {
    const { axis } = model;
    const next: LooseOption = {};
    if (axis?.type === "time" && defined[model.componentIndex]?.splitNumber === undefined) {
      const [start, end] = axis.getExtent();
      const fitting = Math.floor(Math.abs(end - start) / TIME_INTERVAL_WIDTH);
      next.splitNumber = Math.max(1, Math.min(TIME_SPLIT_NUMBER, fitting));
      if (model.get("splitNumber") !== next.splitNumber) changed = true;
    }
    axes[model.componentIndex] = next;
  });
  if (changed) chart.setOption({ xAxis: axes });
}

/** Gap in pixels between two tick labels of a numeric axis. */
const LABEL_SPACE = { xAxis: 4, yAxis: 2 };
/** ECharts' `splitNumber` of a value axis. */
const VALUE_SPLIT_NUMBER = 5;

/**
 * Whether two neighboring tick labels of `model`, an axis of the kind `kind`,
 * stand closer than {@link LABEL_SPACE}. A vertical axis is also crowded where
 * ECharts leaves out a label between others, as it does beside an end label.
 */
function isCrowded(
  chart: EChartsInstance,
  model: EChartsInstance,
  kind: "xAxis" | "yAxis",
): boolean {
  const spans: { start: number; end: number; isShown: boolean }[] = [];
  chart.getViewOfComponentModel(model)?.group.traverse((el: EChartsInstance) => {
    if (el.type !== "text" || !String(el.anid).startsWith("label_")) return;
    const box = el.getBoundingRect().clone();
    box.applyTransform(el.getComputedTransform());
    const [start, length] = kind === "xAxis" ? [box.x, box.width] : [box.y, box.height];
    spans.push({ start, end: start + length, isShown: !el.ignore });
  });
  spans.sort((a, b) => a.start - b.start);
  if (kind === "yAxis" && spans.slice(1, -1).some((span) => !span.isShown)) return true;
  const shown = spans.filter((span) => span.isShown);
  return shown.some(
    ({ start }, i) => i > 0 && start - (shown[i - 1]?.end ?? start) < LABEL_SPACE[kind],
  );
}

/**
 * Gives the value axes fewer ticks where their labels touch, down to one
 * interval, unless the option sets the ticks itself. ECharts takes
 * `splitNumber` as a target, so each number is drawn and measured, from its
 * default of five in every pass.
 */
export function fitValueTicks(
  chart: EChartsInstance,
  context: { readonly option?: OptionRecord | null },
): void {
  const source = context?.option as LooseOption | null | undefined;
  if (typeof chart?.getModel !== "function" || !source) return;
  for (const kind of ["xAxis", "yAxis"] as const) {
    const axis = source[kind] as LooseOption | undefined;
    if (!axis || Array.isArray(axis) || axis.type !== "value" || axis.show === false) continue;
    const label = axis.axisLabel ?? {};
    const isSet = [axis.splitNumber, axis.interval, label.customValues, label.rotate];
    if (isSet.some((v) => v !== undefined && v !== null)) continue;
    const model = () => chart.getModel().getComponent(kind);
    for (let n = VALUE_SPLIT_NUMBER; n >= 1; n--) {
      if (model().get("splitNumber") !== n) {
        chart.setOption({ [kind]: { splitNumber: n } });
        fitEndpointLabels(chart, context);
      }
      if (!isCrowded(chart, model(), kind)) break;
    }
  }
}

/** Gap in pixels between two level labels, and between the values of two cells. */
export const LEVEL_SPACE = 4;
/** Gap in pixels between the lines of two turned labels. */
const LINE_SPACE = 2;
/** The most labels measured on an axis whose bands are too narrow to label each one. */
const LABEL_SAMPLE = 200;
/** The members of `axisLabel` that place the labels; an option that sets one keeps its own. */
const LABEL_MEMBERS = ["interval", "rotate", "customValues", "width", "overflow"];

/** The labels of a category axis as drawn, in pixels. */
export interface LabelSizes {
  /** Width of each label, or of an even sample of them. */
  readonly widths: readonly number[];
  readonly widest: number;
  /** Height of one line. */
  readonly height: number;
  readonly isSample: boolean;
}

/**
 * The pixels of the axis that a label `height` pixels high takes when turned by
 * `angle` degrees, which grow as the angle falls.
 */
function turnedLine(height: number, angle: number): number {
  return (height + LINE_SPACE) / Math.sin((angle * Math.PI) / 180);
}

/**
 * Measures the labels of the category axis of `model` in their font. With the
 * `band` and the `angle` of turned labels, an axis whose bands are too narrow to
 * label each category gives a sample.
 */
export function measureLabels(
  echarts: EChartsModule,
  model: EChartsInstance,
  { band, angle }: { readonly band: number; readonly angle: number } = {
    band: Number.POSITIVE_INFINITY,
    angle: 90,
  },
): LabelSizes {
  const { scale } = model.axis;
  const font = model.getModel("axisLabel").getFont();
  const formatter = model.get(["axisLabel", "formatter"]);
  const height: number = echarts.format.getTextRect("Mg", font).height;
  const ticks: { value: number }[] = scale.getTicks();
  const step = band < turnedLine(height, angle) ? Math.ceil(ticks.length / LABEL_SAMPLE) : 1;
  const widths = ticks
    .filter((_, i) => i % step === 0)
    .map((tick) => {
      const name = scale.getLabel(tick);
      const text =
        typeof formatter === "function"
          ? formatter(name, tick.value)
          : (formatter?.replace("{value}", name) ?? name);
      return echarts.format.getTextRect(text, font).width as number;
    });
  const widest = widths.reduce((a, b) => Math.max(a, b), 0);
  return { widths, widest, height, isSample: step > 1 };
}

/**
 * How the labels of a horizontal category axis stand on bands of `band` pixels,
 * as members of `axisLabel`: level where they all fit side by side, else turned
 * by `angle` degrees where every band holds a turned line. On narrower bands
 * ECharts leaves out labels at even steps, turned where the widest one takes
 * more than the room of two turned ones, so years and other short labels stay
 * level.
 */
export function placeLabels(
  { widths, widest, height, isSample }: LabelSizes,
  band: number,
  angle: number,
): { interval: number | "auto"; rotate: number } {
  const line = turnedLine(height, angle);
  const fits = (width: number, i: number) =>
    i === 0 || (width + (widths[i - 1] as number)) / 2 + LEVEL_SPACE <= band;
  if (!isSample && widths.every(fits)) return { interval: 0, rotate: 0 };
  if (band >= line) return { interval: 0, rotate: angle };
  return { interval: "auto", rotate: widest > 2 * line ? angle : 0 };
}

/**
 * Labels every category of the horizontal axis where the plot has room for it.
 * `placeLabels()` turns those that do not fit by the angle that the builder
 * writes on the axis (`rtemisLabelAngle`), else by 90 degrees. `heatmapLabels()`
 * places the labels of a heatmap by the same functions.
 */
export function fitCategoryLabels(
  echarts: EChartsModule,
  chart: EChartsInstance,
  context: { readonly option?: OptionRecord | null },
): void {
  const source = context?.option as LooseOption | null | undefined;
  const defined = source?.xAxis as LooseOption | undefined;
  if (typeof chart?.getModel !== "function" || !defined || Array.isArray(defined)) return;
  if (defined.type !== "category" || defined.show === false) return;
  const label = defined.axisLabel ?? {};
  if (label.show === false || LABEL_MEMBERS.some((member) => label[member] != null)) return;
  const series: LooseOption[] = ([] as LooseOption[]).concat(source?.series ?? []);
  if (series.some((s) => s?.type === "heatmap")) return;
  const model = () => chart.getModel().getComponent("xAxis");
  const place = (interval: number | "auto", rotate: number) => {
    const { interval: atInterval, rotate: atRotate } = model().get("axisLabel");
    if ((atInterval ?? "auto") === interval && (atRotate ?? 0) === rotate) return;
    chart.setOption({ xAxis: { axisLabel: { interval, rotate } } });
  };
  // The labels move the edges of the plot, so its bands are measured in every
  // pass over the labels that ECharts itself draws.
  place("auto", 0);
  const { axis } = model();
  const band = axis.getBandWidth();
  const angle: number = defined.rtemisLabelAngle ?? CATEGORY_LABEL_ANGLE;
  const sizes = measureLabels(echarts, model(), { band, angle });
  const { interval, rotate } = placeLabels(sizes, band, angle);
  place(interval, rotate);
}
