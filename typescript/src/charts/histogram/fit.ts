/**
 * The ticks of a histogram's x axis stand on the edges of its bins, so that a
 * reader sees where each bar begins. Which edges are labeled depends on the
 * axis length in pixels and on the zoomed window, so this runs after every
 * layout change and zoom.
 */
import type { EChartsInstance, LooseOption, OptionRecord } from "../../layout/instance.ts";
import { extent } from "../../shared/limits.ts";
import { HISTOGRAM } from "./renderers.ts";

/** Gap in pixels between two labels of a time axis. */
const LABEL_SPACE = 8;

/**
 * The calendar units an edge can stand on, coarsest first: how much of the
 * ISO form of a time, from its end, is that of the unit's start, and a text as
 * wide as the unit's labels.
 */
const UNITS = [
  { start: "-01-01T00:00:00.000Z", sample: "0000" },
  { start: "-01T00:00:00.000Z", sample: "MMM" },
  { start: "T00:00:00.000Z", sample: "MMM 00" },
  { start: ":00.000Z", sample: "00:00" },
  { start: ".000Z", sample: "00:00:00" },
  { start: "Z", sample: "00:00:00 000" },
] as const;

/**
 * The edges that are labeled on a time axis: those of the coarsest unit first,
 * and within a unit from left to right, each where it leaves
 * {@link LABEL_SPACE} to the labels already placed. A year among months keeps
 * its label.
 */
export function labeledEdges(
  edges: readonly number[],
  position: (edge: number) => number,
  width: (text: string) => number,
): number[] {
  const units = edges.map((edge) => {
    const iso = new Date(edge).toISOString();
    return UNITS.findIndex(({ start }) => iso.endsWith(start));
  });
  const placed: { edge: number; at: number; half: number }[] = [];
  UNITS.forEach(({ sample }, unit) => {
    if (!units.includes(unit)) return;
    const half = width(sample) / 2;
    edges.forEach((edge, i) => {
      if (units[i] !== unit) return;
      const at = position(edge);
      if (placed.every((p) => Math.abs(p.at - at) >= p.half + half + LABEL_SPACE)) {
        placed.push({ edge, at, half });
      }
    });
  });
  return placed.map((p) => p.edge).sort((a, b) => a - b);
}

/** The tick interval ECharts gives a value axis: `span / splitNumber`, rounded to 1, 2, 3, or 5 times a power of ten. */
function roundInterval(span: number, splitNumber: number): number {
  const raw = span / splitNumber;
  const power = 10 ** Math.floor(Math.log10(raw));
  const f = raw / power;
  return (f < 1.5 ? 1 : f < 2.5 ? 2 : f < 4 ? 3 : f < 7 ? 5 : 10) * power;
}

/** The most intervals ECharts draws for each one that `splitNumber` asks for. */
const MOST_INTERVALS = 1.5;

/**
 * The tick interval that puts every tick of a numeric axis on an edge: that of
 * ECharts where it is a multiple of the bin width, otherwise the smallest of 1,
 * 2, and 5 times a power of ten bins that gives about `splitNumber` intervals.
 * `null` leaves the ticks to ECharts: for bins of unequal widths, for edges
 * that are not multiples of the width, such as 0.5, 1.5, and 2.5 around whole
 * numbers, and for a window narrower than one bin.
 */
export function edgeInterval(
  edges: readonly number[],
  span: number,
  splitNumber: number,
): number | null {
  const first = edges[0] as number;
  const width = Number((((edges.at(-1) as number) - first) / (edges.length - 1)).toPrecision(12));
  const isMultiple = (value: number) =>
    Math.abs(value / width - Math.round(value / width)) <
    1e-6 * Math.max(1, Math.abs(value / width));
  const isRegular = edges.every((edge, i) => Math.abs(edge - first - i * width) < 1e-6 * width);
  if (!isRegular || !isMultiple(first) || !(span >= width)) return null;
  const natural = roundInterval(span, splitNumber);
  if (natural > width / 2 && isMultiple(natural)) return Number(natural.toPrecision(12));
  for (let power = 1; ; power *= 10) {
    for (const step of [1, 2, 5]) {
      const interval = Number((width * step * power).toPrecision(12));
      if (span / interval <= splitNumber * MOST_INTERVALS) return interval;
    }
  }
}

/** The x values a series of a histogram spans: the edges of its bars, or the points of its curve. */
function xValues(series: LooseOption): number[] {
  const data = (series.data ?? []) as number[][];
  return series.renderItem === HISTOGRAM
    ? [...data.map((d) => d[0] as number), data.at(-1)?.[1] as number]
    : data.map((d) => d[0] as number);
}

/** Puts the ticks and the labels of a histogram's x axes on the edges, unless the option sets the ticks itself. */
export function fitBinTicks(
  chart: EChartsInstance,
  context: { readonly option?: OptionRecord | null },
): void {
  const source = context?.option as LooseOption | null | undefined;
  if (typeof chart?.getModel !== "function" || !source) return;
  const series = ([] as LooseOption[]).concat(source.series ?? []);
  if (!series.some((s) => s?.renderItem === HISTOGRAM)) return;
  const defined = ([] as LooseOption[]).concat(source.xAxis ?? []);
  const axes: LooseOption[] = [];
  let changed = false;
  chart.getModel().eachComponent("xAxis", (model: EChartsInstance) => {
    const index = model.componentIndex;
    const own = series.filter((s) => (s.xAxisIndex ?? 0) === index);
    const bars = own.find((s) => s.renderItem === HISTOGRAM);
    const { axis } = model;
    const set = defined[index] ?? {};
    axes[index] = {};
    if (!bars || !axis) return;
    const edges = xValues(bars);
    const [low, high] = axis.scale.getExtent();
    if (axis.type === "time") {
      // The builder gives the axis every edge as its ticks.
      if (!set.axisTick?.customValues) return;
      const visible = edges.filter((edge) => edge >= low && edge <= high);
      const label = model.getModel("axisLabel");
      const labeled = labeledEdges(
        visible,
        (edge) => axis.dataToCoord(edge),
        (text) => label.getTextRect(text).width,
      );
      // A window within one bin has no edge, and takes ECharts' own ticks.
      const values = labeled.length ? labeled : null;
      if (String(label.get("customValues") ?? null) === String(values)) return;
      changed = true;
      axes[index] = {
        axisLabel: { customValues: values, showMinLabel: values !== null },
        axisTick: { customValues: values && edges },
      };
    } else if (axis.type === "value") {
      const ticks = [set.interval, set.minInterval, set.maxInterval, set.axisLabel?.customValues];
      if (ticks.some((v) => v !== undefined && v !== null)) return;
      const [least, most] = extent(own.flatMap(xValues));
      const span = Math.min(high, most) - Math.max(low, least);
      const interval = edgeInterval(edges, span, model.get("splitNumber") ?? 5);
      if ((model.get("minInterval") ?? null) === interval) return;
      changed = true;
      axes[index] = { minInterval: interval, maxInterval: interval };
    }
  });
  if (changed) chart.setOption({ xAxis: axes });
}
