/**
 * The place of a funnel, a treemap, or a sunburst under its header. Each has a
 * fixed place in its built option, which a title or a legend that stands lower,
 * by a member of the host or in a larger type, would run into. Reads ECharts'
 * FunnelSeriesOption, TreemapSeriesOption, and SunburstSeriesOption.
 */
import type { EChartsInstance, LooseOption, OptionRecord } from "./instance.ts";
import { contentTop, seriesBox } from "./title.ts";

/** The members that place each series on the surface. */
const PLACED: Readonly<Record<string, readonly string[]>> = {
  funnel: ["top"],
  treemap: ["top"],
  sunburst: ["center", "radius"],
};

/** The largest part of its height that a series gives up to the header above it. */
const MOST = 0.75;

/** Takes the series back to their places in the built option. */
export function resetPlaces(
  chart: EChartsInstance,
  { option }: { readonly option: OptionRecord },
): void {
  const built = [option.series ?? []].flat() as LooseOption[];
  let isMoved = false;
  const series = built.map((authored, i) => {
    const model = chart.getModel().getSeriesByIndex(i);
    const members = model?.subType === authored.type ? (PLACED[authored.type] ?? []) : [];
    const place = members.map((name) => [name, authored[name] ?? model.getDefaultOption()[name]]);
    isMoved ||= place.some(([name, value]) => String(model.get(name)) !== String(value));
    return Object.fromEntries(place);
  });
  if (isMoved) chart.setOption({ series });
}

/**
 * Takes the upper edge of each series that begins above `top` down to it, with
 * its lower edge and at least a quarter of its height kept; false where every
 * one stands clear already.
 */
export function clearHeader(chart: EChartsInstance, top: number): boolean {
  if (contentTop(chart) > top - 0.5) return false;
  const half = Math.min(chart.getWidth(), chart.getHeight()) / 2;
  const pixels = (radius: unknown) =>
    typeof radius === "string" && radius.endsWith("%")
      ? (Number.parseFloat(radius) * half) / 100
      : Number(radius);
  const series: LooseOption[] = [];
  chart.getModel().eachSeries((model: EChartsInstance) => {
    const members = PLACED[model.subType];
    const box = members ? seriesBox(chart, model) : null;
    if (!members || !box) return series.push({});
    const from = Math.max(box.y, Math.min(top, box.y + MOST * box.height));
    if (members.includes("top")) return series.push({ top: from });
    const radius = (box.y + box.height - from) / 2;
    const scale = (2 * radius) / box.height;
    series.push({
      center: [box.x + box.width / 2, from + radius],
      radius: model.get("radius").map((value: unknown) => pixels(value) * scale),
    });
  });
  if (series.every((place) => Object.keys(place).length === 0)) return false;
  chart.setOption({ series });
  return true;
}
