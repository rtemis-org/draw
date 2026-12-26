import { existsSync } from "node:fs";
import { createRequire } from "node:module";
import { describe, expect, it } from "vitest";
import { buildHistogramOption, type HistogramChartConfig } from "../src/charts/histogram/config.ts";
import { edgeInterval, labeledEdges } from "../src/charts/histogram/fit.ts";
import { fitEndpointLabels } from "../src/layout/axes.ts";
import { fit as fitChart } from "../src/layout/fit.ts";
import { registerRenderers } from "../src/shared/renderers.ts";

const DAY = 86_400_000;
/** The first days of `n + 1` months, `by` months apart. */
const months = (year: number, month: number, n: number, by = 1) =>
  Array.from({ length: n + 1 }, (_, i) => Date.UTC(year, month + i * by, 1));
/** The edges of `n` bins of one width. */
const regular = (from: number, width: number, n: number) =>
  Array.from({ length: n + 1 }, (_, i) => Number((from + i * width).toPrecision(12)));

describe("edgeInterval", () => {
  it("keeps the interval of ECharts where its ticks stand on edges", () => {
    expect(edgeInterval(regular(20, 5, 14), 70, 5)).toBe(10);
    expect(edgeInterval(regular(0, 2.5, 14), 35, 5)).toBe(10);
    expect(edgeInterval(regular(0, 1, 16), 16, 5)).toBe(3);
  });

  it("takes a multiple of the bin width in place of an interval that ends inside a bin", () => {
    // ECharts' own: 5, 0.5, 0.3, and 500,000.
    expect(edgeInterval(regular(4, 2, 12), 24, 5)).toBe(4);
    expect(edgeInterval(regular(0, 1, 2), 2, 5)).toBe(1);
    expect(edgeInterval(regular(-0.4, 0.2, 9), 1.8, 5)).toBe(0.4);
    expect(edgeInterval(regular(1_200_000, 200_000, 11), 2_200_000, 5)).toBe(400_000);
    expect(edgeInterval(regular(4, 2, 12), 24, 2)).toBe(10);
  });

  it("leaves unequal bins, bins around whole numbers, and a window within a bin to ECharts", () => {
    expect(edgeInterval([0, 1, 5, 20], 20, 5)).toBeNull();
    expect(edgeInterval(regular(0.5, 1, 9), 9, 5)).toBeNull();
    expect(edgeInterval(regular(0, 2, 10), 1.5, 5)).toBeNull();
  });
});

describe("labeledEdges", () => {
  // Labels 20 pixels wide.
  const labeled = (edges: readonly number[], pixels: number) =>
    labeledEdges(
      edges,
      (edge) => edges.indexOf(edge) * pixels,
      () => 20,
    ).map((edge) => new Date(edge).toISOString().slice(0, 10));

  it("labels every edge where the labels have room", () => {
    expect(labeled(months(2026, 0, 5, 3), 28)).toHaveLength(6);
  });

  it("keeps the years where the labels of the months are thinned", () => {
    expect(labeled(months(2025, 10, 14), 10)).toEqual([
      "2026-01-01",
      "2026-04-01",
      "2026-07-01",
      "2026-10-01",
      "2027-01-01",
    ]);
  });
});

// biome-ignore lint/suspicious/noExplicitAny: the R package's ECharts bundle carries no types.
function loadECharts(): any {
  const path = new URL("../../r/inst/htmlwidgets/lib/echarts/echarts.min.js", import.meta.url)
    .pathname;
  return existsSync(path) ? createRequire(import.meta.url)(path) : null;
}
const echarts = loadECharts();
if (echarts) registerRenderers(echarts);

describe.skipIf(!echarts)("the ticks of a histogram", () => {
  const draw = (edges: readonly number[], time: boolean, width: number, more = {}) => {
    const counts = edges.slice(1).map(() => 2);
    const sample = { n: 2 * counts.length, counts };
    const config: HistogramChartConfig = { x: "x", zoom: true, ...more };
    const option = buildHistogramOption(
      {
        edges,
        samples: [
          { name: "A", ...sample },
          { name: "B", ...sample },
        ],
        ...(time ? { types: { x: "time" as const } } : {}),
      },
      config,
      { animation: false },
    );
    const chart = echarts.init(null, null, { renderer: "svg", ssr: true, width, height: 300 });
    chart.setOption(option);
    const run = () =>
      fitChart(echarts, chart, {
        type: "histogram",
        option,
        members: { position: "top", placement: "outside" },
      });
    run();
    const zoom = (start: number, end: number) => {
      chart.dispatchAction({ type: "dataZoom", start, end });
      fitEndpointLabels(chart, { option });
    };
    return { chart, run, zoom };
  };
  /** The labels of the lowest x axis, from left to right. */
  // biome-ignore lint/suspicious/noExplicitAny: ECharts' model API has no published types.
  const labels = (chart: any): string[] => {
    const model = chart.getModel().queryComponents({ mainType: "xAxis" }).at(-1);
    const found: [number, string][] = [];
    // biome-ignore lint/suspicious/noExplicitAny: as above.
    chart.getViewOfComponentModel(model).group.traverse((el: any) => {
      if (el.type !== "text" || el.ignore || !String(el.anid).startsWith("label_")) return;
      const box = el.getBoundingRect().clone();
      box.applyTransform(el.getComputedTransform());
      found.push([box.x, String(el.style.text)]);
    });
    return found.sort((a, b) => a[0] - b[0]).map(([, text]) => text);
  };

  it("stand on the edges of a time axis, the first one included", () => {
    for (const width of [330, 900]) {
      const { chart, run } = draw(months(2026, 0, 5, 3), true, width);
      const quarters = ["2026", "Apr", "Jul", "Oct", "2027", "Apr"];
      expect(labels(chart)).toEqual(quarters);
      run();
      expect(labels(chart)).toEqual(quarters);
      chart.dispose();
    }
  });

  it("give a day its month", () => {
    const { chart } = draw(regular(Date.UTC(2026, 0, 5), 7 * DAY, 4), true, 900);
    expect(labels(chart)).toEqual(["Jan 5", "Jan 12", "Jan 19", "Jan 26", "Feb 2"]);
    chart.dispose();
  });

  it("follow the zoom, down to the ticks of ECharts within one bin", () => {
    const { chart, zoom } = draw(months(2021, 3, 20, 3), true, 330);
    const whole = labels(chart);
    expect(whole).toEqual(["Apr", "2022", "2023", "2024", "2025", "2026"]);
    zoom(20, 50);
    expect(labels(chart)).toEqual(["Jul", "Oct", "2023", "Apr", "Jul", "Oct"]);
    zoom(41, 44);
    expect(labels(chart).length).toBeGreaterThan(1);
    zoom(0, 100);
    expect(labels(chart)).toEqual(whole);
    chart.dispose();
  });

  it("stand on the edges of a numeric axis, also in a ridge and zoomed", () => {
    for (const mode of ["overlap", "ridge"]) {
      const { chart, zoom } = draw(regular(4, 2, 12), false, 600, { mode });
      expect(labels(chart)).toEqual(["4", "8", "12", "16", "20", "24", "28"]);
      zoom(20, 50);
      expect(labels(chart)).toEqual(["10", "12", "14", "16"]);
      chart.dispose();
    }
  });
});
