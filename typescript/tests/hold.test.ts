import { existsSync } from "node:fs";
import { createRequire } from "node:module";
import { describe, expect, it, vi } from "vitest";
import { buildScatterOption } from "../src/charts/scatter/config.ts";
import { type FitContext, fit as fitChart } from "../src/layout/fit.ts";
import { holdSeries, resizeSurface } from "../src/layout/hold.ts";
import { registerRenderers } from "../src/shared/renderers.ts";

// biome-ignore lint/suspicious/noExplicitAny: the R package's ECharts bundle carries no types.
function loadECharts(): any {
  const path = new URL("../../r/inst/htmlwidgets/lib/echarts/echarts.min.js", import.meta.url)
    .pathname;
  return existsSync(path) ? createRequire(import.meta.url)(path) : null;
}

const echarts = loadECharts();
if (echarts) registerRenderers(echarts);

function render(option: Record<string, unknown>) {
  const chart = echarts.init(null, null, { renderer: "svg", ssr: true, width: 600, height: 400 });
  chart.setOption({ ...option, animation: false });
  return chart;
}

const scatter = buildScatterOption(
  {
    columns: {
      x: [1.3, 2.1, 3.7, 4.2, 5.9, 6.4],
      y: [2.2, 1.7, 4.1, 3.3, 6.2, 5.5],
      g: ["a", "b", "c", "a", "b", "c"],
    },
  },
  { x: "x", y: "y", group: "g" },
);
const context: FitContext = {
  type: "scatter",
  option: scatter,
  members: { position: "right", placement: "outside", title: "Group" },
};

// biome-ignore lint/suspicious/noExplicitAny: ECharts' views have no published types.
function seriesViews(chart: any): any[] {
  // biome-ignore lint/suspicious/noExplicitAny: ECharts' views have no published types.
  const views: any[] = [];
  chart.getModel().eachSeries((model: unknown) => views.push(chart.getViewOfSeriesModel(model)));
  return views;
}

// ECharts numbers its clip paths and styles across the charts of a page.
const picture = (chart: { renderToSVGString(): string }) =>
  chart.renderToSVGString().replace(/zr\d+-(\D+)\d+/g, "$1");

// A chart whose series cannot be held: each step draws them.
const withoutViews = (chart: object) =>
  new Proxy(chart, {
    get(target, key) {
      const value = Reflect.get(target, key);
      if (key === "getViewOfSeriesModel") return undefined;
      return typeof value === "function" ? value.bind(target) : value;
    },
  }) as Parameters<typeof fitChart>[1];

describe.skipIf(!echarts)("holdSeries", () => {
  it("draws each series once in a fit of several steps", () => {
    const chart = render(scatter);
    const prototype = Object.getPrototypeOf(seriesViews(chart)[0]);
    const draw = vi.spyOn(prototype, "render");
    const set = vi.spyOn(chart, "setOption");
    fitChart(echarts, chart, context);
    expect(set.mock.calls.length).toBeGreaterThan(2);
    expect(draw).toHaveBeenCalledTimes(3);
    draw.mockRestore();
    chart.dispose();
  });

  it("leaves the picture that a fit of drawn series leaves", () => {
    const held = render(scatter);
    fitChart(echarts, held, context);
    const drawn = render(scatter);
    fitChart(echarts, withoutViews(drawn), context);
    expect(picture(held)).toBe(picture(drawn));
    expect(picture(held)).not.toBe(picture(render(scatter)));
  });

  it("draws nothing for a layout that sets no option", () => {
    const chart = render(scatter);
    const set = vi.spyOn(chart, "setOption");
    expect(holdSeries(chart, () => 7)).toBe(7);
    expect(set).not.toHaveBeenCalled();
    chart.dispose();
  });

  it("releases the series and the painting when the layout fails", () => {
    const chart = render(scatter);
    expect(() =>
      holdSeries(chart, () => {
        chart.setOption({ grid: { left: 200 } });
        throw new Error("no room");
      }),
    ).toThrow("no room");
    for (const view of seriesViews(chart)) expect(Object.hasOwn(view, "render")).toBe(false);
    expect(Object.hasOwn(chart.getZr(), "flush")).toBe(false);
    const other = render(scatter);
    other.setOption({ grid: { left: 200 } });
    expect(picture(chart)).toBe(picture(other));
  });
});

describe("the first canvas of a chart that a fit resizes", () => {
  it("has the new size, though ECharts' painter paints before it takes one", () => {
    const canvases: number[] = [];
    // The order of CanvasPainter.resize(), whose first paint makes the canvas.
    class Painter {
      height = 300;
      refresh() {
        canvases.push(this.height);
      }
    }
    const painter = new Painter();
    const chart = {
      getZr: () => ({ painter }),
      getDom: () => ({ querySelector: () => canvases[0] ?? null }),
      resize({ height }: { height: number }) {
        painter.refresh();
        painter.height = height;
      },
    };
    resizeSurface(chart, { width: 600, height: 500 });
    expect(canvases).toEqual([]);
    painter.refresh();
    expect(canvases).toEqual([500]);
    resizeSurface(chart, { width: 600, height: 400 });
    expect(canvases).toHaveLength(2);
  });
});
