import { existsSync } from "node:fs";
import { createRequire } from "node:module";
import { describe, expect, it } from "vitest";
import { buildHeatmapOption, heatmapHints } from "../src/charts/heatmap/config.ts";
import { buildPieOption } from "../src/charts/pie/config.ts";
import { buildScatterOption } from "../src/charts/scatter/config.ts";
import { buildSurvivalOption } from "../src/charts/survival/config.ts";
import { type FitContext, fit as fitChart } from "../src/layout/fit.ts";
import { type LayoutRect, paintedExtent } from "../src/layout/measure.ts";
import { CAPTION_ID, CAPTION_MARGIN } from "../src/shared/caption.ts";
import { registerRenderers } from "../src/shared/renderers.ts";
import { lightThemeTokens, type TitlePosition, themeOption } from "../src/theme/tokens.ts";

// biome-ignore lint/suspicious/noExplicitAny: the R package's ECharts bundle carries no types.
function loadECharts(): any {
  const path = new URL("../../r/inst/htmlwidgets/lib/echarts/echarts.min.js", import.meta.url)
    .pathname;
  return existsSync(path) ? createRequire(import.meta.url)(path) : null;
}
const echarts = loadECharts();
if (echarts) registerRenderers(echarts);

const points = {
  columns: { x: [1, 2, 3, 4], y: [2000, 4000, 3000, 5000], g: ["a", "b", "a", "b"] },
};
const scatter = (config = {}) =>
  buildScatterOption(points, { x: "x", y: "y", title: "Title", ylab: "Value", ...config });
const right = (box: LayoutRect) => box.x + box.width;

describe.skipIf(!echarts)("fitTitle", () => {
  const draw = (
    option: Record<string, unknown>,
    position: TitlePosition,
    context: Partial<FitContext> = {},
    width = 640,
  ) => {
    const theme = themeOption(lightThemeTokens({ title_position: position }));
    const chart = echarts.init(null, theme, { renderer: "svg", ssr: true, width, height: 420 });
    chart.setOption({ ...option, animation: false });
    const refit = () => {
      fitChart(echarts, chart, { option, ...context });
      chart.renderToSVGString();
    };
    refit();
    const model = chart.getModel();
    const boxOf = (type: string, index = 0) =>
      paintedExtent(
        chart.getViewOfComponentModel(model.getComponent(type, index)).group,
      ) as LayoutRect;
    const series = () =>
      model.getSeries().flatMap((s: unknown) => {
        const box = paintedExtent(chart.getViewOfSeriesModel(s).group);
        return box ? [box] : [];
      }) as LayoutRect[];
    const plot = () => model.getComponent("grid").coordinateSystem.getRect() as LayoutRect;
    return { chart, refit, boxOf, series, plot };
  };

  it("begins at the name of the y axis, or at its labels without a name", () => {
    for (const ylab of ["Value", ""]) {
      const { boxOf, plot, chart } = draw(scatter({ ylab }), "left", { type: "scatter" });
      expect(boxOf("title").x).toBeCloseTo(boxOf("yAxis").x, 0);
      expect(boxOf("title").x).toBeLessThan(plot().x);
      chart.dispose();
    }
  });

  it("passes a note of the host", () => {
    const note = { id: "note", type: "text", left: 2, bottom: 2, style: { text: "A note" } };
    const { boxOf, chart } = draw({ ...scatter(), graphic: [note] }, "left", { type: "scatter" });
    expect(boxOf("title").x).toBeCloseTo(boxOf("yAxis").x, 0);
    chart.dispose();
  });

  it("ends at the plot, or at the legend beside it", () => {
    const plain = draw(scatter(), "right", { type: "scatter" });
    expect(right(plain.boxOf("title"))).toBeCloseTo(right(plain.plot()), 0);
    plain.chart.dispose();
    const members = { position: "right", placement: "outside" };
    const grouped = draw(scatter({ group: "g" }), "right", { type: "scatter", members });
    expect(right(grouped.boxOf("legend"))).toBeGreaterThan(right(grouped.plot()));
    expect(right(grouped.boxOf("title"))).toBeCloseTo(right(grouped.boxOf("legend")), 0);
    grouped.chart.dispose();
  });

  it("aligns with a heatmap's labels and with its color scale", () => {
    const data = {
      values: [
        [1, 2, 3],
        [4, 5, 6],
      ],
      row_names: ["First gene", "Second gene"],
      col_names: ["A", "B", "C"],
    };
    const config = { title: "Title" };
    const hints = { heatmap: heatmapHints(data, config) };
    for (const position of ["left", "right"] as const) {
      const option = buildHeatmapOption(data, config);
      const { boxOf, chart } = draw(option, position, { type: "heatmap", hints });
      const title = boxOf("title");
      if (position === "left") expect(title.x).toBeCloseTo(boxOf("yAxis").x, 0);
      else expect(right(title)).toBeCloseTo(right(boxOf("visualMap")), 0);
      chart.dispose();
    }
  });

  it("begins at the names of the groups at risk", () => {
    const curve = (name: string) => ({ name, time: [0, 5, 10], survival: [1, 0.6, 0.2] });
    const data = {
      curves: [curve("Treatment with a long name"), curve("Control")],
      risk: {
        time: [0, 5, 10],
        counts: [
          [138, 80, 20],
          [90, 40, 5],
        ],
      },
    };
    const config = { title: "Title", risk_table: true, show_risk_names: true };
    const option = buildSurvivalOption(data as never, config);
    const { boxOf, series, chart } = draw(option, "left", { type: "survival" });
    const names = Math.min(...series().map((box) => box.x));
    expect(names).toBeLessThan(boxOf("yAxis").x);
    expect(Math.abs(boxOf("title").x - names)).toBeLessThan(3);
    chart.dispose();
  });

  it("takes the edges of what a chart without axes draws", () => {
    const table = { columns: { g: ["Short", "A long name"], v: [1, 3] } };
    const option = buildPieOption(table, { labels: "g", values: "v", title: "Title" });
    for (const position of ["left", "right"] as const) {
      const { boxOf, series, chart } = draw(option, position, { type: "pie" });
      const boxes = [...series(), boxOf("legend")].filter(Boolean);
      const title = boxOf("title");
      if (position === "left") {
        expect(title.x).toBeCloseTo(Math.min(...boxes.map((b) => b.x)), 0);
      } else {
        expect(right(title)).toBeCloseTo(Math.max(...boxes.map(right)), 0);
      }
      chart.dispose();
    }
  });

  it("aligns again after a resize, and repeated fits leave it", () => {
    const { chart, refit, boxOf, plot } = draw(scatter(), "right", { type: "scatter" });
    chart.resize({ width: 420, height: 420 });
    refit();
    const title = boxOf("title");
    expect(right(title)).toBeCloseTo(right(plot()), 0);
    refit();
    expect(boxOf("title")).toEqual(title);
    chart.dispose();
  });

  it("keeps a long title inside the chart", () => {
    const at = (words: number, position: TitlePosition) => {
      const title = Array.from({ length: words }, () => "word").join(" ");
      const { boxOf, chart } = draw(scatter({ title }), position, { type: "scatter" }, 420);
      const box = boxOf("title");
      chart.dispose();
      return box;
    };
    const long = at(8, "left");
    expect(right(long)).toBeLessThanOrEqual(420 - CAPTION_MARGIN + 0.5);
    expect(at(30, "left").x).toBeCloseTo(CAPTION_MARGIN, 0);
    expect(at(30, "right").x).toBeCloseTo(CAPTION_MARGIN, 0);
  });

  it("leaves a centered title, one at a place of the host, and the caption", () => {
    const centered = draw(scatter(), "center", { type: "scatter" });
    const { x, width } = centered.boxOf("title");
    expect(x + width / 2).toBeCloseTo(320, 0);
    centered.chart.dispose();
    const placed = { ...scatter(), title: { text: "Title", left: 100 } };
    const own = draw(placed, "left", { type: "scatter" });
    expect(own.boxOf("title").x).toBeCloseTo(100 + CAPTION_MARGIN, 0);
    own.chart.dispose();
    const ended = draw({ ...scatter(), title: { text: "Title", right: 100 } }, "left", {
      type: "scatter",
    });
    const last = ended.boxOf("title");
    expect(last.x + last.width).toBeCloseTo(640 - 100 - CAPTION_MARGIN, 0);
    ended.chart.dispose();
    const { chart, boxOf } = draw(scatter({ caption: "Below" }), "right", { type: "scatter" });
    expect(chart.getModel().getComponent("title", 1).get("id")).toBe(CAPTION_ID);
    expect(boxOf("title", 1).x).toBeCloseTo(CAPTION_MARGIN, 0);
    chart.dispose();
  });
});
