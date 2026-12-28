import { existsSync, readFileSync } from "node:fs";
import { createRequire } from "node:module";
import { A3 } from "@rtemis/a3";
import { describe, expect, it } from "vitest";
import { a3SurfaceHints, buildA3Option } from "../src/charts/a3/config.ts";
import { buildFunnelOption } from "../src/charts/funnel/config.ts";
import { buildHeatmapOption, heatmapHints } from "../src/charts/heatmap/config.ts";
import { buildPieOption } from "../src/charts/pie/config.ts";
import { buildScatterOption } from "../src/charts/scatter/config.ts";
import { buildSurvivalOption } from "../src/charts/survival/config.ts";
import { type FitContext, fit as fitChart } from "../src/layout/fit.ts";
import { type LayoutRect, paintedExtent } from "../src/layout/measure.ts";
import { fitTitle } from "../src/layout/title.ts";
import { CAPTION_ID, CAPTION_MARGIN } from "../src/shared/caption.ts";
import { registerRenderers } from "../src/shared/renderers.ts";
import {
  lightThemeTokens,
  type TitleAlignTo,
  type TitlePosition,
  themeOption,
} from "../src/theme/tokens.ts";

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
    alignTo: TitleAlignTo | null = "chart",
  ) => {
    const theme = themeOption(
      lightThemeTokens({ title_position: position, title_align_to: alignTo }),
    );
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
        const { group } = chart.getViewOfSeriesModel(s);
        const boxes = [paintedExtent(group)];
        // biome-ignore lint/suspicious/noExplicitAny: zrender's elements carry no types here.
        group.traverse((el: any) => {
          if (el.getTextContent?.()) boxes.push(paintedExtent(el.getTextContent()));
        });
        return boxes.filter((box) => box !== null);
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

  it("begins at the marks of an A3 diagram with their borders at the first fit", () => {
    const doc = new A3(
      JSON.parse(readFileSync(new URL("./fixtures/mapt.a3.json", import.meta.url), "utf8")),
    ).toData();
    const config = { n_per_row: 21, title: "Tau" };
    const option = buildA3Option(doc, config) as unknown as Record<string, unknown>;
    const a3 = { ...a3SurfaceHints(doc, config), autoGrid: true, legendGap: 24 };
    const theme = themeOption(lightThemeTokens({ title_position: "left" }));
    const placeOf = (animation: boolean) => {
      const chart = echarts.init(null, theme, {
        renderer: "svg",
        ssr: true,
        width: 640,
        height: 700,
      });
      const lefts = [0, 1].map(() => {
        // The marks have their built size until the fit scales them to the surface.
        chart.setOption({ ...option, animation });
        fitChart(echarts, chart, { type: "a3", option, hints: { a3 } });
        return chart.getModel().getComponent("title").get("left") as number;
      });
      chart.dispose();
      return lefts;
    };
    const [first, second] = placeOf(false);
    expect(second).toBe(first);
    expect(placeOf(true)).toEqual([first, first]);
  });

  it("begins where the marks of a chart without a plotting area end their animation", () => {
    const table = { columns: { name: ["a", "b"], value: [3, 1] } };
    const option = buildFunnelOption(table, { labels: "name", values: "value", title: "Title" });
    const { chart } = draw(option, "left", { type: "funnel" });
    const left = () => chart.getModel().getComponent("title").get("left") as number;
    const mark = new echarts.graphic.Circle({
      shape: { cx: 0, cy: 0, r: 1 },
      style: { fill: "#000" },
      x: 60,
      y: 200,
      scaleX: 50,
      scaleY: 50,
    });
    chart.getViewOfSeriesModel(chart.getModel().getSeries()[0]).group.add(mark);
    mark.animateTo({ shape: { cx: -1 }, x: 40, scaleX: 10, scaleY: 10 }, { duration: 1000 });
    fitTitle(echarts, chart, { option, byPlot: false });
    const inset = chart.getModel().getComponent("title").get("padding")[1];
    expect(left() + inset).toBeCloseTo(20, 0);
    expect([mark.x, mark.scaleX, mark.shape.cx]).toEqual([60, 50, 0]);
    chart.dispose();
  });

  it("begins at the symbols of a line where its path takes them", () => {
    const line = {
      title: { text: "Title" },
      grid: { left: 100, show: false },
      xAxis: { type: "value", min: 0, max: 1, show: false },
      yAxis: { type: "value", min: 0, max: 1, show: false },
      series: [
        {
          type: "line",
          symbolSize: 20,
          data: [
            [0, 0.5],
            [1, 0.5],
          ],
        },
      ],
    };
    const { chart } = draw(line, "left", { type: "a3" });
    const symbol = chart.getModel().getSeries()[0].getData().getItemGraphicEl(0);
    const x = symbol.x;
    symbol.attr({ x: x - 50 });
    fitTitle(echarts, chart, { option: line, byPlot: false });
    const title = chart.getModel().getComponent("title");
    expect(title.get("left") + title.get("padding")[1]).toBeCloseTo(x - 10, 0);
    expect(symbol.x).toBe(x - 50);
    chart.dispose();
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

  it("aligns with the plotting area by default", () => {
    const members = { position: "right", placement: "outside" };
    const context = { type: "scatter", members } as const;
    for (const side of ["left", "center", "right"] as const) {
      const { boxOf, plot, chart } = draw(scatter({ group: "g" }), side, context, 640, null);
      const { x, width } = boxOf("title");
      const area = plot();
      expect(area.x).toBeGreaterThan(boxOf("yAxis").x);
      if (side === "left") expect(x).toBeCloseTo(area.x, 0);
      if (side === "center") expect(x + width / 2).toBeCloseTo(area.x + area.width / 2, 0);
      if (side === "right") expect(x + width).toBeCloseTo(right(area), 0);
      chart.dispose();
    }
  });

  it("aligns with the edges of several plotting areas together", () => {
    const axes = (type: string) => [0, 1].map((gridIndex) => ({ type, gridIndex }));
    const option = {
      title: { text: "Title" },
      grid: [
        { left: 80, width: 200 },
        { left: 340, width: 250 },
      ],
      xAxis: axes("value"),
      yAxis: axes("value"),
      series: [0, 1].map((i) => ({ type: "line", xAxisIndex: i, yAxisIndex: i, data: [[1, 2]] })),
    };
    const at = (side: TitlePosition) => {
      const { boxOf, chart } = draw(option, side, {}, 640, "plot_area");
      const box = boxOf("title");
      chart.dispose();
      return box;
    };
    expect(at("left").x).toBeCloseTo(80, 0);
    expect(right(at("right"))).toBeCloseTo(590, 0);
  });

  it("moves a title wider than the plotting area outward, to the labels and then to the margin", () => {
    const at = (words: number, side: TitlePosition) => {
      const title = Array.from({ length: words }, () => "word").join(" ");
      const option = {
        title: { text: title },
        grid: { left: 200, right: 40, outerBoundsMode: "none" },
        xAxis: { type: "value" },
        yAxis: { type: "category", data: ["A category with a long name"] },
        series: [{ type: "bar", data: [1] }],
      };
      const { boxOf, plot, chart } = draw(option, side, { type: "bar" }, 470, "plot_area");
      const boxes = { title: boxOf("title"), labels: boxOf("yAxis"), plot: plot() };
      chart.dispose();
      return boxes;
    };
    const short = at(3, "left");
    expect(short.title.x).toBeCloseTo(short.plot.x, 0);
    const wide = at(6, "left");
    expect(wide.title.width).toBeGreaterThan(wide.plot.width);
    expect(wide.title.x).toBeCloseTo(wide.labels.x, 0);
    const widest = at(11, "left");
    expect(widest.title.x).toBeLessThan(widest.labels.x);
    expect(widest.title.x).toBeGreaterThanOrEqual(CAPTION_MARGIN - 0.5);
    expect(right(widest.title)).toBeLessThanOrEqual(470 - CAPTION_MARGIN + 0.5);
    for (const side of ["center", "right"] as const) {
      const { title } = at(11, side);
      expect(title.x).toBeGreaterThanOrEqual(CAPTION_MARGIN - 0.5);
      expect(right(title)).toBeLessThanOrEqual(470 - CAPTION_MARGIN + 0.5);
    }
  });

  it("ends a vertical legend above the plot at its right edge, and leaves one beside it", () => {
    const pastPlot = (own: object, grid: object) => {
      const built = scatter({ group: "g", title: "Title" });
      const legend = { ...(built.legend as object), left: undefined, right: 0, ...own };
      const option = { ...built, legend: { ...legend, orient: "vertical" } };
      const { boxOf, plot, chart } = draw(
        { ...option, grid: { ...(built.grid as object), ...grid } },
        "left",
        { type: "scatter" },
      );
      const past = right(boxOf("legend")) - right(plot());
      chart.dispose();
      return past;
    };
    expect(Math.abs(pastPlot({ top: 6 }, { top: 120, right: 60 }))).toBeLessThan(1);
    expect(pastPlot({ top: 150 }, { top: 40, right: 100 })).toBeGreaterThan(80);
  });

  it("moves a legend that the title meets below it, for a host that places the legend", () => {
    const at = (title: string, side: TitlePosition, top = 6) => {
      const built = scatter({ group: "g", title });
      const legend = { ...(built.legend as object), top, right: 0, left: undefined };
      const { boxOf, refit, chart } = draw({ ...built, legend }, side, { type: "scatter" });
      const boxes = { title: boxOf("title"), legend: boxOf("legend") };
      refit();
      expect(boxOf("legend")).toEqual(boxes.legend);
      chart.dispose();
      return boxes;
    };
    const apart = at("Title", "left");
    expect(apart.legend.y).toBeLessThan(apart.title.y + apart.title.height);
    const wide = "A title long enough to reach the legend at the other end of its line, and more";
    for (const [title, side] of [
      ["Title", "right"],
      [wide, "left"],
    ] as const) {
      const met = at(title, side);
      expect(met.legend.y).toBeGreaterThan(met.title.y + met.title.height);
      // A legend that already stands lower stays there.
      expect(at(title, side, 80).legend.y).toBeGreaterThan(80);
    }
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
