import { existsSync } from "node:fs";
import { createRequire } from "node:module";
import { describe, expect, it, vi } from "vitest";
import { confusionLayout } from "../src/charts/confusion/config.ts";
import { fitConfusion } from "../src/charts/confusion/fit.ts";
import { type HeatmapHints, heatmapHints } from "../src/charts/heatmap/config.ts";
import type { AspectHint } from "../src/charts/line/config.ts";
import { aspectHints, builders, fitAspectBox } from "../src/index.ts";
import { type FitContext, fit as fitChart } from "../src/layout/fit.ts";
import { type LayoutRect, paintedExtent } from "../src/layout/measure.ts";
import { HEADER_GAP } from "../src/shared/layout.ts";
import { registerRenderers } from "../src/shared/renderers.ts";
import { lightThemeTokens, type TitlePosition, themeOption } from "../src/theme/tokens.ts";

// The space of the title and of a legend above the plot, by what is drawn.

// biome-ignore lint/suspicious/noExplicitAny: the R package's ECharts bundle carries no types.
function loadECharts(): any {
  const path = new URL("../../r/inst/htmlwidgets/lib/echarts/echarts.min.js", import.meta.url)
    .pathname;
  return existsSync(path) ? createRequire(import.meta.url)(path) : null;
}
const echarts = loadECharts();
if (echarts) registerRenderers(echarts);

type Option = Record<string, unknown>;
const columns = { x: [1, 2, 3, 4], y: [3, 1, 4, 2], g: ["a", "b", "a", "b"] };
const scatter = (config = {}) =>
  builders.scatter({ columns }, { x: "x", y: "y", title: "Title", ...config }) as Option;
/** A bar chart of `n` series, each named by a word of ten letters. */
const bars = (n: number, config = {}) => {
  const x = Array.from({ length: n }, (_, i) => `category ${i + 1}`);
  return builders.bar({ columns: { x: x.map(() => "one"), y: x.map(() => 1), g: x } }, {
    x: "x",
    y: "y",
    group: "g",
    title: "Title",
    ...config,
  } as never) as Option;
};
const bottom = (box: LayoutRect) => box.y + box.height;
const MEMBERS = { position: "top", placement: "outside" };

function draw(
  option: Option,
  context: Partial<FitContext> = {},
  title: TitlePosition = "left",
  size = { width: 640, height: 420 },
) {
  const theme = themeOption(lightThemeTokens({ title_position: title }));
  const chart = echarts.init(null, theme, { renderer: "svg", ssr: true, ...size });
  chart.setOption({ ...option, animation: false });
  const refit = () => fitChart(echarts, chart, { option, ...context });
  const measure = () => {
    const boxOf = (type: string) => {
      const model = chart.getModel().getComponent(type);
      return (
        model && (paintedExtent(chart.getViewOfComponentModel(model).group) as LayoutRect | null)
      );
    };
    const plot = chart.getModel().getComponent("grid").coordinateSystem.getRect() as LayoutRect;
    const axis = boxOf("xAxis") as LayoutRect;
    return { title: boxOf("title"), legend: boxOf("legend"), plot, axis };
  };
  refit();
  const drawn = measure();
  refit();
  // A second fit leaves everything in its place.
  for (const [name, box] of Object.entries(measure())) {
    const before = drawn[name as keyof typeof drawn];
    if (box && before) {
      expect(Math.abs(box.y - before.y), name).toBeLessThan(1);
      expect(Math.abs(box.height - before.height), name).toBeLessThan(1);
    }
  }
  return { ...drawn, chart };
}
/** The space between the lowest text of the header and the plot. */
const space = ({ title, legend, plot }: ReturnType<typeof draw>) =>
  plot.y - Math.max(title ? bottom(title) : 0, legend ? bottom(legend) : 0);

describe.skipIf(!echarts)("fitHeader", () => {
  it("begins the plot below the title of a chart of every axis type", () => {
    const survival = builders.survival(
      { curves: [{ name: null, time: [0, 1, 2], survival: [1, 0.6, 0.3] }] },
      { type: "survival" } as never,
    ) as Option;
    for (const [option, type] of [
      [scatter(), "scatter"],
      [bars(1), "bar"],
      [{ ...survival, title: { text: "Title" } }, "survival"],
    ] as const) {
      const drawn = draw(option, { type, members: { position: "right", placement: "outside" } });
      expect(drawn.title?.y, type).toBeCloseTo(12, -1);
      expect(Math.abs(space({ ...drawn, legend: null }) - HEADER_GAP), type).toBeLessThan(1);
    }
  });

  it("sets a legend on the title's line where it has room, and below it where not", () => {
    const beside = draw(scatter({ group: "g" }), { type: "scatter", members: MEMBERS });
    const middle = (box: LayoutRect | null) => (box ? box.y + box.height / 2 : Number.NaN);
    expect(Math.abs(middle(beside.legend) - middle(beside.title))).toBeLessThan(2);
    expect(Math.abs(space(beside) - HEADER_GAP)).toBeLessThan(1);
    const met = draw(scatter({ group: "g" }), { type: "scatter", members: MEMBERS }, "center");
    expect(met.legend?.y).toBeGreaterThan(bottom(met.title as LayoutRect));
    expect(Math.abs(space(met) - HEADER_GAP)).toBeLessThan(1);
  });

  it("wraps the entries of a legend, and turns pages above a third of the height", () => {
    // A host that places its legend itself, and one that passes legend members.
    for (const members of [null, { position: "top-right", placement: "outside" }]) {
      const host = (n: number, title: string | null, header = {}) => {
        const option = bars(n, { title });
        const place = members ? {} : { top: 4, right: 0, left: undefined };
        const legend = { ...(option.legend as object), type: "scroll", ...place };
        return draw({ ...option, legend }, { type: "bar", hints: { header }, members });
      };
      for (const title of ["Title", null]) {
        const drawn = host(16, title);
        expect(drawn.legend?.height).toBeGreaterThan(40);
        expect(drawn.legend?.width).toBeLessThanOrEqual(drawn.plot.width + 1);
        expect(Math.abs(space(drawn) - HEADER_GAP)).toBeLessThan(1);
        // The rows stand beside the title or below it.
        const { title: text, legend } = drawn;
        const isBeside = !text || (legend?.x ?? 0) > text.x + text.width;
        expect(isBeside || (legend?.y ?? 0) > bottom(text as LayoutRect)).toBe(true);
        expect(legend?.y).toBeGreaterThan(5);
      }
      const paged = host(120, "Title");
      expect(paged.legend?.height).toBeLessThan(40);
      expect(Math.abs(space(paged) - HEADER_GAP)).toBeLessThan(1);
      // What the user of the host sets: the gap, the margin that it adds, and the legend's offset.
      expect(Math.abs(space(host(2, "Title", { gap: 30 })) - 30)).toBeLessThan(1);
      const [set, moved] = [host(2, "Title"), host(2, "Title", { top: 20 })];
      expect(moved.plot.y - set.plot.y).toBeCloseTo(20, 0);
      expect(Math.abs(space(moved) - HEADER_GAP)).toBeLessThan(1);
      if (members) {
        const lower = host(2, "Title", { offset: 10 });
        expect((lower.legend?.y ?? 0) - (set.legend?.y ?? 0)).toBeCloseTo(10, 0);
        expect(Math.abs(space(lower) - HEADER_GAP)).toBeLessThan(1);
      }
    }
    // A plain legend shows every entry.
    const plain = draw(bars(60), { type: "bar", members: MEMBERS });
    expect(plain.legend?.height).toBeGreaterThan(140);
  });

  it("keeps a margin of the config, and moves the header down to it", () => {
    const drawn = draw(scatter({ margin_top: 120 }), { type: "scatter", members: MEMBERS });
    expect(drawn.plot.y).toBeGreaterThanOrEqual(119);
    expect(Math.abs(space(drawn) - HEADER_GAP)).toBeLessThan(1);
    const short = draw(scatter({ margin_top: 10 }), { type: "scatter", members: MEMBERS });
    expect(short.plot.y).toBeLessThan(20);
  });

  it("leaves a legend inside the plot, or at its side, out of the header", () => {
    for (const members of [
      { position: "top-right", placement: "inside" },
      { position: "right", placement: "outside" },
    ]) {
      const drawn = draw(scatter({ group: "g" }), { type: "scatter", members });
      expect(Math.abs(space({ ...drawn, legend: null }) - HEADER_GAP)).toBeLessThan(1);
      expect(drawn.legend?.y).toBeGreaterThan(drawn.plot.y);
    }
  });

  it("keeps the keys of a scatter chart beside the plot at a corner, below its header", () => {
    for (const position of ["top-right", "top-left", "bottom-right", "bottom-left"]) {
      const members = { position, placement: "outside" };
      for (const config of [{ color: "y" }, { size: "y" }, { size: "y", group: "g" }]) {
        const { title, legend, plot, chart } = draw(scatter({ ...config, xlab: "" }), {
          type: "scatter",
          members,
        });
        const context = `${position} ${JSON.stringify(config)}`;
        const isAbove = position.startsWith("top") && legend !== undefined;
        const header = isAbove ? legend : null;
        expect(
          Math.abs(space({ title, legend: header, plot } as never) - HEADER_GAP),
          context,
        ).toBeLessThan(1);
        expect(plot.height, context).toBeGreaterThan(280);
        // A legend at a corner leaves the right side to the keys.
        const isRight = position.endsWith("right") || "group" in config;
        expect(plot.x + plot.width < 580, context).toBe(isRight);
        chart.dispose();
      }
    }
  });

  it.each([46, 52, 60])(
    "sets a legend below a title of %i letters that the aspect box moves to it",
    (letters) => {
      // In a wide chart, the square plot ends far from the right edge of the surface.
      const text = "Observed and predicted values of ".repeat(2).slice(0, letters);
      const config = { title: text, group: "g", equal_axes: true, square: true };
      const option = scatter(config);
      const aspect = aspectHints.scatter(option, config) as AspectHint;
      const members = { position: "top-right", placement: "outside" };
      const context = { type: "scatter", hints: { aspect }, members };
      const drawn = draw(option, context, "left", { width: 662, height: 463 });
      const [title, legend] = [drawn.title as LayoutRect, drawn.legend as LayoutRect];
      expect(title.x + title.width).toBeGreaterThan(legend.x);
      expect(legend.y).toBeGreaterThan(bottom(title));
      expect(Math.abs(space(drawn) - HEADER_GAP)).toBeLessThan(1);
    },
  );

  it("stands above the names of the panels of confusion matrices", () => {
    const counts = [
      [27, 4],
      [0, 29],
    ];
    const size = { width: 760, height: 900 };
    const place = (names: string[], title: string | null) => {
      const panels = names.map((name) => ({ name, counts }));
      const config = { title, panel: "set" };
      const option = builders.confusion({ classes: ["a", "b"], panels }, config as never) as Option;
      const payload = { option, confusion: confusionLayout(config as never) };
      fitConfusion(echarts, payload, undefined, size.width, size.height);
      const { chart } = draw(option, { type: "confusion", members: {} }, "left", size);
      const boxes = (option.title as unknown[]).map((_, i) => {
        const model = chart.getModel().getComponent("title", i);
        return paintedExtent(chart.getViewOfComponentModel(model).group) as LayoutRect;
      });
      chart.dispose();
      return boxes;
    };
    const [title, first, second] = place(["Training", "Test"], "Classifications") as LayoutRect[];
    expect(second?.y).toBe(first?.y);
    expect((first?.y ?? 0) - bottom(title as LayoutRect)).toBeCloseTo(HEADER_GAP, 0);
    // Without a title of the chart, the names keep one line.
    const names = place(["Training", "Test"], null);
    expect(names.map((box) => box.y)).toEqual([first?.y, second?.y].map(() => names[0]?.y));
  });

  it("stands above square cells centered in a high chart", () => {
    const data = {
      values: [
        [1, 2, 3, 4, 5, 6],
        [6, 5, 4, 3, 2, 1],
      ],
    };
    const config = { title: "Title", square_cells: true };
    const option = builders.heatmap(data as never, config as never) as Option;
    const heatmap = heatmapHints(data as never, config as never) as HeatmapHints;
    const drawn = draw(option, { type: "heatmap", hints: { heatmap }, members: {} });
    expect(drawn.plot.y).toBeGreaterThan(80);
    expect(Math.abs(space(drawn) - HEADER_GAP)).toBeLessThan(1);
  });

  it.each(["roc", "scatter"])(
    "stands above the centered square plot of a high %s chart",
    (type) => {
      const curve = { group: 0, x: [0, 0.2, 1], y: [0, 0.8, 1], summary: 0.9 };
      const curves = { groups: [{ split: "Sample", class: "yes", mean: 0.9 }], curves: [curve] };
      const config = { title: "Title", square: true };
      // A host can size the box in the option before the fit, or leave it to the fit.
      const place = (isSized: boolean) => {
        const option =
          type === "roc" ? (builders.roc(curves as never, config) as Option) : scatter(config);
        const aspect = aspectHints[type as "roc"](option, config) as AspectHint;
        if (isSized) fitAspectBox(option, aspect, 300, 600);
        const context = { type, hints: { aspect }, members: MEMBERS };
        return draw(option, context, "left", { width: 300, height: 600 });
      };
      const { title, legend, plot } = place(true);
      const unsized = place(false);
      expect([title, legend, plot]).toEqual([unsized.title, unsized.legend, unsized.plot]);
      expect(Math.abs(plot.y + plot.height / 2 - 300)).toBeLessThan(40);
      expect(Math.abs(space(unsized) - HEADER_GAP)).toBeLessThan(1);
    },
  );

  it("stands above what a chart without a plotting area draws", () => {
    const columns = { k: ["a", "b", "c"], v: [3, 4, 5] };
    const pie = { labels: "k", values: "v", title: "Shares" };
    const option = builders.pie({ columns }, pie as never) as Option;
    const theme = themeOption(lightThemeTokens());
    const size = { renderer: "svg", ssr: true, width: 700, height: 460 };
    const chart = echarts.init(null, theme, size);
    chart.setOption({ ...option, animation: false });
    const place = () => {
      fitChart(echarts, chart, { type: "pie", option, members: MEMBERS });
      const model = chart.getModel();
      const boxOf = (type: string) =>
        paintedExtent(chart.getViewOfComponentModel(model.getComponent(type)).group) as LayoutRect;
      const { cy, r } = model.getSeriesByIndex(0).getData().getItemLayout(0);
      return { title: boxOf("title"), legend: boxOf("legend"), top: cy - r };
    };
    const { title, legend, top } = place();
    expect(Math.abs(top - Math.max(bottom(title), bottom(legend)) - HEADER_GAP)).toBeLessThan(1);
    // The title stands at the left of the labels, beside the legend.
    expect(title.x + title.width).toBeLessThan(legend.x);
    expect(place()).toEqual({ title, legend, top });
    chart.dispose();
  });

  it.each(["radar", "pie"])("moves the title of the legend of a %s with the legend", (type) => {
    const option = (
      type === "pie"
        ? builders.pie({ columns: { k: ["a", "b"], v: [3, 4] } }, {
            labels: "k",
            values: "v",
          } as never)
        : builders.radar({ columns: { ...columns, z: columns.y } }, {
            indicators: ["x", "y", "z"],
            group: "g",
            aggregate: "mean",
          } as never)
    ) as Option;
    const size = { renderer: "svg", ssr: true, width: 420, height: 900 };
    const chart = echarts.init(null, themeOption(lightThemeTokens()), size);
    chart.setOption({ ...option, animation: false });
    const members = { position: "top-right", placement: "outside", title: "Group" };
    const middles = () => {
      fitChart(echarts, chart, { type, option, members });
      const viewOf = (name: string) =>
        chart.getViewOfComponentModel(chart.getModel().getComponent(name));
      const boxes = [viewOf("legend").group, viewOf("graphic")._elMap.get("rtemis-legend-title")];
      return boxes.map((el) => {
        const box = paintedExtent(el) as LayoutRect;
        return box.y + box.height / 2;
      });
    };
    const [legend, title] = middles() as [number, number];
    expect(legend).toBeGreaterThan(60);
    expect(Math.abs(title - legend)).toBeLessThan(2);
    expect(middles()).toEqual([legend, title]);
    chart.dispose();
  });

  it("sets a legend below the title of a radar that meets the title of the legend", () => {
    const config = { indicators: ["x", "y", "z"], group: "g", aggregate: "mean", title: "Short" };
    const data = { columns: { ...columns, z: columns.y } };
    const option = builders.radar(data, config as never) as Option;
    const members = { position: "top", placement: "outside", title: "Species" };
    for (const [width, height] of [
      [463, 463],
      [350, 700],
      [1000, 420],
    ]) {
      const size = { renderer: "svg", ssr: true, width, height };
      const chart = echarts.init(null, themeOption(lightThemeTokens()), size);
      chart.setOption({ ...option, animation: false });
      const place = () => {
        fitChart(echarts, chart, { type: "radar", option, members });
        const viewOf = (name: string) =>
          chart.getViewOfComponentModel(chart.getModel().getComponent(name));
        const heading = viewOf("graphic")._elMap.get("rtemis-legend-title");
        return [viewOf("title").group, heading].map((el) => paintedExtent(el) as LayoutRect);
      };
      const [title, heading] = place() as [LayoutRect, LayoutRect];
      const isBeside = title.x + title.width < heading.x || heading.x + heading.width < title.x;
      expect(isBeside || bottom(title) < heading.y, `${width} px`).toBe(true);
      expect(place()).toEqual([title, heading]);
      chart.dispose();
    }
  });

  it.each([
    ["a legend", { group: "g" }, 3],
    ["a color scale", { color: "y" }, 4],
  ])(
    "updates a resized chart with %s as often as its place is measured, set, and drawn",
    (_, config, times) => {
      // Each update visits every item of every series.
      const option = scatter(config);
      const size = { renderer: "svg", ssr: true, width: 900, height: 640 };
      const context = { type: "scatter", option, members: MEMBERS };
      const start = () => {
        const chart = echarts.init(null, themeOption(lightThemeTokens()), size);
        chart.setOption({ ...option, animation: false });
        return chart;
      };
      const place = (chart: ReturnType<typeof start>) => {
        const model = chart.getModel();
        const title = model.getComponent("title");
        const { x, y, width, height } = model.getComponent("grid").coordinateSystem.getRect();
        return [title.get("top"), x, y, width, height].map((v) => Math.round(v));
      };
      const chart = start();
      fitChart(echarts, chart, context);
      chart.resize({ width: 780, height: 600 });
      const update = vi.spyOn(chart, "setOption");
      fitChart(echarts, chart, context);
      expect(update).toHaveBeenCalledTimes(times);
      // The chart stands as one first drawn at that size.
      const fresh = start();
      fresh.resize({ width: 780, height: 600 });
      fitChart(echarts, fresh, context);
      expect(place(chart)).toEqual(place(fresh));
      for (const drawn of [chart, fresh]) drawn.dispose();
    },
  );

  it("creates no title in a chart without one", () => {
    const columns = { k: ["a", "b"], v: [3, 4] };
    const option = builders.pie({ columns }, { labels: "k", values: "v" } as never) as Option;
    const size = { renderer: "svg", ssr: true, width: 700, height: 460 };
    const chart = echarts.init(null, themeOption(lightThemeTokens()), size);
    chart.setOption({ ...option, animation: false });
    fitChart(echarts, chart, { type: "pie", option, members: MEMBERS });
    expect(chart.getModel().getComponent("title")).toBeUndefined();
    chart.dispose();
  });

  it("sets a legend below the names of the axes", () => {
    const under = ({ axis, legend }: ReturnType<typeof draw>) =>
      (legend as LayoutRect).y - bottom(axis);
    const option = bars(2, { xlab: "Name" });
    const members = { position: "bottom", placement: "outside" };
    expect(Math.abs(under(draw(option, { type: "bar", members })) - HEADER_GAP)).toBeLessThan(1);
    const legend = { ...(option.legend as object), bottom: 4, right: 0, left: undefined };
    const host = { type: "bar", hints: { header: { bottom: 0 } } };
    expect(Math.abs(under(draw({ ...option, legend }, host)) - HEADER_GAP)).toBeLessThan(1);
  });
});
