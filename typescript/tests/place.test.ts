import { existsSync } from "node:fs";
import { createRequire } from "node:module";
import { describe, expect, it } from "vitest";
import { heatmapHints } from "../src/charts/heatmap/config.ts";
import { anchorOf, builders, type Place, placeOf } from "../src/index.ts";
import { type FitContext, fit as fitChart } from "../src/layout/fit.ts";
import { COLOR_KEY_TITLE_ID, SIZE_KEY_ID } from "../src/layout/keys.ts";
import { LEGEND_TITLE_ID } from "../src/layout/legend.ts";
import type { LayoutRect } from "../src/layout/measure.ts";
import { componentBox, graphicBox, unionOf } from "../src/layout/place.ts";
import { registerRenderers } from "../src/shared/renderers.ts";
import { lightThemeTokens, themeOption } from "../src/theme/tokens.ts";

// biome-ignore lint/suspicious/noExplicitAny: the R package's ECharts bundle carries no types.
function loadECharts(): any {
  const path = new URL("../../r/inst/htmlwidgets/lib/echarts/echarts.min.js", import.meta.url)
    .pathname;
  return existsSync(path) ? createRequire(import.meta.url)(path) : null;
}
const echarts = loadECharts();
if (echarts) registerRenderers(echarts);

type Option = Record<string, unknown>;
const SIZE = { width: 640, height: 420 };
const PLACES: readonly Place[] = [
  [0, 0],
  [1, 0],
  [0.5, 0.5],
  [0.3, 0.8],
  [1, 1],
];

const columns = {
  x: [1, 2, 3, 4],
  y: [3, 1, 4, 2],
  z: [1, 3, 2, 5],
  g: ["first", "second", "third", "first"],
};
const build = (type: "scatter" | "bar" | "pie" | "line" | "calibration", config: object) =>
  builders[type]({ columns } as never, config as never) as Option;

/** Draws `option` and fits it twice, the second time on a surface of another size where one is given. */
function draw(
  option: Option,
  context: Partial<FitContext>,
  at: { readonly title?: Place; readonly legend?: Place } = {},
) {
  const tokens = lightThemeTokens({
    title_coordinates: at.title ?? null,
    legend_coordinates: at.legend ?? null,
  });
  const chart = echarts.init(null, themeOption(tokens), { renderer: "svg", ssr: true, ...SIZE });
  chart.setOption({ ...option, animation: false });
  const box = (type: string) => componentBox(chart, chart.getModel().getComponent(type));
  const measure = () => {
    fitChart(echarts, chart, { option, ...context });
    const block = unionOf([
      box("legend"),
      box("visualMap"),
      ...[LEGEND_TITLE_ID, COLOR_KEY_TITLE_ID, SIZE_KEY_ID].map((id) => graphicBox(chart, id)),
    ]);
    const grid = chart.getModel().getComponent("grid");
    return {
      block: block as LayoutRect,
      legend: box("legend") as LayoutRect,
      scale: box("visualMap") as LayoutRect,
      title: box("title") as LayoutRect,
      plot: grid?.coordinateSystem.getRect() as LayoutRect,
    };
  };
  const first = measure();
  const again = measure();
  chart.resize({ width: 500, height: 360 });
  const resized = measure();
  chart.dispose();
  return { first, again, resized };
}

/** The box stands where its measured size puts it on the surface. */
function expectAt(box: LayoutRect, place: Place, surface = SIZE) {
  const at = placeOf(place, box, surface);
  expect(Math.abs(box.x - at.x), `x at ${place}`).toBeLessThan(0.5);
  expect(Math.abs(box.y - at.y), `y at ${place}`).toBeLessThan(0.5);
}

describe("placeOf", () => {
  it("shares out the room that the element leaves", () => {
    const element = { width: 100, height: 20 };
    const surface = { width: 500, height: 220 };
    expect(placeOf([0, 0], element, surface)).toEqual({ x: 0, y: 200 });
    expect(placeOf([1, 1], element, surface)).toEqual({ x: 400, y: 0 });
    expect(placeOf([0.5, 0.25], element, surface)).toEqual({ x: 200, y: 150 });
  });

  it("starts an element larger than the surface at its edge", () => {
    const at = placeOf([1, 0], { width: 600, height: 20 }, { width: 500, height: 220 });
    expect(at).toEqual({ x: 0, y: 200 });
  });
});

describe("anchorOf", () => {
  const surface = { width: 500, height: 220 };
  const left = (x: number, estimated: number, width: number) => {
    const at = anchorOf([x, 0], { width: estimated, height: 20 }, surface);
    return at.x - { start: 0, middle: 0.5, end: 1 }[at.anchor] * width;
  };

  it("stands where `placeOf()` puts the text", () => {
    for (const x of [0, 0.2, 0.25, 0.5, 0.75, 0.9, 1])
      expect(left(x, 100, 100)).toBeCloseTo(400 * x);
  });

  it("holds an edge and the middle whatever the width of the text", () => {
    expect(left(0, 80, 100)).toBe(0);
    expect(left(0.5, 80, 100)).toBe(200);
    expect(left(1, 80, 100)).toBe(400);
  });
});

describe.skipIf(!echarts)("a legend at a free place", () => {
  const check = (option: Option, context: Partial<FitContext>) => {
    const bare = draw(option, { ...context, members: { ...context.members, position: null } });
    for (const place of PLACES) {
      const members = { ...context.members, position: "right", placement: "outside" };
      const { first, again, resized } = draw(option, { ...context, members }, { legend: place });
      expectAt(first.block, place);
      expectAt(again.block, place);
      expectAt(resized.block, place, { width: 500, height: 360 });
      expect(again.plot).toEqual(first.plot);
      // The plot has the room of a chart whose legend takes none.
      if (bare.first.plot) expect(first.plot.width).toBeGreaterThanOrEqual(bare.first.plot.width);
    }
  };

  it("holds with and without a title, in rows and in a column", () => {
    const option = build("scatter", { x: "x", y: "y", group: "g" });
    for (const title of [null, "Group"]) {
      for (const orientation of [null, "horizontal"] as const) {
        check(option, { type: "scatter", members: { title, orientation } });
      }
    }
  });

  it("holds in a chart without a plotting area", () => {
    const option = build("pie", { labels: "g", values: "y" });
    check(option, { type: "pie", members: { title: "Slices" } });
  });

  it("holds for a color scale, which leaves its margin to the cells", () => {
    const matrix = {
      values: [
        [1, 0.2, -0.4],
        [0.2, 1, 0.1],
      ],
    };
    const option = builders.heatmap(matrix, {} as never) as Option;
    const hints = { heatmap: heatmapHints(matrix, {}) };
    for (const title of [null, "Correlation"]) {
      check(option, { type: "heatmap", hints, members: { title, target: "visualMap" } });
    }
    const members = { target: "visualMap", position: "right", placement: "outside" };
    const beside = draw(option, { type: "heatmap", hints, members });
    const free = draw(option, { type: "heatmap", hints, members }, { legend: [1, 0] });
    expect(free.first.plot.width).toBeGreaterThan(beside.first.plot.width);
    // A host without members places the scale by the theme as well.
    const bare = draw(option, { type: "heatmap", hints }, { legend: [1, 0] });
    expectAt(bare.again.scale, [1, 0]);
  });

  it("holds for the keys of a scatter chart", () => {
    for (const config of [{ color: "z" }, { size: "z" }, { color: "z", size: "y" }]) {
      const option = build("scatter", { x: "x", y: "y", ...config });
      for (const orientation of [null, "horizontal"] as const) {
        check(option, { type: "scatter", members: { orientation } });
      }
    }
  });

  it("is the place of the legend where a chart has keys as well, which stay beside the plot", () => {
    const option = build("scatter", { x: "x", y: "y", group: "g", size: "z" });
    const theme = themeOption(lightThemeTokens({ legend_coordinates: [0, 1] }));
    const chart = echarts.init(null, theme, { renderer: "svg", ssr: true, ...SIZE });
    chart.setOption({ ...option, animation: false });
    fitChart(echarts, chart, { option, type: "scatter", members: {} });
    const legend = componentBox(chart, chart.getModel().getComponent("legend")) as LayoutRect;
    const plot = chart.getModel().getComponent("grid").coordinateSystem.getRect();
    expectAt(legend, [0, 1]);
    expect((graphicBox(chart, SIZE_KEY_ID) as LayoutRect).x).toBeGreaterThan(plot.x + plot.width);
    chart.dispose();
  });
});

describe.skipIf(!echarts)("a title at a free place", () => {
  const members = { position: "right", placement: "outside" };

  it("aligns its lines by the position of the title", () => {
    const option = build("line", { x: "x", y: "y", title: "A first line\nand" });
    for (const [title_position, align] of [
      ["left", "left"],
      ["center", "center"],
      ["right", "right"],
    ] as const) {
      const tokens = lightThemeTokens({ title_position, title_coordinates: [0.5, 0.5] });
      const chart = echarts.init(null, themeOption(tokens), {
        renderer: "svg",
        ssr: true,
        ...SIZE,
      });
      chart.setOption({ ...option, animation: false });
      fitChart(echarts, chart, { option, type: "line", members });
      const model = chart.getModel().getComponent("title");
      expect(model.get("textAlign")).toBe(align);
      expectAt(componentBox(chart, model) as LayoutRect, [0.5, 0.5]);
      chart.dispose();
    }
  });

  it("stands there, and the plot takes its room", () => {
    const config = { x: "x", y: "y", group: "g" };
    const option = build("scatter", { ...config, title: "A title" });
    const untitled = draw(build("scatter", config), { type: "scatter", members });
    for (const place of PLACES) {
      const { first, again, resized } = draw(
        option,
        { type: "scatter", members },
        { title: place },
      );
      expectAt(first.title, place);
      expectAt(again.title, place);
      expectAt(resized.title, place, { width: 500, height: 360 });
      expect(first.plot.y).toBeCloseTo(untitled.first.plot.y, 0);
      expect(again.plot).toEqual(first.plot);
    }
  });

  it("leaves a legend at the top the line of the title", () => {
    const top = { position: "top-left", placement: "outside" };
    const config = { x: "x", y: "y", group: "g" };
    const place: Place = [1, 1];
    const titled = build("scatter", { ...config, title: "A title" });
    const { first } = draw(titled, { type: "scatter", members: top }, { title: place });
    const untitled = draw(build("scatter", config), { type: "scatter", members: top });
    expect(first.legend.y).toBeCloseTo(untitled.first.legend.y, 0);
  });

  it("stays there where the legend of a pie moves down to it", () => {
    const pie = build("pie", { labels: "g", values: "y", title: "A title" });
    const top = { position: "top", placement: "outside" };
    for (const place of PLACES) {
      const { first, again } = draw(pie, { type: "pie", members: top }, { title: place });
      expectAt(first.title, place);
      expectAt(again.title, place);
    }
  });

  it("holds in a chart without a plotting area, and for a host without members", () => {
    const pie = build("pie", { labels: "g", values: "y", title: "A title" });
    for (const place of PLACES) {
      const { first, again } = draw(pie, { type: "pie", members }, { title: place });
      expectAt(first.title, place);
      expectAt(again.title, place);
      const bare = draw(
        build("line", { x: "x", y: "y", title: "A title" }),
        { type: "line" },
        { title: place },
      );
      expectAt(bare.again.title, place);
    }
  });
});
