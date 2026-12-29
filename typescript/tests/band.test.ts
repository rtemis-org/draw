import { existsSync } from "node:fs";
import { createRequire } from "node:module";
import { describe, expect, it } from "vitest";
import { buildScatterOption } from "../src/charts/scatter/config.ts";

// biome-ignore lint/suspicious/noExplicitAny: the R package's ECharts bundle carries no types.
function loadECharts(): any {
  const path = new URL("../../r/inst/htmlwidgets/lib/echarts/echarts.min.js", import.meta.url)
    .pathname;
  return existsSync(path) ? createRequire(import.meta.url)(path) : null;
}
const echarts = loadECharts();

/** Closer than a pixel on the chart, where ECharts leaves a point out of an area. */
const x = Array.from({ length: 1000 }, (_, i) => i / 100);
const HALF_WIDTH = 2;

/** What is filled of the intervals of `lines`, by a point in data units. */
function filled(
  lines: readonly { group?: string; at: (x: number) => number; from?: number }[],
  config: object,
  isMissing: (i: number) => boolean = () => false,
) {
  const fits = lines.map(({ group, at, from = 0 }) => {
    const known = x.filter((v) => v >= from);
    const bound = (by: number) =>
      known.map((v, i) => (isMissing(i) ? null : at(v) + by)) as number[];
    return {
      group: group ?? null,
      x: known,
      fitted: known.map(at),
      lower: bound(-HALF_WIDTH),
      upper: bound(HALF_WIDTH),
    };
  });
  const columns = { x: [0, 10], y: [0, 0], g: ["a", "b"] };
  const option = buildScatterOption(
    { columns, fits },
    { x: "x", y: "y", fit: "glm", pad: 0, ...config },
  );
  const chart = echarts.init(null, null, { renderer: "svg", ssr: true, width: 700, height: 400 });
  chart.setOption({ ...option, animation: false });
  const axes = chart.getModel().getComponent("grid").coordinateSystem.getCartesian(0, 0);
  const areas = chart
    .getZr()
    .storage.getDisplayList(true)
    // biome-ignore lint/suspicious/noExplicitAny: ECharts and zrender are untyped here.
    .filter((element: any) => element.type === "ec-polygon");
  return {
    areas: areas.length as number,
    /** Whether an area covers a point, `px` pixels right of its position. */
    has: (at: number, y: number, px = 0): boolean => {
      const [left, top] = axes.dataToPoint([at, y]);
      // biome-ignore lint/suspicious/noExplicitAny: ECharts and zrender are untyped here.
      return areas.some((area: any) => area.contain(left + px, top));
    },
  };
}

describe.skipIf(!echarts)("the interval of a fit", () => {
  const steps = Array.from({ length: 24 }, (_, i) => i / 8);

  it("fills nothing between its lower bound and the axis", () => {
    for (const [base, ylim] of [
      [200, [180, 220]],
      [10, [0, 30]],
      [-5, [-20, 20]],
      [-200, [-220, -180]],
    ] as const) {
      const { has } = filled([{ at: (v) => base + v }], { ylim });
      const below = [ylim[0] + 1, base - 2 * HALF_WIDTH];
      expect(below.some((y) => steps.some((px) => has(0, y, px)))).toBe(false);
      expect(has(5, base + 5)).toBe(true);
    }
  });

  it("holds for each of several groups", () => {
    const lines = [
      { group: "a", at: (v: number) => 200 + v },
      { group: "b", at: (v: number) => 220 - v, from: 4 },
    ];
    const { areas, has } = filled(lines, { group: "g", ylim: [180, 240] });
    expect(areas).toBe(2);
    expect(steps.some((px) => has(0, 190, px) || has(4, 210, px))).toBe(false);
    expect(has(2, 202) && has(6, 214)).toBe(true);
  });

  it("begins at its first bound, and is open where one is missing", () => {
    const isMissing = (i: number) => i < 100 || (i >= 500 && i < 600);
    const { areas, has } = filled([{ at: (v) => 200 + v }], { ylim: [180, 220] }, isMissing);
    expect(areas).toBe(2);
    expect(steps.some((px) => has(1, 190, px) || has(6, 190, px))).toBe(false);
    expect([0.5, 3, 5.5, 8].map((at) => has(at, 200 + at))).toEqual([false, true, false, true]);
  });
});
