import { existsSync } from "node:fs";
import { createRequire } from "node:module";
import { describe, expect, it } from "vitest";
import { buildPrOption } from "../src/charts/curves/config.ts";
import { buildSurvivalOption } from "../src/charts/survival/config.ts";
import { fit as fitChart, fitState } from "../src/layout/fit.ts";
import { drawStepPath } from "../src/layout/steps.ts";
import { registerRenderers } from "../src/shared/renderers.ts";

type Point = [number, number];
/** The drawn runs of points; a closed run ends at its first point. */
function recorder() {
  const runs: Point[][] = [];
  return {
    runs,
    moveTo: (x: number, y: number) => runs.push([[x, y]]),
    lineTo: (x: number, y: number) => runs.at(-1)?.push([x, y]),
    closePath: () => runs.at(-1)?.push(runs.at(-1)?.[0] as Point),
  };
}
const slanted = (runs: readonly Point[][]) =>
  runs.flatMap((run) =>
    run.slice(1).filter(([x, y], i) => {
      const [px, py] = run[i] as Point;
      return Math.abs(x - px) > 1e-3 && Math.abs(y - py) > 1e-3;
    }),
  );

describe("drawStepPath", () => {
  it("draws every vertex further than a quarter of a pixel from the last", () => {
    const sink = recorder();
    drawStepPath(sink, { points: [0, 0, 1, 0, 1, 0.5, 9, 0.5, 9, 4] });
    expect(sink.runs).toEqual([
      [
        [0, 0],
        [1, 0],
        [1, 0.5],
        [9, 0.5],
        [9, 4],
      ],
    ]);
  });

  it("puts a corner where it leaves a vertex out", () => {
    // Steps of 0.1 pixels down, then of 0.1 pixels across.
    const down = recorder();
    drawStepPath(down, { points: [0, 0, 5, 0, 5, 0.1, 9, 0.1, 9, 4] });
    const across = recorder();
    drawStepPath(across, { points: [0, 0, 0, 5, 0.1, 5, 0.1, 9, 4, 9] });
    expect(slanted(down.runs)).toEqual([]);
    expect(slanted(across.runs)).toEqual([]);
    expect(down.runs[0]?.at(-1)).toEqual([9, 4]);
    expect(across.runs[0]?.at(-1)).toEqual([4, 9]);
  });

  it("ends a line at its last vertex, however near", () => {
    const sink = recorder();
    drawStepPath(sink, { points: [0, 0, 5, 0, 5, 0.1] });
    expect(sink.runs[0]?.at(-1)).toEqual([5, 0.1]);
  });

  it("leaves a gap at an unknown value, in the line and in the area", () => {
    const points = [0, 1, 2, 1, 2, Number.NaN, 4, 3, 6, 3];
    const line = recorder();
    drawStepPath(line, { points });
    expect(line.runs).toHaveLength(2);
    const area = recorder();
    drawStepPath(area, { points, stackedOnPoints: [0, 9, 2, 9, 2, 9, 4, 9, 6, 9] });
    expect(area.runs).toEqual([
      [
        [0, 1],
        [2, 1],
        [2, 9],
        [0, 9],
        [0, 1],
      ],
      [
        [4, 3],
        [6, 3],
        [6, 9],
        [4, 9],
        [4, 3],
      ],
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

/** A cohort followed for 161 weeks, with events a week apart and bounds that nearly repeat. */
const cohort = {
  name: "A",
  time: [0, 5, 8, 9, 12, 13, 18, 23, 27, 30, 31, 33, 34, 43, 45, 48, 161],
  survival: [
    1, 0.913, 0.826, 0.783, 0.739, 0.696, 0.646, 0.547, 0.497, 0.442, 0.387, 0.331, 0.276, 0.221,
    0.166, 0.083, 0.083,
  ],
  lower: [
    1, 0.805, 0.685, 0.631, 0.58, 0.531, 0.476, 0.373, 0.323, 0.27, 0.22, 0.173, 0.13, 0.092, 0.057,
    0.015, 0.015,
  ],
  upper: [
    1, 1, 0.996, 0.971, 0.942, 0.912, 0.876, 0.802, 0.763, 0.722, 0.679, 0.633, 0.585, 0.533, 0.462,
    0.4625, 0.4625,
  ],
};

describe.skipIf(!echarts)("a drawn step line", () => {
  const draw = (type: string, option: Record<string, unknown>, width: number) => {
    const chart = echarts.init(null, null, { renderer: "svg", ssr: true, width, height: 420 });
    chart.setOption({ ...option, animation: false });
    const refit = () => fitChart(echarts, chart, { type, option });
    return { chart, refit };
  };
  /** The paths of the step series as a canvas draws them, one device pixel for each pixel. */
  // biome-ignore lint/suspicious/noExplicitAny: ECharts' model API has no published types.
  const paths = (chart: any): Point[][] => {
    const runs: Point[][] = [];
    // biome-ignore lint/suspicious/noExplicitAny: as above.
    chart.getModel().eachSeriesByType("line", (model: any) => {
      if (!model.get("step")) return;
      // biome-ignore lint/suspicious/noExplicitAny: as above.
      chart.getViewOfSeriesModel(model).group.traverse((el: any) => {
        if (!String(el.type).startsWith("ec-poly")) return;
        const sink = recorder();
        el.createPathProxy();
        el.path.setScale(1, 1, el.segmentIgnoreThreshold);
        el.path.setContext({ ...sink, beginPath: () => {} });
        el.path.beginPath();
        el.buildPath(el.path, el.shape);
        el.path.toStatic();
        runs.push(...sink.runs);
      });
    });
    return runs;
  };

  it("has no slanted segment at any width, in a survival curve and its band", () => {
    const option = buildSurvivalOption({ curves: [cohort] }, {});
    for (const width of [180, 300, 450, 1000]) {
      const { chart, refit } = draw("survival", option, width);
      if (width === 300) expect(slanted(paths(chart)).length).toBeGreaterThan(0);
      refit();
      expect(paths(chart)).toHaveLength(6);
      expect(slanted(paths(chart))).toEqual([]);
      chart.dispose();
    }
  });

  it("has none in a precision-recall curve", () => {
    const n = 2000;
    const x = Array.from({ length: n }, (_, i) => i / (n - 1));
    const option = buildPrOption(
      {
        groups: [{ class: "yes", split: "Test", mean: 0.8, sd: 0 }],
        curves: [
          { group: 0, x, y: x.map((v, i) => 1 - 0.4 * v - (i % 7) / 100), summary: 0.8, fold: "1" },
        ],
      } as never,
      {},
    );
    const { chart, refit } = draw("pr", option, 300);
    expect(slanted(paths(chart)).length).toBeGreaterThan(0);
    refit();
    expect(slanted(paths(chart))).toEqual([]);
    chart.dispose();
  });

  it("is fitted again after its legend entry hides and shows it", () => {
    const option = buildSurvivalOption({ curves: [cohort] }, {});
    const { chart, refit } = draw("survival", option, 300);
    const { state } = refit();
    expect(fitState(chart)).toBe(state);
    chart.dispatchAction({ type: "legendUnSelect", name: "A" });
    chart.dispatchAction({ type: "legendSelect", name: "A" });
    refit();
    expect(fitState(chart)).toBe(state);
    expect(slanted(paths(chart))).toEqual([]);
    chart.dispose();
  });
});
