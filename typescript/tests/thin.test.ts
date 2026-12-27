import { existsSync } from "node:fs";
import { createRequire } from "node:module";
import { describe, expect, it } from "vitest";
import { buildCalibrationOption } from "../src/charts/calibration/config.ts";
import { buildPrOption, buildRocOption, type CurveData } from "../src/charts/curves/config.ts";
import { progressive } from "../src/shared/progressive.ts";
import { hoverVertices, rugTicks, THIN_FROM } from "../src/shared/thin.ts";

const n = 200_000;

describe("rugTicks", () => {
  it("keeps the ticks that add to the color of their place", () => {
    const values = Array.from({ length: 50_000 }, (_, i) => (i % 2 ? 0.25 : i / 50_000));
    const kept = rugTicks(values, 0.3);
    expect(kept.length).toBeLessThan(26_000);
    const one = kept.filter((i) => values[i] === 0.25).length;
    expect(0.7 ** one).toBeLessThan(0.001);
    expect(rugTicks(values, 1).filter((i) => values[i] === 0.25)).toHaveLength(1);
    expect(rugTicks(values, 0)).toHaveLength(values.length);
    expect(rugTicks(values.slice(0, 100), 1)).toHaveLength(100);
  });
});

describe("a calibration chart of many rows", () => {
  it("draws the ticks of its rug that a chart shows apart", () => {
    const length = (option: Record<string, unknown>, type: string) =>
      Math.max(
        ...(option.series as { type: string; data: unknown[] }[])
          .filter((s) => s.type === type)
          .map((s) => s.data.length),
      );
    const calibration = buildCalibrationOption(
      {
        groups: [
          {
            name: "a",
            bins: { probability: [0.5], observed: [0.5], n: [n], lower: [0], upper: [1] },
            probability: Array.from({ length: n }, (_, i) => i / (n - 1)),
            brier: 0.25,
            omitted: 0,
          },
        ],
      } as never,
      {},
    );
    expect(length(calibration, "scatter")).toBeLessThan(85_000);
  });
});

// A staircase from (0, 0) to (1, 1), as the ROC curve of random scores.
function staircase(vertices: number): { x: number[]; y: number[] } {
  let seed = 7;
  const x = [0];
  const y = [0];
  for (let i = 1; i < vertices; i++) {
    seed = (seed * 16807) % 2147483647;
    const right = seed % 2;
    x.push((x[i - 1] as number) + right);
    y.push((y[i - 1] as number) + 1 - right);
  }
  return { x: x.map((v) => v / (x.at(-1) as number)), y: y.map((v) => v / (y.at(-1) as number)) };
}

describe("hoverVertices", () => {
  it("takes every vertex of a curve up to the limit", () => {
    const { x, y } = staircase(THIN_FROM);
    expect(hoverVertices(x, y)).toEqual(x.map((_, i) => i));
  });

  it("takes both ends, and leaves no vertex further than 1/10,000 from a target", () => {
    const { x, y } = staircase(n);
    const taken = hoverVertices(x, y);
    expect(taken.length).toBeLessThan(20_003);
    expect([taken[0], taken.at(-1)]).toEqual([0, n - 1]);
    let k = 0;
    let furthest = 0;
    for (let i = 0; i < n; i++) {
      if (taken[k + 1] === i) k++;
      const at = taken[k] as number;
      furthest = Math.max(
        furthest,
        Math.abs((x[i] as number) - (x[at] as number)),
        Math.abs((y[i] as number) - (y[at] as number)),
      );
    }
    expect(furthest).toBeLessThanOrEqual(1 / 10_000);
  });
});

describe("curves of many vertices", () => {
  type Series = { type: string; name: string; data: number[][]; showSymbol?: boolean };
  type Builder = (data: CurveData, config: object) => Record<string, unknown>;
  const build = (builder: Builder, vertices: number) => {
    const curve = staircase(vertices);
    const option = builder(
      {
        groups: [{ split: "Sample", class: "a", mean: 0.5, sd: null, reference: 0.5 }],
        curves: [{ group: 0, fold: "aggregate", ...curve, summary: 0.5 }],
      },
      {},
    );
    const all = option.series as Series[];
    return {
      option,
      curve,
      legend: (option.legend as { data: string[] }).data,
      series: all.filter((s) => s.data.length > 2),
    };
  };

  for (const [name, builder] of [
    ["ROC", buildRocOption as Builder],
    ["precision-recall", buildPrOption as Builder],
  ] as const) {
    it(`${name}: one series holds the line and its targets up to the limit`, () => {
      const { series } = build(builder, THIN_FROM);
      expect(series).toHaveLength(1);
      expect(series[0]).toMatchObject({ type: "line", showSymbol: true });
      expect(series[0]?.data).toHaveLength(THIN_FROM);
    });

    it(`${name}: the line holds every vertex, and the targets are some of them`, () => {
      const { curve, legend, series } = build(builder, n);
      const [line, targets] = series as [Series, Series];
      expect(series).toHaveLength(2);
      expect(line).toMatchObject({ type: "line", showSymbol: false });
      expect(line.data).toEqual(curve.x.map((x, i) => [x, curve.y[i]]));
      expect(targets.type).toBe("scatter");
      // Drawn at once: ECharts' default draws 400 a frame.
      expect(targets).toMatchObject(progressive([targets]));
      const vertices = new Set(curve.x.map((x, i) => `${x} ${curve.y[i]}`));
      expect(targets.data.every(([x, y]) => vertices.has(`${x} ${y}`))).toBe(true);
      expect(targets.data.length).toBeLessThan(20_003);
      expect([line.name, targets.name, ...legend]).toEqual(Array(3).fill(line.name));
    });
  }

  const path = new URL("../../r/inst/htmlwidgets/lib/echarts/echarts.min.js", import.meta.url)
    .pathname;
  it.skipIf(!existsSync(path))("the legend's one entry shows and hides both series", () => {
    const echarts = createRequire(import.meta.url)(path);
    const { option, legend, series } = build(buildRocOption as Builder, n);
    const chart = echarts.init(null, null, { renderer: "svg", ssr: true, width: 600, height: 400 });
    try {
      chart.setOption({ ...option, animation: false });
      const model = chart.getModel();
      const shown = () =>
        model
          .getSeries()
          .filter((s: { name: string }) => s.name === series[0]?.name)
          .map((s: unknown) => !model.isSeriesFiltered(s));
      expect(legend).toHaveLength(1);
      expect(shown()).toEqual([true, true]);
      chart.dispatchAction({ type: "legendToggleSelect", name: legend[0] });
      expect(shown()).toEqual([false, false]);
      chart.dispatchAction({ type: "legendToggleSelect", name: legend[0] });
      expect(shown()).toEqual([true, true]);
    } finally {
      chart.dispose();
    }
  });
});
