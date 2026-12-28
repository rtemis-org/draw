import { describe, expect, it } from "vitest";
import { buildBarOption } from "../src/charts/bar/config.ts";
import { buildBoxplotOption } from "../src/charts/boxplot/config.ts";
import { buildDensityOption } from "../src/charts/density/config.ts";
import { buildHeatmapOption } from "../src/charts/heatmap/config.ts";
import { buildHistogramOption } from "../src/charts/histogram/config.ts";
import { buildLineOption, lineAspect } from "../src/charts/line/config.ts";
import { buildScatterOption } from "../src/charts/scatter/config.ts";
import { buildScatter3DOption } from "../src/charts/scatter3d/config.ts";
import { buildSpectrogramOption } from "../src/charts/spectrogram/config.ts";
import { buildSurvivalOption } from "../src/charts/survival/config.ts";
import { buildTimeSeriesOption } from "../src/charts/timeseries/config.ts";
import { memberLimits } from "../src/shared/limits.ts";

type Axis = { min?: number; max?: number };
type Axes = { xAxis: Axis | Axis[]; yAxis: Axis | Axis[] };
const limits = { xlim: [1, 4], ylim: [0, 5] } as const;
const ranges = (option: Record<string, unknown>) => {
  const { xAxis, yAxis } = option as unknown as Axes;
  return [xAxis, yAxis].map((axis) =>
    [axis].flat().map(({ min, max }) => [min ?? null, max ?? null]),
  );
};

const density = {
  samples: ["a", "b"].map((name) => ({ name, n: 3, x: [0, 1, 2, 5], y: [0.1, 0.2, 0.3, 0.1] })),
};
const histogram = {
  edges: [0, 1, 2, 3, 4, 5],
  samples: ["a", "b"].map((name) => ({ name, n: 9, counts: [1, 2, 3, 2, 1] })),
};
const columns = { x: [1, 2, 3, 4], y: [3, 1, 4, 2], z: [1, 3, 2, 5], h: [0, 1, 2, 3] };

describe("limit members", () => {
  it("must be two increasing finite numbers", () => {
    expect(memberLimits(null, "xlim")).toBeNull();
    expect(memberLimits([1, 2], "xlim")).toEqual([1, 2]);
    for (const wrong of [[1], [2, 1], [1, 1], [0, Number.POSITIVE_INFINITY], [1, 2, 3]]) {
      expect(() => memberLimits(wrong, "ylim")).toThrow(/`ylim` must hold two increasing/);
    }
  });

  it("stop every chart whose limits are out of order", () => {
    const wrong: [number, number] = [5, 0];
    const boxes = {
      variables: ["u"],
      cells: [{ variable: "u", stats: [0, 1, 2, 3, 4] as const, n: 9, range: [0, 4] as const }],
    };
    const xy = { x: "x", y: "y" };
    const values = [
      [1, 2],
      [3, 4],
    ];
    const grid = { frequency: [1, 2], time: [0, 1], values };
    const builds: [string, () => unknown][] = [
      ["ylim", () => buildBarOption({ columns }, { ...xy, ylim: wrong })],
      ["ylim", () => buildBoxplotOption(boxes, { x: "u", ylim: wrong })],
      ["xlim", () => buildLineOption({ columns }, { ...xy, xlim: wrong })],
      ["ylim", () => buildScatterOption({ columns }, { ...xy, ylim: wrong })],
      ["value_limits", () => buildHeatmapOption({ values }, { value_limits: wrong })],
      ["value_limits", () => buildSpectrogramOption(grid, { value_limits: wrong })],
      ["freq_range", () => buildSpectrogramOption(grid, { freq_range: wrong })],
      ["time_range", () => buildSpectrogramOption(grid, { time_range: wrong })],
    ];
    for (const [member, build] of builds) {
      expect(build).toThrow(`\`${member}\` must hold two increasing finite numbers, not [5, 0].`);
    }
  });

  it("set the axes of a density chart, a histogram, and their ridge rows", () => {
    const one = [[[1, 4]], [[0, 5]]];
    expect(ranges(buildDensityOption(density, limits))).toEqual(one);
    expect(ranges(buildHistogramOption(histogram, limits))).toEqual(one);
    const rows = one.map(([range]) => [range, range]);
    expect(ranges(buildDensityOption(density, { ...limits, mode: "ridge" }))).toEqual(rows);
    expect(ranges(buildHistogramOption(histogram, { ...limits, mode: "ridge" }))).toEqual(rows);
  });

  it("set the time axis and the left axis of a time series, and its zeitgeber labels", () => {
    const config = { x: "x", y: "y", y2: "z" };
    expect(ranges(buildTimeSeriesOption({ columns }, { ...config, ...limits }))).toEqual([
      [[1, 4]],
      [
        [0, 5],
        [null, null],
      ],
    ]);
    const option = buildTimeSeriesOption({ columns }, { x: "x", y: "y", zt: "h", xlim: [2, 3] });
    const labels = (option.series as { type: string; data: unknown[][] }[]).find(
      (s) => s.type === "custom",
    );
    expect(labels?.data.map(([x]) => x)).toEqual([2, 3]);
  });

  it("leave out of a 3D scatter chart what lies beyond them", () => {
    const xyz = { x: "x", y: "y", z: "z" };
    const surface = {
      name: "Fit",
      x: [1, 2, 3],
      y: [1, 4],
      z: [
        [1, 1],
        [2, 2],
        [9, 9],
      ],
    };
    const option = buildScatter3DOption(
      { columns, surfaces: [surface] },
      { ...xyz, xlim: [1.5, 3.5], zlim: [0, 4] },
    ) as Record<string, Axis> & { series: { type: string; data: unknown[][] }[] };
    expect(option.xAxis3D).toMatchObject({ min: 1.5, max: 3.5 });
    expect(option.zAxis3D).toMatchObject({ min: 0, max: 4 });
    const [points, drawn] = option.series;
    expect(points?.data).toEqual([
      [2, 1, 3],
      [3, 4, 2],
    ]);
    // The points of the surface vary by x first.
    expect(drawn?.data.map((p) => p[2])).toEqual([null, 2, null, null, 2, null]);
    expect(() => buildScatter3DOption({ columns }, { ...xyz, xlim: [10, 20] })).toThrow(
      /at least one complete observation/,
    );
  });

  it("label the 3D ticks at the multiples of the interval alone", () => {
    const option = buildScatter3DOption(
      { columns },
      { x: "x", y: "y", z: "z", xlim: [1.3, 3.7] },
    ) as unknown as Record<string, { axisLabel: { formatter: (v: number) => string } }>;
    const label = option.xAxis3D?.axisLabel.formatter as (v: number) => string;
    expect(label(1.3)).toBe("");
    expect(label(2)).not.toBe("");
  });
});

describe("a square plot", () => {
  it("takes an axis of categories, which has no unit for equal axes", () => {
    const data = { columns: { x: ["a", "b"], y: [1, 2] } };
    const config = { x: "x", y: "y", square: true };
    const option = buildLineOption(data, config);
    expect(lineAspect(option, config)?.ratio).toBe(1);
    expect(() => lineAspect(option, { equal_axes: true })).toThrow(/numeric x axis/);
  });
});

describe("margin members", () => {
  it("set the margins of a survival chart and of a time series", () => {
    const curves = [{ name: null, time: [0, 1, 2], survival: [1, 0.6, 0.3] }];
    const margins = { margin_left: 90, margin_bottom: 80 };
    expect(buildSurvivalOption({ curves } as never, margins).grid).toMatchObject({
      left: 90,
      right: 30,
      bottom: 80,
    });
    const config = { x: "x", y: "y" };
    expect(buildTimeSeriesOption({ columns }, { ...config, ...margins }).grid).toMatchObject({
      left: 90,
      bottom: 80,
    });
  });
});
