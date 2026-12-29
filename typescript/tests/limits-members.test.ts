import { describe, expect, it } from "vitest";
import { buildBarOption } from "../src/charts/bar/config.ts";
import { buildBoxplotOption } from "../src/charts/boxplot/config.ts";
import { buildDensityOption } from "../src/charts/density/config.ts";
import { buildHeatmapOption } from "../src/charts/heatmap/config.ts";
import { buildHistogramOption } from "../src/charts/histogram/config.ts";
import { buildLineOption, lineAspect } from "../src/charts/line/config.ts";
import { buildScatterOption } from "../src/charts/scatter/config.ts";
import { buildScatter3DOption } from "../src/charts/scatter3d/config.ts";
import { buildSignificanceOption } from "../src/charts/significance/config.ts";
import { buildSpectrogramOption } from "../src/charts/spectrogram/config.ts";
import { buildSurvivalOption } from "../src/charts/survival/config.ts";
import { buildTimeSeriesOption } from "../src/charts/timeseries/config.ts";
import { equalAxisLimits, memberLimits, statedLimits } from "../src/shared/limits.ts";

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

describe("an open end of an axis's limits", () => {
  const xy = { x: "x", y: "y" };
  const boxes = {
    variables: ["u"],
    cells: [{ variable: "u", stats: [0, 1, 2, 3, 4] as const, n: 9, range: [0, 4] as const }],
  };
  const tests = {
    label: ["a", "b"],
    estimate: [-1, 2],
    p_value: [0.5, 0.01],
    p_adjusted: [0.5, 0.02],
  };
  type Limits = readonly [number | null, number | null];
  const charts: Record<string, (ylim: Limits | null) => Record<string, unknown>> = {
    bar: (ylim) => buildBarOption({ columns }, { ...xy, ylim }),
    boxplot: (ylim) => buildBoxplotOption(boxes, { x: "u", ylim }),
    violin: (ylim) => buildBoxplotOption(boxes, { x: "u", boxpoints: "all", ylim }),
    line: (ylim) => buildLineOption({ columns }, { ...xy, ylim }),
    area: (ylim) => buildLineOption({ columns }, { ...xy, area: true, ylim }),
    scatter: (ylim) => buildScatterOption({ columns }, { ...xy, ylim }),
    density: (ylim) => buildDensityOption(density, { ylim }),
    "density ridges": (ylim) => buildDensityOption(density, { mode: "ridge", ylim }),
    histogram: (ylim) => buildHistogramOption(histogram, { ylim }),
    "histogram ridges": (ylim) => buildHistogramOption(histogram, { mode: "ridge", ylim }),
    "time series": (ylim) => buildTimeSeriesOption({ columns }, { ...xy, ylim }),
    significance: (ylim) => buildSignificanceOption(tests, { ylim }),
  };
  const yRange = (option: Record<string, unknown>) => {
    const { min, max } = [option.yAxis].flat()[0] as Axis;
    return [min ?? null, max ?? null];
  };

  for (const [name, build] of Object.entries(charts)) {
    it(`takes its value without the member in a ${name} chart`, () => {
      const [min, max] = yRange(build(null));
      expect(yRange(build([0.05, null]))).toEqual([0.05, max]);
      expect(yRange(build([null, 8]))).toEqual([min, 8]);
    });

    it(`stops where it leaves no axis in a ${name} chart`, () => {
      expect(() => build([1000, null])).toThrow(/`ylim` must start below .*, not at 1000\./);
      expect(() => build([null, -1000])).toThrow(/`ylim` must end above .*, not at -1000\./);
    });
  }

  it("holds one number at least, and finite ones", () => {
    expect(statedLimits([null, 2], "ylim")).toEqual([null, 2]);
    expect(() => statedLimits([null, null], "ylim")).toThrow(/at least one number/);
    expect(() => statedLimits([null], "ylim")).toThrow(/two increasing/);
    expect(() => statedLimits([null, Number.POSITIVE_INFINITY], "ylim")).toThrow(/finite/);
  });

  it("adds up stacked bars on each side of zero", () => {
    const data = { columns: { x: ["a", "a"], y: [3, 4], g: ["u", "v"] } };
    const build = (ylim: Limits, stack: boolean) => () =>
      buildBarOption(data, { ...xy, group: "g", stack, ylim });
    expect(build([5, null], true)).not.toThrow();
    expect(build([5, null], false)).toThrow(/start below 4/);
    expect(() =>
      buildBarOption({ columns: { x: ["a"], y: [0] } }, { ...xy, ylim: [0, null] }),
    ).not.toThrow();
  });

  it("follows the data in a 3D scatter chart, which leaves out the points beyond the other", () => {
    const xyz = { ...xy, z: "z" };
    const build = (zlim: Limits | null) =>
      buildScatter3DOption({ columns }, { ...xyz, zlim }) as Record<string, Axis> & {
        series: { data: unknown[] }[];
      };
    const open = build([2, null]);
    expect(open.zAxis3D).toMatchObject({ min: 2, max: build(null).zAxis3D?.max });
    expect(open.series[0]?.data).toHaveLength(3);
    expect(() => build([9, null])).toThrow(/at least one complete observation/);
  });

  it("keeps the zeitgeber labels on its side", () => {
    const option = buildTimeSeriesOption(
      { columns },
      { ...xy, zt: "h", xlim: [3, null] },
    ) as unknown as { series: { type: string; data: unknown[][] }[] };
    const labels = option.series.find((s) => s.type === "custom");
    expect(labels?.data.map(([x]) => x)).toEqual([3, 4]);
  });

  it("is shared by the axes of a square plot of one scale", () => {
    const equal = (xlim: Limits | null, ylim: Limits | null) =>
      equalAxisLimits([1, 2], [3, 5], xlim, ylim, 0, true, true).xlim;
    expect(equal(null, null)).toEqual([1, 5]);
    expect(equal([0, null], null)).toEqual([0, 5]);
    expect(equal([0, null], [null, 9])).toEqual([0, 9]);
    expect(equal([0, null], [0, 9])).toEqual([0, 9]);
    expect(() => equal([0, null], [1, 9])).toThrow(/same interval, but `xlim` is \[0, null\]/);
    expect(() => equal([9, null], [null, 0])).toThrow(/same interval/);
    expect(() => equal(null, [7, null])).toThrow(/`ylim` must start below 5/);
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
      right: 36,
      top: 36,
      bottom: 80,
    });
  });
});
