import { describe, expect, it } from "vitest";
import { type BoxplotData, buildBoxplotOption } from "../src/charts/boxplot/config.ts";
import { buildDensityOption } from "../src/charts/density/config.ts";
import { buildHistogramOption } from "../src/charts/histogram/config.ts";
import { buildScatterOption } from "../src/charts/scatter/config.ts";
import { builders } from "../src/index.ts";

type Option = Record<string, unknown>;
type Config = Record<string, unknown>;
type Axis = { name?: string };

/** The names an option draws: the x axis, then each y axis. */
const namesOf = (option: Option) =>
  [option.xAxis, option.yAxis].flat().map((axis) => (axis as Axis).name ?? null);

const table = {
  columns: { g: ["a", "b"], t: [1, 2], u: [3, 4], v: [5, 6] },
};
const curve = { samples: [{ n: 2, x: [0, 1], y: [0.4, 0.6] }] };
const bins = { edges: [0, 1, 2], samples: [{ n: 3, counts: [1, 2] }] };
const stats = [1, 2, 3, 4, 5] as const;
const boxes = (variables: string[], levels: string[] | null): BoxplotData => ({
  variables,
  levels,
  cells: variables.flatMap((variable) =>
    (levels ?? [null]).map((level) => ({ variable, level, stats, n: 5, range: [1, 5] })),
  ),
});

const draw = {
  bar: (config: Config) => builders.bar(table, config) as Option,
  line: (config: Config) => builders.line(table, config) as Option,
  scatter: (config: Config) => builders.scatter(table, config) as Option,
  timeseries: (config: Config) => builders.timeseries(table, config) as Option,
  histogram: (config: Config) => buildHistogramOption(bins, config) as Option,
  density: (config: Config) => buildDensityOption(curve, config) as Option,
  boxplot: (config: Config) => buildBoxplotOption(boxes(["u"], ["a", "b"]), config) as Option,
};
type Kind = keyof typeof draw;

describe("the names of the axes", () => {
  const unset: [Kind, Config, (string | null)[]][] = [
    ["bar", { x: "g", y: "u" }, ["g", "u"]],
    ["bar", { x: "g" }, ["g", "Count"]],
    ["bar", { x: "g", y: "u", aggregate: "mean" }, ["g", "Mean u"]],
    ["bar", { x: "g", y: "u", aggregate: "median" }, ["g", "Median u"]],
    ["bar", { x: "g", y: ["u"], aggregate: "sum" }, ["g", "Sum of u"]],
    ["bar", { x: "g", y: ["u", "v"], aggregate: "sum" }, ["g", "Sum"]],
    ["bar", { x: "g", y: ["u", "v"] }, ["g", null]],
    ["bar", { x: "g", y: "u", aggregate: "mean", horizontal: true }, ["Mean u", "g"]],
    ["line", { x: "t", y: "u" }, ["t", "u"]],
    ["line", { x: "g", y: "u", aggregate: "sum" }, ["g", "Sum of u"]],
    ["line", { x: "t", y: ["u", "v"] }, ["t", null]],
    ["scatter", { x: "t", y: "u" }, ["t", "u"]],
    ["scatter", { x: "t", y: ["u", "v"] }, ["t", null]],
    ["timeseries", { x: "t", y: "u" }, ["t", "u"]],
    ["timeseries", { x: "t", y: "u", y2: ["v"] }, ["t", "u", "v"]],
    ["timeseries", { x: "t", y: ["u", "v"] }, ["t", null]],
    ["histogram", { x: "u" }, ["u", "Count"]],
    ["histogram", { x: ["u"], normalization: "percent" }, ["u", "Percent"]],
    ["histogram", { x: "u", normalization: "count_density" }, ["u", "Count density"]],
    ["histogram", { x: "u", bin_stat: "max" }, ["u", "Maximum u"]],
    ["histogram", { x: ["u", "v"], bin_stat: "sum" }, [null, "Sum"]],
    ["histogram", {}, [null, "Count"]],
    ["density", { x: ["u"] }, ["u", "Density"]],
    ["density", { x: ["u", "v"] }, [null, "Density"]],
    ["density", {}, [null, "Density"]],
    ["boxplot", {}, [null, "u"]],
    ["boxplot", { horizontal: true }, ["u", null]],
    ["boxplot", { labels: ["Mass"] }, [null, "Mass"]],
    ["boxplot", { group_layout: "legend" }, [null, null]],
  ];

  it.each(unset)("%s %j draws %j", (kind, config, names) => {
    const option = draw[kind](config);
    expect(namesOf(option)).toEqual(names);
    // An R host writes an unset member as null.
    expect(namesOf(draw[kind]({ ...config, xlab: null, ylab: null }))).toEqual(names);
    expect(option.grid).toMatchObject({
      outerBoundsContain: names.some((name) => name !== null) ? "all" : "axisLabel",
    });
  });

  it("a boxplot leaves the axes of several columns, and of one without a group, unnamed", () => {
    for (const levels of [null, ["a", "b"]]) {
      expect(namesOf(buildBoxplotOption(boxes(["u", "v"], levels), {}))).toEqual([null, null]);
    }
    expect(namesOf(buildBoxplotOption(boxes(["u"], null), {}))).toEqual([null, null]);
  });

  const bound: [Kind, Config][] = [
    ["bar", { x: "g", y: "u" }],
    ["line", { x: "t", y: "u" }],
    ["scatter", { x: "t", y: "u" }],
    ["timeseries", { x: "t", y: "u", y2: "v" }],
    ["histogram", { x: "u" }],
    ["density", { x: "u" }],
    ["boxplot", {}],
  ];

  it.each(bound)("a given name of a %s chart stays, also an empty one", (kind, config) => {
    const right = kind === "timeseries";
    const named = draw[kind]({ ...config, xlab: "Bottom", ylab: "Left", y2lab: "Right" });
    expect(namesOf(named)).toEqual(["Bottom", "Left", ...(right ? ["Right"] : [])]);
    const empty = draw[kind]({ ...config, xlab: "", ylab: "", y2lab: "" });
    expect(namesOf(empty)).toEqual([null, null, ...(right ? [null] : [])]);
    expect(empty.grid).toMatchObject({ outerBoundsContain: "axisLabel" });
  });

  it("the row of ridges names the x axis alone", () => {
    const samples = ["a", "b"].map((name) => ({ name, n: 2, x: [0, 1], y: [0.4, 0.6] }));
    const option = buildDensityOption({ samples }, { x: "u", mode: "ridge" });
    expect((option.xAxis as Axis[]).map((axis) => axis.name ?? null)).toEqual([null, "u"]);
  });

  it("the tooltip of a scatter chart names a value by its column where its axis has no name", () => {
    const tooltip = (config: Config) => {
      const option = buildScatterOption(table, { x: "t", xlab: "", ylab: "", ...config });
      return (option.tooltip as { formatter: (p: unknown) => string }).formatter({ value: [1, 3] });
    };
    expect(tooltip({ y: "u" })).toBe("t: 1<br/>u: 3");
    expect(tooltip({ y: ["u", "v"] })).toBe("t: 1<br/>y: 3");
    expect(tooltip({ y: "u", ylab: "Mass" })).toBe("t: 1<br/>Mass: 3");
  });
});
