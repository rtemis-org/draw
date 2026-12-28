import { describe, expect, it } from "vitest";
import { builders } from "../src/index.ts";
import { withGridlines } from "../src/shared/gridlines.ts";

type Axis = { splitLine?: { show?: boolean } };
const columns = {
  x: [1, 2, 3, 4],
  y: [3, 1, 4, 2],
  z: [1, 3, 2, 5],
  g: ["a", "b", "a", "b"],
};
const names = { x: "x", y: "y" };
const boxes = {
  variables: ["y"],
  cells: [{ variable: "y", level: null, stats: [1, 2, 3, 4, 5], n: 4, range: [1, 5] }],
};
const curves = {
  samples: [
    { name: "a", n: 3, x: [0, 1, 2], y: [0.1, 0.5, 0.1] },
    { name: "b", n: 3, x: [1, 2, 3], y: [0.2, 0.3, 0.2] },
  ],
};
const bins = {
  edges: [0, 1, 2],
  samples: [
    { name: "a", n: 3, counts: [2, 1] },
    { name: "b", n: 3, counts: [1, 2] },
  ],
};

/** A small chart of each type with gridline members, and its config. */
const charts: [keyof typeof builders, unknown, Record<string, unknown>][] = [
  ["line", { columns }, names],
  ["scatter", { columns }, names],
  ["timeseries", { columns }, { ...names, y2: "z" }],
  ["bar", { columns: { x: columns.g.slice(0, 2), y: [1, 2] } }, names],
  ["boxplot", boxes, {}],
  ["density", curves, {}],
  ["histogram", bins, {}],
  ["histogram", bins, { mode: "ridge" }],
];

describe("gridline members", () => {
  it("leave an axis as it is where unset", () => {
    const axis = { type: "value", splitLine: { showMinLine: false } };
    expect(withGridlines(axis, null)).toBe(axis);
    expect(withGridlines(axis, false)).toEqual({
      type: "value",
      splitLine: { showMinLine: false, show: false },
    });
  });

  for (const [type, data, config] of charts) {
    it(`draw or hide the gridlines of each axis: ${type} ${config.mode ?? ""}`, () => {
      const build = (members: object) => {
        const option = (builders[type] as (d: unknown, c: unknown) => Record<string, unknown>)(
          data,
          { ...config, ...members },
        );
        // The first axis: the right axis of a time series has no gridlines.
        const first = (axis: unknown) => [axis].flat()[0] as Axis;
        return [first(option.xAxis), first(option.yAxis)].map((axis) => axis.splitLine?.show);
      };
      expect(build({})).toEqual([undefined, undefined]);
      expect(build({ show_x_grid: true, show_y_grid: false })).toEqual([true, false]);
      expect(build({ show_x_grid: false })).toEqual([false, undefined]);
    });
  }

  it("set the three axes of a 3D scatter chart", () => {
    const option = builders.scatter3d({ columns }, {
      x: "x",
      y: "y",
      z: "z",
      show_z_grid: false,
    } as never) as Record<string, Axis>;
    expect(option.zAxis3D?.splitLine?.show).toBe(false);
    expect(option.xAxis3D?.splitLine?.show).toBeUndefined();
  });
});
