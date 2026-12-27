import { describe, expect, it } from "vitest";
import { buildBarOption } from "../src/charts/bar/config.ts";
import { buildGanttOption } from "../src/charts/gantt/config.ts";
import { buildLineOption } from "../src/charts/line/config.ts";
import { buildPieOption } from "../src/charts/pie/config.ts";
import { buildRadarOption } from "../src/charts/radar/config.ts";
import { buildSankeyOption } from "../src/charts/sankey/config.ts";
import { buildScatterOption } from "../src/charts/scatter/config.ts";
import { buildTreemapOption } from "../src/charts/treemap/config.ts";
import {
  column,
  distinct,
  isTime,
  levelsOf,
  rowsByValue,
  textColumn,
} from "../src/shared/source.ts";

describe("columns named as members every object inherits", () => {
  const names = ["toString", "valueOf", "constructor"];

  it("have no levels, no type, and no values of their own", () => {
    for (const name of names) {
      const data = { columns: { x: [1] }, levels: {}, types: {} };
      expect(levelsOf(data, name)).toBeUndefined();
      expect(isTime(data, name)).toBe(false);
      expect(() => column(data.columns, name, "x")).toThrow(`Column '${name}'`);
    }
  });

  it("draw as any other column", () => {
    const text = (option: unknown) => JSON.stringify(option);
    for (const name of names) {
      const build = (c: string) => {
        const columns = { [c]: ["a", "b"], u: [1, 2], v: [3, 4] };
        const data = { columns, levels: {}, types: {} };
        return [
          buildBarOption(data, { x: c, y: "u" }),
          buildLineOption(data, { x: c, y: "u" }),
          buildLineOption(data, { x: "u", y: "v", group: c }),
          buildScatterOption(data, { x: "u", y: "v", group: c }),
          buildPieOption(data, { labels: c, values: "u" }),
          buildRadarOption(data, { indicators: ["u", "v"], group: c }),
          buildTreemapOption(data, { levels: [c], value: "u" }),
          buildGanttOption(data, { label: c, start: "u", end: "v", group: c }),
        ].map(text);
      };
      expect(build(name)).toEqual(build("g").map((t) => t.replaceAll('"g"', `"${name}"`)));
    }
  });
});

describe("missing categories", () => {
  const missing = { g: ["a", null, "a", "null", "NA"], u: [1, 2, 3, 4, 5], v: [2, 3, 4, 5, 6] };
  const series = (option: Record<string, unknown>) =>
    option.series as { name?: string; data: unknown[] }[];

  it("are apart from the text of a category", () => {
    expect(textColumn({ columns: missing }, "g", "x")).toEqual(["a", null, "a", "null", "NA"]);
    expect(distinct([null, "b", "null", null], ["null"])).toEqual(["null", "b"]);
  });

  it("are apart from numbers, which are text at 15 digits", () => {
    const x = [0.3, 0.1 + 0.2, 2 ** 53, 1e15 + 1, null, Number.NaN];
    const text = ["0.3", "0.3", "9007199254740992", "1000000000000001", null, null];
    expect(textColumn({ columns: { x } }, "x", "x")).toEqual(text);
  });

  it("belong to no bar", () => {
    const counts = buildBarOption({ columns: missing }, { x: "g" });
    expect((counts.xAxis as { data: unknown }).data).toEqual(["a", "null", "NA"]);
    expect(series(counts)[0]?.data).toEqual([2, 1, 1]);
    const columns = { g: ["a", null, "b"], h: ["p", "p", null], u: [1, 2, 3] };
    const plain = buildBarOption({ columns }, { x: "g", y: "u" });
    expect((plain.xAxis as { data: unknown }).data).toEqual(["a", "b"]);
    expect(series(plain)[0]?.data).toEqual([1, 3]);
    const grouped = buildBarOption({ columns }, { x: "g", y: "u", group: "h" });
    expect((grouped.xAxis as { data: unknown }).data).toEqual(["a"]);
    expect(series(grouped)[0]?.data).toEqual([1]);
  });

  it("belong to no polygon of a radar chart", () => {
    const columns = { g: ["a", null], u: [1, 2], v: [3, 4] };
    const option = buildRadarOption({ columns }, { indicators: ["u", "v"], group: "g" });
    expect(JSON.stringify(option.series)).not.toContain("null");
  });

  it("stop a chart that needs each row's name", () => {
    const link = { columns: { source: ["a", null], target: ["b", "c"], value: [1, 2] } };
    expect(() => buildSankeyOption(link, {})).toThrow(
      "Column 'source' (config member 'source') must hold a node in every row; row 2 is missing.",
    );
    const tasks = { columns: { label: ["a", null], start: [0, 1], end: [1, 2] } };
    expect(() => buildGanttOption(tasks, {})).toThrow("Column 'label'");
  });
});

describe("rowsByValue", () => {
  it("lists the rows of each value in order, a missing value apart from any name", () => {
    const rows = rowsByValue(["b", null, "", "b", "null"]);
    expect([...rows]).toEqual([
      ["b", [0, 3]],
      [null, [1]],
      ["", [2]],
      ["null", [4]],
    ]);
  });

  it("takes the given rows alone", () => {
    expect([...rowsByValue(["a", "b", "a"], [1, 2])]).toEqual([
      ["b", [1]],
      ["a", [2]],
    ]);
  });
});
