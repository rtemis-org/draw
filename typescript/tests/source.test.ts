import { describe, expect, it } from "vitest";
import { buildBarOption } from "../src/charts/bar/config.ts";
import { buildGanttOption } from "../src/charts/gantt/config.ts";
import { buildLineOption } from "../src/charts/line/config.ts";
import { buildPieOption } from "../src/charts/pie/config.ts";
import { buildRadarOption } from "../src/charts/radar/config.ts";
import { buildScatterOption } from "../src/charts/scatter/config.ts";
import { buildTreemapOption } from "../src/charts/treemap/config.ts";
import { column, isTime, levelsOf } from "../src/shared/source.ts";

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
