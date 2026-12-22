import { existsSync } from "node:fs";
import { createRequire } from "node:module";
import { describe, expect, it } from "vitest";
import {
  associationText,
  buildPairsOption,
  PAIRS_ASSOCIATION_ID,
  type PairsChartConfig,
  type PairsData,
  tickText,
} from "../src/charts/pairs/config.ts";
import { fit as fitChart } from "../src/layout/fit.ts";
import { lightThemeTokens, themeObject } from "../src/theme/tokens.ts";

// spec: draw/pairs

// biome-ignore lint/suspicious/noExplicitAny: options and ECharts models are read without declared shapes.
type Loose = any;

const curve = (name?: string) => ({ ...(name ? { name } : {}), n: 4, x: [0, 5], y: [0.1, 0.2] });

function dataOf(names: readonly string[], groups: readonly string[] = []): PairsData {
  const rows = 8;
  const columns: Record<string, unknown[]> = {};
  names.forEach((name, i) => {
    columns[name] = Array.from({ length: rows }, (_, row) => (row * (i + 3)) % 7);
  });
  if (groups.length > 0) {
    columns.g = Array.from({ length: rows }, (_, row) => groups[row % groups.length]);
  }
  return {
    columns,
    ...(groups.length > 0 ? { levels: { g: groups } } : {}),
    densities: names.map((variable) => ({
      variable,
      samples: groups.length > 0 ? groups.map((g) => curve(g)) : [curve()],
    })),
    associations: names.flatMap((a, i) =>
      names.slice(i + 1).map((b) => ({
        variables: [a, b] as const,
        statistic: "pearson" as const,
        value: 0.5,
        n: rows,
        ...(groups.length > 0
          ? { groups: groups.map((name) => ({ name, value: -0.25, n: rows / groups.length })) }
          : {}),
      })),
    ),
  };
}

const build = (data: PairsData, config: PairsChartConfig): Loose => buildPairsOption(data, config);
const at = (option: Loose, type: string, r: number, c: number, k: number): Loose[] =>
  option.series.filter((s: Loose) => s.type === type && s.xAxisIndex === r * k + c);

describe("buildPairsOption", () => {
  const abc = ["a", "b", "c"];

  it("draws scatterplots below the diagonal, densities on it, and associations above it", () => {
    const option = build(dataOf(abc), { variables: abc });
    expect(option.grid).toHaveLength(10);
    expect(option.xAxis.map((a: Loose) => a.gridIndex)).toEqual([1, 2, 3, 4, 5, 6, 7, 8, 9]);
    for (const [r, c] of [
      [1, 0],
      [2, 0],
      [2, 1],
    ] as const) {
      const [cell, ...more] = at(option, "scatter", r, c, 3);
      expect(more).toEqual([]);
      expect(cell.encode).toMatchObject({ x: `v${c}`, y: `v${r}` });
    }
    for (const i of [0, 1, 2]) expect(at(option, "line", i, i, 3)).toHaveLength(1);
    const texts = option.series.filter((s: Loose) => s.id?.startsWith(PAIRS_ASSOCIATION_ID));
    expect(texts.map((s: Loose) => s.xAxisIndex)).toEqual([1, 2, 5]);
    expect(texts[0].label.formatter()).toBe("r = 0.50");
    expect(option.legend).toBeUndefined();
  });

  it("mirrors the scatterplots, with the first row's tick labels on the right", () => {
    const { associations: _, ...data } = dataOf(abc);
    const option = build(data, { variables: abc, upper_panel: "mirror" });
    expect(at(option, "scatter", 0, 2, 3)[0].encode).toMatchObject({ x: "v2", y: "v0" });
    const labeled = option.yAxis.flatMap((a: Loose, i: number) =>
      a.axisLabel?.show ? [[i, a.position]] : [],
    );
    expect(labeled).toEqual([
      [2, "right"],
      [3, "left"],
      [6, "left"],
    ]);
  });

  it("shares the x axis limits in a column and the y axis limits in a row", () => {
    const option = build(dataOf(abc), { variables: abc, pad: 0 });
    const lim = (a: Loose) => [a.min, a.max];
    expect(lim(option.xAxis[3])).toEqual(lim(option.xAxis[0]));
    expect(lim(option.yAxis[6])).toEqual(lim(option.yAxis[7]));
    expect(lim(option.yAxis[6])).toEqual(lim(option.xAxis[8]));
  });

  it("sends each row once, in one dataset per group, without rows that have no group", () => {
    const data = dataOf(["a", "b"], ["u", "v"]);
    (data.columns.g as unknown[])[0] = null;
    const option = build(data, { variables: ["a", "b"], group: "g", palette: ["#111111"] });
    expect(option.dataset.map((d: Loose) => d.source.length)).toEqual([3, 4]);
    expect(option.legend.data).toEqual(["u", "v"]);
    expect(at(option, "scatter", 1, 0, 2).map((s) => [s.name, s.datasetIndex])).toEqual([
      ["u", 0],
      ["v", 1],
    ]);
    expect(option.color).toEqual(["#111111"]);
  });

  it("escapes names in tooltips and reads the hovered cell's values", () => {
    const names = ["<b>", "x{a}"];
    const option = build(dataOf(names), { variables: names });
    const tip = at(option, "scatter", 1, 0, 2)[0].tooltip.formatter({ value: [1.23456, 2] });
    expect(tip).toBe("&lt;b&gt;: 1.23<br/>x{a}: 2");
  });

  it("writes an undefined association as NA, and no negative zero", () => {
    const pair = { variables: ["a", "b"], n: 3 } as const;
    expect(associationText({ ...pair, statistic: "spearman", value: null })).toBe("ρ = NA");
    expect(associationText({ ...pair, statistic: "kendall", value: -0.001 })).toBe("τ = 0.00");
  });

  it("shortens large and small tick labels", () => {
    expect([2e6, -2.5e-4, 12000, 0, 0.5].map(tickText)).toEqual([
      "2e6",
      "-2.5e-4",
      "12,000",
      "0",
      "0.5",
    ]);
  });

  it("needs two variables, their columns, and their associations", () => {
    expect(() => build(dataOf(abc), { variables: "a" })).toThrow("two or more");
    expect(() => build(dataOf(abc), { variables: ["a", "z"] })).toThrow("Column 'z'");
    expect(() => build({ ...dataOf(abc), associations: [] }, { variables: abc })).toThrow(
      "no association of 'a' and 'b'",
    );
  });
});

const path = new URL("../../r/inst/htmlwidgets/lib/echarts/echarts.min.js", import.meta.url)
  .pathname;
const echarts: Loose = existsSync(path) ? createRequire(import.meta.url)(path) : null;

describe.skipIf(!echarts)("fitPairs", () => {
  const names = ["a", "b", "c", "d"];

  function drawn(
    data: PairsData,
    config: PairsChartConfig,
    [width, height]: readonly [number, number],
    members: Loose = { position: "top", placement: "outside" },
    passes = 1,
  ) {
    const chart = echarts.init(null, themeObject(lightThemeTokens()), {
      renderer: "svg",
      ssr: true,
      width,
      height,
    });
    const option = build(data, config);
    chart.setOption({ ...option, animation: false });
    for (let i = 0; i < passes; i++) {
      fitChart(echarts, chart, { type: "pairs", option, members });
    }
    const rects: Loose[] = [];
    chart.getModel().eachComponent("grid", (g: Loose) => rects.push(g.coordinateSystem.getRect()));
    const svg: string = chart.renderToSVGString();
    chart.dispose();
    return { cells: rects.slice(1), svg };
  }

  for (const position of ["top", "bottom", "left", "right"]) {
    it(`divides the area a ${position} legend leaves into equal cells`, () => {
      const { cells } = drawn(
        dataOf(names, ["u", "v"]),
        { variables: names, group: "g" },
        [800, 600],
        { position, placement: "outside" },
      );
      expect(cells).toHaveLength(16);
      for (const cell of cells) {
        expect(cell.width).toBeCloseTo(cells[0].width);
        expect(cell.height).toBeCloseTo(cells[0].height);
        expect(cell.x).toBeGreaterThan(36);
        expect(cell.x + cell.width).toBeLessThanOrEqual(800 - 36 + 0.01);
        expect(cell.y + cell.height).toBeLessThan(600 - 36);
      }
      expect(cells[1].x - cells[0].x - cells[0].width).toBeCloseTo(10);
      expect(cells[4].y - cells[0].y - cells[0].height).toBeCloseTo(10);
    });
  }

  it("leaves the layout as it is on a second pass", () => {
    const args = [
      dataOf(names, ["u", "v"]),
      { variables: names, group: "g" },
      [700, 500],
      undefined,
    ] as const;
    expect(drawn(...args, 2).cells).toEqual(drawn(...args).cells);
  });

  it("names the groups where they fit, then writes values alone, then the overall value", () => {
    const data = dataOf(names, ["first group", "second group"]);
    const config = { variables: names, group: "g" };
    const none = { position: null };
    const large = drawn(data, config, [900, 800], none).svg;
    expect(large).toContain("first group -0.25");
    const medium = drawn(data, config, [420, 420], none).svg;
    expect(medium).not.toContain("first group -0.25");
    expect(medium).toContain(">-0.25<");
    const small = drawn(data, config, [420, 260], none).svg;
    expect(small).toContain("r = 0.50");
    expect(small).not.toContain("-0.25");
  });
});
