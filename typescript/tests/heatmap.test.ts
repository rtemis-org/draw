// biome-ignore-all lint/suspicious/noExplicitAny: the tests read nested fields of built options, which are untyped JSON.
import { readFileSync } from "node:fs";
import { createRequire } from "node:module";
import { describe, expect, it } from "vitest";
import {
  branchColors,
  buildHeatmapOption,
  fitHeatmap,
  type HeatmapChartConfig,
  type HeatmapData,
  type HeatmapTree,
  heatmapHints,
  heatmapMargins,
  MISSING_CELLS_NAME,
} from "../src/charts/heatmap/config.ts";
import { fit as fitChart } from "../src/layout/fit.ts";
import { measureLayout } from "../src/layout/measure.ts";
import { channelsOf, colorRamp, dark3, divergingRamp, withAlpha } from "../src/shared/color.ts";
import { lightThemeTokens, themeOption } from "../src/theme/tokens.ts";

// R's heatmap options before the builder, with the data rtemis.draw's
// heatmap_data() sends for the same input: written by R into the fixture.
interface ParityCase {
  name: string;
  data: HeatmapData;
  config: Record<string, unknown>;
  option: Record<string, unknown>;
  hints: Record<string, unknown>;
}
const parity = JSON.parse(
  readFileSync(new URL("./fixtures/heatmap/r-parity.json", import.meta.url), "utf8"),
) as ParityCase[];

const channels = (hex: string) => [1, 3, 5].map((i) => Number.parseInt(hex.slice(i, i + 2), 16));
// R's colorRampPalette() computes with fused multiply-adds on arm64, so a
// channel can differ by one.
const sameColors = (a: readonly string[], b: readonly string[]) =>
  a.length === b.length &&
  a.every((x, i) =>
    channels(x).every((v, c) => Math.abs(v - (channels(b[i] as string)[c] as number)) <= 1),
  );

// Numbers rounded to 10 decimals, which R and JavaScript agree on.
const rounded = (value: unknown): unknown =>
  typeof value === "number"
    ? Math.round(value * 1e10) / 1e10
    : Array.isArray(value)
      ? value.map(rounded)
      : value && typeof value === "object"
        ? Object.fromEntries(Object.entries(value).map(([k, v]) => [k, rounded(v)]))
        : value;

describe("buildHeatmapOption against rtemis.draw's heatmap_option()", () => {
  for (const c of parity) {
    it(c.name, () => {
      // R's option turned the column labels by 45 degrees.
      const config = { ...c.config, category_label_angle: 45 as const };
      const option = JSON.parse(JSON.stringify(buildHeatmapOption(c.data, config))) as Record<
        string,
        any
      >;
      for (const axis of [option.xAxis].flat()) delete axis.rtemisLabelAngle;
      // The scale of the values comes before the one of the missing cells.
      option.visualMap = [option.visualMap].flat()[0];
      const expected = structuredClone(c.option) as Record<string, any>;
      expect(sameColors(option.visualMap.inRange.color, expected.visualMap.inRange.color)).toBe(
        true,
      );
      delete option.visualMap.inRange;
      delete expected.visualMap.inRange;
      // A vertical scale's labels sit right of its bar, where R left ECharts
      // to place them.
      expect(option.visualMap.align).toBe(
        option.visualMap.orient === "vertical" ? "left" : undefined,
      );
      delete option.visualMap.align;
      // The builder's heatmap series turns animation and hover emphasis off,
      // which R's option left at ECharts' defaults.
      const heatmap = [option.series].flat().find((s: any) => s.type === "heatmap");
      expect(heatmap).toMatchObject({ animation: false, emphasis: { disabled: true } });
      delete heatmap.animation;
      delete heatmap.emphasis;
      // The missing cells have a series of their own, where R's option left them blank.
      option.series = option.series.filter((s: any) => s.name !== MISSING_CELLS_NAME);
      // The theme places the title, where R's option set it at the left edge of
      // the cells.
      if (expected.title) delete expected.title.left;
      for (const key of ["grid", "xAxis", "yAxis", "visualMap", "series", "title"]) {
        expect(rounded(option[key]), key).toEqual(rounded(expected[key]));
      }
      expect(heatmapHints(c.data, config as never)).toMatchObject(c.hints);
    });
  }
});

// hclust(dist(c(0, 1, 9, 10))): leaves 1 and 2 join, then 3 and 4, then both.
const tree: HeatmapTree = {
  merge: [
    [-1, -2],
    [-3, -4],
    [1, 2],
  ],
  height: [1, 1, 10],
  order: [1, 2, 3, 4],
};

describe("branchColors", () => {
  it("colors the merges inside each cluster, in displayed order", () => {
    const colors = branchColors(tree, 2, "gray") as string[];
    expect(colors.slice(0, 2)).toEqual(dark3(2));
    expect(colors[2]).toBe("gray");
    expect(branchColors(tree, 4, "gray")).toEqual(["gray", "gray", "gray"]);
    expect(new Set(branchColors(tree, 1, "gray")).size).toBe(1);
    expect(branchColors(tree, null, "gray")).toBeNull();
    expect(() => branchColors(tree, 1.5, "gray")).toThrow("whole number of clusters");
  });
});

describe("dendrograms", () => {
  const data: HeatmapData = {
    values: [
      [1, 2],
      [3, 4],
      [5, 6],
      [7, 8],
    ],
    row_tree: tree,
  };

  it("draws one U shape per merge at the leaves' positions and merge heights", () => {
    const option = buildHeatmapOption(data, {}) as Record<string, any>;
    const dendro = option.series[0];
    expect(dendro.renderItem).toBe("rtemis.dendrogram.v1");
    expect(dendro.data).toEqual([
      [0, 1, 0, 0, 1],
      [2, 3, 0, 0, 1],
      [0.5, 2.5, 1, 1, 10],
    ]);
    const uniform = buildHeatmapOption(data, { dendro_uniform: true }) as Record<string, any>;
    expect(uniform.series[0].data.map((d: number[]) => d[4])).toEqual([1, 2, 3]);
  });

  it("keeps leaves the tree leaves out in place", () => {
    // Row 1 has no values and stays at position 1; the tree swaps rows 0, 2, and 3.
    const partial: HeatmapData = {
      values: [[1], [null], [3], [2]],
      row_names: ["a", "b", "c", "d"],
      row_tree: {
        merge: [
          [-1, -3],
          [-2, 1],
        ],
        height: [1, 2],
        order: [2, 1, 3],
        leaves: [0, 2, 3],
      },
    };
    const option = buildHeatmapOption(partial, {}) as Record<string, any>;
    expect(option.yAxis[1].data).toEqual(["c", "b", "a", "d"]);
  });

  it("gives a tree of equal heights a visible panel", () => {
    const flat = buildHeatmapOption(
      { ...data, row_tree: { ...tree, height: [0, 0, 0] } },
      {},
    ) as Record<string, any>;
    expect(flat.xAxis[0].max).toBeGreaterThan(0);
  });

  it("stops on a cut without a tree", () => {
    expect(() => buildHeatmapOption({ values: [[1]] }, { row_cut: 2 })).toThrow("row tree");
  });
});

describe("color scales", () => {
  it("derive from the sign colors and the background, light or dark", () => {
    const option = (dark: boolean) =>
      (buildHeatmapOption({ values: [[-1, 1]] }, {}, { dark }) as Record<string, any>).visualMap
        .inRange.color;
    expect(option(false)[50]).toBe("#FFFFFF");
    expect(option(true)[50]).toBe("#181818");
    expect(option(false)[0]).toBe("#2D83D3");
    expect(option(false)[100]).toBe("#C55E28");
  });

  it("match R's grDevices", () => {
    expect(dark3(4)).toEqual(["#E16A86", "#909800", "#00AD9A", "#9183E6"]);
    expect(dark3(7)).toEqual([
      "#E16A86",
      "#C18500",
      "#799D00",
      "#00AB6E",
      "#00A9BE",
      "#6C8EE6",
      "#D169D0",
    ]);
    expect(
      sameColors(colorRamp(["#2D83D3", "#ffffff"], 5), [
        "#2D83D3",
        "#61A2DE",
        "#96C1E9",
        "#CAE0F3",
        "#FFFFFF",
      ]),
    ).toBe(true);
    // R: diverging_palette("#2D83D3", "#ffffff", "#C55E28", c(-0.74, 1))[c(1, 26, 51, 76, 101)]
    expect(colorRamp(["rgb(45, 131, 211)", "rgba(255,255,255,0.5)"], 5)).toEqual(
      colorRamp(["#2D83D3", "#fff"], 5),
    );
    expect(() => colorRamp(["blue", "#fff"], 5)).toThrow("'blue' is not a #rrggbb or rgb() color");
    expect(channelsOf("#2D83D300")).toEqual([45, 131, 211, 0]);
    expect(withAlpha("rgb(1, 2, 3)", 0.2)).toBe("rgba(1, 2, 3, 0.2)");
    expect(withAlpha("rgba(1, 2, 3, 0.5)", 0.2)).toBe("rgba(1, 2, 3, 0.5)");
    const d = divergingRamp("#2D83D3", "#ffffff", "#C55E28", [-0.74, 1]);
    expect(
      sameColors(
        [0, 25, 50, 75, 100].map((i) => d[i] as string),
        ["#2D83D3", "#A7CBEC", "#F7EBE4", "#DEA486", "#C55E28"],
      ),
    ).toBe(true);
  });
});

describe("cells", () => {
  it("write values with ddSci and notes on request", () => {
    const option = buildHeatmapOption(
      { values: [[0.5951, null]], cell_notes: [["n1", "n2"]] },
      { show_values: true },
    ) as Record<string, any>;
    expect(option.series[0].data).toEqual([
      { value: [0, 0, 0.5951], name: "n1", note: "n1", label: { formatter: "0.60" } },
      { value: [1, 0, null], name: "n2", note: "n2", label: { formatter: "" } },
    ]);
    expect(() => buildHeatmapOption({ values: [[1]] }, { show_notes: true })).toThrow("cell notes");
    const tip = option.tooltip.formatter({
      value: [0, 0, 0.5951],
      data: { note: "<b>", label: { formatter: "0.60" } },
    });
    expect(tip).toBe("1 × 1: 0.60<br>&lt;b&gt;");
  });
});

describe("heatmapMargins and fitHeatmap", () => {
  const data: HeatmapData = {
    values: [
      [1, 2, 3],
      [4, 5, 6],
    ],
    row_names: ["alpha", "b"],
    col_names: ["x", "y", "z"],
  };

  it("derive the margins from the labels, and take each margin member", () => {
    expect(heatmapMargins(data, {})).toEqual({ left: 20 + 5 * 8, right: 90, top: 10, bottom: 36 });
    expect(heatmapMargins(data, { margin_left: 12, title: "T" })).toMatchObject({
      left: 12,
      top: 40,
    });
  });

  it("square the cells, centered, and shift the color scale with them", () => {
    const option = buildHeatmapOption(data, { square_cells: true });
    const hints = heatmapHints(data, { square_cells: true });
    let update: any = null;
    fitHeatmap(
      { getWidth: () => 1000, getHeight: () => 400, setOption: (o) => (update = o) },
      option,
      hints,
    );
    // 354 pixels of height over 2 rows: 177-pixel cells, 531 pixels wide.
    const width = 1000 - hints.leftPx - hints.rightPx;
    const dx = (width - 3 * 177) / 2;
    expect(update.grid[0].left).toBeCloseTo(hints.leftPx + dx);
    expect(update.grid[0].right).toBeCloseTo(hints.rightPx + dx);
    expect(update.grid[0].top).toBeCloseTo(hints.topPx);
    expect(update.visualMap[0].right).toBeCloseTo(dx);
    update = null;
    fitHeatmap(
      { getWidth: () => 1000, getHeight: () => 400, setOption: (o) => (update = o) },
      option,
      {
        ...hints,
        squareCells: false,
      },
    );
    expect(update).toBeNull();
  });
});

describe("a matrix of zeros", () => {
  it("takes the background color, as zero does beside other values", () => {
    const build = (values: number[][]) =>
      buildHeatmapOption(
        { values, row_names: ["a", "b"], col_names: ["u", "v"] },
        {},
        { background: "#FFFFFF" },
      ) as any;
    const colors = (values: number[][]) => build(values).visualMap.inRange.color as string[];
    const zeros = colors([
      [0, 0],
      [0, 0],
    ]);
    expect(new Set(zeros.map((c) => c.toUpperCase()))).toEqual(new Set(["#FFFFFF"]));
    expect(
      colors([
        [0, 1],
        [0, 0],
      ])[0]?.toUpperCase(),
    ).toBe("#FFFFFF");
  });
});

describe("the names of the axes", () => {
  const echarts = createRequire(import.meta.url)(
    "../../r/inst/htmlwidgets/lib/echarts/echarts.min.js",
  );
  const data: HeatmapData = {
    values: [
      [1, 2],
      [3, 4],
    ],
    row_names: ["a", "b"],
    col_names: ["c", "d"],
  };
  const names = { xlab: "Day", ylab: "Department" };

  it("names the columns with xlab and the rows with ylab, and gives each its room", () => {
    const [named, unnamed] = [names, {}].map(
      (config) => buildHeatmapOption(data, config) as Record<string, any>,
    ) as [Record<string, any>, Record<string, any>];
    expect([named.xAxis.name, named.yAxis.name]).toEqual(["Day", "Department"]);
    expect("name" in unnamed.xAxis || "name" in unnamed.yAxis).toBe(false);
    expect(named.grid.left - unnamed.grid.left).toBe(24);
    expect(named.grid.bottom - unnamed.grid.bottom).toBe(24);
    expect(heatmapHints(data, names)).toMatchObject({
      leftPx: named.grid.left,
      botPx: named.grid.bottom,
    });
    expect(buildHeatmapOption(data, { xlab: "", ylab: null }).xAxis).toEqual(unnamed.xAxis);
  });

  it("leaves a margin that the config sets", () => {
    const { grid } = buildHeatmapOption(data, { ...names, margin_left: 50 }) as Record<string, any>;
    expect(grid.left).toBe(50);
  });

  it("names the axes of the cells beside a dendrogram", () => {
    const option = buildHeatmapOption(
      { ...data, col_tree: { merge: [[-1, -2]], height: [1], order: [1, 2] } },
      { ...names, dendro_col_side: "bottom" },
    ) as Record<string, any>;
    expect(option.xAxis.map((axis: any) => axis.name)).toEqual([undefined, "Day"]);
    expect(option.xAxis[1].position).toBe("top");
    expect(option.yAxis[1].name).toBe("Department");
  });

  it.each([
    ["labels as they are", ["a", "b"], ["c", "d"]],
    ["long labels", ["Cardiology", "Emergency medicine"], ["Hemoglobin", "Creatinine"]],
  ])("draws them clear of the labels and inside the chart: %s", (_, row_names, col_names) => {
    const long = { ...data, row_names, col_names };
    const chart = echarts.init(null, themeOption(lightThemeTokens({})), {
      renderer: "svg",
      ssr: true,
      width: 600,
      height: 400,
    });
    const option = { ...buildHeatmapOption(long, names), animation: false };
    chart.setOption(option);
    fitChart(echarts, chart, {
      type: "heatmap",
      option,
      hints: { heatmap: heatmapHints(long, names) },
      members: { target: "visualMap", position: "right", placement: "outside" },
    } as never);
    const boxes = new Map<string, any>();
    for (const el of chart.getZr().storage.getDisplayList(true)) {
      const text = el.style?.text;
      if (!text) continue;
      const box = el.getBoundingRect().clone();
      box.applyTransform(el.transform);
      boxes.set(text, box);
    }
    const [x, y] = [boxes.get("Day"), boxes.get("Department")];
    expect(y.x).toBeGreaterThanOrEqual(0);
    expect(x.y + x.height).toBeLessThanOrEqual(400);
    for (const name of row_names) expect(y.x + y.width).toBeLessThan(boxes.get(name).x);
    for (const name of col_names) {
      const label = boxes.get(name);
      expect(x.y).toBeGreaterThan(label.y + label.height);
    }
    chart.dispose();
  });
});

describe("missing cells", () => {
  const build = (data: HeatmapData, config: HeatmapChartConfig = {}, appearance = {}) =>
    buildHeatmapOption(data, config, appearance) as Record<string, any>;
  const gaps = (option: Record<string, any>) =>
    option.series.find((s: any) => s.name === MISSING_CELLS_NAME);
  const values = [
    [0, null, 4],
    [1, 2, null],
  ];

  it("are gray in either scheme, apart from the page and from the color scale", () => {
    const filled = (appearance = {}) =>
      build({ values }, {}, appearance).visualMap[1].inRange.color[0];
    expect(filled().toUpperCase()).toBe("#B2B2B2");
    expect(filled({ dark: true }).toUpperCase()).toBe("#565656");
    expect(filled({ background: "#FFFFFF", neutral: "#000000" }).toUpperCase()).toBe("#656565");
    const option = build({ values });
    expect(option.visualMap.map((map: any) => option.series[map.seriesIndex].name)).toEqual([
      undefined,
      MISSING_CELLS_NAME,
    ]);
    expect(option.visualMap.map((map: any) => map.show)).toEqual([true, false]);
    expect(gaps(build({ values: [[0, 1]] }))).toBeUndefined();
  });

  it("read NA and their note", () => {
    const cell_notes = [
      ["a", "not measured", "c"],
      ["d", "e", ""],
    ];
    const option = build({ values, cell_notes }, { show_values: true });
    const texts = gaps(option).data.map((data: any) =>
      option.tooltip.formatter({ value: data.value, data, seriesName: MISSING_CELLS_NAME }),
    );
    expect(texts).toEqual(["1 × 2: NA<br>not measured", "2 × 3: NA"]);
  });

  it("have no id, by which a host that replaces the series would keep their old axes", () => {
    expect(gaps(build({ values }))).not.toHaveProperty("id");
  });

  it("follow the order of a tree", () => {
    const row_tree = { merge: [[-1, -2]], height: [1], order: [2, 1] } as HeatmapTree;
    expect(gaps(build({ values, row_tree })).data.map((d: any) => d.value.slice(0, 2))).toEqual([
      [2, 0],
      [1, 1],
    ]);
  });

  it("are told from the cells that `triangle` hides by the positions in the full matrix", () => {
    // The upper triangle of a 4 by 4 matrix whose row 2 holds no value.
    const upper = {
      values: [
        [null, 3, 4],
        [null, null, 5],
      ],
      row_positions: [0, 2],
      col_positions: [1, 2, 3],
    };
    const at = (option: Record<string, any>) => gaps(option)?.data.map((d: any) => d.value);
    expect(at(build(upper, { triangle: "upper" }))).toEqual([[0, 0, 0]]);
    expect(at(build({ values: upper.values }, { triangle: "upper" }))).toBeUndefined();
    const lower = {
      values: [
        [3, null],
        [null, 5],
      ],
      row_positions: [1, 2],
      col_positions: [0, 1],
    };
    expect(at(build(lower, { triangle: "lower" }))).toEqual([[0, 1, 0]]);
  });
});

describe("the decimals without value_digits", () => {
  const written = (values: (number | null)[][], config: Record<string, unknown> = {}) => {
    const option = buildHeatmapOption({ values }, { show_values: true, ...config }) as Record<
      string,
      any
    >;
    const cells = option.series[0].data as any[];
    return {
      cells: cells.map((cell) => cell.label.formatter),
      tooltip: option.tooltip.formatter({ value: cells[0].value }),
      precision: [option.visualMap].flat()[0].precision,
    };
  };

  it("are none where the values and the limits are whole numbers", () => {
    const counts = { cells: ["12", "", "0", "7"], tooltip: "1 × 1: 12", precision: 0 };
    const values = [
      [12, null],
      [0, 7],
    ];
    expect(written(values)).toEqual(counts);
    expect(written(values, { value_digits: null })).toEqual(counts);
    expect(written(values, { value_limits: [0, 20] })).toEqual(counts);
  });

  it("are two with a fraction in a value or a limit, and the number that the config sets", () => {
    expect(written([[12, 0.5]]).cells).toEqual(["12.00", "0.50"]);
    expect(written([[12, 0]], { value_limits: [-0.5, 12] })).toMatchObject({
      cells: ["12.00", "0.00"],
      precision: 2,
    });
    expect(written([[12, 0]], { value_digits: 1 }).cells).toEqual(["12.0", "0.0"]);
  });
});

describe("the labels and values of a heatmap at the size of its surface", () => {
  const echarts = createRequire(import.meta.url)(
    "../../r/inst/htmlwidgets/lib/echarts/echarts.min.js",
  );
  const names = ["Age", "Weight", "Height", "Glucose", "Creatinine", "Hemoglobin"];
  const data: HeatmapData = {
    values: names.map((_, i) => names.map((_, j) => (i === j ? 1 : -0.25))),
    row_names: names,
    col_names: names,
  };
  /** Draws and fits at each width in turn, and reads what the last fit left. */
  const drawn = (
    widths: number[],
    config: HeatmapChartConfig = {},
    { bounded = true, source = data } = {},
  ) => {
    const members = { show_values: true, value_limits: [-1, 1], ...config };
    const option = { ...buildHeatmapOption(source, members), animation: false };
    const chart = echarts.init(null, null, {
      renderer: "svg",
      ssr: true,
      width: widths[0],
      height: 300,
    });
    chart.setOption(option);
    let height: number | undefined;
    for (const width of widths) {
      chart.resize({ width, height: 300 });
      ({ height } = fitChart(echarts, chart, {
        type: "heatmap",
        option,
        hints: { heatmap: heatmapHints(source, members) },
        members: { target: "visualMap", position: "right", placement: "outside" },
        bounded,
      }));
    }
    const model = chart.getModel();
    const { interval, rotate, width: cut } = model.getComponent("xAxis").get("axisLabel");
    const { x, y, width, height: high } = model.getComponent("grid").coordinateSystem.getRect();
    const texts = new Set(
      [...chart.renderToSVGString().matchAll(/<text[^>]*>([^<]*)</g)].map((match) => match[1]),
    );
    chart.dispose();
    const cell = [width / names.length, high / source.values.length];
    return { interval, rotate, cut, x, y, cell, height, texts };
  };

  it("names every row and column of a narrow chart, and leaves out values without room", () => {
    const narrow = drawn([300]);
    expect(narrow).toMatchObject({ interval: 0, rotate: 90 });
    for (const name of names) expect(narrow.texts).toContain(name);
    expect(narrow.texts).not.toContain("-0.25");
    expect(drawn([300], { category_label_angle: 45 }).rotate).toBe(45);
  });

  it("draws the values where each one is 4 pixels from the next", () => {
    const { width } = echarts.format.getTextRect("-0.25", "12px sans-serif");
    const widths = [300, 340, 360, 370, 380, 400, 500];
    const fits = widths.map((at) => {
      const { cell, texts } = drawn([at], { square_cells: false });
      expect(texts.has("-0.25"), `${at} pixels`).toBe((cell[0] as number) >= width + 4);
      return texts.has("-0.25");
    });
    expect(new Set(fits).size).toBe(2);
  });

  it("keeps a horizontal color scale and its title on a narrow surface", () => {
    const config = { value_limits: [-1, 1] as [number, number], square_cells: true };
    const option = { ...buildHeatmapOption(data, config), animation: false };
    for (const width of [240, 560]) {
      for (const position of ["top", "top-right", "bottom-left"]) {
        for (const title of ["Correlation", "Correlation of the measurements"]) {
          const chart = echarts.init(null, null, {
            renderer: "svg",
            ssr: true,
            width,
            height: 420,
          });
          chart.setOption(option);
          fitChart(echarts, chart, {
            type: "heatmap",
            option,
            hints: { heatmap: heatmapHints(data, config) },
            members: { target: "visualMap", position, placement: "outside", title },
          });
          const { colorScale } = measureLayout(chart);
          const texts = chart
            .getZr()
            .storage.getDisplayList(true)
            .filter((el: any) => title.startsWith(String(el.style?.text ?? "?").slice(0, 5)));
          const boxes = [
            colorScale,
            ...texts.map((el: any) => {
              const rect = el.getBoundingRect().clone();
              rect.applyTransform(el.getComputedTransform());
              return rect;
            }),
          ] as any[];
          expect(boxes.length).toBeGreaterThan(1);
          for (const box of boxes) {
            expect(box.x, `${position} at ${width}`).toBeGreaterThanOrEqual(0);
            expect(box.x + box.width, `${position} at ${width}`).toBeLessThanOrEqual(width);
          }
          chart.dispose();
        }
      }
    }
  });

  it("keeps the values of a matrix with a missing cell in view, and that cell gray", () => {
    const values = data.values.map((row, i) => row.map((v, j) => (i === 2 && j === 3 ? null : v)));
    const { texts, rotate } = drawn(
      [300, 900],
      { square_cells: false },
      { source: { ...data, values } },
    );
    expect(rotate).toBe(0);
    expect(texts).toContain("-0.25");
    expect(texts).not.toContain("0");
    expect(texts).not.toContain("0.00");
  });

  it("draws level names and every value where they fit, whatever the width before", () => {
    const wide = drawn([900], { square_cells: false });
    expect(wide).toMatchObject({ interval: 0, rotate: 0 });
    expect(wide.texts).toContain("-0.25");
    expect(drawn([900, 300, 900], { square_cells: false })).toEqual(wide);
  });

  it("keeps a margin that the config sets, and cuts a long name at half of the chart", () => {
    const flat = { square_cells: false };
    expect(drawn([600], { ...flat, margin_left: 90 }).x).toBe(90);
    const long = { ...data, row_names: names.map((name) => name.repeat(12)) };
    expect(drawn([300], flat, { source: long }).x).toBe(150 + 12);
  });

  it("takes the height of square cells that span an unbounded surface", () => {
    const { height, cell } = drawn([600], {}, { bounded: false });
    expect(height).toBeGreaterThan(300);
    expect(cell[0]).toBeCloseTo(cell[1] as number);
    expect(drawn([600]).height).toBeUndefined();
  });
});
