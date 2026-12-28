import { readdirSync, readFileSync } from "node:fs";
import { createRequire } from "node:module";
import { A3 } from "@rtemis/a3";
import { afterEach, beforeEach, describe, expect, it, type MockInstance, vi } from "vitest";
import { heatmapHints } from "../src/charts/heatmap/config.ts";
import { builders, type ChartType } from "../src/index.ts";
import { fit as fitChart } from "../src/layout/fit.ts";
import { registerRenderers } from "../src/shared/renderers.ts";
import { darkThemeTokens, lightThemeTokens, themeObject } from "../src/theme/tokens.ts";

// Every chart type drawn and fitted by a development build of ECharts, which
// checks an option that a production build draws as it is, such as a heatmap
// series without a visualMap: it throws, or writes to the console.

const echarts = createRequire(import.meta.url)("echarts/dist/echarts.js");
registerRenderers(echarts);

const read = (name: string) => JSON.parse(readFileSync(new URL(name, import.meta.url), "utf8"));

type Example = readonly [data: unknown, config?: Record<string, unknown>];

/** The corpus cases of a chart type. */
const corpus = (type: ChartType): readonly Example[] =>
  readdirSync(new URL("./corpus/", import.meta.url))
    .filter((file) => file.endsWith(".case.json"))
    .map((file) => read(`./corpus/${file}`))
    .filter((c) => c.type === type)
    .map((c) => {
      const data = read(`./fixtures/${c.data}`);
      return [type === "a3" ? new A3(data).toData() : data, c.config];
    });

/** The cases of a fixture that R and TypeScript share. */
const shared = (type: string): readonly Example[] => {
  const cases = read(`./fixtures/${type}/r-parity.json`);
  return (cases.cases ?? cases).map((c: { data: unknown; config: Example[1] }) => [
    c.data,
    c.config,
  ]);
};

const table = {
  columns: {
    x: [1, 2, 3, 4, 5, 6],
    y: [2, 1, 4, 3, 6, 5],
    z: [0, 1, 2, 3, 4, 5],
    g: ["a", "a", "a", "b", "b", "b"],
    k: ["p", "q", "r", "p", "q", "r"],
  },
};
const curves = {
  groups: [
    { split: "training", class: "yes", mean: 0.9, sd: 0.02 },
    { split: "test", class: "yes", mean: 0.8, sd: 0.07 },
  ],
  curves: [
    { group: 0, fold: "Fold01", x: [0, 0.5, 1], y: [0, 0.8, 1], summary: 0.9 },
    { group: 1, fold: "Fold01", x: [0, 0.5, 1], y: [0, 0.7, 1], summary: 0.8 },
  ],
};
const samples = [
  { name: "a", n: 10, x: [0, 1, 2], y: [0.1, 0.5, 0.1] },
  { name: "b", n: 5, x: [1, 2, 3], y: [0.2, 0.3, 0.2] },
];
const strata = ["A", "B"].map((name) => ({
  name,
  time: [0, 2, 5],
  survival: [1, 0.6, 0.2],
  lower: [1, 0.4, null],
  upper: [1, 0.8, null],
  n_censor: [0, 2, 1],
  n_risk: [10, 8, 1],
}));
const gaps = {
  values: [
    [0, null, 4],
    [1, 2, null],
  ],
};
const density = (variable: string) => ({
  variable,
  samples: [{ n: 6, x: [0, 5], y: [0.1, 0.2] }],
});
const pairs = {
  columns: table.columns,
  levels: { g: ["a", "b"] },
  densities: [density("x"), density("z")],
  associations: [
    { variables: ["x", "z"], statistic: "pearson", value: 1, n: 6 },
    { variables: ["x", "g"], statistic: "eta", value: 0.9, n: 6 },
    { variables: ["z", "g"], statistic: "eta", value: 0.9, n: 6 },
  ],
};
const places = {
  columns: { region: ["E", "E", "A"], country: ["F", "S", "J"], n: [3, 2, 5] },
};
const levels = ["region", "country"];

/**
 * Examples of every chart type that ECharts alone draws. The series of a 3D
 * scatter chart come from echarts-gl, which needs WebGL.
 */
const EXAMPLES: Readonly<Record<Exclude<ChartType, "scatter3d">, readonly Example[]>> = {
  a3: corpus("a3"),
  bar: [
    ...corpus("bar"),
    [table, { x: "k", y: "y", group: "g" }],
    [table, { x: "k", y: "y", group: "g", mode: "stack", orientation: "horizontal" }],
  ],
  boxplot: corpus("boxplot"),
  calibration: shared("calibration"),
  confusion: [
    [
      {
        classes: ["a", "b"],
        panels: [
          {
            name: "Test",
            counts: [
              [4, 1],
              [2, 5],
            ],
          },
        ],
      },
    ],
  ],
  density: [[{ samples }], [{ samples }, { mode: "ridge", zoom: true }]],
  funnel: [[{ columns: { k: ["a", "b"], n: [4, 2] } }, { labels: "k", values: "n" }]],
  gantt: [
    [
      { columns: { label: ["load", "clean"], start: [0, 12], end: [12, 30], g: ["a", "b"] } },
      { group: "g" },
    ],
  ],
  heatmap: [
    ...shared("heatmap"),
    [gaps],
    [gaps, { triangle: "upper", show_values: true, colorbar_orient: "horizontal" }],
    [{ ...gaps, row_tree: { merge: [[-1, -2]], height: [1], order: [2, 1] } }, { row_cut: 2 }],
  ],
  histogram: [
    [{ edges: [0, 2, 4], samples: [{ name: "x", n: 7, counts: [2, 5] }] }],
    [
      {
        edges: [0, 2, 4],
        samples: [
          { name: "a", n: 7, counts: [2, 5] },
          { name: "b", n: 4, counts: [1, 3] },
        ],
      },
      { mode: "ridge" },
    ],
  ],
  line: [
    ...corpus("line"),
    [table, { x: "x", y: "y" }],
    [table, { x: "k", y: "y", group: "g", category_label_angle: 45 }],
  ],
  pairs: [[pairs, { variables: ["x", "z", "g"], group: null }]],
  pie: [[{ columns: { k: ["a", "b"], n: [4, 2] } }, { labels: "k", values: "n" }]],
  pr: [[curves, { variant: "per_resample" }]],
  radar: [[table, { indicators: ["x", "y", "z"], group: "g", aggregate: "mean" }]],
  roc: [[curves, { variant: "per_resample" }]],
  sankey: [[{ columns: { source: ["a", "b"], target: ["b", "c"], value: [1, 2] } }]],
  scatter: [
    ...corpus("scatter"),
    [table, { x: "x", y: "y", group: "g" }],
    [table, { x: "x", y: "y", color: "z", size: "z" }],
  ],
  significance: [
    [
      {
        label: ["A", "B", "C"],
        estimate: [-2, 1, 3],
        p_value: [0.001, 0.4, 0.002],
        p_adjusted: [0.003, 0.4, 0.004],
      },
      { annotate_n: 1 },
    ],
  ],
  spectrogram: [
    ...shared("spectrogram"),
    [
      {
        time: [0, 1],
        frequency: [0, 10],
        values: [
          [1, 2],
          [3, 4],
        ],
      },
      { db: false },
    ],
  ],
  sunburst: [[places, { levels, value: "n" }]],
  survival: [
    [{ curves: strata }, { landmarks: [2] }],
    [
      {
        curves: strata,
        risk: {
          time: [0, 2, 4],
          counts: [
            [10, 8, 1],
            [10, 8, 1],
          ],
        },
      },
      { risk_table: true, show_risk_names: true },
    ],
  ],
  timeseries: [
    [table, { x: "x", y: ["y", "z"], window: 3, roll_fn: "mean", zoom: true }],
    [table, { x: "x", y: "y", y2: "z" }],
  ],
  treemap: [[places, { levels, value: "n" }]],
};

let written: MockInstance[] = [];
beforeEach(() => {
  written = (["warn", "error"] as const).map((level) =>
    vi.spyOn(console, level).mockImplementation(() => {}),
  );
});
afterEach(() => vi.restoreAllMocks());

/** Draw and fit one example; returns the SVG. */
function draw(type: ChartType, [data, config = {}]: Example, dark: boolean): string {
  const build = builders[type] as (d: unknown, c: unknown) => Record<string, unknown>;
  const tokens = dark ? darkThemeTokens() : lightThemeTokens();
  const chart = echarts.init(null, themeObject(tokens), {
    renderer: "svg",
    ssr: true,
    width: 700,
    height: 500,
  });
  try {
    const option = build(data, config);
    chart.setOption({ ...option, animation: false });
    const hints =
      type === "heatmap"
        ? { hints: { heatmap: heatmapHints(data as never, config as never) } }
        : {};
    fitChart(echarts, chart, { type, option, ...hints });
    return chart.renderToSVGString();
  } finally {
    chart.dispose();
  }
}

describe("a development build of ECharts", () => {
  it("refuses a heatmap series without a visualMap", () => {
    const chart = echarts.init(null, null, { renderer: "svg", ssr: true, width: 300, height: 200 });
    const axis = { type: "category", data: ["a"] };
    const option = { xAxis: axis, yAxis: axis, series: [{ type: "heatmap", data: [[0, 0, 1]] }] };
    expect(() => chart.setOption(option)).toThrow("visualMap");
    chart.dispose();
  });

  it("has an example of every chart type but the 3D scatter chart", () => {
    const types = Object.keys(builders).filter((type) => type !== "scatter3d");
    expect(Object.keys(EXAMPLES).sort()).toEqual(types.sort());
    for (const [type, examples] of Object.entries(EXAMPLES)) {
      expect(examples.length, type).toBeGreaterThan(0);
    }
  });

  for (const [type, examples] of Object.entries(EXAMPLES)) {
    examples.forEach((example, i) => {
      it(`draws ${type}, example ${i + 1}, without a message`, () => {
        for (const dark of [false, true]) {
          expect(draw(type as ChartType, example, dark)).toMatch(/<(path|text|rect|circle)/);
        }
        expect(written.flatMap((spy) => spy.mock.calls)).toEqual([]);
      });
    });
  }
});
