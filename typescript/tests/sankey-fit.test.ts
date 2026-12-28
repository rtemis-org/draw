import { existsSync } from "node:fs";
import { createRequire } from "node:module";
import { describe, expect, it, vi } from "vitest";
import { buildSankeyOption } from "../src/charts/sankey/config.ts";
import { labelWidths } from "../src/charts/sankey/fit.ts";
import { fit as fitChart } from "../src/layout/fit.ts";
import { lightThemeTokens, themeOption } from "../src/theme/tokens.ts";

describe("labelWidths", () => {
  const label = (center: number, least: number, wanted = least) => ({ center, least, wanted });

  it("keeps a label that holds its words", () => {
    expect(labelWidths([label(50, 40), label(150, 60)], 300)).toEqual([40, 60]);
  });

  it("gives a label the room its neighbor leaves", () => {
    // 100 between the centers less 16 between the labels, of which 10 are the neighbor's half.
    expect(labelWidths([label(100, 20, 60), label(200, 20)], 400)).toEqual([60, 20]);
    expect(labelWidths([label(100, 20, 300), label(200, 20)], 400)).toEqual([148, 20]);
  });

  it("halves the room between two labels that both want it", () => {
    expect(labelWidths([label(100, 10, 80), label(150, 10, 80)], 400)).toEqual([34, 34]);
    // One that wants less than half leaves the rest to the other.
    expect(labelWidths([label(100, 10, 80), label(150, 10, 20)], 400)).toEqual([48, 20]);
  });

  it("stops at the edges of the chart", () => {
    expect(labelWidths([label(20, 10, 80)], 400)).toEqual([32]);
    expect(labelWidths([label(380, 10, 80)], 400)).toEqual([32]);
  });
});

// biome-ignore lint/suspicious/noExplicitAny: the R package's ECharts bundle carries no types.
function loadECharts(): any {
  const path = new URL("../../r/inst/htmlwidgets/lib/echarts/echarts.min.js", import.meta.url)
    .pathname;
  if (!existsSync(path)) return null;
  const require = createRequire(import.meta.url);
  delete require.cache[path];
  return require(path);
}
const echarts = loadECharts();

describe.skipIf(!echarts)("fitSankey", () => {
  const members = { source: "from", target: "to", value: "n", orientation: "vertical" } as const;
  const trial = {
    from: ["Screened", "Screened", "Eligible", "Eligible", "Eligible", "Eligible"],
    to: [
      "Eligible",
      "Excluded participants",
      "Completed follow-up",
      "Withdrew consent",
      "Lost to follow-up",
      "Adverse event",
    ],
    n: [300, 60, 270, 8, 12, 10],
  };
  // Both narrow nodes stand side by side at the right end of their layer.
  const pair = {
    from: ["Start", "Start", "Start", "Start"],
    to: ["Continued", "Transferred", "Discontinued", "Unclassifiable"],
    n: [200, 200, 3, 3],
  };
  const draw = (
    columns: Record<string, unknown[]>,
    width: number,
    config = {},
    lib: typeof echarts = echarts,
  ) => {
    const option = buildSankeyOption({ columns }, { ...members, ...config });
    const chart = lib.init(null, themeOption(lightThemeTokens({})), {
      renderer: "svg",
      ssr: true,
      width,
      height: 420,
    });
    chart.setOption({ ...option, animation: false });
    const refit = () => {
      fitChart(lib, chart, { type: "sankey", option, members: {} });
      chart.renderToSVGString();
    };
    refit();
    return { chart, refit };
  };
  // biome-ignore lint/suspicious/noExplicitAny: ECharts' model API has no published types.
  const seriesOf = (chart: any) => chart.getModel().getSeriesByIndex(0);
  /** The drawn lines of each node's label, with their boxes on the chart. */
  // biome-ignore lint/suspicious/noExplicitAny: as above.
  const linesOf = (chart: any) => {
    const data = seriesOf(chart).getData();
    const lines: { node: string; text: string; left: number; right: number; y: number }[] = [];
    for (let i = 0; i < data.count(); i++) {
      for (const line of data.getItemGraphicEl(i).getTextContent().childrenRef()) {
        if (line.type !== "tspan") continue;
        const box = line.getBoundingRect().clone();
        box.applyTransform(line.getComputedTransform());
        lines.push({
          node: data.getName(i),
          text: line.style.text.trim(),
          left: box.x,
          right: box.x + box.width,
          y: box.y,
        });
      }
    }
    return lines;
  };
  // biome-ignore lint/suspicious/noExplicitAny: as above.
  const expectClear = (chart: any) => {
    const lines = linesOf(chart);
    for (const a of lines) {
      expect(a.left).toBeGreaterThanOrEqual(0);
      expect(a.right).toBeLessThanOrEqual(chart.getWidth());
      for (const b of lines) {
        if (a.node === b.node || Math.abs(a.y - b.y) > 8) continue;
        expect(Math.min(a.right, b.right) - Math.max(a.left, b.left)).toBeLessThanOrEqual(0);
      }
    }
  };
  // biome-ignore lint/suspicious/noExplicitAny: as above.
  const isWhole = (chart: any, names: readonly string[]) =>
    names.every(
      (name) =>
        linesOf(chart)
          .filter((line) => line.node === name)
          .map((line) => line.text)
          .join(" ") === name,
    );

  it("breaks no word over nodes narrower than their words", () => {
    const { chart } = draw(trial, 900);
    expect(isWhole(chart, ["Screened", "Eligible", ...trial.to])).toBe(true);
    expectClear(chart);
  });

  it("breaks no word in a font of the theme that is wider than the default one", () => {
    // Node measures every font alike, so a copy of ECharts takes its widths from here.
    const lib = loadECharts();
    lib.setPlatformAPI({
      measureText: (text: string, font: string) => {
        const size = Number.parseFloat(font.match(/([\d.]+)px/)?.[1] ?? "12");
        const kerning = 0.3 * (text.length - 1);
        return { width: text.length * size * (font.includes("system-ui") ? 0.62 : 0.5) - kerning };
      },
    });
    const { chart } = draw(trial, 1400, {}, lib);
    expect(isWhole(chart, ["Screened", "Eligible", ...trial.to])).toBe(true);
    expectClear(chart);
  });

  it("widens the gap and the margin until every word fits", () => {
    const flow = {
      from: ["Screened", "Screened", "Screened", "Randomized", "Randomized"],
      to: ["Ineligible", "Declined", "Randomized", "Treatment", "Control"],
      n: [310, 140, 550, 275, 275],
    };
    const outcomes = ["Completed", "Withdrew", "Lost to follow-up"];
    for (const [arm, n] of [
      ["Treatment", [228, 30, 17]],
      ["Control", [232, 25, 18]],
    ] as const) {
      flow.from.push(arm, arm, arm);
      flow.to.push(...outcomes);
      flow.n.push(...n);
    }
    const lib = loadECharts();
    lib.setPlatformAPI({
      measureText: (text: string) => {
        const letter = (char: string) => {
          if (/[ il]/.test(char)) return 3.4;
          if (/[frt]/.test(char)) return 5.3;
          if (char === "-") return 6;
          if (char === "W") return 14;
          return /[mw]/.test(char) ? 11.5 : /[A-Z]/.test(char) ? 9.8 : 8.1;
        };
        return { width: Array.from(text, letter).reduce((sum, width) => sum + width, 0) };
      },
    });
    const { chart, refit } = draw(flow, 900, { node_align: "left" }, lib);
    for (let width = 640; width <= 700; width += 1) {
      chart.resize({ width, height: 420 });
      refit();
      expect(isWhole(chart, [...flow.from, ...flow.to]), `${width} pixels`).toBe(true);
      expectClear(chart);
    }
  });

  it("breaks no word with a letter outside ASCII", () => {
    const names = ["Größe übermäßig", "Äquivalenz", "Überprüfung"];
    const lib = loadECharts();
    lib.setPlatformAPI({
      measureText: (text: string) => ({ width: text === "国" ? 14 : 7 * text.length }),
    });
    const { chart } = draw({ from: ["A", "A", "A"], to: names, n: [200, 3, 3] }, 900, {}, lib);
    expect(isWhole(chart, names)).toBe(true);
    expectClear(chart);
  });

  it("breaks a label without spaces between its letters where a narrow chart holds it", () => {
    const names = ["追跡不能となった参加者", "同意を撤回した参加者", "試験を完了した参加者"];
    const { chart } = draw({ from: ["A", "A", "A"], to: names, n: [3, 3, 200] }, 390);
    for (const name of names) {
      const lines = linesOf(chart).filter((line) => line.node === name);
      expect(lines.map((line) => line.text).join("")).toBe(name);
    }
    expect(linesOf(chart).length).toBeGreaterThan(4);
    expectClear(chart);
  });

  it("breaks no word on a page where the renderer measures a font slowly", () => {
    vi.useFakeTimers({ toFake: ["Date"] });
    try {
      const lib = loadECharts();
      lib.setPlatformAPI({
        measureText: (text: string) => {
          vi.setSystemTime(Date.now() + 1);
          let width = 0;
          for (const char of text) width += "fijlrt-".includes(char) ? 4 : 8;
          return { width };
        },
      });
      // The first slow font keeps its table of widths; each later one has none.
      const style = { text: "a b", font: "10px serif", width: 10, overflow: "break" };
      new lib.graphic.Text({ style }).getBoundingRect();
      const { chart } = draw(trial, 1000, {}, lib);
      expect(isWhole(chart, ["Screened", "Eligible", ...trial.to])).toBe(true);
      expectClear(chart);
    } finally {
      vi.useRealTimers();
    }
  });

  it("gives two adjacent narrow nodes the room that both need", () => {
    const { chart } = draw(pair, 900);
    expect(isWhole(chart, pair.to)).toBe(true);
    expectClear(chart);
  });

  it("keeps the labels apart where a narrow chart breaks their words", () => {
    for (const columns of [trial, pair]) expectClear(draw(columns, 390).chart);
  });

  it("leaves the nodes in place where every word fits", () => {
    const { chart } = draw({ from: ["A", "A"], to: ["B", "C"], n: [1, 1] }, 600);
    expect(seriesOf(chart).get("nodeGap")).toBe(8);
    expect(seriesOf(chart).get("right")).toBe(12);
    // Labels that wrap to their nodes stand closer than those that outgrow them.
    const names = ["Alpha beta gamma delta", "Alpha beta gamma epsilon", "Alpha beta gamma zeta"];
    const wrapped = draw({ from: ["A", "A", "A"], to: names, n: [1, 1, 1] }, 300);
    expect(seriesOf(wrapped.chart).get("nodeGap")).toBe(8);
  });

  it("returns to the same layout after a narrower size", () => {
    const { chart, refit } = draw(trial, 900);
    const wide = linesOf(chart);
    chart.resize({ width: 390, height: 420 });
    refit();
    chart.resize({ width: 900, height: 420 });
    refit();
    expect(linesOf(chart)).toEqual(wide);
  });

  it("keeps the gap that the config sets", () => {
    const { chart } = draw(pair, 900, { node_gap: 5 });
    expect(seriesOf(chart).get("nodeGap")).toBe(5);
    expectClear(chart);
  });
});
