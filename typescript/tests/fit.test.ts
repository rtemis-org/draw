import { existsSync, readFileSync } from "node:fs";
import { createRequire } from "node:module";
import { A3 } from "@rtemis/a3";
import { describe, expect, it } from "vitest";
import { a3SurfaceHints, buildA3Option } from "../src/charts/a3/config.ts";
import { buildBarOption } from "../src/charts/bar/config.ts";
import { buildLineOption } from "../src/charts/line/config.ts";
import { buildScatterOption } from "../src/charts/scatter/config.ts";
import { buildTimeSeriesOption } from "../src/charts/timeseries/config.ts";
import { FIT_EVENTS, fit as fitChart, fitState } from "../src/layout/fit.ts";
import { COLOR_KEY_TITLE_ID, SIZE_KEY_ID } from "../src/layout/keys.ts";
import { registerRenderers } from "../src/shared/renderers.ts";

// biome-ignore lint/suspicious/noExplicitAny: the R package's ECharts bundle carries no types.
function loadECharts(): any {
  const path = new URL("../../r/inst/htmlwidgets/lib/echarts/echarts.min.js", import.meta.url)
    .pathname;
  return existsSync(path) ? createRequire(import.meta.url)(path) : null;
}

const echarts = loadECharts();
if (echarts) registerRenderers(echarts);

function render(option: Record<string, unknown>) {
  const chart = echarts.init(null, null, { renderer: "svg", ssr: true, width: 600, height: 400 });
  chart.setOption({ ...option, animation: false });
  return chart;
}

const bar = buildBarOption(
  { columns: { g: ["A", "B", "A", "B"], u: [3, 7, 2, 5], s: ["f", "f", "m", "m"] } },
  { x: "g", y: "u", group: "s" },
);

describe.skipIf(!echarts)("fit", () => {
  it("returns the state it leaves, and a second pass leaves it unchanged", () => {
    const chart = render(bar);
    const first = fitChart(echarts, chart, { type: "bar", option: bar });
    expect(first.state).toBe(fitState(chart));
    expect(fitChart(echarts, chart, { type: "bar", option: bar }).state).toBe(first.state);
    chart.dispose();
  });

  it("aligns a centered legend row with the plot area", () => {
    const chart = render(bar);
    fitChart(echarts, chart, { type: "bar", option: bar });
    const grid = chart.getModel().getComponent("grid").coordinateSystem.getRect();
    const legend = chart.getModel().getComponent("legend");
    const box = chart.getViewOfComponentModel(legend).group.getBoundingRect();
    const left = chart.getOption().legend[0].left as number;
    expect(left + box.width / 2).toBeCloseTo(grid.x + grid.width / 2, 0);
    chart.dispose();
  });

  it("aligns the legend with the plot area with legend members too", () => {
    for (const placement of ["outside", "inside"]) {
      const chart = render(bar);
      fitChart(echarts, chart, {
        type: "bar",
        option: bar,
        members: { position: "top", placement },
      });
      const grid = chart.getModel().getComponent("grid").coordinateSystem.getRect();
      const legend = chart.getModel().getComponent("legend");
      const group = chart.getViewOfComponentModel(legend).group;
      const box = group.getBoundingRect().clone();
      box.applyTransform(group.getComputedTransform());
      expect(box.x + box.width / 2).toBeCloseTo(grid.x + grid.width / 2, 0);
      if (placement === "outside") expect(box.y + box.height).toBeLessThanOrEqual(grid.y);
      chart.dispose();
    }
  });

  it("fits an A3 diagram without legend members: the rail sets the right margin", () => {
    const doc = new A3(
      JSON.parse(readFileSync(new URL("./fixtures/mapt.a3.json", import.meta.url), "utf8")),
    ).toData();
    const option = buildA3Option(doc, { n_per_row: 21 }) as unknown as Record<string, unknown>;
    const chart = render(option);
    const hints = { ...a3SurfaceHints(doc, { n_per_row: 21 }), autoGrid: true, legendGap: 24 };
    fitChart(echarts, chart, { type: "a3", option, hints: { a3: hints } });
    const legend = chart.getModel().getComponent("legend");
    const rail = chart.getViewOfComponentModel(legend).group.getBoundingRect().width;
    const legendRight = (option.legend as { right: number }).right;
    expect(chart.getOption().grid[0].right).toBeCloseTo(legendRight + rail + 24, 5);
    chart.dispose();
  });

  it("returns no height for a chart without an A3 surface", () => {
    const chart = render(bar);
    expect(fitChart(echarts, chart, { type: "bar", option: bar, members: {} }).height).toBe(
      undefined,
    );
    chart.dispose();
  });

  it("places a scatter chart's keys on the side the host asks for", () => {
    const option = buildScatterOption(
      { columns: { x: [1, 2, 3, 4], y: [2, 1, 4, 3], c: [0, 1, 2, 3] } },
      { x: "x", y: "y", color: "c" },
    );
    const right = render(option);
    fitChart(echarts, right, { type: "scatter", option });
    const left = render(option);
    fitChart(echarts, left, {
      type: "scatter",
      option,
      placement: { side: "left", inside: false },
    });
    const scaleLeft = (chart: typeof right) => chart.getOption().visualMap[0].left as number;
    expect(scaleLeft(left)).toBeLessThan(scaleLeft(right));
    right.dispose();
    left.dispose();
  });

  it("leaves a chart that lays out its own legend as built", () => {
    const chart = render(bar);
    const before = JSON.stringify(chart.getOption().legend);
    fitChart(echarts, chart, { type: "a3", option: bar });
    expect(JSON.stringify(chart.getOption().legend)).toBe(before);
    chart.dispose();
  });

  it("names the events after which a host fits again", () => {
    expect(FIT_EVENTS).toEqual(["legendselectchanged", "legendscroll", "datazoom", "restore"]);
  });
});

const DAY = 86_400_000;
const visits = Array.from({ length: 44 }, (_, i) => Date.UTC(2025, 10, 20) + i * 7 * DAY);
const dated = {
  columns: {
    visit: visits,
    crp: visits.map((_, i) => 5 + ((i * 37) % 50)),
    age: visits.map((_, i) => 20 + ((i * 13) % 69)),
    bmi: visits.map((_, i) => 17 + ((i * 7) % 16)),
  },
  types: { visit: "time" as const },
};

// biome-ignore lint/suspicious/noExplicitAny: ECharts is untyped here.
function drawnBox(chart: any, component: any) {
  const { group } = chart.getViewOfComponentModel(component);
  const box = group.getBoundingRect().clone();
  box.applyTransform(group.getComputedTransform());
  return box;
}

/** The options of the color scale's title and of the size key. */
// biome-ignore lint/suspicious/noExplicitAny: ECharts is untyped here.
function keyElements(chart: any): Record<"color" | "size", { left: number; top: number }> {
  const { elements } = chart.getOption().graphic[0];
  const find = (id: string) => elements.find((e: { id: string }) => e.id === id);
  return { color: find(COLOR_KEY_TITLE_ID), size: find(SIZE_KEY_ID) };
}

/** The drawn labels of the x axis from left to right, each with its extent. */
// biome-ignore lint/suspicious/noExplicitAny: ECharts is untyped here.
function dateLabels(chart: any): { text: string; left: number; right: number }[] {
  const labels: { text: string; left: number; right: number }[] = [];
  const axis = chart.getModel().getComponent("xAxis");
  // biome-ignore lint/suspicious/noExplicitAny: ECharts is untyped here.
  chart.getViewOfComponentModel(axis).group.traverse((el: any) => {
    if (el.type !== "text" || el.ignore || !String(el.anid).startsWith("label_")) return;
    const box = el.getBoundingRect().clone();
    box.applyTransform(el.getComputedTransform());
    const text = String(el.style.text).replace(/\{\w+\|(.*)\}/, "$1");
    labels.push({ text, left: box.x, right: box.x + box.width });
  });
  return labels.sort((a, b) => a.left - b.left);
}

describe.skipIf(!echarts)("a narrow chart", () => {
  const narrow = (option: Record<string, unknown>, width = 290) => {
    const chart = echarts.init(null, null, { renderer: "svg", ssr: true, width, height: 640 });
    chart.setOption(option);
    return chart;
  };
  const keyed = buildScatterOption(
    dated,
    { x: "visit", y: "crp", color: "age", size: "bmi", title: "CRP by visit" },
    { animation: false },
  );
  const members = (position: string) => ({ position, placement: "outside" });

  it("puts the size key below the color scale where a row of both is too wide", () => {
    for (const position of ["top", "bottom"]) {
      const chart = narrow(keyed);
      const context = { type: "scatter", option: keyed, members: members(position) };
      const { state } = fitChart(echarts, chart, context);
      const scale = drawnBox(chart, chart.getModel().getComponent("visualMap"));
      const key = drawnBox(chart, chart.getModel().getComponent("graphic"));
      expect(scale.x).toBeGreaterThanOrEqual(0);
      expect(scale.x + scale.width).toBeLessThanOrEqual(290);
      expect(key.x).toBeGreaterThanOrEqual(0);
      expect(key.x + key.width).toBeLessThanOrEqual(290);
      const { color, size } = keyElements(chart);
      expect(size.left).toBe(color.left);
      expect(size.top).toBeGreaterThan(scale.y + scale.height);
      expect(fitChart(echarts, chart, context).state).toBe(state);
      chart.dispose();
    }
  });

  it("keeps both keys in one row where the chart holds it", () => {
    const chart = narrow(keyed, 600);
    fitChart(echarts, chart, { type: "scatter", option: keyed, members: members("top") });
    const { color, size } = keyElements(chart);
    expect(size.top).toBe(color.top);
    expect(size.left).toBeGreaterThan(color.left);
    chart.dispose();
  });

  it("reserves the keys' space from the default margin, not from the builder's static column", () => {
    expect((keyed.grid as { right: number }).right).toBe(100);
    for (const position of ["top", "right"]) {
      const chart = narrow(keyed, 600);
      const context = { type: "scatter", option: keyed, members: members(position) };
      fitChart(echarts, chart, context);
      fitChart(echarts, chart, context);
      const { right } = chart.getOption().grid[0];
      const set = buildScatterOption(
        dated,
        {
          ...{ x: "visit", y: "crp", color: "age", size: "bmi", title: "CRP by visit" },
          ...{ margin_top: 36, margin_right: 36, margin_bottom: 36, margin_left: 36 },
        },
        { animation: false },
      );
      const authored = narrow(set, 600);
      fitChart(echarts, authored, { ...context, option: set });
      expect(right).toBe(authored.getOption().grid[0].right);
      if (position === "top") expect(right).toBe(36);
      chart.dispose();
      authored.dispose();
    }
  });

  it("labels a date axis without overlap, the year among the labels", () => {
    const options = {
      scatter: buildScatterOption(dated, { x: "visit", y: "crp" }),
      line: buildLineOption(dated, { x: "visit", y: "crp" }),
      timeseries: buildTimeSeriesOption(dated, { x: "visit", y: ["crp"] }),
    };
    for (const [type, option] of Object.entries(options)) {
      const chart = narrow(option);
      for (const context of [
        { type, option },
        { type, option, members: members("top") },
      ]) {
        fitChart(echarts, chart, context);
        const labels = dateLabels(chart);
        expect(labels.length).toBeGreaterThan(1);
        expect(labels.map((l) => l.text)).toContain("2026");
        for (const [i, label] of labels.entries()) {
          if (i > 0) expect(label.left).toBeGreaterThan(labels[i - 1]?.right ?? 0);
        }
      }
      chart.resize({ width: 900 });
      fitChart(echarts, chart, { type, option });
      expect(chart.getOption().xAxis[0].splitNumber).toBe(6);
      chart.dispose();
    }
  });

  it("keeps the number of tick intervals that the option sets", () => {
    const built = buildScatterOption(dated, { x: "visit", y: "crp" });
    const option = { ...built, xAxis: { ...(built.xAxis as object), splitNumber: 3 } };
    const chart = narrow(option);
    fitChart(echarts, chart, { type: "scatter", option });
    expect(chart.getOption().xAxis[0].splitNumber).toBe(3);
    chart.dispose();
  });
});
