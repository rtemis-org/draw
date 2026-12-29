import { existsSync, readFileSync } from "node:fs";
import { createRequire } from "node:module";
import { A3 } from "@rtemis/a3";
import { describe, expect, it } from "vitest";
import { a3SurfaceHints, buildA3Option } from "../src/charts/a3/config.ts";
import { buildBarOption } from "../src/charts/bar/config.ts";
import { buildBoxplotOption } from "../src/charts/boxplot/config.ts";
import { buildLineOption } from "../src/charts/line/config.ts";
import { buildScatterOption, scatterAspect } from "../src/charts/scatter/config.ts";
import { buildTimeSeriesOption } from "../src/charts/timeseries/config.ts";
import { FIT_EVENTS, fit as fitChart, fitState } from "../src/layout/fit.ts";
import { COLOR_KEY_TITLE_ID, SIZE_KEY_ID } from "../src/layout/keys.ts";
import { paintedExtent } from "../src/layout/measure.ts";
import { HEADER_GAP, sideMargin } from "../src/shared/layout.ts";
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

  it("moves the zoom slider to the other axis when a host replaces the zooms", () => {
    const table = { columns: { g: ["a", "b"], v: [1, 2] } };
    const bars = (horizontal: boolean) =>
      buildBarOption(table, { x: "g", y: "v", horizontal, zoom: true }) as Record<string, unknown>;
    const chart = render(bars(false));
    const orients = () => {
      const found: string[] = [];
      const query = { mainType: "dataZoom", subType: "slider" };
      chart.getModel().eachComponent(query, (zoom: { getOrient(): string }) => {
        found.push(zoom.getOrient());
      });
      return found;
    };
    expect(orients()).toEqual(["horizontal"]);
    const replaceMerge = ["dataZoom", "grid", "xAxis", "yAxis", "series"];
    chart.setOption(bars(true), { replaceMerge });
    expect(orients()).toEqual(["vertical"]);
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

interface KeyElement {
  readonly left: number;
  readonly top: number;
  readonly shape: { readonly r: number };
}

/** The options of the color scale's title, of the size key, and of the key's first circle. */
// biome-ignore lint/suspicious/noExplicitAny: ECharts is untyped here.
function keyElements(chart: any): Record<"color" | "size" | "circle", KeyElement> {
  const { elements } = chart.getOption().graphic[0];
  const find = (id: string) => elements.find((e: { id: string }) => e.id === id);
  return {
    color: find(COLOR_KEY_TITLE_ID),
    size: find(SIZE_KEY_ID),
    circle: find(`${SIZE_KEY_ID}-circle-0`),
  };
}

/** The drawn labels of the x axis from left to right, each with its extent. */
// biome-ignore lint/suspicious/noExplicitAny: ECharts is untyped here.
function tickLabels(chart: any): { text: string; left: number; right: number }[] {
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

  it("labels every category, level or turned, and leaves out labels at even steps", () => {
    const names = (n: number) => Array.from({ length: n }, (_, i) => `Category ${i + 1}`);
    const years = Array.from({ length: 100 }, (_, i) => String(1926 + i));
    const placed = (x: string[], width: number, config: object = {}, axisLabel?: object) => {
      const y = x.map((_, i) => i + 1);
      const data = { columns: { x, y } };
      const cells = x.map((variable, i) => {
        const stats = [i, i, i, i, i] as const;
        return { variable, level: null, stats, n: 1, range: [i, i] as const };
      });
      // biome-ignore lint/suspicious/noExplicitAny: an option's members are read untyped.
      const options: Record<string, any> = {
        bar: buildBarOption(data, { x: "x", y: "y", ...config }),
        line: buildLineOption(data, { x: "x", y: "y", ...config }),
        boxplot: buildBoxplotOption({ variables: x, cells }, config),
      };
      return Object.entries(options).flatMap(([type, option]) => {
        if (axisLabel) option.xAxis = { ...option.xAxis, axisLabel };
        const chart = narrow(option, width);
        return [
          { type, option },
          { type, option, members: members("top") },
        ].map((context) => {
          const first = fitChart(echarts, chart, context).state;
          expect(fitChart(echarts, chart, context).state).toBe(first);
          const { interval, rotate } = chart.getModel().getComponent("xAxis").get("axisLabel");
          const shown = tickLabels(chart).filter((l) => x.includes(l.text)).length;
          return `${interval ?? "auto"} ${rotate ?? 0} ${shown === x.length ? "all" : "some"}`;
        });
      });
    };
    const every = (state: string) => Array(6).fill(state);
    expect(placed(names(4), 600)).toEqual(every("0 0 all"));
    expect(placed(names(12), 600)).toEqual(every("0 90 all"));
    const diagonal = { category_label_angle: 45 };
    expect(placed(names(4), 600, diagonal)).toEqual(every("0 0 all"));
    expect(placed(names(12), 600, diagonal)).toEqual(every("0 45 all"));
    // Turned lines stand closer at 90 degrees.
    expect(placed(names(33), 600)).toEqual(every("0 90 all"));
    expect(placed(names(33), 600, diagonal)).toEqual(every("auto 45 some"));
    expect(placed(names(60), 600)).toEqual(every("auto 90 some"));
    expect(placed(years, 600)).toEqual(every("auto 0 some"));
    // The option's own placement stays.
    expect(placed(names(12), 600, {}, { rotate: 60 })).toEqual(every("auto 60 all"));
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
        const labels = tickLabels(chart);
        expect(labels.length).toBeGreaterThan(1);
        expect(labels.map((l) => l.text)).toContain("2026");
        for (const [i, label] of labels.entries()) {
          if (i > 0) expect(label.left).toBeGreaterThan(labels[i - 1]?.right ?? 0);
        }
      }
      chart.resize({ width: 900, height: 640 });
      fitChart(echarts, chart, { type, option });
      expect(chart.getOption().xAxis[0].splitNumber).toBe(6);
      chart.dispose();
    }
  });

  it("labels the first date of a chart where it is a tick, and leaves it out where not", () => {
    const months = (day: number) => {
      const dates = Array.from({ length: 153 }, (_, i) =>
        new Date(Date.UTC(2025, 4, day + i)).toISOString().slice(0, 10),
      );
      const data = {
        columns: { date: dates, value: dates.map((_, i) => i % 7) },
        types: { date: "time" as const },
      };
      const option = buildTimeSeriesOption(data, { x: "date", y: ["value"] });
      const chart = narrow(option, 700);
      fitChart(echarts, chart, { type: "timeseries", option, members: members("top") });
      const labels = tickLabels(chart).map((label) => label.text);
      chart.dispose();
      return labels;
    };
    expect(months(1)).toEqual(["May", "Jun", "Jul", "Aug", "Sep"]);
    expect(months(12)[0]).toBe("Jun");
  });

  const ages = Array.from({ length: 60 }, (_, i) => i);
  const aged = {
    columns: {
      age: ages,
      crp: ages.map((i) => 10 + ((i * 37) % 51)),
      bmi: ages.map((i) => 18 + ((i * 7) % 20)),
      count: ages.map((i) => i * 50_000),
    },
  };
  // biome-ignore lint/suspicious/noExplicitAny: ECharts is untyped here.
  const area = (chart: any) =>
    chart.getModel().getComponent("grid").coordinateSystem.getRect() as {
      x: number;
      y: number;
      width: number;
      height: number;
    };

  it("narrows the default side margins with the surface, and keeps a margin that is set", () => {
    const option = buildScatterOption(aged, { x: "age", y: "crp" }, { animation: false });
    const context = { type: "scatter", option, members: members("top") };
    const chart = narrow(option);
    const margins = () => {
      const { left, right, top, bottom } = chart.getOption().grid[0];
      return [left, right, top, bottom];
    };
    for (const [width, side] of [
      [290, 8],
      [480, 25],
      [900, 36],
      [290, 8],
    ] as const) {
      chart.resize({ width, height: 640 });
      fitChart(echarts, chart, context);
      expect(margins()).toEqual([side, side, 36, 36]);
    }
    chart.dispose();
    const set = buildScatterOption(aged, { x: "age", y: "crp", margin_left: 36 });
    const kept = narrow(set);
    fitChart(echarts, kept, { ...context, option: set });
    const [grid] = kept.getOption().grid;
    expect([grid.left, grid.right]).toEqual([36, sideMargin(kept.getWidth())]);
    kept.dispose();
  });

  it("moves only the side whose margin is set", () => {
    const plot = (margins: object) => {
      const config = { x: "age", y: "crp", xlab: "Age", ylab: "CRP", ...margins };
      const option = buildScatterOption(aged, config, { animation: false });
      const chart = narrow(option);
      chart.resize({ width: 700, height: 420 });
      fitChart(echarts, chart, { type: "scatter", option, members: members("right") });
      const { x, y, width, height } = chart
        .getModel()
        .getComponent("grid")
        .coordinateSystem.getRect();
      chart.dispose();
      return [x, y, 700 - x - width, 420 - y - height].map(Math.round);
    };
    const [left = 0, top = 0, ...others] = plot({});
    const by = 50;
    expect(plot({ margin_left: 36 + by })).toEqual([left + by, top, ...others]);
    expect(plot({ margin_top: 36 + by })).toEqual([left, top + by, ...others]);
  });

  it("narrows the default margins above and below with the surface, and starts the plot below a title", () => {
    for (const title of [null, "CRP by age"]) {
      const config = { x: "age", y: "crp", title, xlab: "", ylab: "" };
      const option = buildScatterOption(aged, config, { animation: false });
      const chart = narrow(option);
      const fitted = { type: "scatter", option, members: members("top") };
      /** Pixels from the title to the plot. */
      const space = () => {
        const { group } = chart.getViewOfComponentModel(chart.getModel().getComponent("title"));
        const text = paintedExtent(group) as { y: number; height: number };
        const plot = chart.getModel().getComponent("grid").coordinateSystem.getRect();
        return plot.y - text.y - text.height;
      };
      const ends = [130, 230, 640, 130].map((height) => {
        chart.resize({ width: 290, height });
        fitChart(echarts, chart, fitted);
        if (title) expect(Math.abs(space() - HEADER_GAP)).toBeLessThan(1);
        return [title ? null : chart.getOption().grid[0].top, chart.getOption().grid[0].bottom];
      });
      expect(ends).toEqual([8, 23, 36, 8].map((end) => [title ? null : end, end]));
      if (title) {
        const aspect = scatterAspect(option, { square: true });
        fitChart(echarts, chart, { ...fitted, hints: { aspect } });
        expect(Math.abs(space() - HEADER_GAP)).toBeLessThan(1);
      }
      chart.dispose();
    }
  });

  it("gives a short y axis the ticks that its height holds, and labels each of them", () => {
    const option = buildScatterOption(aged, { x: "age", y: "crp" }, { animation: false });
    const context = { type: "scatter", option, members: members("top") };
    const chart = narrow(option);
    // biome-ignore lint/suspicious/noExplicitAny: ECharts is untyped here.
    const labels = (): any[] => {
      // biome-ignore lint/suspicious/noExplicitAny: ECharts is untyped here.
      const found: any[] = [];
      const model = chart.getModel().getComponent("yAxis");
      // biome-ignore lint/suspicious/noExplicitAny: ECharts is untyped here.
      chart.getViewOfComponentModel(model).group.traverse((el: any) => {
        if (el.type !== "text" || el.ignore || !String(el.anid).startsWith("label_")) return;
        const box = el.getBoundingRect().clone();
        box.applyTransform(el.getComputedTransform());
        found.push({ top: box.y, bottom: box.y + box.height, value: Number(el.style.text) });
      });
      return found.sort((a, b) => a.top - b.top);
    };
    const counts = [90, 130, 200, 640, 90].map((height) => {
      chart.resize({ width: 290, height });
      const { state } = fitChart(echarts, chart, context);
      const shown = labels();
      const steps = new Set(shown.slice(1).map((l, i) => shown[i].value - l.value));
      expect(steps.size).toBeLessThanOrEqual(1);
      for (const [i, label] of shown.entries()) {
        if (i > 0) expect(label.top).toBeGreaterThanOrEqual(shown[i - 1].bottom + 2);
      }
      expect(fitChart(echarts, chart, context).state).toBe(state);
      return shown.length;
    });
    expect(counts[0]).toBeGreaterThan(0);
    expect(counts[0]).toBeLessThan(counts[3] as number);
    expect(counts[4]).toBe(counts[0]);
    chart.dispose();
    const set = buildScatterOption(aged, { x: "age", y: "crp" }, { animation: false });
    // biome-ignore lint/suspicious/noExplicitAny: the option's axis is untyped here.
    (set.yAxis as any).splitNumber = 9;
    const kept = narrow(set);
    fitChart(echarts, kept, { ...context, option: set });
    expect(kept.getOption().yAxis[0].splitNumber).toBe(9);
    kept.dispose();
  });

  it("keeps the axis labels of a square chart with keys on the surface at every width", () => {
    const option = buildScatterOption(
      aged,
      { x: "age", y: "crp", color: "bmi", square: true },
      { animation: false },
    );
    const aspect = scatterAspect(option, { square: true });
    const context = { type: "scatter", option, hints: { aspect }, members: members("top") };
    const chart = narrow(option);
    const sizes = [290, 480, 900, 290].map((width) => {
      chart.resize({ width, height: 640 });
      const { state } = fitChart(echarts, chart, context);
      expect(fitChart(echarts, chart, context).state).toBe(state);
      const box = drawnBox(chart, chart.getModel().getComponent("xAxis"));
      expect(box.x + box.width).toBeLessThanOrEqual(width);
      expect(box.y + box.height).toBeLessThanOrEqual(640);
      expect(area(chart).width).toBeCloseTo(area(chart).height, 6);
      return area(chart).width;
    });
    expect(sizes[1]).toBeGreaterThan(sizes[0] as number);
    expect(sizes[3]).toBe(sizes[0]);
    chart.dispose();
  });

  it("gives the largest symbol of `size` a twelfth of the plot's width, up to 30 pixels", () => {
    const option = buildScatterOption(
      aged,
      { x: "age", y: "crp", size: "bmi" },
      { animation: false },
    );
    for (const position of ["top", "right"]) {
      const chart = narrow(option);
      const context = { type: "scatter", option, members: members(position) };
      const diameters = [290, 480, 900, 290].map((width) => {
        chart.resize({ width, height: 640 });
        const { state } = fitChart(echarts, chart, context);
        expect(fitChart(echarts, chart, context).state).toBe(state);
        const data = chart.getModel().getSeriesByIndex(0).getData();
        const drawn = Math.max(...ages.map((i) => data.getItemVisual(i, "symbolSize")));
        // The key at the drawn diameters leaves the plot slightly wider.
        expect(drawn).toBeLessThanOrEqual(Math.min(30, Math.round(area(chart).width / 12)));
        expect(drawn).toBeGreaterThanOrEqual(Math.min(30, area(chart).width / 12 - 2));
        // The size key's largest value is 35, the column's 37.
        expect(2 * keyElements(chart).circle.shape.r).toBeCloseTo(drawn * Math.sqrt(35 / 37), 6);
        return drawn;
      });
      expect(diameters[0]).toBeLessThanOrEqual(20);
      expect(diameters[2]).toBe(30);
      expect(diameters[3]).toBe(diameters[0]);
      chart.dispose();
    }
  });

  it("sizes the symbols of a series that the legend hides", () => {
    const grouped = { columns: { ...aged.columns, arm: ages.map((i) => (i % 2 ? "a" : "b")) } };
    const option = buildScatterOption(grouped, { x: "age", y: "crp", size: "bmi", group: "arm" });
    const chart = narrow(option);
    const context = { type: "scatter", option, members: members("top") };
    chart.dispatchAction({ type: "legendUnSelect", name: "a" });
    fitChart(echarts, chart, context);
    const sizes = chart
      .getOption()
      .series.map((s: { symbolSize: { largest: number } }) => s.symbolSize.largest);
    expect(new Set(sizes).size).toBe(1);
    expect(sizes[0]).toBeLessThan(30);
    chart.dispose();
  });

  it("draws the symbols of `size` at the diameters that `point_size` sets", () => {
    const option = buildScatterOption(aged, { x: "age", y: "crp", size: "bmi", point_size: 6 });
    const chart = narrow(option);
    fitChart(echarts, chart, { type: "scatter", option, members: members("top") });
    const data = chart.getModel().getSeriesByIndex(0).getData();
    expect(Math.max(...ages.map((i) => data.getItemVisual(i, "symbolSize")))).toBe(30);
    chart.dispose();
  });

  it("leaves a gap between the labels of a numeric axis", () => {
    for (const x of ["age", "count"]) {
      for (const width of [180, 230, 290]) {
        const option = buildScatterOption(aged, { x, y: "crp", size: "bmi" });
        const chart = narrow(option, width);
        const context = { type: "scatter", option, members: members("right") };
        fitChart(echarts, chart, context);
        const drawn = tickLabels(chart);
        for (const [i, { left }] of drawn.entries()) {
          if (i > 0) expect(left - (drawn[i - 1]?.right ?? 0)).toBeGreaterThanOrEqual(4);
        }
        chart.resize({ width: 900, height: 640 });
        fitChart(echarts, chart, context);
        expect(chart.getOption().xAxis[0].splitNumber).toBe(5);
        chart.dispose();
      }
    }
  });

  it("leaves nothing to move for a second pass", () => {
    for (const width of [290, 480, 900]) {
      for (const position of ["top", "right", "bottom", "left"]) {
        const chart = narrow(keyed, width);
        const context = { type: "scatter", option: keyed, members: members(position) };
        const { state } = fitChart(echarts, chart, context);
        expect(fitChart(echarts, chart, context).state).toBe(state);
        chart.dispose();
      }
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
