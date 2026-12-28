import { existsSync } from "node:fs";
import { createRequire } from "node:module";
import { describe, expect, it } from "vitest";
import {
  buildSurvivalOption,
  type SurvivalChartConfig,
  type SurvivalData,
} from "../src/charts/survival/config.ts";
import { clearest } from "../src/charts/survival/fit.ts";
import { fit as fitChart } from "../src/layout/fit.ts";
import { registerRenderers } from "../src/shared/renderers.ts";

interface Box {
  x: number;
  y: number;
  width: number;
  height: number;
}
const isOver = (a: Box, b: Box) =>
  a.x < b.x + b.width && b.x < a.x + a.width && a.y < b.y + b.height && b.y < a.y + a.height;

describe("clearest", () => {
  const bounds = { x: 0, y: 0, width: 100, height: 100 };
  const box = (x: number, y: number) => ({ x, y, width: 10, height: 10 });

  it("takes the first box that covers nothing, and otherwise the one that covers least", () => {
    expect(clearest([box(0, 0), box(20, 0), box(40, 0)], [box(5, 5)], bounds)).toBe(1);
    expect(clearest([box(0, 0), box(4, 0)], [box(-5, 0), box(12, 0)], bounds)).toBe(1);
  });

  it("covers a line before another label", () => {
    const label = { ...box(8, 0), weight: 10 };
    expect(clearest([box(0, 0), box(20, 0)], [label, { ...box(20, 0), width: 5 }], bounds)).toBe(1);
  });

  it("keeps within the bounds first", () => {
    expect(clearest([box(95, 0), box(50, 0)], [box(52, 2)], bounds)).toBe(1);
  });
});

// biome-ignore lint/suspicious/noExplicitAny: the R package's ECharts bundle carries no types.
function loadECharts(): any {
  const path = new URL("../../r/inst/htmlwidgets/lib/echarts/echarts.min.js", import.meta.url)
    .pathname;
  return existsSync(path) ? createRequire(import.meta.url)(path) : null;
}
const echarts = loadECharts();
if (echarts) registerRenderers(echarts);

/** Two arms with medians of 23 and 31 weeks, which are close on an axis of 161. */
const arms: SurvivalData = {
  curves: [
    {
      name: "maintained",
      time: [0, 9, 13, 18, 23, 28, 31, 34, 45, 48, 161],
      survival: [1, 0.91, 0.82, 0.72, 0.61, 0.61, 0.49, 0.37, 0.37, 0.18, 0.18],
    },
    {
      name: "not maintained",
      time: [0, 5, 8, 12, 16, 23, 27, 30, 33, 43, 45],
      survival: [1, 0.83, 0.67, 0.58, 0.58, 0.49, 0.39, 0.29, 0.19, 0.1, 0],
    },
  ],
  risk: {
    time: [0, 50, 100, 150],
    counts: [
      [11, 1, 1, 1],
      [12, 0, 0, 0],
    ],
  },
};

describe.skipIf(!echarts)("the labels of a drawn survival chart", () => {
  const draw = (config: SurvivalChartConfig, width: number) => {
    const option = buildSurvivalOption(arms, config);
    const chart = echarts.init(null, null, { renderer: "svg", ssr: true, width, height: 420 });
    chart.setOption({ ...option, animation: false });
    const refit = () =>
      fitChart(echarts, chart, {
        type: "survival",
        option,
        members: { position: "top", placement: "outside" },
      });
    refit();
    chart.renderToSVGString();
    return { chart, refit };
  };
  /** The boxes of the drawn texts of every series, by text. */
  // biome-ignore lint/suspicious/noExplicitAny: ECharts' model API has no published types.
  const texts = (chart: any): { text: string; box: Box }[] => {
    const found: { text: string; box: Box }[] = [];
    // biome-ignore lint/suspicious/noExplicitAny: as above.
    const add = (el: any) => {
      if (el?.type !== "text" || !el.style.text) return;
      const box = el.getBoundingRect().clone();
      box.applyTransform(el.getComputedTransform());
      found.push({ text: el.style.text, box });
    };
    // biome-ignore lint/suspicious/noExplicitAny: as above.
    chart.getModel().eachSeries((model: any) => {
      // biome-ignore lint/suspicious/noExplicitAny: as above.
      chart.getViewOfSeriesModel(model).group.traverse((el: any) => {
        add(el);
        add(el.getTextContent?.());
      });
    });
    return found;
  };
  /** The boxes of the lines of the step series, 2 pixels thick. */
  // biome-ignore lint/suspicious/noExplicitAny: as above.
  const lines = (chart: any): Box[] => {
    const boxes: Box[] = [];
    // biome-ignore lint/suspicious/noExplicitAny: as above.
    chart.getModel().eachSeriesByType("line", (model: any) => {
      if (!model.get("step")) return;
      // biome-ignore lint/suspicious/noExplicitAny: as above.
      chart.getViewOfSeriesModel(model).group.traverse((el: any) => {
        if (el.type !== "ec-polyline") return;
        const p = el.shape.points as number[];
        for (let i = 2; i < p.length; i += 2) {
          const [ax, ay, bx, by] = [p[i - 2], p[i - 1], p[i], p[i + 1]] as [
            number,
            number,
            number,
            number,
          ];
          boxes.push({
            x: Math.min(ax, bx) - 1,
            y: Math.min(ay, by) - 1,
            width: Math.abs(ax - bx) + 2,
            height: Math.abs(ay - by) + 2,
          });
        }
      });
    });
    return boxes;
  };

  it("cover no label and no curve, at three widths", () => {
    for (const width of [300, 450, 1000]) {
      const { chart, refit } = draw({ landmarks: [24] }, width);
      const labels = texts(chart).filter(({ text }) => /^Median|%$/.test(text));
      expect(labels.map(({ text }) => text).sort()).toEqual([
        "49%",
        "61%",
        "Median 23",
        "Median 31",
      ]);
      labels.forEach(({ box }, i) => {
        for (const other of labels.slice(i + 1)) expect(isOver(box, other.box)).toBe(false);
      });
      for (const { text, box } of labels.filter((label) => label.text.endsWith("%"))) {
        // The box holds a blank pixel above and below the digits.
        const digits = { ...box, y: box.y + 1, height: box.height - 2 };
        expect({ width, text, over: lines(chart).filter((line) => isOver(digits, line)) }).toEqual({
          width,
          text,
          over: [],
        });
      }
      refit();
      chart.renderToSVGString();
      expect(texts(chart).filter(({ text }) => /^Median|%$/.test(text))).toEqual(labels);
      chart.dispose();
    }
  });

  it("leave the margin of the plot and the rotated heading without the names", () => {
    const { chart } = draw({ risk_table: true }, 450);
    const plot = chart.getModel().getComponent("grid").coordinateSystem.getRect() as Box;
    expect(plot.x).toBe(70);
    const heading = texts(chart).find(({ text }) => text === "At risk")?.box as Box;
    expect(heading.height).toBeGreaterThan(heading.width);
    expect(texts(chart).some(({ text }) => text.endsWith("maintained"))).toBe(false);
    chart.dispose();
  });

  it("write the group of each row at risk, whole where it has room", () => {
    for (const width of [300, 450, 1000]) {
      const { chart } = draw({ risk_table: true, show_risk_names: true }, width);
      const drawn = texts(chart);
      const plot = chart.getModel().getComponent("grid").coordinateSystem.getRect() as Box;
      for (const name of ["maintained", "not maintained"]) {
        const row = drawn.find(({ text }) => text === name)?.box as Box;
        expect(row.x).toBeGreaterThanOrEqual(0);
        expect(row.x + row.width).toBeLessThan(plot.x - 6);
        if (width > 300) expect(row.width).toBeGreaterThan(name.length * 4);
      }
      expect(plot.x).toBeLessThanOrEqual(Math.max(70, 0.3 * width));
      const heading = drawn.find(({ text }) => text === "At risk")?.box as Box;
      const names = drawn.filter(({ text }) => text.endsWith("maintained"));
      for (const { box } of names) expect(isOver(heading, box)).toBe(false);
      chart.dispose();
    }
  });

  it("give the names room beside the margin of a host without legend members", () => {
    const option = buildSurvivalOption(arms, { risk_table: true, show_risk_names: true });
    option.grid = { ...(option.grid as object), left: 36 };
    const theme = { textStyle: { fontFamily: "Courier New" } };
    const size = { renderer: "svg", ssr: true, width: 700, height: 420 };
    const chart = echarts.init(null, theme, size);
    chart.setOption({ ...option, animation: false });
    fitChart(echarts, chart, { type: "survival", option });
    chart.renderToSVGString();
    const row = texts(chart).find(({ text }) => text === "not maintained")?.box as Box;
    expect(row.x).toBeGreaterThanOrEqual(0);
    // The strip takes the font of the theme.
    expect(chart.renderToSVGString()).toMatch(/<text[^>]*Courier New[^>]*>not maintained</);
    chart.dispose();
  });
});
