import { existsSync } from "node:fs";
import { createRequire } from "node:module";
import { describe, expect, it } from "vitest";
import { buildFunnelOption } from "../src/charts/funnel/config.ts";
import { buildSunburstOption } from "../src/charts/sunburst/config.ts";
import { buildTreemapOption } from "../src/charts/treemap/config.ts";
import { fit as fitChart } from "../src/layout/fit.ts";
import { type LayoutRect, paintedExtent } from "../src/layout/measure.ts";
import { contentTop } from "../src/layout/title.ts";
import { HEADER_GAP } from "../src/shared/layout.ts";
import { lightThemeTokens, themeOption } from "../src/theme/tokens.ts";

// biome-ignore lint/suspicious/noExplicitAny: the R package's ECharts bundle carries no types.
function loadECharts(): any {
  const path = new URL("../../r/inst/htmlwidgets/lib/echarts/echarts.min.js", import.meta.url)
    .pathname;
  return existsSync(path) ? createRequire(import.meta.url)(path) : null;
}
const echarts = loadECharts();

const table = { columns: { name: ["a", "b", "c"], value: [5, 3, 2] } };
const parts = { values: "value", title: "Title" };
const charts = {
  funnel: buildFunnelOption(table, { ...parts, labels: "name" }),
  treemap: buildTreemapOption(table, { ...parts, levels: ["name"] }),
  sunburst: buildSunburstOption(table, { ...parts, levels: ["name"] }),
} as const;

describe.skipIf(!echarts)("clearHeader", () => {
  for (const [type, built] of Object.entries(charts)) {
    const optionAt = (top: number) => ({ ...built, title: { text: "Title", top } });
    const render = (width: number, tokens = {}) => {
      const theme = themeOption(lightThemeTokens(tokens));
      const chart = echarts.init(null, theme, { renderer: "svg", ssr: true, width, height: 420 });
      const refit = (option: Record<string, unknown>) => {
        fitChart(echarts, chart, { type, option, members: { position: "top-right" } });
        const title = chart.getModel().getComponent("title");
        const box = paintedExtent(chart.getViewOfComponentModel(title).group) as LayoutRect;
        return { title: box.y + box.height, content: contentTop(chart) };
      };
      const draw = (option: Record<string, unknown>) => {
        chart.setOption({ ...option, animation: false });
        return refit(option);
      };
      return { chart, draw, refit };
    };

    it(`keeps a ${type} below a title that stands low or is large`, () => {
      for (const width of [600, 390]) {
        for (const tokens of [{}, { title_font_size: 40 }]) {
          const { chart, draw, refit } = render(width, tokens);
          const option = optionAt(80);
          const first = draw(option);
          expect(Math.abs(first.content - first.title - HEADER_GAP)).toBeLessThan(1);
          expect(refit(option)).toEqual(first);
          chart.dispose();
        }
      }
    });

    it(`leaves a ${type} a height that draws where the title leaves none`, () => {
      const { chart, draw, refit } = render(600);
      const built = draw(optionAt(6)).content;
      for (const top of [300, 415, 900]) {
        const { content } = draw(optionAt(top));
        expect(content).toBeGreaterThan(built);
        expect(content).toBeLessThan(400);
        expect(refit(optionAt(top)).content).toBeCloseTo(content, 0);
      }
      for (const height of [90, 40, 10]) {
        chart.resize({ width: 60, height });
        expect(() => refit(optionAt(80))).not.toThrow();
        expect(chart.renderToSVGString()).not.toContain("NaN");
      }
      chart.dispose();
    });

    it(`takes a ${type} back to its place with a title that moves up, without its series`, () => {
      const { chart, draw, refit } = render(600);
      const high = draw(optionAt(6));
      draw(optionAt(80));
      const { title } = optionAt(6);
      chart.setOption({ title });
      expect(refit(optionAt(6))).toEqual(high);
      chart.dispose();
    });
  }
});
