import { existsSync } from "node:fs";
import { createRequire } from "node:module";
import { describe, expect, it } from "vitest";
import { widestRadius } from "../src/charts/radar/fit.ts";
import { builders } from "../src/index.ts";
import { fit as fitChart } from "../src/layout/fit.ts";
import { type LayoutRect, paintedExtent, paintedExtents } from "../src/layout/measure.ts";
import { lightThemeTokens, themeOption } from "../src/theme/tokens.ts";

describe("widestRadius", () => {
  it("leaves room for the names at both ends", () => {
    const ends = [
      { direction: -1, near: -30, far: 0 },
      { direction: 1, near: 0, far: 50 },
    ];
    expect(widestRadius(ends, 0, 280)).toBe(100);
    expect(widestRadius([{ direction: 0, near: 0, far: 10 }], 0, 5)).toBe(Number.POSITIVE_INFINITY);
  });
});

// biome-ignore lint/suspicious/noExplicitAny: the R package's ECharts bundle carries no types.
function loadECharts(): any {
  const path = new URL("../../r/inst/htmlwidgets/lib/echarts/echarts.min.js", import.meta.url)
    .pathname;
  return existsSync(path) ? createRequire(import.meta.url)(path) : null;
}
const echarts = loadECharts();

describe.skipIf(!echarts)("fitRadar", () => {
  const indicators = ["Bill length (mm)", "Bill depth (mm)", "Flipper length (mm)"];
  const columns = {
    [indicators[0] as string]: [39, 49, 47],
    [indicators[1] as string]: [18, 18, 15],
    [indicators[2] as string]: [190, 196, 217],
    species: ["Adelie", "Chinstrap", "Gentoo"],
  };
  const config = { indicators, group: "species", title: "Penguins of three species" };
  const option = builders.radar({ columns }, config as never) as Record<string, unknown>;
  const draw = (width: number, height: number, position: string) => {
    const theme = themeOption(lightThemeTokens());
    const chart = echarts.init(null, theme, { renderer: "svg", ssr: true, width, height });
    chart.setOption({ ...option, animation: false });
    const members = { position, placement: "outside", title: "Species" };
    const refit = () => {
      fitChart(echarts, chart, { type: "radar", option, members });
      const model = chart.getModel();
      const viewOf = (name: string) => chart.getViewOfComponentModel(model.getComponent(name));
      const { cx, cy, r } = model.getComponent("radar").coordinateSystem;
      return {
        names: paintedExtents(viewOf("radar").group, "text") as LayoutRect[],
        header: [
          viewOf("title").group,
          viewOf("legend").group,
          viewOf("graphic")._elMap.get("rtemis-legend-title"),
        ].map((el) => paintedExtent(el) as LayoutRect),
        web: [cx, cy, r],
      };
    };
    return { chart, refit };
  };
  const isApart = (a: LayoutRect, b: LayoutRect) =>
    a.x + a.width <= b.x || b.x + b.width <= a.x || a.y + a.height <= b.y || b.y + b.height <= a.y;

  it.each(["top-right", "top", "bottom", "left", "right"])(
    "keeps the names of the indicators whole, and clear of a legend at the %s",
    (position) => {
      for (const [width, height] of [
        [490, 270],
        [420, 640],
        [700, 460],
        [1000, 300],
      ] as const) {
        const { chart, refit } = draw(width, height, position);
        const { names, header, web } = refit();
        for (const name of names) {
          expect(name.x).toBeGreaterThanOrEqual(0);
          expect(name.x + name.width).toBeLessThanOrEqual(width);
          expect(name.y + name.height).toBeLessThanOrEqual(height);
          for (const box of header) expect(isApart(name, box), `${width} px`).toBe(true);
        }
        expect(web[2]).toBeGreaterThan(16);
        // A second fit, also after a smaller size, gives the same web.
        chart.resize({ width: 380, height: 240 });
        refit();
        chart.resize({ width, height });
        for (const [i, value] of refit().web.entries()) expect(value).toBeCloseTo(web[i] ?? 0, 0);
        chart.dispose();
      }
    },
  );

  it("keeps the built center and radius on a surface with room", () => {
    const { chart, refit } = draw(900, 800, "top-right");
    const { web } = refit();
    expect(web).toEqual([450, 0.56 * 800, 0.62 * 400]);
    chart.dispose();
  });
});
