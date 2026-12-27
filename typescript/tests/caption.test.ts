import { existsSync } from "node:fs";
import { createRequire } from "node:module";
import { describe, expect, it } from "vitest";
import { buildLineOption } from "../src/charts/line/config.ts";
import { buildScatterOption } from "../src/charts/scatter/config.ts";
import { buildSurvivalOption } from "../src/charts/survival/config.ts";
import { type FitContext, fit as fitChart } from "../src/layout/fit.ts";
import { CAPTION_ID, CAPTION_MARGIN, titleAndCaption } from "../src/shared/caption.ts";
import { registerRenderers } from "../src/shared/renderers.ts";
import { lightThemeTokens, themeOption } from "../src/theme/tokens.ts";

interface Box {
  x: number;
  y: number;
  width: number;
  height: number;
}

describe("titleAndCaption", () => {
  it("leaves the title as it is without a caption", () => {
    expect(titleAndCaption({ text: "A" }, {})).toEqual({ title: { text: "A" } });
    expect(titleAndCaption(null, { caption: "" })).toEqual({});
  });

  it("adds the caption after the title", () => {
    const { title } = titleAndCaption({ text: "A" }, { caption: "Below" });
    expect(title).toMatchObject([{ text: "A" }, { id: CAPTION_ID, subtext: "Below" }]);
    expect(titleAndCaption(null, { caption: "Below" }).title).toHaveLength(1);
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

const CAPTION = "GAM fit (REML), pointwise 95% confidence band of the mean";
const table = {
  columns: { x: [1, 2, 3, 4], y: [2, 4, 3, 5], g: ["a", "b", "a", "b"], s: [1, 2, 3, 4] },
};

describe.skipIf(!echarts)("fitCaption", () => {
  const tokens = lightThemeTokens({ subtitle_color: "#123456", subtitle_font_size: 11 });
  const draw = (
    type: string,
    option: Record<string, unknown>,
    width: number,
    members: FitContext["members"] = { position: "top", placement: "outside" },
  ) => {
    const chart = echarts.init(null, themeOption(tokens), {
      renderer: "svg",
      ssr: true,
      width,
      height: 420,
    });
    chart.setOption({ ...option, animation: false });
    const refit = () => {
      fitChart(echarts, chart, { type, option, members });
      chart.renderToSVGString();
    };
    refit();
    return { chart, refit };
  };
  // biome-ignore lint/suspicious/noExplicitAny: ECharts' model API has no published types.
  const boxOf = (chart: any, model: any): Box => {
    const { group } = chart.getViewOfComponentModel(model);
    const box = group.getBoundingRect().clone();
    box.applyTransform(group.getComputedTransform());
    return box;
  };
  // biome-ignore lint/suspicious/noExplicitAny: as above.
  const caption = (chart: any): Box => {
    let found: Box | undefined;
    // biome-ignore lint/suspicious/noExplicitAny: as above.
    chart.getModel().eachComponent("title", (model: any) => {
      if (model.get("id") === CAPTION_ID) found = boxOf(chart, model);
    });
    return found as Box;
  };
  /** The lowest edge of the components `types`. */
  // biome-ignore lint/suspicious/noExplicitAny: as above.
  const lowest = (chart: any, types: string[]) => {
    const edges = types.flatMap((type) => {
      const model = chart.getModel().getComponent(type);
      const box = model && boxOf(chart, model);
      return box && box.height > 0 ? [box.y + box.height] : [];
    });
    return Math.max(...edges);
  };

  it("stands at the bottom in the theme's subtitle style, below the axis name, at every width", () => {
    const option = buildLineOption(table, { x: "x", y: "y", xlab: "Time", caption: CAPTION });
    const heights = [300, 450, 1000].map((width) => {
      const { chart, refit } = draw("line", option, width);
      const box = caption(chart);
      expect(box.x).toBeGreaterThanOrEqual(0);
      expect(box.x + box.width).toBeLessThanOrEqual(width + 0.5);
      expect(box.y + box.height).toBeCloseTo(420, 0);
      expect(lowest(chart, ["xAxis"])).toBeLessThanOrEqual(box.y);
      const svg = chart.renderToSVGString();
      expect(svg).toContain("GAM fit");
      expect(svg).toContain("#123456");
      refit();
      expect(caption(chart)).toEqual(box);
      chart.dispose();
      return box.height;
    });
    // The text takes more lines where the chart is narrow.
    expect(heights[0]).toBeGreaterThan(heights[2] as number);
    expect(heights[2]).toBeLessThan(2 * 11 + CAPTION_MARGIN);
  });

  it("starts each line with a word and keeps the caption's own line breaks", () => {
    const option = buildLineOption(table, { x: "x", y: "y", caption: `${CAPTION}\nSecond` });
    for (const width of [180, 260, 300, 340]) {
      const { chart } = draw("line", option, width);
      let lines: string[] = [];
      // biome-ignore lint/suspicious/noExplicitAny: ECharts' model API has no published types.
      chart.getModel().eachComponent("title", (model: any) => {
        lines = model.get("subtext").split("\n");
      });
      expect(lines.length).toBeGreaterThanOrEqual(2);
      expect(lines.at(-1)).toBe("Second");
      expect(lines.every((line) => line === line.trim() && line !== "")).toBe(true);
      expect(lines.join(" ")).toBe(`${CAPTION} Second`);
      chart.dispose();
    }
  });

  it("wraps again after a resize", () => {
    const option = buildLineOption(table, { x: "x", y: "y", caption: CAPTION });
    const { chart, refit } = draw("line", option, 1000);
    const wide = caption(chart).height;
    chart.resize({ width: 260 });
    refit();
    const narrow = caption(chart);
    expect(narrow.height).toBeGreaterThan(wide);
    expect(lowest(chart, ["xAxis"])).toBeLessThanOrEqual(narrow.y);
    chart.resize({ width: 1000 });
    refit();
    expect(caption(chart).height).toBe(wide);
    chart.dispose();
  });

  it("keeps the bottom margin of the config above it", () => {
    const bottom = (config: object) => {
      const option = buildLineOption(table, { x: "x", y: "y", margin_bottom: 50, ...config });
      const { chart } = draw("line", option, 600);
      const at = { margin: chart.getOption().grid[0].bottom, caption: caption(chart)?.height };
      chart.dispose();
      return at;
    };
    const drawn = bottom({ caption: "Short" });
    expect(bottom({}).margin).toBe(50);
    expect(drawn.margin).toBe(50 + Math.ceil(drawn.caption) + CAPTION_MARGIN);
  });

  it("stands below a legend and a zoom slider at the bottom", () => {
    const option = buildLineOption(table, {
      x: "x",
      y: "y",
      group: "g",
      zoom: true,
      caption: CAPTION,
    });
    const { chart } = draw("line", option, 450, { position: "bottom", placement: "outside" });
    const box = caption(chart);
    expect(lowest(chart, ["legend"])).toBeLessThanOrEqual(box.y);
    const slider = chart.getOption().dataZoom.find((z: { type: string }) => z.type === "slider");
    const legend = boxOf(chart, chart.getModel().getComponent("legend"));
    expect(420 - slider.bottom).toBeLessThanOrEqual(legend.y);
    expect(lowest(chart, ["xAxis"])).toBeLessThanOrEqual(420 - slider.bottom - slider.height);
    chart.dispose();
  });

  it("stands below the keys of a scatter chart at the bottom", () => {
    const option = buildScatterOption(table, { x: "x", y: "y", size: "s", caption: CAPTION });
    const { chart } = draw("scatter", option, 450, { position: "bottom", placement: "outside" });
    const [graphic] = chart.getOption().graphic;
    const key = graphic.elements.find((e: { id: string }) => e.id === "rtemis-size-key");
    expect(key.top + 20).toBeLessThan(caption(chart).y);
    chart.dispose();
  });

  it("stands below the rows at risk of a survival chart", () => {
    const option = buildSurvivalOption(
      {
        curves: [{ name: null, time: [0, 5, 9], survival: [1, 0.6, 0.2] }],
        risk: { time: [0, 5], counts: [[10, 4]] },
      },
      { risk_table: true, caption: "Pointwise 95% confidence band" },
    );
    const { chart } = draw("survival", option, 300);
    const rows = chart.getModel().getSeries().at(-2);
    const group = chart.getViewOfSeriesModel(rows).group;
    const box = group.getBoundingRect().clone();
    box.applyTransform(group.getComputedTransform());
    expect(box.y + box.height).toBeLessThanOrEqual(caption(chart).y);
    chart.dispose();
  });
});
