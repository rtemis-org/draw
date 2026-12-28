import { existsSync } from "node:fs";
import { createRequire } from "node:module";
import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";
import { buildConfusionOption, confusionLayout } from "../src/charts/confusion/config.ts";
import { confusionHeight, fitConfusion } from "../src/charts/confusion/fit.ts";
import { buildLineOption } from "../src/charts/line/config.ts";
import { fit as fitChart } from "../src/layout/fit.ts";
import { breakLines } from "../src/layout/wrap.ts";
import { CAPTION_ID } from "../src/shared/caption.ts";
import { lightThemeTokens, themeOption } from "../src/theme/tokens.ts";

const path = new URL("../../r/inst/htmlwidgets/lib/echarts/echarts.min.js", import.meta.url)
  .pathname;

/** A new copy of ECharts, whose letters have the widths of a proportional font. */
function loadECharts(isSlow: boolean) {
  const require = createRequire(import.meta.url);
  delete require.cache[path];
  const echarts = require(path);
  echarts.setPlatformAPI({
    measureText: (text: string) => {
      if (isSlow) vi.setSystemTime(Date.now() + 1);
      let width = -0.3 * (text.length - 1);
      for (const char of text) width += char === "国" ? 14 : "fijlrt-– ".includes(char) ? 4 : 8;
      return { width };
    },
  });
  // The first slow font keeps its table of widths, and each later one has none.
  const style = { text: "a b", font: "10px serif", width: 10, overflow: "break" };
  new echarts.graphic.Text({ style }).getBoundingRect();
  return echarts;
}

describe("breakLines", () => {
  const measure = (text: string) => text.length;

  it("wraps at the spaces and gives a word that fits one line", () => {
    expect(breakLines("Lost to  follow-up", measure, 9)).toEqual(["Lost to", "follow-up"]);
    expect(breakLines("Größe", measure, 5)).toEqual(["Größe"]);
    expect(breakLines("", measure, 5)).toEqual([""]);
  });

  it("divides a word that is too wide after a sign, then between its letters", () => {
    expect(breakLines("a Withdrew/lost", measure, 10)).toEqual(["a", "Withdrew/", "lost"]);
    expect(breakLines("Discontinued", measure, 5)).toEqual(["Disco", "ntinu", "ed"]);
    expect(breakLines("Discontinued by", measure, 5)).toEqual(["Disco", "ntinu", "ed by"]);
    expect(breakLines("ab", measure, 0)).toEqual(["a", "b"]);
  });

  it("divides a text without spaces between its letters", () => {
    expect(breakLines("追跡不能となった参加者", measure, 4)).toEqual([
      "追跡不能",
      "となった",
      "参加者",
    ]);
    expect(breakLines("追跡不能 参加者", measure, 5)).toEqual(["追跡不能", "参加者"]);
  });
});

describe.skipIf(!existsSync(path)).each([false, true])(
  "lines of a chart, slow fonts %s",
  (isSlow) => {
    beforeEach(() => {
      vi.useFakeTimers({ toFake: ["Date"] });
    });
    afterEach(() => {
      vi.useRealTimers();
    });

    it("breaks no class name of a confusion chart that has its room", () => {
      const echarts = loadECharts(isSlow);
      const classes = ["früh-illicit", "spät-trivial"];
      const counts = [
        [40, 10],
        [5, 30],
      ];
      const option = buildConfusionOption({ classes, panels: [{ name: "Test", counts }] }, {});
      const payload = { option, confusion: confusionLayout({}) };
      const theme = { textStyle: { fontFamily: "serif" } };
      const height = confusionHeight(echarts, payload, theme, 700);
      fitConfusion(echarts, payload, theme, 700, height);
      const chart = echarts.init(null, theme, { renderer: "svg", ssr: true, width: 700, height });
      chart.setOption(option);
      // Each name stands once beside its row and once below its column.
      for (const name of classes) {
        expect(chart.renderToSVGString().split(`>${name}<`)).toHaveLength(3);
      }
      chart.dispose();
    });

    it("wraps a caption into the lines that the chart draws", () => {
      const echarts = loadECharts(isSlow);
      const caption =
        "Fitted in 1990–2020 – with a trial of all participants – by a follow-up study";
      const table = { columns: { x: [1, 2, 3], y: [2, 1, 3] } };
      const option = buildLineOption(table, { x: "x", y: "y", caption });
      for (let width = 200; width <= 400; width += 10) {
        const chart = echarts.init(null, themeOption(lightThemeTokens({})), {
          renderer: "svg",
          ssr: true,
          width,
          height: 420,
        });
        chart.setOption({ ...option, animation: false });
        fitChart(echarts, chart, { type: "line", option, members: {} });
        chart.renderToSVGString();
        // biome-ignore lint/suspicious/noExplicitAny: ECharts' model API has no published types.
        chart.getModel().eachComponent("title", (model: any) => {
          if (model.get("id") !== CAPTION_ID) return;
          const drawn: string[] = [];
          // biome-ignore lint/suspicious/noExplicitAny: as above.
          chart.getViewOfComponentModel(model).group.traverse((element: any) => {
            if (element.type !== "text") return;
            for (const line of element.childrenRef()) {
              if (line.type === "tspan" && line.style.text) drawn.push(line.style.text);
            }
          });
          expect(drawn).toEqual(model.get("subtext").split("\n"));
        });
        chart.dispose();
      }
    });
  },
);
