import { describe, expect, it } from "vitest";
import { canvasTitle, placeCanvasTitle } from "../src/shared/canvas-title.ts";
import { darkThemeTokens, lightThemeTokens, themeOption } from "../src/theme/tokens.ts";

const TOKENS = lightThemeTokens();
const at = (tokens: object) => {
  const title = canvasTitle("Rates", { ...TOKENS, ...tokens });
  if (!title) throw new Error("no title");
  const width = () => 60;
  return { ...title, ...placeCanvasTitle(title, { width: 400, height: 300 }, width) };
};

describe("canvasTitle", () => {
  it("has the type of an ECharts title in every theme", () => {
    const own = { title_font_size: 24, title_font_weight: 400, title_color: "#d62728" };
    for (const tokens of [TOKENS, darkThemeTokens(), { ...TOKENS, ...own }]) {
      const { textStyle } = themeOption(tokens).title as { textStyle: object };
      // ECharts draws a title without a weight bold.
      expect(canvasTitle("Rates", tokens)).toMatchObject({ fontWeight: 700, ...textStyle });
    }
  });

  it("is absent without a text", () => {
    expect(canvasTitle(null, TOKENS)).toBeNull();
    expect(canvasTitle("", TOKENS)).toBeNull();
  });

  it("takes a height that follows its size, and none at a free place", () => {
    expect(at({ title_font_size: 14 }).height).toBe(30);
    expect(at({ title_font_size: 17 }).height).toBe(34);
    expect(at({ title_coordinates: [0, 1] }).height).toBe(0);
  });
});

describe("placeCanvasTitle", () => {
  it("stands at the side of the theme, with its line inside its height", () => {
    expect(at({ title_position: "left" })).toMatchObject({ x: 8, anchor: "start" });
    expect(at({ title_position: "center" })).toMatchObject({ x: 200, anchor: "middle" });
    expect(at({ title_position: "right" })).toMatchObject({ x: 392, anchor: "end" });
    for (const title_font_size of [10, 14, 40]) {
      const { y, height } = at({ title_font_size });
      expect(y - title_font_size).toBeGreaterThanOrEqual(8);
      expect(y + 0.25 * title_font_size).toBeLessThan(height);
    }
  });

  it("stands at the free place of the theme", () => {
    const size = { title_font_size: 20 };
    expect(at({ ...size, title_coordinates: [0, 0] })).toMatchObject({ x: 0, y: 293 });
    expect(at({ ...size, title_coordinates: [1, 1] })).toMatchObject({ x: 400, y: 21 });
    expect(at({ ...size, title_coordinates: [0.5, 1] })).toMatchObject({ x: 200, y: 21 });
  });
});
