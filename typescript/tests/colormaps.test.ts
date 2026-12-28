import { describe, expect, it } from "vitest";
import { buildHeatmapOption } from "../src/charts/heatmap/config.ts";
import { buildScatterOption } from "../src/charts/scatter/config.ts";
import { COLORMAPS, type ColormapName, colormapColors } from "../src/shared/colormaps.ts";

const colorsOf = (option: Record<string, unknown>) =>
  (option.visualMap as { inRange: { color: string[] } }).inRange.color;
const heatmap = (values: number[][], config: object = {}) =>
  colorsOf(
    buildHeatmapOption({ values }, config, {
      background: "#ffffff",
      signColors: { negative: "#0000ff", positive: "#ff0000" },
    }),
  );
const scatter = (config: object = {}) =>
  colorsOf(
    buildScatterOption(
      { columns: { x: [1, 2], y: [1, 2], c: [1, 2] } },
      { x: "x", y: "y", color: "c", ...config },
    ),
  );

describe("colormap", () => {
  it("takes the name of a scheme or two or more colors", () => {
    expect(colormapColors(null)).toBeNull();
    expect(colormapColors("viridis")).toBe(COLORMAPS.viridis);
    expect(colormapColors(["magma"])).toBe(COLORMAPS.magma);
    expect(colormapColors(["#000000", "#ffffff"])).toEqual(["#000000", "#ffffff"]);
    expect(() => colormapColors("Blues")).toThrow(/one of magma, .*, or two or more colors/);
  });

  it("draws every scheme in a heatmap and in a scatter chart", () => {
    for (const name of Object.keys(COLORMAPS) as ColormapName[]) {
      const colors = [...COLORMAPS[name]];
      expect(heatmap([[1, 2]], { colormap: name })).toEqual(colors);
      expect(scatter({ colormap: name })).toEqual(colors);
      const reversed = { colormap: name, reverse_colormap: true };
      expect(heatmap([[1, 2]], reversed)).toEqual(colors.reverse());
      expect(scatter(reversed)).toEqual(colors);
    }
  });

  it("reverses the colors of the theme", () => {
    expect(scatter({ reverse_colormap: true })).toEqual([...scatter()].reverse());
    // A range that is wider above zero keeps the background at zero.
    const values = [[-1, 3]];
    const [plain, reversed] = [heatmap(values), heatmap(values, { reverse_colormap: true })];
    const isWhite = (color: string) => color.toLowerCase() === "#ffffff";
    expect(reversed.findIndex(isWhite)).toBe(plain.findIndex(isWhite));
    expect(reversed[0]?.toLowerCase()).toBe("#ff0000");
    expect(reversed.at(-1)?.toLowerCase()).toBe("#0000ff");
  });
});
