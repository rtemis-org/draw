import { describe, expect, it } from "vitest";
import {
  layoutMapLegend,
  type MapLegendInput,
  type MapLegendLayout,
} from "../src/charts/choropleth/index.ts";

const scale = {
  legend: [
    { label: "1 – 5", color: "#111111" },
    { label: "5 – 9", color: "#222222" },
  ],
  missingColor: "#cccccc",
};
const base: MapLegendInput = {
  scale,
  name: "Rate",
  width: 400,
  height: 300,
  measure: (text) => text.length * 10,
  covers: () => false,
};
const layOut = (input: Partial<MapLegendInput> = {}) =>
  layoutMapLegend({ ...base, ...input }) as MapLegendLayout;

describe("layoutMapLegend", () => {
  it("lists the classes and the regions without a value under the name", () => {
    const { items } = layOut();
    expect(items.map(({ text, swatch }) => [text, swatch?.color ?? null])).toEqual([
      ["Rate", null],
      ["1 – 5", "#111111"],
      ["5 – 9", "#222222"],
      ["No data", "#cccccc"],
    ]);
    expect(layOut({ name: null }).items).toHaveLength(3);
    const empty = { legend: [], missingColor: "#cccccc" };
    expect(layoutMapLegend({ ...base, scale: empty })).toBeNull();
  });

  it("stands 12 pixels inside each corner, and under a title above the map", () => {
    for (const position of ["top-left", "top-right", "bottom-left", "bottom-right"] as const) {
      for (const titleHeight of [0, 30]) {
        const { ground, top, bottom } = layOut({ position, titleHeight });
        if (!ground) throw new Error("The legend has no ground.");
        const isTop = position.startsWith("top");
        expect([top, bottom]).toEqual([titleHeight, 0]);
        expect(position.endsWith("left") ? ground.x : 400 - ground.x - ground.width).toBe(12);
        expect(isTop ? ground.y : 300 - ground.y - ground.height).toBeCloseTo(
          isTop && titleHeight ? 34 : 12,
        );
      }
    }
  });

  it("asks for the regions under its box in the map below the title", () => {
    const boxes: number[] = [];
    const covers = ({ y }: { y: number }) => boxes.push(y) < 0;
    for (const position of ["top-left", "bottom-left"] as const) {
      const { ground } = layOut({ covers, position, titleHeight: 30 });
      expect(boxes.at(-1)).toBe((ground?.y ?? 0) - 30);
    }
  });

  it("keeps every mark on its ground", () => {
    const { ground, items } = layOut();
    if (!ground) throw new Error("The legend has no ground.");
    for (const { text, x, y, swatch } of items) {
      expect(swatch?.x ?? x).toBe(ground.x + 10);
      expect(x + text.length * 10).toBeLessThanOrEqual(ground.x + ground.width - 10);
      expect(y - 12).toBeGreaterThan(ground.y);
      expect(y).toBeLessThan(ground.y + ground.height - 6);
    }
  });

  it("takes a strip beside the map where its corner covers a region", () => {
    const covers = () => true;
    const above = layOut({ covers, position: "top-left", titleHeight: 30 });
    expect(above.ground).toBeNull();
    expect([above.top, above.bottom]).toEqual([54.8, 0]);
    expect(new Set(above.items.map(({ y }) => y))).toEqual(new Set([46]));
    const below = layOut({ covers, width: 200, titleHeight: 30 });
    expect(below.top).toBe(30);
    expect(below.bottom).toBeGreaterThan(above.top - 30);
    for (const { text, x, y, swatch } of below.items) {
      expect(swatch?.x ?? x).toBeGreaterThanOrEqual(12);
      expect(x + text.length * 10).toBeLessThanOrEqual(188);
      expect(y - 12).toBeGreaterThanOrEqual(300 - below.bottom);
      expect(y).toBeLessThanOrEqual(288);
    }
  });

  it("stands at the free place of the theme, whatever it covers", () => {
    const { ground, top, bottom } = layOut({ place: [0, 1], covers: () => true });
    expect(ground).toMatchObject({ x: 0, y: 0, color: "#ffffff" });
    expect([top, bottom]).toEqual([0, 0]);
    expect(layOut({ isDark: true }).ground?.color).toBe("#282828");
  });
});
