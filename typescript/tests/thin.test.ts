import { describe, expect, it } from "vitest";
import { buildCalibrationOption } from "../src/charts/calibration/config.ts";
import { buildRocOption } from "../src/charts/curves/config.ts";
import { curveVertices, rugTicks, THIN_FROM } from "../src/shared/thin.ts";

const n = 200_000;
// A staircase from (0, 0) to (1, 1), as the ROC curve of random scores.
let seed = 7;
const x = [0];
const y = [0];
for (let i = 1; i < n; i++) {
  seed = (seed * 16807) % 2147483647;
  const right = seed % 2 === 0;
  x.push((x[i - 1] as number) + (right ? 1 : 0));
  y.push((y[i - 1] as number) + (right ? 0 : 1));
}
const [right, top] = [x[n - 1] as number, y[n - 1] as number];
const fpr = x.map((v) => v / right);
const tpr = y.map((v) => v / top);

describe("curveVertices", () => {
  it("keeps every vertex of a curve that a chart draws at once", () => {
    const few = fpr.slice(0, THIN_FROM);
    expect(curveVertices(few, tpr.slice(0, THIN_FROM))).toEqual(few.map((_, i) => i));
  });

  it("stays within the resolution of a long curve, and keeps its ends", () => {
    const kept = curveVertices(fpr, tpr);
    expect(kept.length).toBeLessThan(20_002);
    expect([kept[0], kept.at(-1)]).toEqual([0, n - 1]);
    let k = 0;
    let furthest = 0;
    for (let i = 0; i < n; i++) {
      if (kept[k + 1] === i) k++;
      const at = kept[k] as number;
      furthest = Math.max(
        furthest,
        Math.abs((fpr[i] as number) - (fpr[at] as number)),
        Math.abs((tpr[i] as number) - (tpr[at] as number)),
      );
    }
    expect(furthest).toBeLessThanOrEqual(1 / 10_000);
  });
});

describe("rugTicks", () => {
  it("keeps the ticks that add to the color of their place", () => {
    const values = Array.from({ length: 50_000 }, (_, i) => (i % 2 ? 0.25 : i / 50_000));
    const kept = rugTicks(values, 0.3);
    expect(kept.length).toBeLessThan(26_000);
    const one = kept.filter((i) => values[i] === 0.25).length;
    expect(0.7 ** one).toBeLessThan(0.001);
    expect(rugTicks(values, 1).filter((i) => values[i] === 0.25)).toHaveLength(1);
    expect(rugTicks(values, 0)).toHaveLength(values.length);
    expect(rugTicks(values.slice(0, 100), 1)).toHaveLength(100);
  });
});

describe("charts of many rows", () => {
  it("draw a long ROC curve and a long rug with the marks a chart shows apart", () => {
    const length = (option: Record<string, unknown>, type: string) =>
      Math.max(
        ...(option.series as { type: string; data: unknown[] }[])
          .filter((s) => s.type === type)
          .map((s) => s.data.length),
      );
    const roc = buildRocOption(
      {
        groups: [{ split: "Sample", class: "a", mean: 0.5, sd: null, available: 1, total: 1 }],
        curves: [{ group: 0, fold: "aggregate", x: fpr, y: tpr, summary: 0.5, omitted: 0 }],
      } as never,
      {},
    );
    expect(length(roc, "line")).toBeLessThan(20_002);
    const calibration = buildCalibrationOption(
      {
        groups: [
          {
            name: "a",
            bins: { probability: [0.5], observed: [0.5], n: [n], lower: [0], upper: [1] },
            probability: fpr,
            brier: 0.25,
            omitted: 0,
          },
        ],
      } as never,
      {},
    );
    expect(length(calibration, "scatter")).toBeLessThan(85_000);
  });
});
