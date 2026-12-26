import { describe, expect, it } from "vitest";
import { buildCalibrationOption } from "../src/charts/calibration/config.ts";
import { rugTicks } from "../src/shared/thin.ts";

const n = 200_000;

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

describe("a calibration chart of many rows", () => {
  it("draws the ticks of its rug that a chart shows apart", () => {
    const length = (option: Record<string, unknown>, type: string) =>
      Math.max(
        ...(option.series as { type: string; data: unknown[] }[])
          .filter((s) => s.type === type)
          .map((s) => s.data.length),
      );
    const calibration = buildCalibrationOption(
      {
        groups: [
          {
            name: "a",
            bins: { probability: [0.5], observed: [0.5], n: [n], lower: [0], upper: [1] },
            probability: Array.from({ length: n }, (_, i) => i / (n - 1)),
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
