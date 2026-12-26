import { readFileSync } from "node:fs";
import { describe, expect, it } from "vitest";
import { builders, type ChartType } from "../src/index.ts";
import { PROGRESSIVE, PROGRESSIVE_STEP } from "../src/shared/progressive.ts";

const fixture = (name: string) =>
  JSON.parse(readFileSync(new URL(`./${name}`, import.meta.url), "utf8"));
const firstParity = (name: string) => {
  const parity = fixture(`fixtures/${name}/r-parity.json`);
  return Array.isArray(parity) ? parity[0] : parity.cases[0];
};
const corpus = (name: string) => {
  const c = fixture(`corpus/${name}.case.json`);
  return { ...c, data: fixture(`fixtures/${c.data}`) };
};

// The charts whose scatter, heatmap, or custom series hold one item per row or
// cell, and so can pass the count from which ECharts draws in parts.
const cases: Partial<Record<ChartType, { data: unknown; config: unknown }>> = {
  scatter: { data: { columns: { x: [0, 1], y: [0, 1] } }, config: { x: "x", y: "y" } },
  significance: {
    data: { label: ["A", "B"], estimate: [-1, 1], p_value: [0.01, 0.5], p_adjusted: [0.02, 0.5] },
    config: {},
  },
  pairs: {
    data: {
      columns: { a: [1, 2], b: [2, 1] },
      densities: ["a", "b"].map((variable) => ({
        variable,
        samples: [{ n: 2, x: [1, 2], y: [0.5, 0.5] }],
      })),
      associations: [{ variables: ["a", "b"], statistic: "pearson", value: -1, n: 2 }],
    },
    config: { variables: ["a", "b"] },
  },
  heatmap: firstParity("heatmap"),
  spectrogram: firstParity("spectrogram"),
  calibration: firstParity("calibration"),
  boxplot: corpus("boxplot-grouped"),
  survival: {
    data: { curves: [{ name: "A", time: [0, 1], survival: [1, 0.5], n_censor: [0, 1] }] },
    config: {},
  },
};

describe("long series", () => {
  for (const [type, { data, config }] of Object.entries(cases)) {
    it(`${type}: draws at once up to the step, then in parts in data order`, () => {
      const build = builders[type as ChartType] as (d: unknown, c: unknown) => object;
      expect(build(data, config)).toMatchObject({
        progressive: PROGRESSIVE_STEP,
        progressiveThreshold: PROGRESSIVE_STEP,
        progressiveChunkMode: "sequential",
      });
    });
  }

  it("shares one frozen setting", () => expect(Object.isFrozen(PROGRESSIVE)).toBe(true));
});
