import { readFileSync } from "node:fs";
import { describe, expect, it } from "vitest";
import {
  type BreaksRule,
  classCount,
  decimalEdges,
  type HistogramSummary,
  histogramEdges,
  pretty,
} from "../src/charts/histogram/edges.ts";

// Written by rtemis.draw's data-raw/histogram_edges.R from graphics::hist()
// and base::pretty().
interface Fixture {
  cases: {
    name: string;
    summary: HistogramSummary;
    breaks: Record<"Sturges" | "Scott" | "FD", number[]>;
  }[];
  pretty: { lo: number; hi: number; n: number; edges: number[] }[];
}
const fixture = JSON.parse(
  readFileSync(new URL("./fixtures/histogram-edges.json", import.meta.url), "utf8"),
) as Fixture;

/** R's edges for bins that hold their lower edge, where the largest value lies below the last. */
const below = (edges: number[], { min, max }: HistogramSummary) => {
  const width = (edges[1] as number) - (edges[0] as number);
  const last = edges.at(-1) as number;
  const open = max >= last - 1e-9 * width ? [...edges, last + width] : edges;
  return (open[1] as number) <= min ? open.slice(1) : open;
};

const close = (actual: number[], expected: number[]) => {
  expect(actual).toHaveLength(expected.length);
  actual.forEach((v, i) => {
    expect(v).toBeCloseTo(expected[i] as number, 12);
  });
};

describe("histogramEdges", () => {
  for (const c of fixture.cases) {
    for (const rule of ["Sturges", "Scott", "FD"] as const) {
      it(`matches graphics::hist() for ${c.name} by ${rule}`, () => {
        const edges = histogramEdges(c.summary, { breaks: rule as BreaksRule });
        close(edges, below(c.breaks[rule], c.summary));
      });
    }
  }

  it("puts a decimal edge at the double nearest its text", () => {
    const edges = histogramEdges({ n: 60, min: 0, max: 0.7 }, { breaks: "Sturges" });
    expect(edges).toEqual([0, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8]);
  });

  it("opens a bin where the largest value stands on the last edge", () => {
    const summary = { n: 5, min: 1, max: 5 };
    expect(histogramEdges(summary, { breaks: "Sturges" })).toEqual([1, 2, 3, 4, 5, 6]);
    // Equal values take one bin.
    for (const [value, edges] of [
      [5, [5, 10]],
      [2.5, [2, 4]],
      [0, [0, 1]],
      [-3, [-4, -2]],
    ] as const) {
      const one = { n: 9, min: value, max: value };
      expect(histogramEdges(one, { breaks: "Scott" })).toEqual(edges);
    }
  });

  it("takes at most `bins` bins, also beside a rule", () => {
    const summary = { n: 100, min: 0, max: 10 };
    for (const breaks of [null, "Sturges"] as const) {
      expect(histogramEdges(summary, { breaks, bins: 8 })).toEqual([0, 2, 4, 6, 8, 10, 12]);
    }
    expect(histogramEdges({ n: 100, min: -1, max: 1 }, { bins: 2 })).toEqual([-2, 0, 2]);
    expect(histogramEdges({ n: 9, min: 0, max: 1 }, { bins: 1e6 }).length).toBeLessThan(1e6 + 2);
  });

  it("puts the default edges at multiples of a round width", () => {
    expect(histogramEdges({ n: 100, min: 0, max: 100 })).toEqual(
      [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11].map((k) => 10 * k),
    );
  });

  it("treats Freedman-Diaconis as FD", () => {
    const c = fixture.cases[0] as Fixture["cases"][number];
    expect(classCount(c.summary, "Freedman-Diaconis")).toBe(classCount(c.summary, "FD"));
  });

  it("stops without a finite value or with a number of bins out of range", () => {
    expect(() => histogramEdges({ n: 0, min: Number.NaN, max: Number.NaN })).toThrow(
      "at least one finite value",
    );
    for (const bins of [0, 1, 2.5, 1e6 + 1]) {
      expect(() => histogramEdges({ n: 3, min: 0, max: 1 }, { bins })).toThrow(
        `\`bins\` must be a whole number from 2 to 1000000, not ${bins}`,
      );
    }
  });
});

describe("pretty", () => {
  for (const p of fixture.pretty) {
    it(`matches base::pretty() over [${p.lo}, ${p.hi}] in about ${p.n} intervals`, () => {
      close(pretty(p.lo, p.hi, p.n, 1), p.edges);
    });
  }
});

/** Cases of one rule in every language: another implementation reads the same file. */
interface BinCase {
  name: string;
  values: number[];
  /** How often each value occurs. */
  times: number;
  is_whole: boolean;
  /** The most bins; unset takes the number that the count of values gives. */
  bins?: number;
  edges: number[];
  counts: number[];
}

describe("decimalEdges", () => {
  const { cases } = JSON.parse(
    readFileSync(new URL("./fixtures/histogram-bins.json", import.meta.url), "utf8"),
  ) as { cases: BinCase[] };
  const edgesOf = (values: number[], times = 1, isWhole = false, bins: number | null = null) => {
    const [min, max] = [Math.min(...values), Math.max(...values)];
    return decimalEdges({ n: values.length * times, min, max }, { bins, isWhole });
  };
  const countsOf = (values: number[], edges: number[]) =>
    edges.slice(1).map((upper, i) => {
      const lower = edges[i] as number;
      return values.filter((x) => lower <= x && x < upper).length;
    });

  it.each(cases)("gives the bins of $name", (c) => {
    const edges = edgesOf(c.values, c.times, c.is_whole, c.bins);
    expect(edges).toEqual(c.edges);
    expect(countsOf(c.values, edges).map((n) => n * c.times)).toEqual(c.counts);
  });

  it("holds every value of a range of any size and place", () => {
    // The generator of Park and Miller, for the same ranges on every run.
    let seed = 1;
    const random = () => {
      seed = (seed * 48271) % 2147483647;
      return seed / 2147483647;
    };
    for (let i = 0; i < 5000; i += 1) {
      const middle = (random() - 0.5) * 10 ** (random() * 40 - 20);
      const spread = random() * 10 ** (random() * 40 - 20);
      const values = [middle - spread, middle, middle + spread];
      const n = Math.ceil(10 ** (random() * 6));
      const edges = edgesOf(values, n);
      expect(edges.length).toBeGreaterThan(1);
      expect(edges.length).toBeLessThanOrEqual(21);
      expect(countsOf(values, edges).reduce((a, b) => a + b)).toBe(3);
      expect(edges.every((e, k) => k === 0 || (edges[k - 1] as number) < e)).toBe(true);
    }
  });
});
