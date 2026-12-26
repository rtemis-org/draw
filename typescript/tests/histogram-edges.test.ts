import { readFileSync } from "node:fs";
import { describe, expect, it } from "vitest";
import {
  type BreaksRule,
  classCount,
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
    bins: { bins: number; edges: number[] }[];
  }[];
  pretty: { lo: number; hi: number; n: number; edges: number[] }[];
}
const fixture = JSON.parse(
  readFileSync(new URL("./fixtures/histogram-edges.json", import.meta.url), "utf8"),
) as Fixture;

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
        close(histogramEdges(c.summary, { breaks: rule as BreaksRule }), c.breaks[rule]);
      });
    }
    it(`matches graphics::hist() for ${c.name} with a suggested bin count`, () => {
      for (const b of c.bins) close(histogramEdges(c.summary, { bins: b.bins }), b.edges);
    });
  }

  it("puts a decimal edge at the double nearest its text", () => {
    const edges = histogramEdges({ n: 8, min: 0, max: 0.7 }, { bins: 7 });
    expect(edges).toEqual([0, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7]);
  });

  it("treats Freedman-Diaconis as FD", () => {
    const c = fixture.cases[0] as Fixture["cases"][number];
    expect(classCount(c.summary, "Freedman-Diaconis")).toBe(classCount(c.summary, "FD"));
  });

  it("stops without a finite value or with a bin count below 1", () => {
    expect(() => histogramEdges({ n: 0, min: Number.NaN, max: Number.NaN })).toThrow(
      "at least one finite value",
    );
    expect(() => histogramEdges({ n: 3, min: 0, max: 1 }, { bins: 0 })).toThrow(
      "`bins` must be at least 1",
    );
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
  edges: number[];
  counts: number[];
}

describe("the default edges", () => {
  const { cases } = JSON.parse(
    readFileSync(new URL("./fixtures/histogram-bins.json", import.meta.url), "utf8"),
  ) as { cases: BinCase[] };
  const edgesOf = (values: number[], times = 1, isWhole = false) => {
    const [min, max] = [Math.min(...values), Math.max(...values)];
    return histogramEdges({ n: values.length * times, min, max, isWhole });
  };
  const countsOf = (values: number[], edges: number[]) =>
    edges.slice(1).map((upper, i) => {
      const lower = edges[i] as number;
      return values.filter((x) => lower <= x && x < upper).length;
    });

  it.each(cases)("gives the bins of $name", (c) => {
    const edges = edgesOf(c.values, c.times, c.is_whole);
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
