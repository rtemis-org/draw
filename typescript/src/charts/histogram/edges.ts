/**
 * Histogram bin edges for a host that bins outside R: by default at multiples
 * of a round decimal width ({@link decimalEdges}), and by R's rules on request,
 * from the class count of `nclass.Sturges()`, `nclass.scott()`, and
 * `nclass.FD()` and the edges `graphics::hist()` takes from `pretty()` over
 * the range. rtemislive computes the summary in DuckDB and counts the bins
 * there. A bin holds its lower edge and not its upper one; the last bin holds
 * the last edge too.
 */

/** The summary of the values to bin that the class-count rules read. */
export interface HistogramSummary {
  /** Number of values. */
  readonly n: number;
  /** Smallest value. */
  readonly min: number;
  /** Largest value. */
  readonly max: number;
  /** Sample standard deviation, for Scott's rule. */
  readonly sd?: number | null;
  /** Lower and upper quartiles (type 7), for the Freedman–Diaconis rule. */
  readonly q1?: number | null;
  readonly q3?: number | null;
  /** Whether the column holds whole numbers, whose bins are at least 1 wide. */
  readonly isWhole?: boolean;
}

/** A rule for the number of classes, as `graphics::hist()` names it. */
export type BreaksRule = "Sturges" | "Scott" | "FD" | "Freedman-Diaconis";

/** The largest class count `graphics::hist()` accepts. */
const MAX_CLASSES = 1e6;

/**
 * The class count a rule gives for a summary: `ceiling(log2(n) + 1)` for
 * Sturges, the range over `3.5 * sd * n^(-1/3)` for Scott, and the range over
 * `2 * IQR * n^(-1/3)` for Freedman–Diaconis, each at least 1. A zero spread
 * gives 1. R's `nclass.FD()` replaces a zero IQR by a wider quantile range;
 * a summary carries the quartiles only, so a zero IQR gives 1 here.
 */
export function classCount(summary: HistogramSummary, breaks: BreaksRule): number {
  const { n } = summary;
  const range = summary.max - summary.min;
  switch (breaks) {
    case "Sturges":
      return Math.ceil(Math.log2(n) + 1);
    case "Scott": {
      const h = 3.5 * (summary.sd ?? 0) * n ** (-1 / 3);
      return h > 0 ? Math.max(1, Math.ceil(range / h)) : 1;
    }
    case "FD":
    case "Freedman-Diaconis": {
      const iqr = (summary.q3 ?? 0) - (summary.q1 ?? 0);
      const h = 2 * iqr * n ** (-1 / 3);
      return h > 0 ? Math.max(1, Math.ceil(range / h)) : 1;
    }
  }
}

/**
 * Equally spaced round values covering `[lo, hi]` in about `n` intervals: R's
 * `pretty.default()` with its default biases (`high.u.bias` 1.5, `u5.bias`
 * 2.75, `shrink.sml` 0.75, `eps.correct` 0, `bounds` TRUE), ported from
 * `R_pretty()` in R's `src/appl/pretty.c`.
 */
export function pretty(lo: number, hi: number, n = 5, minN = Math.floor(n / 3)): number[] {
  const h = 1.5;
  const h5 = 0.5 + 1.5 * h;
  const shrink = 0.75;
  const roundingEps = 1e-10;
  const dx = hi - lo;
  let cell: number;
  let small: boolean;
  if (dx === 0 && hi === 0) {
    cell = 1;
    small = true;
  } else {
    cell = Math.max(Math.abs(lo), Math.abs(hi));
    const u = (1 + (h5 >= 1.5 * h + 0.5 ? 1 / (1 + h) : 1.5 / (1 + h5))) * Math.max(1, n);
    small = dx < cell * u * Number.EPSILON * 3;
  }
  if (small) {
    if (cell > 10) cell = 9 + cell / 10;
    cell *= shrink;
    if (minN > 1) cell /= minN;
  } else {
    cell = dx;
    if (n > 1) cell /= n;
  }
  const tiny = 2 ** -20 * Number.MIN_VALUE;
  if (cell < (tiny === 0 ? Number.MIN_VALUE : tiny)) cell = Number.MIN_VALUE;
  else if (cell > Number.MAX_VALUE / 1.25) cell = 0.1 * Number.MAX_VALUE;
  const exponent = Math.floor(Math.log10(cell));
  const base = 10 ** exponent;
  let digit = 1;
  let unit = base;
  if (2 * base - cell < h * (cell - unit)) {
    digit = 2;
    unit = 2 * base;
    if (5 * base - cell < h5 * (cell - unit)) {
      digit = 5;
      unit = 5 * base;
      if (10 * base - cell < h * (cell - unit)) {
        digit = 10;
        unit = 10 * base;
      }
    }
  }
  let ns = Math.floor(lo / unit + roundingEps);
  let nu = Math.ceil(hi / unit - roundingEps);
  while (ns * unit > lo + roundingEps * unit) ns--;
  while (nu * unit < hi - roundingEps * unit) nu++;
  let k = Math.trunc(0.5 + nu - ns);
  if (k < minN) {
    const d = minN - k;
    if (ns >= 0) {
      nu += Math.trunc(d / 2);
      ns -= Math.trunc(d / 2) + (d % 2);
    } else {
      ns -= Math.trunc(d / 2);
      nu += Math.trunc(d / 2) + (d % 2);
    }
    k = minN;
  }
  // Each value is the double nearest its decimal, where a sum of steps gives
  // 0.30000000000000004 and puts 0.3 into the bin below it.
  const values = Array.from({ length: k + 1 }, (_, i) =>
    decimalEdge(BigInt(ns) + BigInt(i), digit, exponent),
  );
  // The bounds cover the range: a round bound inside it by the rounding
  // tolerance gives way to the range's own end, as in R.
  values[0] = Math.min(lo, values[0] as number);
  values[k] = Math.max(hi, values[k] as number);
  return values;
}

/** The fewest and the most bins that {@link decimalEdges} allows a sample of any size. */
const FEWEST_BINS = 5;
const MOST_BINS = 20;

/** The exponent of the smallest width, 5e-324. */
const LEAST_EXPONENT = -324;

/**
 * The edge at `k` widths of `digit` times ten to the power `exponent` from 0:
 * the double nearest its decimal text. A product `k * width` differs from it,
 * as `3 * 0.1` differs from `0.3`.
 */
function decimalEdge(k: bigint, digit: number, exponent: number): number {
  return Number(`${k * BigInt(digit)}e${exponent}`);
}

/**
 * The edges at multiples of a width whose bins hold `lo` to `hi`, or `null`
 * where they are more than `most` bins or two of them are one double.
 */
function edgesOfWidth(
  lo: number,
  hi: number,
  most: number,
  digit: number,
  exponent: number,
): number[] | null {
  const width = decimalEdge(1n, digit, exponent);
  // The halves keep the difference of two numbers near the largest double finite.
  if (width === 0 || (hi / 2 - lo / 2) / width > most) return null;
  let first = BigInt(Math.floor(lo / width));
  // The quotient is rounded, so the comparison with the edges decides.
  while (decimalEdge(first, digit, exponent) > lo) first -= 1n;
  while (decimalEdge(first + 1n, digit, exponent) <= lo) first += 1n;
  const edges = [decimalEdge(first, digit, exponent)];
  for (let k = first + 1n; (edges.at(-1) as number) <= hi; k += 1n) {
    const edge = decimalEdge(k, digit, exponent);
    if (edges.length > most || edge === edges.at(-1)) return null;
    edges.push(edge);
  }
  return edges;
}

/**
 * Edges at multiples of a round width, for bins that hold their lower edge and
 * not their upper one: the smallest width of 1, 2, or 5 times a power of ten
 * that gives at most twice the square root of `n` bins, between 5 and 20. The
 * largest value lies below the last edge. Whole numbers (`isWhole`) take a
 * width of at least 1. Where all values are equal, the width is the power of
 * ten of the value: 5.3 lies in the bin from 5 to 6, and 120 in 100 to 200.
 *
 * A host places a value by comparison with the edges. A division by the width
 * puts 0.3 into the bin that ends at 0.3.
 */
export function decimalEdges({ n, min, max, isWhole = false }: HistogramSummary): number[] {
  const most = Math.min(MOST_BINS, Math.max(FEWEST_BINS, Math.floor(Math.sqrt(4 * n))));
  const least = isWhole ? 0 : LEAST_EXPONENT;
  if (min === max && !isWhole) {
    // 1e-323 is the smallest power of ten that a double holds.
    const exponent = Math.max(Number(min.toExponential().split("e")[1]), LEAST_EXPONENT + 1);
    const edges = edgesOfWidth(min, max, most, 1, exponent);
    if (edges) return edges;
  }
  // A power of ten below the width that divides the range into the most bins.
  const start = Math.floor(Math.log10(max / most - min / most)) - 1;
  for (let exponent = Math.max(start, least); ; exponent += 1) {
    for (const digit of [1, 2, 5]) {
      const edges = edgesOfWidth(min, max, most, digit, exponent);
      if (edges) return edges;
    }
  }
}

/**
 * Histogram edges. Without `breaks` and `bins`, {@link decimalEdges} of the
 * summary. With `bins`, a suggested class count, or else the class count of
 * the rule `breaks`, `pretty()` values over the range with at least one class,
 * as `graphics::hist()` computes them.
 */
export function histogramEdges(
  summary: HistogramSummary,
  options: { readonly breaks?: BreaksRule | null; readonly bins?: number | null } = {},
): number[] {
  if (!(summary.n > 0) || !Number.isFinite(summary.min) || !Number.isFinite(summary.max)) {
    throw new Error("A histogram needs at least one finite value to bin.");
  }
  const { breaks, bins } = options;
  const suggested = bins ?? (breaks ? classCount(summary, breaks) : null);
  if (suggested === null) return decimalEdges(summary);
  const count = Math.min(suggested, MAX_CLASSES);
  if (!(count >= 1)) {
    throw new Error(`\`bins\` must be at least 1; it is ${count}.`);
  }
  return pretty(summary.min, summary.max, count, 1);
}
