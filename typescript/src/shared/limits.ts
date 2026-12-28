/**
 * Axis limits derived from data, shared by the cartesian builders. They equal
 * rtemis.draw's `calc_limits()` and `equal_axis_limits()`, which `resolve()`
 * runs to record the limits in a config.
 */

import { SCATTER_DEFAULTS } from "../options/defaults.ts";

/** An axis's `[min, max]`. */
export type AxisLimits = readonly [number, number];

/** The limit members of a config whose axes ECharts scales to the data. */
export interface LimitMembers {
  /** X axis limits; unset derives them from the data. On a time axis, epoch milliseconds. */
  readonly xlim?: readonly number[] | null;
  /** Y axis limits; unset derives them from the data. */
  readonly ylim?: readonly number[] | null;
}

/** The limits of a member of two numbers, or `null` where unset; another length or order stops with an error. */
export function memberLimits(
  limits: readonly number[] | null | undefined,
  member: string,
): AxisLimits | null {
  if (!limits || limits.length === 0) return null;
  const [min, max] = limits as [number, number];
  if (limits.length !== 2 || !(min < max) || !Number.isFinite(max - min)) {
    throw new Error(
      `\`${member}\` must hold two increasing finite numbers, not [${limits.join(", ")}].`,
    );
  }
  return [min, max];
}

/** The `min` and `max` of an ECharts axis with the limits of a member; none where unset. */
export function limitRange(
  limits: readonly number[] | null | undefined,
  member: string,
): { min?: number; max?: number } {
  const own = memberLimits(limits, member);
  return own ? { min: own[0], max: own[1] } : {};
}

/** Fraction of the data range each axis extends by when its limits are unset. */
export const DEFAULT_PAD: number = SCATTER_DEFAULTS.pad;

/** The lowest and the highest of the finite values, or `null` without one. */
export function finiteRange(values: readonly unknown[]): AxisLimits | null {
  let min = Number.POSITIVE_INFINITY;
  let max = Number.NEGATIVE_INFINITY;
  for (const v of values) {
    if (typeof v !== "number" || !Number.isFinite(v)) continue;
    if (v < min) min = v;
    if (v > max) max = v;
  }
  return min > max ? null : [min, max];
}

/**
 * The range of the finite values extended by `pad` times the range on each
 * side, or `null` without a finite value. One value has no range: a tenth of
 * its magnitude, or 1 at zero, stands in for it, and a `pad` of 0 takes the
 * default, since an axis needs two different ends.
 */
export function calcLimits(values: readonly unknown[], pad = DEFAULT_PAD): AxisLimits | null {
  const range = finiteRange(values);
  if (!range) return null;
  const [min, max] = range;
  if (min === max) {
    const room = (pad || DEFAULT_PAD) * (Math.abs(min) * 0.1 || 1);
    return [min - room, max + room];
  }
  const span = max - min;
  return [min - pad * span, max + pad * span];
}

/**
 * The limits of an axis that shows magnitudes from zero, such as a filled
 * area's: the range of the finite values and zero, extended by `pad` times
 * that range on each side away from zero, so zero is an end of the axis when
 * the values do not cross it, and [0, 1] for values of zero alone. `null`
 * without a finite value.
 */
export function calcLimitsFromZero(
  values: readonly unknown[],
  pad = DEFAULT_PAD,
): AxisLimits | null {
  const range = finiteRange(values);
  if (!range) return null;
  const min = Math.min(range[0], 0);
  const max = Math.max(range[1], 0);
  const span = max - min;
  if (span === 0) return [0, 1];
  return [min === 0 ? 0 : min - pad * span, max === 0 ? 0 : max + pad * span];
}

/**
 * The limits of a plot that is both square and equally scaled, whose two axes
 * span one interval: the limits given for either axis, or the padded range of
 * both axes' values. Either request alone leaves the limits as given.
 */
export function equalAxisLimits(
  x: readonly unknown[] | null,
  y: readonly unknown[],
  xlim: AxisLimits | null,
  ylim: AxisLimits | null,
  pad: number,
  square: boolean,
  equalAxes: boolean,
): { xlim: AxisLimits | null; ylim: AxisLimits | null } {
  if (!square || !equalAxes) return { xlim, ylim };
  if (xlim && ylim) {
    const same = xlim.every(
      (v, i) => Math.abs(v - (ylim[i] as number)) <= 1.5e-8 * Math.max(1, Math.abs(v)),
    );
    if (!same) {
      throw new Error(
        `\`square\` and \`equal_axes\` together require both axes to span the same interval, but \`xlim\` is [${xlim.join(", ")}] and \`ylim\` is [${ylim.join(", ")}]. Give them the same limits, or unset one of the two.`,
      );
    }
    return { xlim, ylim };
  }
  const common = xlim ?? ylim ?? calcLimits([...(x ?? []), ...y], pad);
  return common ? { xlim: common, ylim: common } : { xlim, ylim };
}

/**
 * The lowest and the highest of `values`, from `low` and `high` for none. A
 * loop: `Math.max(...values)` passes each value as an argument, and above about
 * 120,000 of them the call exceeds the stack.
 */
export function extent(
  values: Iterable<number>,
  low = Number.POSITIVE_INFINITY,
  high = Number.NEGATIVE_INFINITY,
): [number, number] {
  let min = low;
  let max = high;
  for (const v of values) {
    if (v < min) min = v;
    if (v > max) max = v;
  }
  return [min, max];
}

/** A value axis with ticks at multiples of a nice interval. */
export interface NiceAxis {
  readonly min: number;
  readonly max: number;
  /** 1, 2, or 5 times a power of ten. */
  readonly interval: number;
  /** Decimal places of the interval, which every tick label takes. */
  readonly decimals: number;
}

/**
 * The axis that spans `[min, max]` with the least room beyond it, among
 * intervals of 1, 2, 2.5, or 5 times a power of ten giving `fewest` to
 * `most` intervals; the limits are the multiples of the interval at or beyond
 * the range, and ties go to fewer decimals, then to a count nearer four. A range of
 * zero is widened by 5% of the value's magnitude, at least 1.
 */
export function niceAxis(min: number, max: number, fewest = 3, most = 6): NiceAxis {
  let lo = min;
  let hi = max;
  if (lo === hi) {
    const r = Math.max(1, Math.abs(lo) * 0.05);
    lo -= r;
    hi += r;
  }
  const decimalsOf = (interval: number) => {
    const text = Number(interval.toPrecision(12)).toString();
    const [, frac = ""] = text.split(".");
    return text.includes("e-") ? Number(text.split("e-")[1]) + frac.length : frac.length;
  };
  let best: NiceAxis | null = null;
  let bestSpan = Number.POSITIVE_INFINITY;
  const top = Math.floor(Math.log10((hi - lo) / fewest)) + 1;
  for (let e = top; e >= top - 2; e--) {
    for (const m of [1, 2, 2.5, 5]) {
      const interval = m * 10 ** e;
      const decimals = Math.max(0, decimalsOf(interval));
      const clean = (v: number) => Number(v.toFixed(Math.min(20, decimals + 2)));
      const a = clean(Math.floor(lo / interval + 1e-9) * interval);
      const b = clean(Math.ceil(hi / interval - 1e-9) * interval);
      const n = Math.round((b - a) / interval);
      if (n < fewest || n > most) continue;
      const span = b - a;
      const better =
        best === null ||
        span < bestSpan - 1e-9 * span ||
        (Math.abs(span - bestSpan) <= 1e-9 * span &&
          (decimals < best.decimals ||
            (decimals === best.decimals &&
              Math.abs(n - 4) < Math.abs(Math.round((best.max - best.min) / best.interval) - 4))));
      if (better) {
        best = { min: a, max: b, interval: clean(interval), decimals };
        bestSpan = span;
      }
    }
  }
  if (best) return best;
  const interval = (hi - lo) / 4;
  return { min: lo, max: hi, interval, decimals: Math.max(0, decimalsOf(interval)) };
}
