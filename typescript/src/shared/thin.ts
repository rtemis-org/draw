/**
 * Leaves out marks that a chart cannot show apart, for charts whose axes span
 * [0, 1]: a curve or a rug of a million rows holds a few thousand marks a
 * screen can tell apart, and ECharts lays out an element for each mark given.
 */

/** Marks up to which nothing is left out. */
export const THIN_FROM = 10_000;

/** The distance on an axis of [0, 1] below which two vertices are one: 0.1 pixels on 1,000. */
const RESOLUTION = 1 / 10_000;

/** The width of a place of a rug on an axis of [0, 1]: a quarter of a pixel on 1,000. */
const PLACE = 1 / 4000;

/**
 * The vertices of a curve on [0, 1] axes that a chart draws, as indices in
 * order: the first, the last, and each vertex further than the resolution from
 * the last one kept on either axis. The curve through them, straight or
 * stepped, stays within the resolution of the whole curve on each axis. A curve
 * of up to {@link THIN_FROM} vertices keeps them all.
 */
export function curveVertices(x: readonly number[], y: readonly number[]): number[] {
  if (x.length <= THIN_FROM) return x.map((_, i) => i);
  const kept: number[] = [0];
  let last = 0;
  for (let i = 1; i < x.length - 1; i++) {
    const across = Math.abs((x[i] as number) - (x[last] as number));
    const up = Math.abs((y[i] as number) - (y[last] as number));
    if (across > RESOLUTION || up > RESOLUTION) {
      kept.push(i);
      last = i;
    }
  }
  kept.push(x.length - 1);
  return kept;
}

/**
 * The ticks of a rug on a [0, 1] axis that a chart draws, as indices in order.
 * Ticks of one place add up to the opacity 1 - (1 - `opacity`)^n: the ones
 * past 99.9% change no color channel by a step of 255, and are left out. A rug
 * of up to {@link THIN_FROM} ticks keeps them all.
 */
export function rugTicks(values: readonly number[], opacity: number): number[] {
  const all = values.map((_, i) => i);
  if (values.length <= THIN_FROM || !(opacity > 0)) return all;
  const most = opacity >= 1 ? 1 : Math.ceil(Math.log(0.001) / Math.log(1 - opacity));
  const held = new Map<number, number>();
  return all.filter((i) => {
    const place = Math.round((values[i] as number) / PLACE);
    const count = held.get(place) ?? 0;
    held.set(place, count + 1);
    return count < most;
  });
}
