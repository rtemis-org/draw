/**
 * Leaves out ticks of a rug that add no visible color: a rug of a million rows
 * holds a few thousand places a screen can tell apart, and ECharts lays out an
 * element for each tick given.
 */

/** Ticks up to which a rug is drawn whole. */
const THIN_FROM = 10_000;

/** The width of a place of a rug on an axis of [0, 1]: a quarter of a pixel on 1,000. */
const PLACE = 1 / 4000;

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
