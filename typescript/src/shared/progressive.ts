/**
 * How ECharts draws a series of many items, shared by the builders whose
 * scatter, heatmap, or custom series hold one item per row or cell.
 */

/** The fewest and the most items of a series that ECharts draws in one frame. */
const STEP_MIN = 10_000;
const STEP_MAX = 50_000;

/** A series, or a dataset that series read, by the items it holds. */
interface Items {
  readonly data?: unknown;
  readonly source?: unknown;
}

const count = (items: unknown) => (Array.isArray(items) ? items.length : 0);

/**
 * Root members of an option, or members of a series, that state how a long
 * series is drawn: up to a step of items at once, and more in parts of that
 * size, one part a frame, so the page answers between the parts. The step is a
 * quarter of the longest series of `holders`, from 10,000 to 50,000 items.
 *
 * ECharts visits every item drawn so far again at each part, so the time grows
 * with the number of parts: its default step of 400 from 3,000 items takes
 * seconds at 100,000, and a step of 10,000 more than doubles the time of
 * 1,000,000 cells. A step of 50,000 for all would draw each of several groups
 * of 33,000 points whole, in one frame. `"sequential"` keeps the parts in data
 * order; ECharts' default `"mod"` interleaves them, which stacks overlapping
 * items in another order than a chart drawn at once.
 */
export function progressive(holders: readonly Items[]) {
  const longest = holders.reduce((m, h) => Math.max(m, count(h.data), count(h.source)), 0);
  const step = Math.min(STEP_MAX, Math.max(STEP_MIN, Math.ceil(longest / 4)));
  return { progressive: step, progressiveThreshold: step, progressiveChunkMode: "sequential" };
}
