/**
 * How ECharts draws a series of many items, shared by the builders whose
 * scatter, heatmap, or custom series hold one item per row or cell.
 */

/** Items of one series ECharts draws in one frame. */
export const PROGRESSIVE_STEP = 50_000;

/**
 * Root members of an option that state how a long series is drawn: up to
 * {@link PROGRESSIVE_STEP} items at once, and more in parts of that size, one
 * part a frame, so the page answers between the parts.
 *
 * ECharts visits every item drawn so far again at each part, so the time grows
 * with the square of the items over the step: its default step of 400 from
 * 3,000 items takes seconds at 100,000. `"sequential"` keeps the parts in data
 * order; ECharts' default `"mod"` interleaves them, which stacks overlapping
 * items in another order than a chart drawn at once.
 */
export const PROGRESSIVE = Object.freeze({
  progressive: PROGRESSIVE_STEP,
  progressiveThreshold: PROGRESSIVE_STEP,
  progressiveChunkMode: "sequential",
});
