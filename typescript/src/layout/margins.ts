/**
 * The side margins of a chart whose config sets none: they narrow with the
 * surface, so a pane keeps its width for the plot. A margin that the config
 * sets stays as it is.
 */
import type { AspectHint } from "../charts/line/config.ts";
import { DEFAULT_MARGIN, hasDefaultMargins, sideMargin } from "../shared/layout.ts";
import type { EChartsInstance, LooseOption, OptionRecord } from "./instance.ts";

/**
 * Gives the grid of `option` the default side margins of the surface's width,
 * on the chart and in the returned option, from which the later steps reserve
 * the space of the legend and the keys. A side that holds a zoom slider keeps
 * the builder's margin.
 */
export function fitSideMargins(chart: EChartsInstance, option: OptionRecord): OptionRecord {
  const grids = [option.grid ?? []].flat() as LooseOption[];
  const [grid] = grids;
  if (grids.length !== 1 || !(grid && hasDefaultMargins(grid))) return option;
  const margin = sideMargin(chart.getWidth());
  const sides = Object.fromEntries(
    ["left", "right"].filter((side) => grid[side] === DEFAULT_MARGIN).map((side) => [side, margin]),
  );
  const drawn = chart.getModel().getComponent("grid");
  if (drawn && Object.keys(sides).some((side) => drawn.get(side) !== margin)) {
    chart.setOption({ grid: sides });
  }
  return { ...option, grid: { ...grid, ...sides } };
}

/**
 * The hint of a fixed-aspect box with the default side margins of a surface
 * `width` pixels wide, also at the side of the builder's column for the keys.
 */
export function narrowedAspect(
  aspect: AspectHint,
  option: OptionRecord,
  width: number,
): AspectHint {
  const [grid] = [option.grid ?? []].flat() as LooseOption[];
  if (!(grid && hasDefaultMargins(grid))) return aspect;
  const margin = (set: number) =>
    set === DEFAULT_MARGIN || set === grid.staticKeys?.right ? sideMargin(width) : set;
  return { ...aspect, leftPx: margin(aspect.leftPx), rightPx: margin(aspect.rightPx) };
}
