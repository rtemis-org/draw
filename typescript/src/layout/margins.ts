/**
 * The margins of a chart whose config sets none: they narrow with the
 * surface, so a pane keeps its space for the plot. A margin that the config
 * sets stays as it is.
 */
import type { AspectHint } from "../charts/line/config.ts";
import { CAPTION_ID } from "../shared/caption.ts";
import { DEFAULT_MARGIN, endMargin, hasDefaultMargin, sideMargin } from "../shared/layout.ts";
import type { EChartsInstance, LooseOption, OptionRecord } from "./instance.ts";

/**
 * Gives the grid of `option` the default margins of the surface's size, on the
 * chart and in the returned option, from which the later steps reserve the
 * space of the legend and the keys. A side that the config sets keeps its
 * margin. A side that holds a zoom slider keeps the
 * builder's margin, and so does the top below a title or a toolbox, which
 * `fitHeader()` places.
 */
export function fitMargins(chart: EChartsInstance, option: OptionRecord): OptionRecord {
  const grids = [option.grid ?? []].flat() as LooseOption[];
  const [grid] = grids;
  if (grids.length !== 1 || !grid) return option;
  const [side, end] = [sideMargin(chart.getWidth()), endMargin(chart.getHeight())];
  const margins = {
    left: side,
    right: side,
    top: hasHeader(option) ? DEFAULT_MARGIN : end,
    bottom: end,
  };
  const fitted = Object.fromEntries(
    Object.entries(margins).filter(
      ([name]) =>
        hasDefaultMargin(grid, name as keyof typeof margins) && grid[name] === DEFAULT_MARGIN,
    ),
  );
  if (Object.keys(fitted).length === 0) return option;
  const drawn = chart.getModel().getComponent("grid");
  if (drawn && Object.entries(fitted).some(([name, margin]) => drawn.get(name) !== margin)) {
    chart.setOption({ grid: fitted });
  }
  return { ...option, grid: { ...grid, ...fitted } };
}

/** Whether a title or a toolbox stands above the plot. */
function hasHeader(option: OptionRecord): boolean {
  const titles = [option.title ?? []].flat() as LooseOption[];
  return (
    option.toolbox != null ||
    titles.some((title) => title?.id !== CAPTION_ID && (title?.text || title?.subtext))
  );
}

/**
 * The hint of a fixed-aspect box with the default side margins of a surface
 * `width` pixels wide, also at the side of the builder's column for the keys,
 * and the top margin of the fitted `option`.
 */
export function narrowedAspect(
  aspect: AspectHint,
  option: OptionRecord,
  width: number,
): AspectHint {
  const [grid] = [option.grid ?? []].flat() as LooseOption[];
  if (!grid) return aspect;
  const margin = (side: "left" | "right", set: number) =>
    hasDefaultMargin(grid, side) && (set === DEFAULT_MARGIN || set === grid.staticKeys?.right)
      ? sideMargin(width)
      : set;
  return {
    ...aspect,
    // The top of a grid with a height is that of its box, centered between the margins.
    topPx: typeof grid.top === "number" && grid.height == null ? grid.top : aspect.topPx,
    leftPx: margin("left", aspect.leftPx),
    rightPx: margin("right", aspect.rightPx),
  };
}
