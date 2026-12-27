/**
 * The margins of a chart whose config sets none: they narrow with the
 * surface, so a pane keeps its space for the plot. A margin that the config
 * sets stays as it is.
 */
import type { AspectHint } from "../charts/line/config.ts";
import { CAPTION_ID } from "../shared/caption.ts";
import { DEFAULT_MARGIN, endMargin, hasDefaultMargins, sideMargin } from "../shared/layout.ts";
import type { EChartsInstance, LooseOption, OptionRecord } from "./instance.ts";

/**
 * Gives the grid of `option` the default margins of the surface's size, on the
 * chart and in the returned option, from which the later steps reserve the
 * space of the legend and the keys. A side that holds a zoom slider keeps the
 * builder's margin, and so does the top below a title or a toolbox, which grows
 * where the title is higher than it.
 */
export function fitMargins(chart: EChartsInstance, option: OptionRecord): OptionRecord {
  const grids = [option.grid ?? []].flat() as LooseOption[];
  const [grid] = grids;
  if (grids.length !== 1 || !(grid && hasDefaultMargins(grid))) return option;
  const [side, end] = [sideMargin(chart.getWidth()), endMargin(chart.getHeight())];
  const margins: Record<string, number> = {
    left: side,
    right: side,
    top: hasHeader(option) ? Math.max(DEFAULT_MARGIN, titleBottom(chart)) : end,
    bottom: end,
  };
  const fitted = Object.fromEntries(
    Object.entries(margins).filter(([name]) => grid[name] === DEFAULT_MARGIN),
  );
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

/** The lower edge, in pixels, of the titles drawn in the upper half of `chart`, their padding included. */
function titleBottom(chart: EChartsInstance): number {
  let bottom = 0;
  chart.getModel().eachComponent("title", (model: EChartsInstance) => {
    const { group } = chart.getViewOfComponentModel(model);
    const box = group.getBoundingRect().clone();
    box.applyTransform(group.getComputedTransform());
    if (box.y < chart.getHeight() / 2) bottom = Math.max(bottom, Math.ceil(box.y + box.height));
  });
  return bottom;
}

/**
 * The hint of a fixed-aspect box with the default side margins of a surface
 * `width` pixels wide, also at the side of the builder's column for the keys,
 * and the top margin of the fitted `option` where a title deepens it.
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
  const top = typeof grid.top === "number" ? grid.top : 0;
  return {
    ...aspect,
    topPx: Math.max(aspect.topPx, top),
    leftPx: margin(aspect.leftPx),
    rightPx: margin(aspect.rightPx),
  };
}
