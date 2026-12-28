/**
 * The fit phase: the layout that depends on the surface and on measured
 * content, computed after `setOption` and after every resize, in the browser
 * and in Node. `fit()` is the one entry point hosts call; it runs its steps in
 * a fixed order, each a no-op unless the option or the context calls for it,
 * and each derived from the authored option, so repeated passes do not
 * accumulate.
 */
import { type A3FitHints, fitA3 } from "../charts/a3/fit.ts";
import { fitGantt } from "../charts/gantt/fit.ts";
import { fitHeatmap, type HeatmapHints } from "../charts/heatmap/config.ts";
import { fitBinTicks } from "../charts/histogram/fit.ts";
import type { AspectHint } from "../charts/line/config.ts";
import { fitPairs } from "../charts/pairs/fit.ts";
import { fitPieLabels } from "../charts/pie/fit.ts";
import { fitRadar, resetRadar } from "../charts/radar/fit.ts";
import { fitSankey } from "../charts/sankey/fit.ts";
import { fitRiskNames, fitSurvivalLabels } from "../charts/survival/fit.ts";
import { HEADER_GAP } from "../shared/layout.ts";
import { aspectGrid, fitAspectAxes } from "./aspect.ts";
import { fitCategoryLabels, fitEndpointLabels, fitTimeTicks, fitValueTicks } from "./axes.ts";
import { fitCaption } from "./caption.ts";
import { clearHeader, resetPlaces } from "./clear.ts";
import { boxHeader, fitHeader, type HeaderHint, wrapLegend } from "./header.ts";
import { heatmapLabels } from "./heatmap.ts";
import { holdSeries } from "./hold.ts";
import {
  type fitKeys,
  fitLegend,
  type KeyPlacement,
  keyPlacement,
  keyState,
  placeColorScale,
  withoutKeyColumn,
} from "./keys.ts";
import { LEGEND_TITLE_ID, layoutLegend } from "./legend.ts";
import { fitMargins, narrowedAspect } from "./margins.ts";
import { paintedExtent } from "./measure.ts";
import { graphicBox, legendPlace } from "./place.ts";
import { centerColorScales, layoutColorScale } from "./scales.ts";
import { fitSteps, hasUnfittedSteps } from "./steps.ts";
import { fitSymbolsAndKeys } from "./symbols.ts";
import { clearTitle, fitTitle, hasPlotEdges } from "./title.ts";

/** The ECharts module, for text measurement. */
export type FitECharts = Parameters<typeof fitKeys>[0];

/** The ECharts instance a fit measures and updates. */
export type FitChart = Parameters<typeof fitKeys>[1];

/** The build-time layout hints of a chart, by the step that reads them. */
export interface FitHints {
  /** A heatmap's cell counts and margins, from `heatmapHints()`. */
  readonly heatmap?: Partial<HeatmapHints> | null;
  /** The fixed-aspect plotting box, from `aspectHints`. */
  readonly aspect?: AspectHint | null;
  /** An A3 diagram's glyph sizes, from `a3SurfaceHints()`, with the host's grid and height flags. */
  readonly a3?: A3FitHints | null;
  /**
   * What the host's user sets of the space around the header. Unset, the margins
   * of a host without legend members stay as built.
   */
  readonly header?: HeaderHint | null;
}

/** A chart's legend members, as its config sets them. */
export interface FitLegendMembers {
  /** An edge or a corner of the plotting area. */
  readonly position?: string | null;
  /** `outside` or `inside` the plotting area. */
  readonly placement?: string | null;
  /** `horizontal` or `vertical`; unset follows the position (`legendOrientation()`). */
  readonly orientation?: string | null;
  readonly title?: string | null;
  /** The title sits above a horizontal legend's items rather than before its first row. */
  readonly titleAbove?: boolean | null;
  /** `visualMap` when the members place the color scale rather than a categorical legend. */
  readonly target?: string | null;
}

/** What `fit()` needs from its host. */
export interface FitContext {
  /** The chart type of the build request (`chart/<type>/v1`); unset for an option no builder made. */
  readonly type?: string | null;
  /** The option the host set, before any fit: every step starts from it. */
  readonly option: Record<string, unknown>;
  /** The build-time layout hints. */
  readonly hints?: FitHints;
  /**
   * The legend members. With them, the legend and the color scale take the
   * members' position and placement; without them, the legend stays where
   * the option puts it and its row aligns with the plot area.
   */
  readonly members?: FitLegendMembers | null;
  /** Where the keys of a scatter chart sit; unset, at the members' position, or right of the plot without members. */
  readonly placement?: KeyPlacement | null;
  /** The surface's height is fixed; an unbounded surface takes that of an A3 diagram or of square heatmap cells. */
  readonly bounded?: boolean;
}

/**
 * What a fit leaves: `state` changes when a later setOption or resize moves
 * what the fit placed, and `height` is the height that an A3 diagram or square
 * heatmap cells took on an unbounded surface.
 */
export interface FitResult {
  readonly state: string;
  readonly height?: number;
}

/**
 * Events after which a host fits again: a legend toggle or scroll changes a
 * centered legend's width, and zoom and restore change the axis extents.
 */
export const FIT_EVENTS = Object.freeze([
  "legendselectchanged",
  "legendscroll",
  "datazoom",
  "restore",
] as const);

/** Chart types whose legend and grid only their own fit lays out. */
const OWN_LAYOUT = new Set(["a3"]);
/** Chart types with a plotting area whose own fit places the title beside a toolbar. */
const OWN_HEADER = new Set(["gantt"]);

/**
 * Fits a drawn chart to its surface. With legend members: the margins
 * that the config leaves unset, the Gantt chart's labels and legend, an A3
 * diagram's rail and glyph scale, the fixed-aspect box, square heatmap cells,
 * Sankey labels, the categorical legend at the members' position, the cells of
 * a pairs chart, edge-aligned pie labels, the scatter chart's keys or the color
 * scale, and the ticks and end labels of value axes. Without them: square
 * heatmap cells, the scatter chart's keys at `placement` or any other chart's
 * vertical color scale, and the legend row aligned with the plot area. Both
 * give a date axis the ticks that its width holds, a histogram's axis ticks on
 * the edges of its bins, a category axis its labels level or turned
 * (`fitCategoryLabels()`), a heatmap the margins of its labels and the values
 * that fit its cells (`heatmapLabels()`), the symbols of a scatter chart's `size` a largest
 * diameter by the plot's width, unless `point_size` is set, and a step line the
 * path that keeps its corners (`fitSteps()`), a title the edges or the
 * middle of the plotting area (`fitTitle()`), and the plot the top margin of its
 * header (`fitHeader()`). Call after `setOption` and after a
 * resize, outside ECharts' own render pass. Without members, an A3 diagram's
 * hints run the A3 fit and nothing else. A radar takes the largest radius at
 * which the names of its indicators clear the title, the legend, and the edges
 * of the surface (`fitRadar()`).
 */
export function fit(echarts: FitECharts, chart: FitChart, given: FitContext): FitResult {
  const context = legendPlace(chart) ? withoutPosition(chart, given) : given;
  const isBox =
    !hasPlotEdges(chart, context.type) &&
    !OWN_LAYOUT.has(context.type ?? "") &&
    !context.option.grid3D &&
    typeof (chart as { getViewOfSeriesModel?: unknown }).getViewOfSeriesModel === "function";
  const header = isBox ? boxHeader(chart, context) : null;
  const isRadar = isBox && context.type === "radar";
  if (isRadar) resetRadar(chart, context);
  header?.reset();
  if (header) resetPlaces(chart, context);
  const { height } = holdSeries(chart, () => layOut(echarts, chart, context));
  if (!hasPlotEdges(chart, context.type)) {
    const placeHeader = () => {
      titleAndLegend(echarts, chart, context, false);
      // The layout placed a legend of the members by a title at the edge of the surface.
      if (isTitleMet(chart, context)) {
        holdSeries(chart, () => layOut(echarts, chart, context));
        titleAndLegend(echarts, chart, context, false);
      }
    };
    placeHeader();
    // The title begins at the marks, which move with the room that it leaves them.
    if (header && clearHeader(chart, header.room().top)) placeHeader();
    // The title begins at the names of a radar, which move with its radius.
    for (let pass = 0; isRadar && header && pass < MAX_PASSES; pass++) {
      if (!fitRadar(chart, header.room())) break;
      placeHeader();
    }
    header?.drop();
  }
  // The end of the layout draws the series, whose elements the steps change.
  fitSteps(chart);
  return { state: fitState(chart), ...(height === undefined ? {} : { height }) };
}

/**
 * The context of a chart whose theme gives the legend a free place: no step
 * takes room at a position, and a host that places the legend itself has the
 * legend, or without one the color scale, placed.
 */
function withoutPosition(chart: FitChart, given: FitContext): FitContext {
  // biome-ignore lint/suspicious/noExplicitAny: the steps read ECharts' untyped model API.
  const model = (chart as any).getModel();
  const hasScale = given.type !== "scatter" && !model.getComponent("legend");
  const members = given.members ?? { target: hasScale ? "visualMap" : null };
  return {
    ...given,
    placement: null,
    members: { ...members, position: null, placement: "inside" },
  };
}

/**
 * The most passes a fit takes: each one places the keys beside the plot that
 * the last ticks left, and the plot under the header that the last pass left.
 */
const MAX_PASSES = 5;

/**
 * Lays the chart out and then sets the ticks its width holds. The tick labels
 * overhang the plot, so other ticks can move it; the layout then runs again
 * around the plot where it is.
 */
function layOut(
  echarts: FitECharts,
  chart: FitChart,
  context: FitContext,
): { height: number | undefined } {
  // biome-ignore lint/suspicious/noExplicitAny: the steps read ECharts' untyped model API.
  const instance = chart as any;
  const { members, option } = context;
  const heatmap = heatmapLabels(echarts, instance, context);
  const isPlaced = hasPlotEdges(instance, context.type) && !OWN_HEADER.has(context.type ?? "");
  const header = isPlaced ? fitHeader(instance, context) : null;
  let height: number | undefined;
  for (let pass = 0; pass < MAX_PASSES; pass++) {
    const sized: { context: FitContext; height?: number } = heatmap?.size(
      header ? header.shift.top + header.shift.bottom : 0,
    ) ?? { context };
    const current = header?.apply(sized.context) ?? sized.context;
    if (members) {
      height = fitWithMembers(echarts, chart, current, members, header?.shift.bottom ?? 0);
    } else fitWithoutMembers(echarts, chart, current);
    height = sized.height ?? height;
    const placed = plotArea(instance);
    fitTimeTicks(instance, { option });
    fitCategoryLabels(echarts, instance, { option });
    fitBinTicks(instance, { option });
    if (members) fitValueTicks(instance, { option });
    const isAgain = heatmap?.place() ?? false;
    if (header) titleAndLegend(echarts, instance, context, true);
    const isSettled = header?.settle() ?? true;
    if (!isAgain && isSettled && plotArea(instance) === placed) break;
  }
  if (members) fitEndpointLabels(instance, { option });
  fitSurvivalLabels(echarts, instance, { option });
  if (hasPlotEdges(instance, context.type)) titleAndLegend(echarts, instance, context, true);
  header?.drop();
  return { height };
}

/** Whether the title of a chart without a plotting area runs into a legend that the members place, or into its title. */
function isTitleMet(chart: FitChart, { members }: FitContext): boolean {
  // biome-ignore lint/suspicious/noExplicitAny: the steps read ECharts' untyped model API.
  const instance = chart as any;
  if (!members?.position || typeof instance.getViewOfComponentModel !== "function") return false;
  const [title, legend] = ["title", "legend"].map((type) => {
    const model = instance.getModel().getComponent(type);
    return model ? paintedExtent(instance.getViewOfComponentModel(model).group) : null;
  });
  return [legend, graphicBox(instance, LEGEND_TITLE_ID)].some(
    (box) =>
      title &&
      box &&
      title.x < box.x + box.width + HEADER_GAP &&
      box.x < title.x + title.width + HEADER_GAP &&
      title.y < box.y + box.height &&
      box.y < title.y + title.height,
  );
}

/** Places the title, and then a legend that the title meets, for a host that places the legend itself. */
function titleAndLegend(
  echarts: FitECharts,
  chart: FitChart,
  { option, type, members }: FitContext,
  byPlot: boolean,
): void {
  fitTitle(echarts, chart, { option, byPlot });
  if (!members && !(type && OWN_LAYOUT.has(type))) clearTitle(chart, { option });
}

/** The first plotting area's rectangle in whole pixels, as a string; empty without one. */
// biome-ignore lint/suspicious/noExplicitAny: ECharts' model API has no published types.
function plotArea(chart: any): string {
  const rect = chart.getModel?.().getComponent("grid")?.coordinateSystem?.getRect();
  return rect ? [rect.x, rect.y, rect.width, rect.height].map(Math.round).join(" ") : "";
}

/** The layout for a host that places the legend itself. */
function fitWithoutMembers(echarts: FitECharts, chart: FitChart, context: FitContext): void {
  const { type } = context;
  // biome-ignore lint/suspicious/noExplicitAny: the steps read ECharts' untyped model API.
  const instance = chart as any;
  const named = fitRiskNames(echarts, instance, context.option, true);
  const { option, foot, shift } = fitCaption(echarts, instance, named);
  const a3 = context.hints?.a3;
  if (a3) {
    // biome-ignore lint/suspicious/noExplicitAny: the A3 fit reads ECharts' untyped model API.
    fitA3(chart as any, { option, hints: a3, bounded: context.bounded ?? true });
  } else if (!(type && OWN_LAYOUT.has(type))) {
    const heatmap = context.hints?.heatmap;
    if (heatmap) fitHeatmap(chart, option, deepened(heatmap, shift) as HeatmapHints);
    if (type === "scatter") {
      fitSymbolsAndKeys(echarts, chart, {
        option,
        foot,
        ...(context.placement ? { placement: context.placement } : {}),
      });
    } else {
      placeColorScale(chart, { option });
    }
    if (context.hints?.header) wrapLegend(instance, { option });
    fitLegend(chart, { option });
    if (type === "pairs") fitPairs(echarts, chart, { option });
  }
}

/** The layout at a host's legend members, with `under` pixels more below the plot. Returns the height an A3 diagram takes, if any. */
function fitWithMembers(
  echarts: FitECharts,
  chart: FitChart,
  context: FitContext,
  members: FitLegendMembers,
  under: number,
): number | undefined {
  // biome-ignore lint/suspicious/noExplicitAny: the steps read ECharts' untyped model API.
  const instance = chart as any;
  const { type } = context;
  const place = legendPlace(instance);
  const named = fitRiskNames(
    echarts,
    instance,
    fitMargins(instance, withoutKeyColumn(context.option)),
  );
  const { option, foot, shift } = fitCaption(echarts, instance, named);
  const hints = {
    ...context.hints,
    heatmap: context.hints?.heatmap && deepened(context.hints.heatmap, shift),
    aspect: context.hints?.aspect && deepened(context.hints.aspect, shift),
  };
  const bounded = context.bounded ?? true;
  fitGantt(echarts, instance, {
    option,
    legendPosition: place ? "free" : (members.position ?? null),
  });
  let height: number | undefined;
  if (hints.a3) {
    fitA3(instance, { option, hints: hints.a3, bounded });
    if (!bounded && hints.a3.autoHeight) height = instance.getHeight();
  }
  const aspect = hints.aspect && narrowedAspect(hints.aspect, option, instance.getWidth());
  const fitBox = () => {
    if (!aspect) return;
    instance.setOption({ grid: aspectGrid(option, aspect) });
    fitAspectAxes(instance, aspect);
  };
  fitBox();
  if (hints.heatmap?.squareCells) fitSquareCells(instance, option, hints.heatmap as HeatmapHints);
  fitSankey(echarts, instance, { option });
  // The end labels change the axis labels' extent, and with it the plotting
  // area the legend aligns with, so they are set before the legend is laid
  // out and again after it changes the axis lengths.
  if (fitEndpointLabels(instance, { option })) fitBox();
  wrapLegend(instance, { option, members });
  layoutLegend(echarts, instance, {
    // The first grid of a pairs chart is its plotting area; fitPairs() places
    // the cells in what the legend leaves of it.
    option: type === "pairs" ? { ...option, grid: [option.grid].flat().slice(0, 1) } : option,
    position: members.position ?? null,
    placement: members.placement ?? null,
    place,
    orientation: members.orientation ?? null,
    title: members.title ?? null,
    titleAbove: members.titleAbove ?? false,
    target: members.target ?? null,
    aspect: aspect ?? null,
    foot,
    offset: context.hints?.header?.offset ?? 0,
    under,
  });
  if (type === "pairs") fitPairs(echarts, instance, { option });
  fitPieLabels(echarts, instance, { option });
  if (type === "scatter") {
    let hasLegend = false;
    instance.getModel().eachComponent("legend", (model: FitModel) => {
      if (model.get("show") && model.getData().length) hasLegend = true;
    });
    fitSymbolsAndKeys(echarts, chart, {
      option: aspect ? { ...option, grid: aspectGrid(option, aspect) } : option,
      placement:
        context.placement ??
        keyPlacement(
          members.position,
          members.placement,
          hasLegend,
          place ? { place, orientation: members.orientation ?? null } : null,
        ),
      foot,
      ...(aspect ? { afterReserve: () => fitAspectAxes(instance, aspect) } : {}),
    });
  } else if (members.target === "visualMap") {
    layoutColorScale(echarts, instance, {
      option,
      position: members.position ?? null,
      placement: members.placement ?? null,
      place,
      orientation: members.orientation ?? null,
      title: members.title ?? null,
      heatmap: hints.heatmap ?? null,
      foot,
    });
  } else {
    centerColorScales(instance, { option });
  }
  return height;
}

/** The hints of a plot whose bottom margin is `shift` pixels deeper than they state. */
function deepened<T extends { readonly botPx?: number }>(hints: T, shift: number): T {
  return shift === 0 || hints.botPx === undefined
    ? hints
    : { ...hints, botPx: hints.botPx + shift };
}

interface FitModel {
  get(key: string): unknown;
  getData(): unknown[];
}

/**
 * Square heatmap cells, which fail on hints or a surface that leave no room
 * for the cells: a host with legend members exports what it draws, where a
 * chart without room for its cells would be wrong. Hints without square cells
 * leave the chart as it is.
 */
export function fitSquareCells(
  chart: FitChart & { getWidth(): number; getHeight(): number },
  option: Record<string, unknown>,
  hints: HeatmapHints,
): void {
  if (!hints.squareCells) return;
  const { nRows, nCols, leftPx, rightPx, topPx, botPx } = hints;
  if (
    ![nRows, nCols].every((v) => Number.isInteger(v) && v > 0) ||
    ![leftPx, rightPx, topPx, botPx].every((v) => Number.isFinite(v) && v >= 0)
  ) {
    throw new Error("Supply positive heatmap dimensions and nonnegative pixel margins.");
  }
  const cell = Math.min(
    (chart.getWidth() - leftPx - rightPx) / nCols,
    (chart.getHeight() - topPx - botPx) / nRows,
  );
  if (cell <= 0) {
    throw new Error("Increase figure dimensions to leave room for heatmap cells and margins.");
  }
  fitHeatmap(chart, option, hints);
}

/**
 * The geometry a fit places, as a string: equal before and after a pass
 * means nothing moved it since. Hosts compare it to skip a redundant fit.
 */
export function fitState(chart: FitChart): string {
  return hasUnfittedSteps(chart) ? `${keyState(chart)} steps` : keyState(chart);
}
