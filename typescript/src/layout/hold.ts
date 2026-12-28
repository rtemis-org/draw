/**
 * The layout of a drawn chart without its series: each `setOption()` of a fit
 * step runs ECharts' whole update, which visits every item of every series
 * and paints the surface. A fit needs the axes, the legend, and the other
 * components alone, so the series wait and are drawn once at its end.
 */
import type { EChartsInstance, LooseOption } from "./instance.ts";

/** The methods through which ECharts draws a series. */
const DRAWS = ["render", "incrementalPrepareRender", "incrementalRender"] as const;

/**
 * Runs `layout` with the drawing of `chart`'s series and its painting held,
 * then draws the series where the layout leaves them, in one update. A layout
 * that sets no option draws nothing. A chart without ECharts' views, as a
 * host's stub, runs `layout` as it is.
 */
export function holdSeries<T>(chart: EChartsInstance, layout: () => T): T {
  if (typeof chart?.getViewOfSeriesModel !== "function") return layout();
  // biome-ignore lint/suspicious/noExplicitAny: ECharts' views have no published types.
  const views = new Set<any>();
  chart.getModel().eachSeries((model: EChartsInstance) => {
    const view = chart.getViewOfSeriesModel(model);
    if (view) views.add(view);
  });
  const zr = chart.getZr();
  const flush = Object.getOwnPropertyDescriptor(zr, "flush");
  let held = false;
  // Own properties shadow the methods of the views' classes until released.
  for (const view of views) {
    for (const name of DRAWS) {
      if (typeof view[name] === "function") {
        view[name] = () => {
          held = true;
        };
      }
    }
  }
  zr.flush = () => {};
  try {
    return layout();
  } finally {
    for (const view of views) for (const name of DRAWS) delete view[name];
    if (flush) Object.defineProperty(zr, "flush", flush);
    else delete zr.flush;
    if (held) chart.setOption({});
  }
}

/**
 * Resizes a chart within a fit. `CanvasPainter.resize()` paints before it takes
 * the new size, so a chart that has not been painted would get a canvas of its
 * old size: the first paint then waits for the end of the fit.
 */
export function resizeSurface(
  chart: EChartsInstance,
  size: { readonly width: number; readonly height: number },
): void {
  const painter = chart.getZr?.().painter;
  if (!painter || chart.getDom?.()?.querySelector?.("canvas")) {
    chart.resize(size);
    return;
  }
  painter.refresh = () => {};
  try {
    chart.resize(size);
  } finally {
    delete painter.refresh;
  }
}

/**
 * Whether the drawn grids hold every member of `grids`, in their order. An
 * update of the grids runs ECharts' whole update, which visits every item of
 * every series, so a step sets only grids that differ.
 */
export function hasGrids(chart: EChartsInstance, grids: readonly LooseOption[]): boolean {
  const drawn: EChartsInstance[] = [];
  chart.getModel().eachComponent("grid", (grid: EChartsInstance) => drawn.push(grid));
  return grids.every((grid, i) =>
    Object.entries(grid).every(
      ([key, value]) => drawn[i] && (drawn[i].get(key) ?? null) === (value ?? null),
    ),
  );
}
