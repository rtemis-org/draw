/**
 * Grid margins and zoom presets shared by the cartesian builders.
 */

/** The four plot-margin members of a config. */
export interface MarginMembers {
  readonly margin_top?: number | null;
  readonly margin_right?: number | null;
  readonly margin_bottom?: number | null;
  readonly margin_left?: number | null;
}

/** Margin in pixels on every side when a config sets none. */
export const DEFAULT_MARGIN = 36;

/**
 * Marks a grid whose config sets no margin, whose margins a fit narrows with
 * the surface ({@link sideMargin}, {@link endMargin}). ECharts and JSON leave a symbol out.
 */
const DEFAULT_MARGINS = Symbol("default margins");

/** Whether a built option's grid has the default margins of {@link cartesianGrid}. */
export function hasDefaultMargins(grid: object): boolean {
  return DEFAULT_MARGINS in grid;
}

/** Pixels between the lowest text of a chart's header and the plot, and between the plot's axis names and a legend below them. */
export const HEADER_GAP = 12;

/** The `top` of a title, whose padding of 5 pixels adds to it, and of a legend above the plot in a chart without a title. */
export const HEADER_TOP = 6;

/** Marks a grid whose config leaves the top margin to the header of the chart. ECharts and JSON leave a symbol out. */
const AUTO_TOP = Symbol("top margin of the header");

/** Marks `grid` as one whose top margin follows from the chart's header where `isAuto`, and returns it. */
export function withAutoTop<T extends object>(grid: T, isAuto = true): T {
  return isAuto ? Object.assign(grid, { [AUTO_TOP]: true }) : grid;
}

/** Whether the top margin of a built option's grid follows from the chart's header. */
export function hasAutoTop(grid: object): boolean {
  return AUTO_TOP in grid;
}

/** The least default margin, on a surface of {@link NARROW_WIDTH} or {@link SHORT_HEIGHT}. */
const LEAST_MARGIN = 8;
/** Width in pixels up to which the default side margins are {@link LEAST_MARGIN}. */
const NARROW_WIDTH = 300;
/** Width in pixels from which the default side margins are {@link DEFAULT_MARGIN}. */
const FULL_WIDTH = 600;

/** Height in pixels up to which the default margins above and below are {@link LEAST_MARGIN}. */
const SHORT_HEIGHT = 150;
/** Height in pixels from which the default margins above and below are {@link DEFAULT_MARGIN}. */
const FULL_HEIGHT = 300;

/** The default margin of an extent, which grows from the least one at `from` to the full one at `to`. */
function marginBetween(extent: number, from: number, to: number): number {
  const within = Math.max(0, Math.min(1, (extent - from) / (to - from)));
  return Math.round(LEAST_MARGIN + within * (DEFAULT_MARGIN - LEAST_MARGIN));
}

/** The default margin in pixels at the left and the right of a surface `width` pixels wide. */
export function sideMargin(width: number): number {
  return marginBetween(width, NARROW_WIDTH, FULL_WIDTH);
}

/** The default margin in pixels above and below the plot of a surface `height` pixels high. */
export function endMargin(height: number): number {
  return marginBetween(height, SHORT_HEIGHT, FULL_HEIGHT);
}

/**
 * The tick labels of a date axis: a label that would overlap another is left
 * out. ECharts labels an end of the axis, which is a limit of the data, only
 * where it falls on a tick, such as the first day of a month.
 * `fitTimeTicks()` first gives the axis the ticks that its width holds.
 */
export const TIME_AXIS_LABEL = Object.freeze({ hideOverlap: true });

/**
 * The glyphs of a horizontal axis's tick labels start this many em inside
 * their text box, so they read that much farther from the plot than their
 * label margin.
 */
export const AXIS_LABEL_INSET_EM = 0.09;

/**
 * Pixels a vertical axis's tick label margin adds at `fontSize`, so the tick
 * labels of both axes read at one distance from the plot.
 */
export function axisLabelInset(fontSize: number): number {
  return fontSize * AXIS_LABEL_INSET_EM;
}

const SIDES = ["top", "right", "bottom", "left"] as const;
type Side = (typeof SIDES)[number];

/**
 * The grid of a cartesian chart. With no margin member set, every side takes
 * {@link DEFAULT_MARGIN}; otherwise only the sides set are fixed. The grid's
 * outer bounds hold the axis labels, and the axis names when an axis has one.
 * {@link DEFAULT_MARGINS} marks a grid without a margin member, and
 * {@link withAutoTop} one without `margin_top`.
 */
export function cartesianGrid(
  config: MarginMembers,
  axisNames: boolean,
): Record<string | symbol, unknown> {
  const set = SIDES.filter((side) => typeof config[`margin_${side}`] === "number");
  const grid: Record<string | symbol, unknown> = {};
  for (const side of SIDES) {
    const value = config[`margin_${side}`];
    if (set.length === 0) grid[side] = DEFAULT_MARGIN;
    else if (typeof value === "number") grid[side] = value;
  }
  if (set.length === 0) grid[DEFAULT_MARGINS] = true;
  grid.outerBoundsMode = "same";
  grid.outerBoundsContain = axisNames ? "all" : "axisLabel";
  return withAutoTop(grid, !set.includes("top"));
}

/**
 * Identifies the slider of a zoom preset by its axis, so that static export can
 * return its band. A host that replaces the zooms of a chart merges two of one
 * id, and a slider on the other axis would keep the axis of the drawn one.
 */
export const ZOOM_SLIDER_IDS = Object.freeze({
  x: "rtemis-zoom-slider-x",
  y: "rtemis-zoom-slider-y",
});

// ECharts' slider filler size, the brush handle drawn outside it, the gap to
// the plot, and its default grid margin on each side (SliderZoomView.ts).
const SLIDER_SIZE = 30;
const SLIDER_HANDLE = 7;
const SLIDER_GAP = 8;

/**
 * The zoom preset on one axis: a slider placed in a band the grid reserves on
 * the axis side, and an inside zoom on Shift+wheel with drag panning, so the
 * plain wheel scrolls the host page. `filterMode: "none"` keeps marks that
 * cross the window edge whole, clipped by the grid. Mutates `grid` to
 * reserve the band.
 */
export function axisZoom(
  axis: "x" | "y",
  grid: Record<string, unknown>,
  options: { readonly filterMode?: "none" } = {},
): Record<string, unknown>[] {
  const side: Side = axis === "x" ? "bottom" : "right";
  const current = grid[side];
  const margin = typeof current === "number" ? current : axis === "x" ? 80 : 15;
  const index = axis === "x" ? { xAxisIndex: 0 } : { yAxisIndex: 0 };
  grid[side] = margin + SLIDER_HANDLE + SLIDER_SIZE + SLIDER_GAP;
  return [
    {
      type: "slider",
      id: ZOOM_SLIDER_IDS[axis],
      start: 0,
      end: 100,
      ...index,
      ...options,
      [side]: margin + SLIDER_HANDLE,
      ...(axis === "x" ? { height: SLIDER_SIZE } : { width: SLIDER_SIZE }),
    },
    { type: "inside", ...index, ...options, zoomOnMouseWheel: "shift", moveOnMouseMove: true },
  ];
}

/**
 * Places the slider of a built option's zoom preset ({@link axisZoom}, an id
 * of {@link ZOOM_SLIDER_IDS}) against the grid's current margin on the slider's
 * side, and grows that margin to hold it, as `axisZoom()` does at build time.
 * A host that sets its own grid margins after the build calls it once
 * afterwards. Mutates the option's first grid and the slider; an option
 * without the slider is left as it is.
 */
export function placeZoomSlider(option: Record<string, unknown>): void {
  const zooms = [option.dataZoom ?? []].flat() as Record<string, unknown>[];
  const ids: readonly unknown[] = Object.values(ZOOM_SLIDER_IDS);
  const slider = zooms.find((z) => ids.includes(z?.id));
  const grid = [option.grid ?? []].flat()[0] as Record<string, unknown> | undefined;
  if (!slider || !grid) return;
  const side: Side = slider.yAxisIndex !== undefined ? "right" : "bottom";
  const current = grid[side];
  const margin = typeof current === "number" ? current : side === "bottom" ? 80 : 15;
  slider[side] = margin + SLIDER_HANDLE;
  grid[side] = margin + SLIDER_HANDLE + SLIDER_SIZE + SLIDER_GAP;
}

/**
 * The zoom preset on both axes of a scatter chart: an inside zoom per axis on
 * Shift+wheel with drag panning, and a toolbox with box zoom, undo, and reset.
 * Wheel zoom and panning scale both axes by one factor; box zoom sets each
 * axis independently, so `boxZoom` is `false` for a square or equally scaled
 * plot. Fits stay continuous to the window edge (`filterMode: "none"`), and
 * the grid clips them.
 */
export function xyZoom(boxZoom: boolean): {
  dataZoom: Record<string, unknown>[];
  toolbox: Record<string, unknown>;
} {
  const inside = (index: Record<string, number>) => ({
    type: "inside",
    ...index,
    filterMode: "none",
    zoomOnMouseWheel: "shift",
    moveOnMouseMove: true,
  });
  return {
    dataZoom: [inside({ xAxisIndex: 0 }), inside({ yAxisIndex: 0 })],
    toolbox: {
      show: true,
      right: 12,
      top: 8,
      itemSize: 14,
      showTitle: false,
      iconStyle: { borderColor: "#808080" },
      emphasis: { iconStyle: { borderColor: "#3F6FB5" } },
      feature: {
        ...(boxZoom
          ? {
              dataZoom: {
                filterMode: "none",
                brushStyle: {
                  color: "rgba(128,128,128,0.2)",
                  borderColor: "rgba(128,128,128,0.6)",
                  borderWidth: 1,
                },
                title: { zoom: "Box zoom", back: "Undo zoom" },
              },
            }
          : {}),
        restore: { title: "Reset" },
      },
    },
  };
}
