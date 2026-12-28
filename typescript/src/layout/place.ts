/**
 * A free place on the chart, which a theme gives its legend or its title: the
 * shares of the width and of the height that an element leaves on the surface.
 * `[0, 0]` puts it in the bottom left corner, and at 1 its right or its upper edge
 * meets that edge of the chart. The place is computed from what is drawn, so
 * every fit computes it again, and it takes no room from the plot.
 */
import type { EChartsInstance } from "./instance.ts";
import { type LayoutRect, paintedExtent } from "./measure.ts";

/** The shares of the free width, from the left, and of the free height, from the bottom, each from 0 to 1. */
export type Place = readonly [x: number, y: number];

type Size = Pick<LayoutRect, "width" | "height">;

/** The upper left corner in pixels of an element of a size at a place; one larger than the surface starts at its edge. */
export function placeOf([x, y]: Place, element: Size, surface: Size): { x: number; y: number } {
  return {
    x: x * Math.max(0, surface.width - element.width),
    y: (1 - y) * Math.max(0, surface.height - element.height),
  };
}

/**
 * An SVG text at a place: its anchor, the point of the anchor across, and its
 * upper edge. The anchor is the one nearest to the place, so that an estimated
 * width moves the text by at most a quarter of its error, and a text at an edge
 * or in the middle stands there exactly.
 */
export function anchorOf(
  place: Place,
  text: Size,
  surface: Size,
): { x: number; y: number; anchor: "start" | "middle" | "end" } {
  const { x, y } = placeOf(place, text, surface);
  if (place[0] < 0.25) return { x, y, anchor: "start" };
  if (place[0] <= 0.75) return { x: x + text.width / 2, y, anchor: "middle" };
  return { x: x + text.width, y, anchor: "end" };
}

/**
 * Puts a block at a place. `draw()` draws it with its corner at a point, and
 * `measure()` returns what it then paints, whose offset from that point is the
 * padding of its components.
 */
export function drawAt(
  chart: EChartsInstance,
  place: Place,
  draw: (x: number, y: number) => void,
  measure: () => LayoutRect | null,
): void {
  draw(0, 0);
  const box = measure();
  if (!box) return;
  const at = placeOf(place, box, { width: chart.getWidth(), height: chart.getHeight() });
  draw(at.x - box.x, at.y - box.y);
}

/** The smallest box around `boxes`, or null without one. */
export function unionOf(boxes: readonly (LayoutRect | null)[]): LayoutRect | null {
  const drawn = boxes.filter((box) => box !== null);
  if (drawn.length === 0) return null;
  const x = Math.min(...drawn.map((box) => box.x));
  const y = Math.min(...drawn.map((box) => box.y));
  return {
    x,
    y,
    width: Math.max(...drawn.map((box) => box.x + box.width)) - x,
    height: Math.max(...drawn.map((box) => box.y + box.height)) - y,
  };
}

/** What the component `model` paints. */
export function componentBox(chart: EChartsInstance, model: EChartsInstance): LayoutRect | null {
  const view = model && chart.getViewOfComponentModel(model);
  return view ? paintedExtent(view.group) : null;
}

/** What the graphic element `id` paints. */
export function graphicBox(chart: EChartsInstance, id: string): LayoutRect | null {
  const graphic = chart.getModel().getComponent("graphic");
  const element = graphic && chart.getViewOfComponentModel(graphic)?._elMap?.get(id);
  return element ? paintedExtent(element) : null;
}

/** The place that the theme gives the legend of the chart, or null where the legend takes its position. */
export function legendPlace(chart: EChartsInstance): Place | null {
  return chart.getModel?.().getTheme?.().get(["legend", "rtemisPlace"]) ?? null;
}

/** The place that the theme gives the title of the chart, or null where the title takes a side. */
export function titlePlace(chart: EChartsInstance): Place | null {
  return chart.getModel?.().getTheme?.().get(["title", "rtemisPlace"]) ?? null;
}
