/**
 * The title of a chart that a host draws outside ECharts: a map and a network,
 * whose WebGL canvas holds no text of its own. {@link canvasTitle} gives its type
 * and its place by the theme, and {@link placeCanvasTitle} its point in an image
 * that a host draws itself, so that every host writes the same title.
 */
import { anchorOf, type Place } from "../layout/place.ts";
import type { FontWeight, ThemeTokens } from "../theme/tokens.ts";
import { fontStack, themeFontSizes } from "../theme/tokens.ts";

/** Pixels between the title and the edges of the chart. */
const INSET = 8;
/** The height of a line, and the baseline in it, in em. */
const LINE_HEIGHT = 1.4;
const BASELINE = 1.05;
/** Pixels between the title and the chart below it. */
const GAP = 2;

/** The type and the place of a title, in pixels. */
export interface CanvasTitle {
  readonly text: string;
  readonly color: string;
  /** A complete CSS font stack. */
  readonly fontFamily: string;
  readonly fontSize: number;
  readonly fontWeight: FontWeight;
  /** In em. */
  readonly lineHeight: number;
  /** The side of the chart that the title stands at, and the alignment of its lines. */
  readonly align: "left" | "center" | "right";
  /** Distance from the upper edge, and from the left and the right one. */
  readonly inset: number;
  /** The free place of the theme (`title_coordinates`), in place of the side. */
  readonly place: Place | null;
  /** What a title of one line takes above the chart; 0 at a free place. */
  readonly height: number;
}

/**
 * The title `text` in the theme: the size and the weight of an ECharts title,
 * 1.2 times the text and bold where the theme sets none. `null` without a text.
 */
export function canvasTitle(
  text: string | null | undefined,
  tokens: ThemeTokens,
): CanvasTitle | null {
  if (!text) return null;
  const fontSize = themeFontSizes(tokens).title;
  const place = tokens.title_coordinates ?? null;
  return {
    text,
    color: tokens.title_color ?? tokens.fg_color,
    fontFamily: fontStack(tokens.font_family),
    fontSize,
    fontWeight: tokens.title_font_weight ?? 700,
    lineHeight: LINE_HEIGHT,
    align: tokens.title_position ?? "left",
    inset: INSET,
    place,
    height: place ? 0 : INSET + Math.ceil(LINE_HEIGHT * fontSize) + GAP,
  };
}

/**
 * The point of a title of one line in an image of `width` by `height` pixels:
 * its baseline, and the end or the middle of the text that stands there.
 * `measure` gives the width of the text in the title's font.
 */
export function placeCanvasTitle(
  title: CanvasTitle,
  { width, height }: { readonly width: number; readonly height: number },
  measure: (title: CanvasTitle) => number,
): { x: number; y: number; anchor: "start" | "middle" | "end" } {
  const { align, fontSize, inset, place } = title;
  const baseline = BASELINE * fontSize;
  if (place) {
    const line = { width: measure(title), height: LINE_HEIGHT * fontSize };
    const { x, y, anchor } = anchorOf(place, line, { width, height });
    return { x, y: y + baseline, anchor };
  }
  const y = inset + baseline;
  if (align === "center") return { x: width / 2, y, anchor: "middle" };
  if (align === "right") return { x: width - inset, y, anchor: "end" };
  return { x: inset, y, anchor: "start" };
}
