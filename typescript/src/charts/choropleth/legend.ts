/**
 * The legend of a choropleth map in an image that a host draws itself: an
 * exported SVG, or the canvas of an exported PNG. The layout gives each mark its
 * place and draws nothing, so that every host writes the same legend. An
 * interactive map draws its legend in HTML over the map, of the same rows.
 */
import { type Place, placeOf } from "../../layout/place.ts";
import type { ChoroplethScale, MapCorner, PanelBox } from "./config.ts";

/** What {@link layoutMapLegend} places, and the image that it places it in. */
export interface MapLegendInput {
  readonly scale: Pick<ChoroplethScale, "legend" | "missingColor">;
  /** The name of the value, above the classes or before them. */
  readonly name?: string | null;
  /** The corner of the image. Default `"bottom-right"`. */
  readonly position?: MapCorner | null;
  /** The free place of the theme (`legend_coordinates`), in place of the corner. */
  readonly place?: Place | null;
  /** The image in pixels: the map, with the strip that a legend beside it takes. */
  readonly width: number;
  readonly height: number;
  /** Pixels at the top of the image that a title above the map takes. Default 0. */
  readonly titleHeight?: number;
  readonly isDark?: boolean;
  /** The width of a text of 12 pixels at a weight, in the font that draws it. */
  measure(text: string, weight: number): number;
  /**
   * Whether a box covers a region of the map below the title, from the upper
   * left corner of that map ({@link coversRegion}).
   */
  covers(box: PanelBox): boolean;
}

/** A text of a map's legend from its left end and its baseline, and the swatch before it. */
export interface MapLegendItem {
  readonly text: string;
  readonly x: number;
  readonly y: number;
  readonly weight: number;
  readonly opacity: number;
  /** A square of `size` pixels; null before the name of the value. */
  readonly swatch: {
    readonly x: number;
    readonly y: number;
    readonly size: number;
    readonly radius: number;
    readonly color: string;
  } | null;
}

/** The places of a map's legend in an image, in pixels from its upper left corner. */
export interface MapLegendLayout {
  /** The ground of a legend over the map; null for one beside it. */
  readonly ground:
    | (PanelBox & { readonly radius: number; readonly color: string; readonly opacity: number })
    | null;
  readonly items: readonly MapLegendItem[];
  /** Pixels of the image above and below the map, which takes the height between them. */
  readonly top: number;
  readonly bottom: number;
}

/** The size of the legend's text, for which `measure()` gives the widths. */
export const MAP_LEGEND_FONT_SIZE = 12;

/** Between the legend and the edges of the image. */
const INSET = 12;
/** Between the legend and the title above it, and between a legend beside the map and the map. */
const GAP = 4;
/** The height of a line, 1.4 times the size of the text, and the distance to its baseline. */
const LINE = 16.8;
const BASELINE = 12;
const SWATCH = 12;
/** From the left edge of a swatch to its label. */
const LABEL_AT = 20;
/** Between two items on a line. */
const ITEM_GAP = 16;
const PADDING = { x: 10, y: 6 } as const;
const GROUND = { light: "#ffffff", dark: "#282828" } as const;

/**
 * Places the legend of a map: the name of the value, the classes, and the
 * regions without a value. It stands over the map, at a free place or in its
 * corner, or where its box in the corner covers a region, centered in a strip
 * above or below the map, on as many lines as its width asks for. Null for a
 * scale without classes.
 *
 * The host measures the texts in its own font, so at a size where the box
 * barely stands clear of the regions, one host may draw the legend over the map
 * and another beside it.
 */
export function layoutMapLegend(input: MapLegendInput): MapLegendLayout | null {
  const { scale, name, place, width, height, titleHeight = 0, isDark, measure } = input;
  if (scale.legend.length === 0) return null;
  const rows = [
    ...(name ? [{ text: name, color: null, width: measure(name, 500) }] : []),
    ...[...scale.legend, { label: "No data", color: scale.missingColor }].map((row) => ({
      text: row.label,
      color: row.color,
      width: LABEL_AT + measure(row.label, 400),
    })),
  ];
  /** An item from its left end and the upper edge of its line. */
  const itemAt = ({ text, color }: (typeof rows)[number], x: number, y: number): MapLegendItem => ({
    text,
    x: color === null ? x : x + LABEL_AT,
    y: y + BASELINE,
    weight: color === null ? 500 : 400,
    opacity: color === null ? 1 : 0.7,
    swatch: color === null ? null : { x, y: y + 2, size: SWATCH, radius: 2, color },
  });
  const position = input.position ?? "bottom-right";
  const isTop = position.startsWith("top");
  const inset = isTop && titleHeight > 0 ? titleHeight + GAP : INSET;
  const most = width - 2 * INSET;
  const box = {
    width: Math.min(most, Math.max(...rows.map((row) => row.width)) + 2 * PADDING.x),
    // The name and the last row, of the regions without a value, stand apart.
    height: 2 * PADDING.y + rows.length * LINE + (name ? 2 : 1) * GAP,
  };
  const corner = {
    x: position.endsWith("left") ? INSET : width - box.width - INSET,
    y: isTop ? inset : height - box.height - inset,
  };
  const at = { ...box, ...(place ? placeOf(place, box, { width, height }) : corner) };
  if (place || !input.covers({ ...at, y: at.y - titleHeight })) {
    let y = at.y + PADDING.y;
    const items = rows.map((row, i) => {
      if (i === rows.length - 1) y += GAP;
      const item = itemAt(row, at.x + PADDING.x, y);
      y += LINE + (row.color === null ? GAP : 0);
      return item;
    });
    const ground = { ...at, radius: 6, color: GROUND[isDark ? "dark" : "light"], opacity: 0.85 };
    return { ground, items, top: titleHeight, bottom: 0 };
  }
  const lines: { width: number; rows: typeof rows }[] = [];
  for (const row of rows) {
    const line = lines.at(-1);
    const extended = (line?.width ?? 0) + ITEM_GAP + row.width;
    if (line && extended <= most) {
      line.rows.push(row);
      line.width = extended;
    } else lines.push({ width: row.width, rows: [row] });
  }
  const taken = inset + lines.length * LINE;
  const items = lines.flatMap((line, i) => {
    let x = (width - line.width) / 2;
    return line.rows.map((row) => {
      const item = itemAt(row, x, (isTop ? inset : height - taken) + i * LINE);
      x += row.width + ITEM_GAP;
      return item;
    });
  });
  return {
    ground: null,
    items,
    top: isTop ? taken + GAP : titleHeight,
    bottom: isTop ? 0 : taken + GAP,
  };
}
