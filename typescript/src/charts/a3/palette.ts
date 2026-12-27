/**
 * Returns a recycled palette color for a zero-based index.
 */
export function paletteColorAt(palette: readonly string[], index: number): string {
  if (palette.length === 0) {
    throw new RangeError("A3 visualization palettes cannot be empty.");
  }

  return palette[index % palette.length] ?? palette[0] ?? "#000000";
}
