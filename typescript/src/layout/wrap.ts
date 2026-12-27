/** Text wrapped by the layout, which needs the lines before they are drawn. */

/**
 * The lines of `text` with words wrapped greedily at `maxWidth`, in the units of
 * `measure`; a word wider than it keeps its own line.
 */
export function wrapWords(
  text: string,
  measure: (text: string) => number,
  maxWidth: number,
): string[] {
  const lines: string[] = [];
  let current = "";
  for (const word of text.split(/\s+/)) {
    const next = current ? `${current} ${word}` : word;
    if (current && measure(next) > maxWidth) {
      lines.push(current);
      current = word;
    } else {
      current = next;
    }
  }
  lines.push(current);
  return lines;
}
