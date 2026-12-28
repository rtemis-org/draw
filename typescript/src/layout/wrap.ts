/**
 * Text broken into lines by the layout. zrender breaks a text (`overflow:
 * "break"`) by its own widths of the letters: it counts each letter outside
 * ASCII as wide as "国", and each other one as wide as "a" where measuring a
 * font is slow (`measureCharWidth()` in `contain/text.ts`). It can then break
 * a word that fits, so a label that the layout fits holds its own line breaks.
 */

/** What a word that is too wide breaks after, as in "Withdrew/lost". */
const WORD_PART_END = /(?<=[,&?/;\]])/;

/** The parts joined by `space` into lines, each as long as `fits` allows. */
function fill(parts: readonly string[], space: string, fits: (line: string) => boolean): string[] {
  const lines: string[] = [];
  let current = "";
  for (const part of parts) {
    const next = current ? current + space + part : part;
    if (current && !fits(next)) {
      lines.push(current);
      current = part;
    } else {
      current = next;
    }
  }
  lines.push(current);
  return lines;
}

/**
 * The lines of `text` with words wrapped greedily at `maxWidth`, in the units of
 * `measure`; a word wider than it keeps its own line.
 */
export function wrapWords(
  text: string,
  measure: (text: string) => number,
  maxWidth: number,
): string[] {
  return fill(text.split(/\s+/), " ", (line) => measure(line) <= maxWidth);
}

/**
 * The lines of `text` as `wrapWords()` gives them, with a word wider than
 * `maxWidth` divided: after a comma, a slash, or a similar sign, and a part that
 * is still wider between its letters, as in a script without spaces. The last
 * part shares its line with the next words.
 */
export function breakLines(
  text: string,
  measure: (text: string) => number,
  maxWidth: number,
): string[] {
  const fits = (line: string) => measure(line) <= maxWidth;
  const divide = (word: string): string[] =>
    fill(word.split(WORD_PART_END), "", fits).flatMap((part) =>
      fits(part) ? [part] : fill(Array.from(part), "", fits),
    );
  const lines: string[] = [];
  let current = "";
  for (const word of text.split(/\s+/)) {
    const next = current ? `${current} ${word}` : word;
    if (fits(next)) {
      current = next;
      continue;
    }
    if (current) lines.push(current);
    const parts = divide(word);
    lines.push(...parts.slice(0, -1));
    current = parts.at(-1) as string;
  }
  lines.push(current);
  return lines;
}
