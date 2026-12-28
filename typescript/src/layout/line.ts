/**
 * The width of a line as zrender breaks it, for a label whose `overflow` is
 * `"break"`. zrender sums the widths of the letters without their kerning and
 * counts each letter outside ASCII as wide as "国". On a page where measuring a
 * font is slow, it counts each ASCII letter as wide as "a"
 * (`measureCharWidth()` in zrender's `contain/text.ts`).
 */
import type { EChartsModule } from "./instance.ts";

/**
 * The measure of a font: a text to the width in pixels at which zrender keeps it
 * on one line. The measured width of the text can be less, so that a label of
 * that width would break within a word.
 */
export function lineMeasure(echarts: EChartsModule, font: string): (text: string) => number {
  const letter = (char: string): number => echarts.format.getTextRect(char, font).width;
  const heightOf = (style: Record<string, unknown>): number =>
    new echarts.graphic.Text({ style: { text: "llll", font, ...style } }).getBoundingRect().height;
  // Four narrow letters break at their own width only where each counts as an "a".
  const isCoarse =
    heightOf({ width: Math.ceil(4 * letter("l")), overflow: "break" }) > heightOf({});
  return (text) => {
    let width = 0;
    // zrender counts the units of a string, two for a letter such as an emoji.
    for (let i = 0; i < text.length; i++) {
      const char = text.charAt(i);
      width += letter(char > "\u007f" ? "国" : isCoarse ? "a" : char);
    }
    return Math.ceil(width);
  };
}
