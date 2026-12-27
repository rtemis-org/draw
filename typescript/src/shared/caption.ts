/**
 * The caption of a chart: a line of the host's text under the plot, in the
 * theme's subtitle color and size. It is an ECharts title component of its own
 * with the text as its subtext, so a theme styles it and every export holds it.
 * `fitCaption()` wraps it to the chart's width and reserves its height.
 */
/** The caption member of a config. */
export interface CaptionMember {
  /** Text under the plot and everything below it. Unset draws none. */
  readonly caption?: string | null;
}

/** The id of the caption's title component. */
export const CAPTION_ID = "rtemis-caption";

/** Pixels between the caption and the edges of the chart. */
export const CAPTION_MARGIN = 8;

/** The `title` member of an option: the chart's title, `null` without one, and the caption. */
export function titleAndCaption(
  title: Record<string, unknown> | null,
  { caption }: CaptionMember,
): { title?: Record<string, unknown> | Record<string, unknown>[] } {
  if (!caption) return title ? { title } : {};
  const line = {
    id: CAPTION_ID,
    // An empty text would take a line of its own over the subtext.
    text: "",
    textStyle: { lineHeight: 0 },
    subtext: caption,
    itemGap: 0,
    left: "left",
    bottom: "bottom",
    textAlign: "left",
    textVerticalAlign: "top",
    padding: [0, CAPTION_MARGIN, CAPTION_MARGIN, CAPTION_MARGIN],
  };
  return { title: title ? [title, line] : [line] };
}
