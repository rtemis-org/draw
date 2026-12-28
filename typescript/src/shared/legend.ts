/** The direction of a legend's entries, or of a color scale's bar. */
export type LegendOrientation = "horizontal" | "vertical";

/**
 * The legend members of a config. rtemis.draw's widget and SVG export place
 * the legend from them after the option is built.
 */
export interface LegendMembers {
  /** Edge or corner of the plotting area the legend anchors to. Default `"top-right"`. */
  readonly legend_position?:
    | "top"
    | "bottom"
    | "left"
    | "right"
    | "top-left"
    | "top-right"
    | "bottom-left"
    | "bottom-right";
  /** Outside or inside the plotting area. Default `"outside"`. */
  readonly legend_placement?: "outside" | "inside";
  /**
   * Entries in rows (`"horizontal"`) or in one column (`"vertical"`), and the
   * direction of a color scale's bar; unset follows the position
   * ({@link legendOrientation}).
   */
  readonly legend_orientation?: LegendOrientation | null;
  /** Legend title; unset draws none. */
  readonly legend_title?: string | null;
}

/**
 * The orientation of a legend or a color scale: the one set, or else vertical
 * at the left or right of the plot and at a free place, and horizontal elsewhere.
 */
export function legendOrientation(
  position: string | null | undefined,
  orientation: string | null | undefined,
  isFree = false,
): LegendOrientation {
  if (orientation === "vertical" || orientation === "horizontal") return orientation;
  return isFree || isBeside(position) ? "vertical" : "horizontal";
}

/** Whether a legend position is the left or the right of the plot. */
export function isBeside(position: string | null | undefined): boolean {
  return position === "left" || position === "right";
}
