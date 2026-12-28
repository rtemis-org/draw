/**
 * The gridlines of each axis: whether a config draws them. Their color, opacity,
 * and style are the theme's. Reads ECharts' `splitLine`
 * (coord/axisCommonTypes.ts).
 */

/** The gridline members of a config of a chart with two axes. */
export interface GridlineMembers {
  /**
   * Draw the gridlines at the ticks of the x axis. Unset follows the type of the
   * axis: drawn for numbers, and not for categories or times.
   */
  readonly show_x_grid?: boolean | null;
  /** Draw the gridlines at the ticks of the y axis; unset follows the type of the axis. */
  readonly show_y_grid?: boolean | null;
}

/** `axis` with its gridlines drawn or hidden as `show` says; unset leaves them as they are. */
export function withGridlines(
  axis: Record<string, unknown>,
  show: boolean | null | undefined,
): Record<string, unknown> {
  if (typeof show !== "boolean") return axis;
  return { ...axis, splitLine: { ...(axis.splitLine as object | undefined), show } };
}
