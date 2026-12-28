/**
 * The names of a chart's axes.
 */
import { BAR_DEFAULTS } from "../options/defaults.ts";
import { asArray, type ColumnNames } from "./source.ts";

/** The names a chart draws at its axes; `null` draws none. */
export interface AxisNames {
  readonly x: string | null;
  readonly y: string | null;
}

/**
 * The name of one axis: `given` as it is, also where it is empty, which draws
 * none; unset, the name `derived` from the config.
 */
export function axisName(
  given: string | null | undefined,
  derived: string | null | undefined,
): string | null {
  return (given ?? derived) || null;
}

/** The name of the column that `names` holds alone; `null` for none or several. */
export function onlyColumn(names: ColumnNames | null | undefined): string | null {
  const columns = asArray(names);
  return columns.length === 1 ? (columns[0] as string) : null;
}

/** The value-axis members a measure is named from. */
interface MeasureMembers {
  readonly y?: ColumnNames | null;
  readonly aggregate?: "none" | "sum" | "mean" | "median";
}

/**
 * The name of the value axis of a bar or a line chart: the measure it shows.
 * With `y` unset, "Count" (a bar chart counting rows); one `y` column gives
 * its name, prefixed by the aggregate ("Mean X", "Median X", "Sum of X");
 * several give the aggregate alone, or `null` without one, since the legend
 * names each series.
 */
export function valueLabel(config: MeasureMembers): string | null {
  if (asArray(config.y).length === 0) return "Count";
  const only = onlyColumn(config.y);
  switch (config.aggregate ?? BAR_DEFAULTS.aggregate) {
    case "mean":
      return only === null ? "Mean" : `Mean ${only}`;
    case "median":
      return only === null ? "Median" : `Median ${only}`;
    case "sum":
      return only === null ? "Sum" : `Sum of ${only}`;
    default:
      return only;
  }
}
