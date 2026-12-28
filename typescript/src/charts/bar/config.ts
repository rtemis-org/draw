import { BAR_DEFAULTS } from "../../options/defaults.ts";
import { membersOf } from "../../options/members.ts";
import { type CaptionMember, titleAndCaption } from "../../shared/caption.ts";
import { type CategoryLabelMember, categoryLabels } from "../../shared/category.ts";
import { tooltipValue } from "../../shared/format.ts";
import { type GridlineMembers, withGridlines } from "../../shared/gridlines.ts";
import { type AxisNames, axisName, valueLabel } from "../../shared/labels.ts";
import { axisZoom, cartesianGrid, type MarginMembers } from "../../shared/layout.ts";
import type { LegendMembers } from "../../shared/legend.ts";
import {
  type AxisLimits,
  calcLimitsFromZero,
  limitRange,
  type StatedLimits,
} from "../../shared/limits.ts";
import {
  asArray,
  type ColumnNames,
  column,
  distinct,
  levelsOf,
  numberOrNull,
  rowsByValue,
  type TabularData,
  textColumn,
} from "../../shared/source.ts";

/**
 * An instance of the `chart/bar/v1` schema, written by rtemis.draw's
 * `BarConfig` class. Every member is optional.
 */
export interface BarChartConfig
  extends CaptionMember,
    CategoryLabelMember,
    MarginMembers,
    GridlineMembers,
    LegendMembers {
  readonly type?: "bar";
  /** Column holding the categories. */
  readonly x?: string | null;
  /**
   * Columns holding the values, one series each. Unset, each bar is the
   * number of rows of its category and group.
   */
  readonly y?: ColumnNames | null;
  /** Column whose values split each value column into one series per group. */
  readonly group?: string | null;
  /**
   * How the `y` values of rows sharing a category and group combine into one
   * bar. The host applies it to the data before building (rtemislive in
   * DuckDB, rtemis.draw in R); the builder requires one row per category and
   * group when it is set, and a `y`. Default `"none"`: one bar per row.
   */
  readonly aggregate?: "none" | "sum" | "mean" | "median";
  /** Category order by total value across series. Default `"input"`. */
  readonly order?: "input" | "increasing" | "decreasing";
  /** Stack the series instead of grouping them. Default `false`. */
  readonly stack?: boolean;
  /** Draw the bars horizontally. Default `false`. */
  readonly horizontal?: boolean;
  /** A slider, Shift+wheel zoom, and drag panning on the category axis. Default `false`. */
  readonly zoom?: boolean;
  /** Bar thickness in pixels; unset uses automatic category spacing. */
  readonly bar_width?: number | null;
  /** Series colors, or bar colors for one series; unset uses the theme palette. */
  readonly palette?: ColumnNames | null;
  /** Value axis limits, `[min, max]`; unset fits the data. */
  readonly ylim?: StatedLimits | null;
  /** Bottom axis name; unset, from {@link barAxisNames}; an empty string draws none. */
  readonly xlab?: string | null;
  /** Left axis name; unset, from {@link barAxisNames}; an empty string draws none. */
  readonly ylab?: string | null;
  /** Chart title. */
  readonly title?: string | null;
}

/** What is not chart config: animation. */
export interface BarAppearance {
  /** Animate the first render and updates; unset leaves the ECharts default. */
  readonly animation?: boolean;
}

/** Every member of {@link BarChartConfig}, checked against `chart/bar/v1`. */
export const BAR_CHART_CONFIG_MEMBERS = /* @__PURE__ */ membersOf(BAR_DEFAULTS);

/**
 * The axis names of a bar chart. Unset, the category axis is named after the
 * `x` column and the value axis after its measure, {@link valueLabel}.
 */
export function barAxisNames(config: BarChartConfig): AxisNames {
  const measure = valueLabel(config);
  const horizontal = config.horizontal ?? BAR_DEFAULTS.horizontal;
  return {
    x: axisName(config.xlab, horizontal ? measure : config.x),
    y: axisName(config.ylab, horizontal ? config.x : measure),
  };
}

interface BarSeries {
  readonly name: string;
  readonly data: (number | null)[];
}

/**
 * Build the ECharts option of a bar chart from tabular data and its
 * `chart/bar/v1` config. One bar per row and series, each category once;
 * with `group`, the categories are the distinct `x` values and each group adds a series per
 * value column, empty where a category lacks the group. With `y` unset, each
 * bar is the number of rows of its category and group: the sum of the data's
 * `frequency` column, or one per row. Distinct categories and groups follow
 * their column's levels, then order of appearance. A row without a category, or
 * without a group where `group` is set, belongs to no bar.
 */
export function buildBarOption(
  data: TabularData,
  config: BarChartConfig,
  appearance: BarAppearance = {},
): Record<string, unknown> {
  const source = data.columns;
  const yColumns = asArray(config.y);
  if (!config.x) {
    throw new Error("A bar chart needs `x` set to draw.");
  }
  const allX = textColumn(data, config.x, "x");
  const allGroups = config.group ? textColumn(data, config.group, "group") : null;
  const rows = allX.flatMap((x, row) =>
    x === null || (allGroups && allGroups[row] === null) ? [] : [row],
  );
  const kept = <T>(values: readonly unknown[]) => rows.map((row) => values[row] as T);
  const xs = kept<string>(allX);
  const aggregate = config.aggregate ?? BAR_DEFAULTS.aggregate;
  const counting = yColumns.length === 0;
  if (counting && aggregate !== "none") {
    throw new Error(
      "`aggregate` combines the values of `y`, and `y` is unset: each bar counts the rows of its category.",
    );
  }
  const frequency = data.frequency
    ? kept<unknown>(column(source, data.frequency, "frequency"))
    : null;
  const valuesOf = (y: string | null): (number | null)[] =>
    y === null
      ? xs.map((_, row) => (frequency ? numberOrNull(frequency[row]) : 1))
      : kept<unknown>(column(source, y, "y")).map(numberOrNull);
  const measures: (string | null)[] = counting ? [null] : [...yColumns];
  const groupValues = allGroups ? kept<string>(allGroups) : null;
  // A bar is one category and group: two rows for one bar would draw two
  // bars under one label, or keep one of them.
  if (!counting) requireOneRowPer(xs, groupValues ?? undefined);

  let categories: string[];
  let series: BarSeries[];
  if (groupValues || counting) {
    categories = distinct(xs, levelsOf(data, config.x));
    const groups = groupValues
      ? distinct(groupValues, levelsOf(data, config.group as string))
      : [null];
    const at = new Map(categories.map((c, i) => [c, i]));
    const rowsOf = rowsByValue(groupValues ?? xs.map(() => null));
    const measured = measures.map((y) => ({ y, values: valuesOf(y) }));
    series = groups.flatMap((g) =>
      measured.map(({ y, values }) => {
        const cells: (number | null)[] = categories.map(() => null);
        for (const row of rowsOf.get(g) ?? []) {
          const i = at.get(xs[row] as string);
          if (i === undefined) continue;
          const value = values[row] ?? null;
          cells[i] = counting ? (cells[i] ?? 0) + (value ?? 0) : value;
        }
        const name =
          g !== null && groups.length > 1
            ? measures.length > 1
              ? `${y} / ${g}`
              : g
            : (y ?? "Count");
        return { name, data: cells };
      }),
    );
  } else {
    categories = xs;
    series = measures.map((y) => ({ name: y as string, data: valuesOf(y) }));
  }

  const permutation = order(categories, series, config.order ?? BAR_DEFAULTS.order);
  categories = permutation.map((i) => categories[i] as string);
  series = series.map((s) => ({ ...s, data: permutation.map((i) => s.data[i] ?? null) }));

  const palette = asArray(config.palette);
  const stack = (config.stack ?? BAR_DEFAULTS.stack) ? "total" : undefined;
  const barWidth = typeof config.bar_width === "number" ? config.bar_width : undefined;
  const builtSeries = series.map((s, i) => {
    const single = series.length === 1;
    const perBar = single && palette.length > 1;
    const color = perBar ? undefined : palette.length > 0 ? palette[i % palette.length] : undefined;
    return {
      type: "bar",
      ...(single ? {} : { name: s.name }),
      data: perBar
        ? s.data.map((value, j) => ({
            value,
            itemStyle: { color: palette[(permutation[j] ?? j) % palette.length] },
          }))
        : s.data,
      ...(stack ? { stack } : {}),
      ...(barWidth === undefined ? {} : { barWidth }),
      ...(color === undefined ? {} : { itemStyle: { color } }),
    };
  });

  const horizontal = config.horizontal ?? BAR_DEFAULTS.horizontal;
  // A horizontal chart lists its categories top to bottom, in reading order.
  const category: Record<string, unknown> = {
    type: "category",
    data: categories,
    axisPointer: { type: "none" },
    ...(horizontal ? { inverse: true } : categoryLabels(config)),
  };
  const value: Record<string, unknown> = {
    type: "value",
    ...limitRange(config.ylim, "ylim", () => barRange(series, Boolean(stack))),
  };
  const xAxis = horizontal ? value : category;
  const yAxis = horizontal ? category : value;
  const names = barAxisNames(config);
  if (names.x) Object.assign(xAxis, { name: names.x });
  if (names.y) Object.assign(yAxis, { name: names.y });

  const grid = cartesianGrid(config, Boolean(names.x || names.y));
  const dataZoom =
    (config.zoom ?? BAR_DEFAULTS.zoom) ? axisZoom(horizontal ? "y" : "x", grid) : undefined;

  return {
    ...titleAndCaption(config.title ? { text: config.title } : null, config),
    tooltip: { trigger: "axis", valueFormatter: tooltipValue },
    ...(series.length > 1 ? { legend: { data: series.map((s) => s.name) } } : {}),
    xAxis: withGridlines(xAxis, config.show_x_grid),
    yAxis: withGridlines(yAxis, config.show_y_grid),
    grid,
    ...(dataZoom ? { dataZoom } : {}),
    series: builtSeries,
    ...(appearance.animation === undefined ? {} : { animation: appearance.animation }),
  };
}

/** The range of the bars and zero; stacked bars add up on each side of zero. */
function barRange(series: readonly BarSeries[], isStacked: boolean): AxisLimits | null {
  const ends = (series[0]?.data ?? []).flatMap((_, i) => {
    const values = series.map((s) => s.data[i] ?? 0);
    if (!isStacked) return values;
    const sum = (sign: number) => values.reduce((a, v) => (v * sign > 0 ? a + v : a), 0);
    return [sum(-1), sum(1)];
  });
  return calcLimitsFromZero(ends, 0);
}

/** The category permutation for an order: input order, or stable by total across series. */
function order(
  categories: readonly string[],
  series: readonly BarSeries[],
  how: "input" | "increasing" | "decreasing",
): number[] {
  const index = categories.map((_, i) => i);
  if (how === "input") return index;
  const total = (i: number) => series.reduce((sum, s) => sum + (s.data[i] ?? 0), 0);
  const sign = how === "increasing" ? 1 : -1;
  return index.sort((a, b) => sign * (total(a) - total(b)) || a - b);
}

/**
 * Stop when two rows share a category (and group): with `group` or
 * `aggregate` set, a bar is one category and group, combined by the host.
 */
function requireOneRowPer(xs: readonly string[], groups?: readonly string[]): void {
  const seen = new Set<string>();
  xs.forEach((x, row) => {
    const key = groups ? `${x}\u0000${groups[row]}` : x;
    if (seen.has(key)) {
      const where = groups ? `category '${x}' in group '${groups[row]}'` : `category '${x}'`;
      throw new Error(
        `Several rows hold ${where}. Combine them before building, as the \`aggregate\` member says (sum, mean, or median).`,
      );
    }
    seen.add(key);
  });
}
