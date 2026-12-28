import { PAIRS_DEFAULTS } from "../../options/defaults.ts";
import { escapeHtml, formatNumber } from "../../shared/format.ts";
import { DEFAULT_MARGIN, type MarginMembers, withAutoTop } from "../../shared/layout.ts";
import type { LegendMembers } from "../../shared/legend.ts";
import { type AxisLimits, calcLimits } from "../../shared/limits.ts";
import { progressive } from "../../shared/progressive.ts";
import {
  asArray,
  type ColumnNames,
  categoryText,
  column,
  distinct,
  levelsOf,
  numberOrNull,
  type TabularData,
} from "../../shared/source.ts";
import { SIGN_COLORS } from "../../theme/tokens.ts";
import { boxplotStats } from "../boxplot/stats.ts";
import type { DensitySample } from "../density/config.ts";
import { autoAlpha } from "../scatter/config.ts";

/**
 * An instance of the `chart/pairs/v1` schema, written by rtemis.draw's
 * `PairsConfig` class. Every member is optional. `cor_method` is applied by
 * the host, which computes {@link PairsData}.
 */
export interface PairsChartConfig extends MarginMembers, LegendMembers {
  readonly type?: "pairs";
  /** Columns to draw, one row and one column of cells each, in order. */
  readonly variables?: ColumnNames | null;
  /** Column whose levels color the scatterplots, densities, and correlations. */
  readonly group?: string | null;
  /** The cells above the diagonal: associations, or the lower cells mirrored. Default `"association"`. */
  readonly upper_panel?: "association" | "mirror";
  /** Correlation coefficient of two numeric variables. Default `"pearson"`. */
  readonly cor_method?: CorrelationMethod;
  /** Symbol diameter in pixels. Default {@link DEFAULT_PAIRS_POINT_SIZE}. */
  readonly point_size?: number;
  /** Point opacity, `[0, 1]`; unset sets it from the number of rows (`autoAlpha()`). */
  readonly point_alpha?: number | null;
  /** Group colors, recycled; unset uses the theme palette. */
  readonly palette?: ColumnNames | null;
  /** Fraction of the data range each axis extends by. Default `0.04`. */
  readonly pad?: number;
  /** Chart title. */
  readonly title?: string | null;
}

/** Every member of {@link PairsChartConfig}, checked against `chart/pairs/v1`. */
export const PAIRS_CHART_CONFIG_MEMBERS = Object.freeze([
  "type",
  "variables",
  "group",
  "upper_panel",
  "cor_method",
  "point_size",
  "point_alpha",
  "palette",
  "pad",
  "title",
  "margin_top",
  "margin_right",
  "margin_bottom",
  "margin_left",
  "legend_position",
  "legend_placement",
  "legend_title",
] as const satisfies readonly (keyof PairsChartConfig)[]);

type MissingMember = Exclude<keyof PairsChartConfig, (typeof PAIRS_CHART_CONFIG_MEMBERS)[number]>;
const _everyMember: MissingMember extends never ? true : never = true;
void _everyMember;

/** A correlation coefficient. */
export type CorrelationMethod = "pearson" | "spearman" | "kendall";

/**
 * An association: a correlation of two numeric variables, the correlation
 * ratio η of a categorical and a numeric variable, or Cramér's V of two
 * categorical variables.
 */
export type AssociationStatistic = CorrelationMethod | "eta" | "cramer";

/** The symbol each association is shown with. */
export const ASSOCIATION_SYMBOLS: Readonly<Record<AssociationStatistic, string>> = Object.freeze({
  pearson: "r",
  spearman: "ρ",
  kendall: "τ",
  eta: "η",
  cramer: "V",
});

/** An association over the rows of one group. */
export interface GroupAssociation {
  readonly name: string;
  /** `null` where the association is undefined, as for a constant variable. */
  readonly value: number | null;
  /** Rows with a value of both variables. */
  readonly n: number;
}

/**
 * The association of two variables over every row drawn. A correlation also has
 * one value per group.
 */
export interface PairAssociation {
  /** The two variables, in the order of `variables`. */
  readonly variables: readonly [string, string];
  readonly statistic: AssociationStatistic;
  readonly value: number | null;
  readonly n: number;
  readonly groups?: readonly GroupAssociation[];
}

/** The density curves of one variable: one, or one per group, named by it. */
export interface VariableDensity {
  readonly variable: string;
  readonly samples: readonly DensitySample[];
}

/**
 * A pairs chart's data: each variable's column once, and the densities of the
 * numeric variables and the associations, which the host computed. A variable
 * with an entry in `levels` is categorical, with its categories in that order.
 * `associations` may be empty with `upper_panel: "mirror"`.
 */
export interface PairsData extends TabularData {
  readonly densities: readonly VariableDensity[];
  readonly associations?: readonly PairAssociation[];
}

/** What is not chart config: the theme palette and animation. */
export interface PairsAppearance {
  /** The theme's categorical palette; unset uses the theme's. */
  readonly palette?: readonly string[];
  /**
   * The theme's neutral color (`neutral_color`), which the cells of a
   * categorical variable take beside the colors of groups; unset is
   * rtemis.draw's, `SIGN_COLORS.neutral`.
   */
  readonly neutral?: string;
  /** Animate the first render; unset leaves the ECharts default. */
  readonly animation?: boolean;
}

/** Default symbol diameter in pixels. */
export const DEFAULT_PAIRS_POINT_SIZE: number = PAIRS_DEFAULTS.point_size;

/** Pixels between neighboring cells. */
export const PAIRS_CELL_GAP = 10;

/** Starts the id of the series that writes a variable's name in its diagonal cell. */
export const PAIRS_NAME_ID = "rtemis-pairs-name-";

/** Starts the id of the series that writes an association in its cell. */
export const PAIRS_ASSOCIATION_ID = "rtemis-pairs-association-";

/**
 * Room above the highest curve of a diagonal cell for the variable's name, as
 * a factor. `fitPairs()` sets the room from the height of the cell.
 */
export const PAIRS_NAME_ROOM = 1.35;

/** Starts the id of the series that draws a count table. */
export const PAIRS_COUNTS_ID = "rtemis-pairs-counts-";

/** Color alpha of a count table's cells, at a count of 0 and at its largest count. */
const COUNT_ALPHA = [0, 0.6] as const;

/** Longest label of a category beside the cells, in pixels; a longer one is truncated. */
export const PAIRS_CATEGORY_WIDTH = 72;

/**
 * Points over every scatterplot above which each series draws as one shape
 * (ECharts' large mode), which looks like normal mode on canvas and whose SVG
 * output is about a quarter of the size, without the darkening of overlaps.
 */
export const PAIRS_LARGE_POINTS = 20000;

/** The name the series of a chart without groups share, so they take one color. */
const ALL_ROWS = "All rows";

/** An association's text: its symbol and its value to two decimals, `r = 0.87`. */
export function associationText(association: PairAssociation): string {
  return `${ASSOCIATION_SYMBOLS[association.statistic]} = ${associationValue(association.value)}`;
}

/** An association's value to two decimals; `NA` where it is undefined. */
export function associationValue(value: number | null): string {
  if (value === null || !Number.isFinite(value)) return "NA";
  const text = value.toFixed(2);
  return Number(text) === 0 ? "0.00" : text;
}

/**
 * Build the ECharts option of a pairs chart: a square grid of cells, one row
 * and one column per variable. Diagonal cells hold the variable's name above
 * its density curves, or above the bars of its category frequencies. A lower
 * cell is a scatterplot, a boxplot per category, or a count table, by the types
 * of its two variables, and an upper cell the association of the two variables
 * or the lower cell mirrored (`upper_panel`). `group` colors the scatterplots
 * and the densities; the cells of a categorical variable hold every row.
 *
 * `grid[0]` holds no axes: it is the plotting area, which the legend layout
 * reads and narrows, and `fitPairs()` divides into the cells, `grid[1]`
 * onward in row order. The points of every cell read one dataset per group.
 */
export function buildPairsOption(
  data: PairsData,
  config: PairsChartConfig,
  appearance: PairsAppearance = {},
): Record<string, unknown> {
  const variables = asArray(config.variables);
  const k = variables.length;
  if (k < 2) {
    throw new Error("A pairs chart needs `variables` set to two or more columns.");
  }
  const mirror = (config.upper_panel ?? PAIRS_DEFAULTS.upper_panel) === "mirror";
  const columns = variables.map((name) => column(data.columns, name, "variables"));
  const levels = variables.map((name) => levelsOf(data, name) ?? null);
  // A categorical variable's values are the indices of its categories.
  const values = columns.map((cells, i) => {
    const categories = levels[i];
    if (!categories) return cells.map((v) => numberOrNull(v));
    const index = new Map(categories.map((level, j) => [level, j]));
    return cells.map((v) =>
      v === null || v === undefined ? null : (index.get(categoryText(v)) ?? null),
    );
  });
  const rowGroups = config.group
    ? column(data.columns, config.group, "group").map((v) =>
        v === null || v === undefined ? null : categoryText(v),
      )
    : null;
  const groups = rowGroups
    ? distinct(
        rowGroups.filter((v) => v !== null),
        levelsOf(data, config.group as string),
      )
    : null;
  const names = groups ?? [ALL_ROWS];
  // A row without a group is in no dataset, as in a scatter chart.
  const rowsOf = names.map((name) =>
    (values[0] as (number | null)[]).flatMap((_, row) =>
      rowGroups === null || rowGroups[row] === name ? [row] : [],
    ),
  );
  const drawn = rowsOf.reduce((sum, rows) => sum + rows.length, 0);
  const alpha = config.point_alpha ?? autoAlpha(drawn);
  const size = config.point_size ?? PAIRS_DEFAULTS.point_size;
  const pad = config.pad ?? PAIRS_DEFAULTS.pad;
  // Boxplots hold the rows without a group too.
  const everyRow = levels.some((l) => l !== null);
  const limits = values.map((v, i) =>
    levels[i]
      ? null
      : calcLimits(everyRow ? v : rowsOf.flatMap((rows) => rows.map((row) => v[row])), pad),
  );
  const densities = new Map(data.densities.map((d) => [d.variable, d.samples]));
  const associations = new Map(
    (data.associations ?? []).map((a) => [JSON.stringify(a.variables), a]),
  );

  const margin = (side: "top" | "right" | "bottom" | "left") =>
    config[`margin_${side}`] ?? DEFAULT_MARGIN;
  const margins = {
    top: margin("top"),
    right: margin("right"),
    bottom: margin("bottom"),
    left: margin("left"),
    outerBoundsMode: "none",
  };
  const grid: Record<string, unknown>[] = [withAutoTop(margins, config.margin_top == null)];
  const xAxis: Record<string, unknown>[] = [];
  const yAxis: Record<string, unknown>[] = [];
  const points: Record<string, unknown>[] = [];
  const curves: Record<string, unknown>[] = [];
  const texts: Record<string, unknown>[] = [];
  const summaries: Record<string, unknown>[] = [];
  const visualMap: Record<string, unknown>[] = [];
  // The one color of a chart without groups, or a neutral one beside theirs.
  const mark = groups ? { color: appearance.neutral ?? SIGN_COLORS.neutral } : {};
  const axisOf = (
    i: number,
    index: number,
    outer: boolean,
    position: "bottom" | "left" | "right",
  ) => {
    const categories = levels[i];
    return categories
      ? categoryAxis(index, categories, outer, position)
      : valueAxis(index, limits[i] ?? null, outer, position);
  };

  const numeric = levels.filter((l) => l === null).length;
  const scatterplots = ((numeric * (numeric - 1)) / 2) * (mirror ? 2 : 1);
  const large =
    scatterplots * rowsOf.reduce((sum, rows) => sum + rows.length, 0) > PAIRS_LARGE_POINTS;

  for (let r = 0; r < k; r++) {
    for (let c = 0; c < k; c++) {
      const index = r * k + c;
      const axes = { xAxisIndex: index, yAxisIndex: index };
      const x = variables[c] as string;
      const y = variables[r] as string;
      grid.push({
        left: `${(100 * c) / k}%`,
        top: `${(100 * r) / k}%`,
        width: `${90 / k}%`,
        height: `${90 / k}%`,
        show: true,
        outerBoundsMode: "none",
      });
      if (c > r && !mirror) {
        xAxis.push(hiddenAxis(index, 0, 1));
        yAxis.push(hiddenAxis(index, 0, 1));
        const association = associations.get(JSON.stringify([y, x]));
        if (!association) {
          throw new Error(`The data holds no association of '${y}' and '${x}'.`);
        }
        texts.push(textSeries(`${PAIRS_ASSOCIATION_ID}${index}`, axes, [0.5, 0.5], association));
        continue;
      }
      xAxis.push(axisOf(c, index, r === k - 1, "bottom"));
      const own = levels[c];
      if (r === c && own) {
        const counts = countOf(values[c] as Index[], own.length);
        const total = counts.reduce((sum, n) => sum + n, 0);
        const peak = Math.max(0, ...counts);
        yAxis.push(hiddenAxis(index, 0, peak > 0 ? peak * PAIRS_NAME_ROOM : 1));
        summaries.push({
          type: "bar",
          name: ALL_ROWS,
          ...axes,
          barWidth: "70%",
          itemStyle: { ...mark, opacity: 0.6 },
          data: counts,
          tooltip: { formatter: countTooltip([x], [own], total) },
        });
        texts.push({
          ...textSeries(
            `${PAIRS_NAME_ID}${index}`,
            axes,
            [0, peak > 0 ? peak * PAIRS_NAME_ROOM : 1],
            null,
          ),
          label: { show: true, position: [6, 6], formatter: escapeFormatter(x) },
        });
        continue;
      }
      if (r === c) {
        const samples = densities.get(x) ?? [];
        const peak = Math.max(0, ...samples.flatMap((s) => s.y));
        yAxis.push(hiddenAxis(index, 0, peak > 0 ? peak * PAIRS_NAME_ROOM : 1));
        for (const s of samples) {
          curves.push({
            type: "line",
            name: groups ? s.name : ALL_ROWS,
            ...axes,
            symbol: "circle",
            showSymbol: false,
            silent: true,
            lineStyle: { width: 1.5 },
            areaStyle: { opacity: 0.25 },
            data: s.x.map((v, i) => [v, s.y[i]]),
          });
        }
        const lim = limits[c];
        texts.push({
          ...textSeries(
            `${PAIRS_NAME_ID}${index}`,
            axes,
            [lim ? lim[0] : 0, peak > 0 ? peak * PAIRS_NAME_ROOM : 1],
            null,
          ),
          label: { show: true, position: [6, 6], formatter: escapeFormatter(x) },
        });
        continue;
      }
      // The first row has no scatterplot in the first column, so its tick
      // labels are on the right edge.
      const outer = r > 0 ? c === 0 : c === k - 1;
      yAxis.push(axisOf(r, index, outer, r > 0 ? "left" : "right"));
      const across = levels[r];
      if (own && across) {
        const counts = countTable(values[c] as Index[], values[r] as Index[], own, across);
        const id = `${PAIRS_COUNTS_ID}${index}`;
        summaries.push({
          type: "heatmap",
          id,
          name: ALL_ROWS,
          ...axes,
          itemStyle: { ...mark },
          label: { show: true, formatter: countLabel },
          data: counts,
          tooltip: { formatter: countTooltip([x, y], [own, across], null) },
        });
        visualMap.push({
          type: "continuous",
          show: false,
          seriesId: id,
          dimension: 2,
          min: 0,
          max: Math.max(1, ...counts.map((cell) => cell[2])),
          // `colorAlpha` shades the cell alone; `opacity` would fade its count too.
          inRange: { colorAlpha: [...COUNT_ALPHA] },
        });
        continue;
      }
      if (own || across) {
        const vertical = own !== null;
        summaries.push(
          ...boxSeries(
            values[vertical ? c : r] as Index[],
            values[vertical ? r : c] as Index[],
            (own ?? across) as readonly string[],
            { vertical, axes, mark, size, names: vertical ? [x, y] : [y, x] },
          ),
        );
        continue;
      }
      names.forEach((name, g) => {
        points.push({
          type: "scatter",
          name,
          ...axes,
          datasetIndex: g,
          encode: { x: `v${c}`, y: `v${r}`, tooltip: [`v${c}`, `v${r}`] },
          symbolSize: size,
          itemStyle: { opacity: alpha },
          ...(large ? { large: true, largeThreshold: 0 } : {}),
          tooltip: { formatter: pointTooltip(c, r, x, y, groups !== null) },
        });
      });
    }
  }

  const palette = asArray(config.palette);
  const colors = palette.length > 0 ? palette : appearance.palette;
  const dataset = rowsOf.map((rows) => ({
    dimensions: variables.map((_, i) => ({ name: `v${i}`, type: "number" })),
    source: rows.map((row) => values.map((v, i) => (levels[i] ? null : v[row]))),
  }));
  return {
    ...(config.title ? { title: { text: config.title } } : {}),
    ...(colors && colors.length > 0 ? { color: [...colors] } : {}),
    tooltip: { trigger: "item" },
    ...(groups ? { legend: { data: groups, itemStyle: { opacity: 1 } } } : {}),
    dataset,
    grid,
    xAxis,
    yAxis,
    ...(visualMap.length > 0 ? { visualMap } : {}),
    series: [...points, ...curves, ...summaries, ...texts],
    ...progressive([...points, ...dataset]),
    ...(appearance.animation === undefined ? {} : { animation: appearance.animation }),
  };
}

/** A numeric value, or the index of a category; `null` where missing. */
type Index = number | null;

/** The number of rows of each category. */
function countOf(values: readonly Index[], categories: number): number[] {
  const counts = new Array<number>(categories).fill(0);
  for (const v of values) if (v !== null) counts[v] = (counts[v] as number) + 1;
  return counts;
}

/** `[x category, y category, rows]` of every pair of categories. */
function countTable(
  x: readonly Index[],
  y: readonly Index[],
  own: readonly string[],
  across: readonly string[],
): [number, number, number][] {
  const cells = across.flatMap((_, j) => own.map((__, i): [number, number, number] => [i, j, 0]));
  x.forEach((i, row) => {
    const j = y[row] ?? null;
    if (i === null || j === null) return;
    (cells[j * own.length + i] as [number, number, number])[2] += 1;
  });
  return cells;
}

function countLabel(params: unknown): string {
  return formatCount((params as { value: readonly number[] }).value[2] as number);
}

const formatCount = (n: number) => n.toLocaleString("en-US");

/** Boxes of a numeric variable per category, and the values outside the whiskers. */
function boxSeries(
  category: readonly Index[],
  value: readonly Index[],
  categories: readonly string[],
  options: {
    readonly vertical: boolean;
    readonly axes: Record<string, number>;
    readonly mark: Record<string, string>;
    readonly size: number;
    /** The categorical and the numeric variable. */
    readonly names: readonly [string, string];
  },
): Record<string, unknown>[] {
  const samples = categories.map((): number[] => []);
  category.forEach((j, row) => {
    const v = value[row] ?? null;
    if (j !== null && v !== null) samples[j]?.push(v);
  });
  const boxes = samples.map((sample) => boxplotStats(sample));
  const [group, name] = options.names;
  const color = options.mark.color;
  const outliers = samples.flatMap((sample, j) =>
    sample.filter((_, i) => boxes[j]?.outlier[i]).map((v) => (options.vertical ? [j, v] : [v, j])),
  );
  return [
    {
      type: "boxplot",
      name: ALL_ROWS,
      ...options.axes,
      boxWidth: ["20%", "60%"],
      itemStyle: { color: "transparent", ...(color ? { borderColor: color } : {}) },
      data: boxes.map((box) => (box ? [...box.stats] : [])),
      tooltip: {
        formatter: (params: unknown) => {
          const j = (params as { dataIndex: number }).dataIndex;
          const [low, q1, median, q3, high] = boxes[j]?.stats ?? [];
          return [
            `${escapeHtml(group)}: ${escapeHtml(categories[j])}`,
            `<b>${escapeHtml(name)}</b>`,
            `Upper whisker: ${formatNumber(high)}`,
            `Q3: ${formatNumber(q3)}`,
            `Median: ${formatNumber(median)}`,
            `Q1: ${formatNumber(q1)}`,
            `Lower whisker: ${formatNumber(low)}`,
            `n = ${formatCount(samples[j]?.length ?? 0)}`,
          ].join("<br/>");
        },
      },
    },
    ...(outliers.length > 0
      ? [
          {
            type: "scatter",
            name: ALL_ROWS,
            ...options.axes,
            symbolSize: options.size,
            itemStyle: { ...options.mark },
            data: outliers,
            tooltip: {
              formatter: (params: unknown) => {
                const at = (params as { value: readonly number[] }).value;
                const [j, v] = options.vertical ? at : [at[1], at[0]];
                return `${escapeHtml(group)}: ${escapeHtml(categories[j as number])}<br/>${escapeHtml(name)}: ${formatNumber(v)}`;
              },
            },
          },
        ]
      : []),
  ];
}

/** The category of each variable, and the rows it holds, as a share of `total` where given. */
function countTooltip(
  names: readonly string[],
  categories: readonly (readonly string[])[],
  total: number | null,
): (params: unknown) => string {
  return (params) => {
    const p = params as { dataIndex: number; value: number | readonly number[] };
    const at = Array.isArray(p.value) ? (p.value as readonly number[]) : [p.dataIndex, p.value];
    const n = at[at.length - 1] as number;
    const share = total ? ` (${((100 * n) / total).toFixed(1)}%)` : "";
    return [
      ...names.map(
        (name, i) => `${escapeHtml(name)}: ${escapeHtml(categories[i]?.[at[i] as number])}`,
      ),
      `n = ${formatCount(n)}${share}`,
    ].join("<br/>");
  };
}

function hiddenAxis(index: number, min: number, max: number): Record<string, unknown> {
  return { type: "value", gridIndex: index + 1, min, max, show: false };
}

/**
 * The axis of a variable in one cell, with tick labels only on the figure's
 * outer edge. A variable without a finite value, or whose values are all
 * zero, has no limits to set.
 */
function valueAxis(
  index: number,
  limits: AxisLimits | null,
  outer: boolean,
  position: "bottom" | "left" | "right",
): Record<string, unknown> {
  return {
    type: "value",
    gridIndex: index + 1,
    position,
    scale: true,
    splitNumber: 3,
    ...(limits && limits[0] < limits[1] ? { min: limits[0], max: limits[1] } : {}),
    axisLine: { show: false, onZero: false },
    ...(outer ? {} : { axisTick: { show: false } }),
    axisLabel: { show: outer, hideOverlap: true, formatter: tickText },
    splitLine: { showMinLine: false, showMaxLine: false },
  };
}

/**
 * The axis of a categorical variable in one cell. A y axis lists its categories
 * from top to bottom. `fitPairs()` turns the labels of an x axis upright where
 * they are wider than their bands.
 */
function categoryAxis(
  index: number,
  categories: readonly string[],
  outer: boolean,
  position: "bottom" | "left" | "right",
): Record<string, unknown> {
  return {
    type: "category",
    gridIndex: index + 1,
    position,
    data: [...categories],
    ...(position === "bottom" ? {} : { inverse: true }),
    axisLine: { show: false, onZero: false },
    axisTick: { show: false },
    axisLabel: { show: outer, width: PAIRS_CATEGORY_WIDTH, overflow: "truncate" },
    splitLine: { show: false },
  };
}

/**
 * A tick label short enough for a narrow cell: in exponent form from 1e5 and
 * below 1e-3, otherwise with thousands separators.
 */
export function tickText(value: number): string {
  const magnitude = Math.abs(value);
  return magnitude >= 1e5 || (magnitude > 0 && magnitude < 1e-3)
    ? value.toExponential().replace("e+", "e")
    : value.toLocaleString("en-US", { maximumFractionDigits: 6 });
}

/**
 * One transparent point whose label is the cell's text, so the text is drawn
 * by both renderers and answers the pointer with a tooltip.
 */
function textSeries(
  id: string,
  axes: Record<string, number>,
  at: readonly [number, number],
  association: PairAssociation | null,
): Record<string, unknown> {
  return {
    type: "scatter",
    id,
    ...axes,
    symbolSize: 1,
    itemStyle: { color: "transparent", opacity: 1 },
    emphasis: { disabled: true },
    z: 3,
    data: [{ value: at, ...(association ? { association } : {}) }],
    ...(association
      ? {
          label: {
            show: true,
            position: "inside",
            formatter: escapeFormatter(associationText(association)),
          },
          tooltip: { formatter: associationTooltip(association) },
        }
      : { silent: true }),
  };
}

/** A label formatter that writes `text` as it is; a string would expand `{a}` in a name. */
function escapeFormatter(text: string): () => string {
  return () => text;
}

function pointTooltip(
  c: number,
  r: number,
  x: string,
  y: string,
  grouped: boolean,
): (params: unknown) => string {
  return (params) => {
    const p = params as { marker?: string; seriesName?: string; value?: unknown };
    const row = (Array.isArray(p.value) ? p.value : []) as unknown[];
    return [
      ...(grouped ? [`${p.marker ?? ""}${escapeHtml(p.seriesName)}`] : []),
      `${escapeHtml(x)}: ${escapeHtml(formatNumber(row[c]))}`,
      `${escapeHtml(y)}: ${escapeHtml(formatNumber(row[r]))}`,
    ].join("<br/>");
  };
}

const STATISTIC_NAMES: Readonly<Record<AssociationStatistic, string>> = Object.freeze({
  pearson: "Pearson correlation",
  spearman: "Spearman correlation",
  kendall: "Kendall correlation",
  eta: "Correlation ratio",
  cramer: "Cramér's V",
});

function associationTooltip(association: PairAssociation): () => string {
  const symbol = ASSOCIATION_SYMBOLS[association.statistic];
  const line = (name: string, value: number | null, n: number) =>
    `${escapeHtml(name)}: ${symbol} = ${associationValue(value)}, n = ${n}`;
  return () =>
    [
      `<b>${association.variables.map(escapeHtml).join(", ")}</b>`,
      STATISTIC_NAMES[association.statistic],
      line(ALL_ROWS, association.value, association.n),
      ...(association.groups ?? []).map((g) => line(g.name, g.value, g.n)),
    ].join("<br/>");
}
