import { formatNumber } from "../../shared/format.ts";
import { DEFAULT_MARGIN, type MarginMembers } from "../../shared/layout.ts";
import type { LegendMembers } from "../../shared/legend.ts";
import { type AxisLimits, calcLimits, DEFAULT_PAD } from "../../shared/limits.ts";
import {
  asArray,
  type ColumnNames,
  column,
  distinct,
  numberOrNull,
  type TabularData,
} from "../../shared/source.ts";
import type { DensitySample } from "../density/config.ts";
import { autoAlpha } from "../scatter/config.ts";

/**
 * An instance of the `chart/pairs/v1` schema, written by rtemis.draw's
 * `PairsConfig` class. Every member is optional. `cor_method` is applied by
 * the host, which computes {@link PairsData}.
 * spec: draw/pairs#cells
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

/** The symbol each correlation coefficient is shown with. */
export const CORRELATION_SYMBOLS: Readonly<Record<CorrelationMethod, string>> = Object.freeze({
  pearson: "r",
  spearman: "ρ",
  kendall: "τ",
});

/** An association over the rows of one group. */
export interface GroupAssociation {
  readonly name: string;
  /** `null` where the association is undefined, as for a constant variable. */
  readonly value: number | null;
  /** Rows with a value of both variables. */
  readonly n: number;
}

/** The association of two variables over every row drawn, and within each group. */
export interface PairAssociation {
  /** The two variables, in the order of `variables`. */
  readonly variables: readonly [string, string];
  readonly statistic: CorrelationMethod;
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
 * A pairs chart's data: each variable's column once, and the densities and
 * associations the host computed. `associations` may be empty with
 * `upper_panel: "mirror"`.
 */
export interface PairsData extends TabularData {
  readonly densities: readonly VariableDensity[];
  readonly associations?: readonly PairAssociation[];
}

/** What is not chart config: the theme palette and animation. */
export interface PairsAppearance {
  /** The theme's categorical palette; unset uses the theme's. */
  readonly palette?: readonly string[];
  /** Animate the first render; unset leaves the ECharts default. */
  readonly animation?: boolean;
}

/** Default symbol diameter in pixels. */
export const DEFAULT_PAIRS_POINT_SIZE = 3;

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

/** The name the series of a chart without groups share, so they take one color. */
const ALL_ROWS = "All rows";

/** An association's text: its symbol and its value to two decimals, `r = 0.87`. */
export function associationText(association: PairAssociation): string {
  return `${CORRELATION_SYMBOLS[association.statistic]} = ${associationValue(association.value)}`;
}

/** An association's value to two decimals; `NA` where it is undefined. */
export function associationValue(value: number | null): string {
  if (value === null || !Number.isFinite(value)) return "NA";
  const text = value.toFixed(2);
  return Number(text) === 0 ? "0.00" : text;
}

/**
 * Build the ECharts option of a pairs chart: a square grid of cells, one row
 * and one column per variable. Lower cells are scatterplots, diagonal cells
 * density curves under the variable's name, and upper cells the association
 * of the two variables or the lower scatterplots mirrored (`upper_panel`).
 *
 * `grid[0]` holds no axes: it is the plotting area, which the legend layout
 * reads and narrows, and `fitPairs()` divides into the cells, `grid[1]`
 * onward in row order. The points of every cell read one dataset per group.
 * spec: draw/pairs#rendering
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
  const mirror = config.upper_panel === "mirror";
  const values = variables.map((name) =>
    column(data.columns, name, "variables").map((v) => numberOrNull(v)),
  );
  const rowGroups = config.group
    ? column(data.columns, config.group, "group").map((v) =>
        v === null || v === undefined ? null : String(v),
      )
    : null;
  const groups = rowGroups
    ? distinct(
        rowGroups.filter((v) => v !== null),
        data.levels?.[config.group as string],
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
  const size = config.point_size ?? DEFAULT_PAIRS_POINT_SIZE;
  const pad = config.pad ?? DEFAULT_PAD;
  const limits = values.map((v) =>
    calcLimits(
      rowsOf.flatMap((rows) => rows.map((row) => v[row])),
      pad,
    ),
  );
  const densities = new Map(data.densities.map((d) => [d.variable, d.samples]));
  const associations = new Map(
    (data.associations ?? []).map((a) => [JSON.stringify(a.variables), a]),
  );

  const margin = (side: "top" | "right" | "bottom" | "left") =>
    config[`margin_${side}`] ?? DEFAULT_MARGIN;
  const frame = {
    top: margin("top"),
    right: margin("right"),
    bottom: margin("bottom"),
    left: margin("left"),
    outerBoundsMode: "none",
  };
  const grid: Record<string, unknown>[] = [frame];
  const xAxis: Record<string, unknown>[] = [];
  const yAxis: Record<string, unknown>[] = [];
  const points: Record<string, unknown>[] = [];
  const curves: Record<string, unknown>[] = [];
  const texts: Record<string, unknown>[] = [];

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
      xAxis.push(valueAxis(index, limits[c] ?? null, r === k - 1, "bottom"));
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
      yAxis.push(valueAxis(index, limits[r] ?? null, outer, r > 0 ? "left" : "right"));
      names.forEach((name, g) => {
        points.push({
          type: "scatter",
          name,
          ...axes,
          datasetIndex: g,
          encode: { x: `v${c}`, y: `v${r}`, tooltip: [`v${c}`, `v${r}`] },
          symbolSize: size,
          itemStyle: { opacity: alpha },
          tooltip: { formatter: pointTooltip(c, r, x, y, groups !== null) },
        });
      });
    }
  }

  const palette = asArray(config.palette);
  const colors = palette.length > 0 ? palette : appearance.palette;
  return {
    ...(config.title ? { title: { text: config.title } } : {}),
    ...(colors && colors.length > 0 ? { color: [...colors] } : {}),
    tooltip: { trigger: "item" },
    ...(groups ? { legend: { data: groups, itemStyle: { opacity: 1 } } } : {}),
    dataset: rowsOf.map((rows) => ({
      dimensions: variables.map((_, i) => ({ name: `v${i}`, type: "number" })),
      source: rows.map((row) => values.map((v) => v[row])),
    })),
    grid,
    xAxis,
    yAxis,
    series: [...points, ...curves, ...texts],
    ...(appearance.animation === undefined ? {} : { animation: appearance.animation }),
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

const html = (s: unknown) =>
  String(s).replace(
    /[&<>"]/g,
    (c) => ({ "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;" })[c] as string,
  );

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
      ...(grouped ? [`${p.marker ?? ""}${html(p.seriesName)}`] : []),
      `${html(x)}: ${html(formatNumber(row[c]))}`,
      `${html(y)}: ${html(formatNumber(row[r]))}`,
    ].join("<br/>");
  };
}

const METHOD_NAMES: Readonly<Record<CorrelationMethod, string>> = Object.freeze({
  pearson: "Pearson correlation",
  spearman: "Spearman correlation",
  kendall: "Kendall correlation",
});

function associationTooltip(association: PairAssociation): () => string {
  const symbol = CORRELATION_SYMBOLS[association.statistic];
  const line = (name: string, value: number | null, n: number) =>
    `${html(name)}: ${symbol} = ${associationValue(value)}, n = ${n}`;
  return () =>
    [
      `<b>${association.variables.map(html).join(", ")}</b>`,
      METHOD_NAMES[association.statistic],
      line(ALL_ROWS, association.value, association.n),
      ...(association.groups ?? []).map((g) => line(g.name, g.value, g.n)),
    ].join("<br/>");
}
