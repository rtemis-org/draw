/**
 * The symbols of a scatter chart's `size` column: their largest diameter
 * follows the width of the plot, unless the config sets `point_size`.
 */
import type { EChartsInstance, LooseOption } from "./instance.ts";
import { fitKeys, type KeyContext, type KeyReserve, sizeKeyOf } from "./keys.ts";

/** Diameter in pixels of the symbol of the largest `size` value on a wide plot. */
export const MAX_SYMBOL_SIZE = 30;
/** The least such diameter, at which three sizes can still be told apart. */
const LEAST_LARGEST_SYMBOL = 10;
/** The largest symbol takes at most this share of the plot's width. */
const LARGEST_SYMBOL_SHARE = 1 / 12;

/** The diameter in pixels of the largest symbol on a plot `width` pixels wide. */
export function largestSymbolAt(width: number): number {
  const share = Math.round(width * LARGEST_SYMBOL_SHARE);
  return Math.max(LEAST_LARGEST_SYMBOL, Math.min(MAX_SYMBOL_SIZE, share));
}

/** How a series reads a symbol's diameter from its item's value. */
export interface SymbolScale {
  /** The dimension of the item's value that holds the `size` value. */
  readonly dimension: number;
  /** The largest drawn `size` value, whose symbol is `largest` pixels wide. */
  readonly maximum: number;
}

/** The `symbolSize` of a series: the area of a symbol is in proportion to its value. */
export function symbolSizer(scale: SymbolScale, largest: number) {
  const diameter = (value: unknown): number => {
    const v = Number((value as unknown[])[scale.dimension]);
    return largest * Math.sqrt(v / scale.maximum);
  };
  return Object.assign(diameter, { largest });
}

/**
 * Places the keys (`fitKeys()`), and gives the symbols of `size` and their key
 * the diameter that the plot's width allows. The keys are placed first with
 * the widest symbols, so every pass finds the same width and diameter.
 */
export function fitSymbolsAndKeys(
  echarts: Parameters<typeof fitKeys>[0],
  chart: EChartsInstance,
  context: KeyContext,
): KeyReserve | null {
  const reserve = fitKeys(echarts, chart, context);
  const scale = sizeKeyOf(context.option)?.symbols;
  const plot = chart.getModel().getComponent("grid")?.coordinateSystem?.getRect();
  if (!scale || !plot) return reserve;
  const largest = largestSymbolAt(plot.width);
  const series: LooseOption[] = [];
  let changed = false;
  // Every series, those that the legend hides among them.
  chart.getModel().eachRawSeries((model: EChartsInstance) => {
    const drawn = model.get("symbolSize")?.largest;
    const isStale = model.subType === "scatter" && drawn !== largest;
    series[model.componentIndex] = isStale ? { symbolSize: symbolSizer(scale, largest) } : {};
    changed ||= isStale;
  });
  if (changed) chart.setOption({ series });
  return largest === MAX_SYMBOL_SIZE
    ? reserve
    : fitKeys(echarts, chart, { ...context, symbolShare: largest / MAX_SYMBOL_SIZE });
}
