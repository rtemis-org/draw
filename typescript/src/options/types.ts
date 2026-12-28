import type { CHART_DEFAULTS } from "./defaults.ts";

/** Every member of the config `T`, with `null` for one that is unset. */
export type Defaults<T> = { readonly [K in keyof T]-?: T[K] | null };

/** A JSON type of a member. */
type JsonType = "string" | "number" | "integer" | "boolean" | "array" | "object" | "null";

/**
 * One option of a chart, in the words of JSON Schema: what a member of the
 * chart's config takes, its default, and what it does.
 */
export interface ChartOption {
  /** The type, or the types where the member takes `null` for unset. */
  readonly type: JsonType | readonly JsonType[];
  /** The allowed values; unset allows every value of the type. */
  readonly enum?: readonly (string | number | null)[];
  readonly minimum?: number;
  readonly maximum?: number;
  readonly exclusiveMinimum?: number;
  readonly exclusiveMaximum?: number;
  readonly minLength?: number;
  /** What each element of an array is. */
  readonly items?: Omit<ChartOption, "default">;
  readonly minItems?: number;
  readonly uniqueItems?: boolean;
  readonly minProperties?: number;
  readonly propertyNames?: Omit<ChartOption, "default" | "type">;
  readonly additionalProperties?: Record<string, unknown> | boolean;
  /** The value of a member that is left out; `null` leaves it unset. */
  readonly default: unknown;
  /** What the option does, in one or more sentences. */
  readonly description?: string;
}

/** A chart of the package by its `type`: those of `builders`, the map, and the network. */
export type OptionChart = keyof typeof CHART_DEFAULTS;

/** The options of a chart, by the name of the config member. */
export type OptionsOf<T extends OptionChart> = {
  readonly [K in Exclude<keyof (typeof CHART_DEFAULTS)[T], "type">]: ChartOption;
};

/** The options of every chart, by its `type`. */
export type ChartOptions = { readonly [T in OptionChart]: OptionsOf<T> };
