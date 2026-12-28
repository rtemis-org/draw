import type { CHART_DEFAULTS, LIGHT_THEME_DEFAULTS } from "./defaults.ts";

/** Every member of the config `T`, with `null` for one that is unset. */
export type Defaults<T> = { readonly [K in keyof T]-?: T[K] | null };

/** A JSON type of a member. */
type JsonType = "string" | "number" | "integer" | "boolean" | "array" | "object" | "null";

/** What an option takes and does, in the words of JSON Schema. */
export interface OptionFragment {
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
  readonly items?: OptionFragment;
  /** What at least one element of an array is. */
  readonly contains?: OptionFragment;
  readonly minItems?: number;
  readonly maxItems?: number;
  readonly uniqueItems?: boolean;
  readonly minProperties?: number;
  readonly propertyNames?: Omit<OptionFragment, "type">;
  readonly additionalProperties?: Record<string, unknown> | boolean;
  /** What each member of an object is. */
  readonly properties?: Readonly<Record<string, OptionFragment>>;
  /** What the option does, in one or more sentences. */
  readonly description?: string;
}

/** What a host checks of an option before it draws the chart of a table. */
export interface ColumnMarks {
  /** The value is the name of a column of the table, or an array of names. */
  readonly data_bound: "column_names";
  /**
   * The chart is drawn only with a column here, and a config without one is
   * valid. A host adds the defaults of the config first, then looks for a value,
   * then for its names in the table.
   */
  readonly required_to_draw?: true;
}

/** One option: a member of a chart's config, or a token of a theme. */
export interface ChartOption extends OptionFragment {
  /** Unset for an option that names no column. */
  readonly "x-rtemis"?: ColumnMarks;
  /** The value of a member that is left out; `null` leaves it unset. */
  readonly default: unknown;
}

/** A chart of the package by its `type`: those of `builders`, the map, and the network. */
export type OptionChart = keyof typeof CHART_DEFAULTS;

/** The options of a chart, by the name of the config member. */
export type OptionsOf<T extends OptionChart> = {
  readonly [K in Exclude<keyof (typeof CHART_DEFAULTS)[T], "type">]: ChartOption;
};

/** The options of every chart, by its `type`. */
export type ChartOptions = { readonly [T in OptionChart]: OptionsOf<T> };

/** A `fit` that a host computes by itself; any other names an rtemis learner. */
export type FitName = "glm" | "polynomial" | "loess" | "gam";

/**
 * The arguments of `fit_params` that are the same in every host, by the `fit`
 * that takes them and by their name. A `glm` takes those of R's `glm()`, and
 * an rtemis learner its hyperparameters, which this does not list.
 */
export type FitOptions = Readonly<Record<FitName, Readonly<Record<string, ChartOption>>>>;

/** A token of a theme that an author sets; the scheme names the theme. */
export type ThemeToken = Exclude<keyof typeof LIGHT_THEME_DEFAULTS, "scheme">;

/** The options of each theme of the package, by its scheme and by the name of the token. */
export type ThemeOptions = Readonly<
  Record<"light" | "dark", Readonly<Record<ThemeToken, ChartOption>>>
>;
