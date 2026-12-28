/**
 * The options of the charts and of the themes as data, for a host that builds
 * its controls from them. An entry of its own, `@rtemis/draw/options`, since
 * the widget script of rtemis.draw needs the defaults alone.
 */
import { DARK_THEME_DEFAULTS, LIGHT_THEME_DEFAULTS } from "./defaults.ts";
import { THEME_TOKENS } from "./theme.ts";
import type { ChartOption, OptionFragment, ThemeOptions, ThemeToken } from "./types.ts";

export { CHART_OPTIONS } from "./charts.ts";
export { FIT_OPTIONS } from "./fits.ts";
export type {
  ChartOption,
  ChartOptions,
  ColumnMarks,
  FitName,
  FitOptions,
  OptionChart,
  OptionFragment,
  OptionsOf,
  ThemeOptions,
  ThemeToken,
} from "./types.ts";

/** An option with its default, and each member of an object with its own. */
function withDefault(fragment: OptionFragment, value: unknown): ChartOption {
  if (!fragment.properties || value === null) return { ...fragment, default: value };
  const properties = Object.entries(fragment.properties).map(([name, member]) => [
    name,
    withDefault(member, (value as Record<string, unknown>)[name] ?? null),
  ]);
  return { ...fragment, properties: Object.fromEntries(properties), default: value };
}

function themeOptions(defaults: Readonly<Record<ThemeToken, unknown>>) {
  return Object.fromEntries(
    Object.entries(THEME_TOKENS).map(([name, fragment]) => [
      name,
      withDefault(fragment, defaults[name as ThemeToken]),
    ]),
  ) as Readonly<Record<ThemeToken, ChartOption>>;
}

/** The tokens that an author sets of each theme, by its scheme, each with the default of the theme. */
export const THEME_OPTIONS: ThemeOptions = {
  light: themeOptions(LIGHT_THEME_DEFAULTS),
  dark: themeOptions(DARK_THEME_DEFAULTS),
};
