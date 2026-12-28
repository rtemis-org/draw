import { describe, expect, it } from "vitest";
import * as draw from "../src/index.ts";
import { CHART_DEFAULTS } from "../src/options/defaults.ts";
import {
  CHART_OPTIONS,
  type ChartOption,
  FIT_OPTIONS,
  type OptionChart,
  THEME_OPTIONS,
} from "../src/options/index.ts";
import { A3_THEME_MEMBERS, A3_THEME_TOKENS } from "../src/theme/tokens.ts";

const typeOf = (value: unknown) =>
  value === null ? "null" : Array.isArray(value) ? "array" : typeof value;

/** What `value` breaks of an option, by JSON Schema's rules. */
function broken(option: Omit<ChartOption, "default">, value: unknown): string[] {
  const types = [option.type].flat();
  const type = typeOf(value);
  const isType = types.some(
    (t) =>
      t === type ||
      (type === "number" && (t === "number" || (t === "integer" && Number.isInteger(value)))),
  );
  if (!isType) return ["type"];
  const out: string[] = [];
  if (option.enum && !option.enum.includes(value as string)) out.push("enum");
  if (typeof value === "number") {
    if (value < (option.minimum ?? -Infinity)) out.push("minimum");
    if (value > (option.maximum ?? Infinity)) out.push("maximum");
    if (value <= (option.exclusiveMinimum ?? -Infinity)) out.push("exclusiveMinimum");
    if (value >= (option.exclusiveMaximum ?? Infinity)) out.push("exclusiveMaximum");
  }
  if (Array.isArray(value)) {
    if (value.length < (option.minItems ?? 0)) out.push("minItems");
    if (value.length > (option.maxItems ?? Infinity)) out.push("maxItems");
    for (const item of value) out.push(...(option.items ? broken(option.items, item) : []));
    const { contains } = option;
    if (contains && value.every((item) => broken(contains, item).length > 0)) out.push("contains");
  }
  return out;
}

describe("the arguments of the fits", () => {
  it("have a default that they allow", () => {
    expect(Object.keys(FIT_OPTIONS)).toEqual(["glm", "polynomial", "loess", "gam"]);
    for (const options of Object.values(FIT_OPTIONS)) {
      for (const [name, option] of Object.entries(options)) {
        expect(broken(option, option.default), name).toEqual([]);
        expect(option.description, name).toBeTruthy();
      }
    }
  });

  it("state their bounds", () => {
    const { polynomial, loess, gam } = FIT_OPTIONS;
    expect(broken(polynomial.degree as ChartOption, 0)).toEqual(["minimum"]);
    expect(broken(loess.span as ChartOption, 0)).toEqual(["exclusiveMinimum"]);
    expect(broken(gam.k as ChartOption, 2)).toEqual(["minimum"]);
    expect(broken(gam.engine as ChartOption, "splines")).toEqual(["enum"]);
  });
});

describe("the options of the charts", () => {
  it("let one end of an axis's limits be null, and no end of a color scale's", () => {
    const { xlim, ylim } = CHART_OPTIONS.scatter;
    const { zlim } = CHART_OPTIONS.scatter3d;
    for (const limits of [xlim, ylim, zlim]) {
      expect(broken(limits, [0, null])).toEqual([]);
      expect(broken(limits, [null, null])).toEqual(["contains"]);
      expect(broken(limits, [0, 1, 2])).toEqual(["maxItems"]);
    }
    expect(broken(CHART_OPTIONS.heatmap.value_limits, [0, null])).toEqual(["type"]);
  });

  // A map and a network are drawn from a model, without an ECharts builder.
  const types = [...Object.keys(draw.builders), "choropleth", "network"] as OptionChart[];

  it("cover every chart that the package builds", () => {
    expect(Object.keys(CHART_OPTIONS).sort()).toEqual([...types].sort());
    expect(Object.keys(CHART_DEFAULTS).sort()).toEqual([...types].sort());
  });

  it("find a value outside an option", () => {
    const { aggregate, bar_width, x, y } = CHART_OPTIONS.bar;
    expect(x["x-rtemis"]).toEqual({ data_bound: "column_names", required_to_draw: true });
    expect(y["x-rtemis"]).toEqual({ data_bound: "column_names" });
    expect(y.items).not.toHaveProperty("x-rtemis");
    expect(aggregate).not.toHaveProperty("x-rtemis");
    expect(broken(aggregate, "mode")).toEqual(["enum"]);
    expect(broken(bar_width, 0)).toEqual(["exclusiveMinimum"]);
    expect(broken(y, [])).toEqual(["minItems"]);
    expect(broken(y, "a")).toEqual(["type"]);
  });

  it.each(types)("give each member of %s a default that the option allows", (type) => {
    const defaults: Record<string, unknown> = CHART_DEFAULTS[type];
    const options: Record<string, ChartOption> = CHART_OPTIONS[type];
    expect(defaults.type).toBe(type);
    expect(["type", ...Object.keys(options)].sort()).toEqual(Object.keys(defaults).sort());
    for (const [name, option] of Object.entries(options)) {
      expect(option.default, name).toBe(defaults[name]);
      expect(broken(option, option.default), name).toEqual([]);
    }
  });

  it.each(types)("name the members of %s in its exported list", (type) => {
    const members = (draw as Record<string, unknown>)[`${type.toUpperCase()}_CHART_CONFIG_MEMBERS`];
    expect(members).toEqual(Object.keys(CHART_DEFAULTS[type]));
    expect(Object.isFrozen(members)).toBe(true);
  });
});

describe("the options of the themes", () => {
  const { light, dark } = THEME_OPTIONS;

  it("name what an author sets of a theme document", () => {
    const set = draw.THEME_DOCUMENT_MEMBERS.filter(
      (name) => !["scheme", "origin", "writer"].includes(name),
    );
    expect(Object.keys(light)).toEqual(set);
    expect(Object.keys(dark)).toEqual(set);
  });

  it.each(["light", "dark"] as const)("give each token of the %s theme its value", (scheme) => {
    const tokens: Record<string, unknown> = {
      ...(scheme === "light" ? draw.lightThemeTokens() : draw.darkThemeTokens()),
    };
    for (const [name, option] of Object.entries(THEME_OPTIONS[scheme])) {
      expect(option.default, name).toEqual(tokens[name] ?? null);
      expect(broken(option, option.default), name).toEqual([]);
    }
  });

  it("give each color of an A3 diagram the default of its scheme", () => {
    const colors = (option: ChartOption) => option.properties as Record<string, ChartOption>;
    expect(Object.keys(colors(light.a3))).toEqual([...A3_THEME_MEMBERS]);
    expect(colors(light.a3).label_color?.default).toBe(A3_THEME_TOKENS.light.label_color);
    expect(colors(dark.a3).label_color?.default).toBe(A3_THEME_TOKENS.dark.label_color);
  });

  it("each say what the token does", () => {
    for (const [name, option] of Object.entries(light))
      expect(option.description, name).toBeTruthy();
  });
});
