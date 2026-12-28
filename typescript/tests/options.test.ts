import { describe, expect, it } from "vitest";
import * as draw from "../src/index.ts";
import { CHART_DEFAULTS } from "../src/options/defaults.ts";
import { CHART_OPTIONS, type ChartOption, type OptionChart } from "../src/options/index.ts";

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
    for (const item of value) out.push(...(option.items ? broken(option.items, item) : []));
  }
  return out;
}

describe("the options of the charts", () => {
  // A map and a network are drawn from a model, without an ECharts builder.
  const types = [...Object.keys(draw.builders), "choropleth", "network"] as OptionChart[];

  it("cover every chart that the package builds", () => {
    expect(Object.keys(CHART_OPTIONS).sort()).toEqual([...types].sort());
    expect(Object.keys(CHART_DEFAULTS).sort()).toEqual([...types].sort());
  });

  it("find a value outside an option", () => {
    const { aggregate, bar_width, y } = CHART_OPTIONS.bar;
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
