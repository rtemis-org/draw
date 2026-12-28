import { readdirSync, readFileSync } from "node:fs";
import { fileURLToPath } from "node:url";
import { describe, expect, it } from "vitest";
import { CHART_DEFAULTS } from "../src/options/defaults.ts";

const SRC = fileURLToPath(new URL("../src/", import.meta.url));

type Members = Record<string, unknown>;
const DEFAULTS: Record<string, Members> = CHART_DEFAULTS;

/** The charts whose members the files of a directory of `src/charts` read. */
const chartsOf = (directory: string) => (directory === "curves" ? ["roc", "pr"] : [directory]);

/** The charts that take the members of `src/shared`. */
const SHARED = { "fit.ts": ["scatter", "line"], "labels.ts": ["bar", "line", "radar"] };

const files = [
  ...readdirSync(`${SRC}charts`).flatMap((directory) =>
    readdirSync(`${SRC}charts/${directory}`).map((file) => ({
      path: `charts/${directory}/${file}`,
      charts: chartsOf(directory),
    })),
  ),
  ...Object.entries(SHARED).map(([file, charts]) => ({ path: `shared/${file}`, charts })),
].map((file) => ({ ...file, text: readFileSync(SRC + file.path, "utf8") }));

const camel = (name: string) => name.replace(/_(.)/g, (_, c: string) => c.toUpperCase());

/** The members of `charts` that have a default, by the names under which the code reads them. */
function withDefault(charts: readonly string[]): Map<string, string> {
  const names = charts.flatMap((chart) =>
    Object.entries(DEFAULTS[chart] as Members).flatMap(([name, value]) =>
      value === null || name === "type" ? [] : [name],
    ),
  );
  return new Map(names.flatMap((name) => [name, camel(name)].map((read) => [read, name])));
}

/**
 * The reads of a member that has a default, without that default beside them.
 *
 * A default is what stands in for a member that is unset, so it stands at the
 * read of the member: `config.pad ?? LINE_DEFAULTS.pad`, or, where `null` has a
 * meaning of its own, `config.xlab === undefined ? CONFUSION_DEFAULTS.xlab :
 * config.xlab`. A literal anywhere else is a value of the drawing, as is one
 * beside a member whose default is `null`: such a member is automatic, and the
 * builder computes its value.
 */
function readsWithoutDefault(text: string, charts: readonly string[]): string[] {
  const members = withDefault(charts);
  const constant = "(?:[A-Z0-9]+_DEFAULTS|kind\\.defaults)";
  return [...text.matchAll(/\b(?:config|options)\.(\w+)\b/g)].flatMap((read) => {
    const name = members.get(read[1] as string);
    if (name === undefined) return [];
    const after = text.slice(read.index + read[0].length);
    const before = text.slice(0, read.index);
    const isStated =
      new RegExp(`^\\s*(?:\\?\\?|=== undefined\\s*\\?)\\s*${constant}\\.${name}\\b`).test(after) ||
      new RegExp(`${constant}\\.${name}\\s*:\\s*$`).test(before);
    return isStated ? [] : [`${read[0]}${after.slice(0, after.indexOf("\n"))}`];
  });
}

/** The reads that state another value, each with its reason. */
const EXCEPTIONS: Record<string, string[]> = {
  // A violin shows its values by its shape, so its points are off.
  "charts/boxplot/config.ts": [
    'config.boxpoints ?? (geometry === "violin" ? "none" : BOXPLOT_DEFAULTS.boxpoints);',
  ],
  // Unset takes the first color of the host's palette, which the R class states
  // as the first color of rtemis.draw's.
  "charts/network/config.ts": ["config.node_color ?? (palette[0] as string);"],
  // Whether the host set a diameter: unset, `fit()` scales the mapped symbols.
  "charts/scatter/config.ts": ['config.point_size !== "number"'],
};

describe("the default of a member", () => {
  it("is found missing at a read", () => {
    const reads = (text: string) => readsWithoutDefault(text, ["bar"]);
    expect(reads("const o = config.order ?? BAR_DEFAULTS.order;\n")).toEqual([]);
    expect(reads("a = config.order === undefined ? BAR_DEFAULTS.order : config.order;\n")).toEqual(
      [],
    );
    expect(reads('const o = config.order ?? "input";\n')).toEqual(['config.order ?? "input";']);
    expect(reads("const o = config.order ?? BAR_DEFAULTS.stack;\n")).toHaveLength(1);
    expect(reads("if (config.stack) {\n")).toEqual(["config.stack) {"]);
    expect(reads("const w = config.bar_width ?? 12;\n")).toEqual([]);
  });

  it("stands at each read of the member in the builders", () => {
    for (const { path, text, charts } of files) {
      expect(readsWithoutDefault(text, charts), path).toEqual(EXCEPTIONS[path] ?? []);
    }
  });

  it("is the one that the member's comment states", () => {
    let stated = 0;
    for (const { path, text, charts } of files) {
      for (const [, comment, name] of text.matchAll(
        /\/\*\*((?:(?!\*\/)[\s\S])*)\*\/\s*readonly (\w+)\?:/g,
      )) {
        const chart = charts.find((type) => (name as string) in (DEFAULTS[type] as Members));
        const value = comment
          ?.replace(/\s*\n\s*\*\s*/g, " ")
          .match(/\bDefault (?:`([^`]+)`|(\d[\d.]*\d|\d))/);
        if (!chart || !value) continue;
        const member = (DEFAULTS[chart] as Members)[name as string];
        // An array of one value is stated by the value.
        const only = Array.isArray(member) && member.length === 1 ? member[0] : member;
        expect(value[1] ?? value[2], `${path}: ${name}`).toBe(JSON.stringify(only));
        stated++;
      }
    }
    expect(stated).toBeGreaterThan(150);
  });

  it("is one for the charts that read it through one function", () => {
    const same = (charts: readonly string[], but: readonly string[] = []) => {
      const [first, ...others] = charts.map((chart) => DEFAULTS[chart] as Members);
      for (const other of others) {
        for (const name of Object.keys(first as Members)) {
          if (name === "type" || but.includes(name) || !(name in other)) continue;
          expect(other[name], `${charts}: ${name}`).toEqual((first as Members)[name]);
        }
      }
    };
    // The curves of both charts are drawn by one builder, under their own axis names.
    same(["roc", "pr"], ["xlab", "ylab"]);
    const pick = (type: string, names: readonly string[]) =>
      Object.fromEntries(names.map((name) => [name, DEFAULTS[type]?.[name]]));
    const fit = ["fit_per_group", "se", "rsq", "n_fit", "fit_alpha"];
    expect(pick("line", fit)).toEqual(pick("scatter", fit));
    const shared = (name: string) =>
      new Set(
        Object.values(DEFAULTS).flatMap((members) => (name in members ? [members[name]] : [])),
      );
    expect([...shared("category_label_angle")]).toHaveLength(1);
    expect([...shared("pad")]).toHaveLength(1);
    expect([...shared("aggregate")]).toHaveLength(1);
  });
});
