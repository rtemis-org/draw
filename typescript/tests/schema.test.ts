import { readFileSync } from "node:fs";
import { join } from "node:path";
import { describe, expect, it } from "vitest";
import { CHART_DEFAULTS } from "../src/options/defaults.ts";
import { THEME_DOCUMENT_MEMBERS } from "../src/theme/tokens.ts";

// `just ts-schema-check` generates the chart schemas from the R classes into a
// temporary directory and sets RTEMIS_DRAW_SCHEMA_DIR; without it the check is
// skipped. Provenance members describe where a config came from and do not
// reach the builder.
const schemaDir = process.env.RTEMIS_DRAW_SCHEMA_DIR;
const PROVENANCE = new Set(["dat_path", "origin", "writer"]);

describe.skipIf(!schemaDir)("config types against the generated schemas", () => {
  for (const [type, defaults] of Object.entries(CHART_DEFAULTS)) {
    it(`the ${type} config type has every chart/${type}/v1 property and no other`, () => {
      const schema = JSON.parse(
        readFileSync(join(schemaDir ?? "", `chart/${type}/v1/schema.json`), "utf8"),
      ) as { properties: Record<string, unknown> };
      const fromSchema = Object.keys(schema.properties)
        .filter((k) => !PROVENANCE.has(k))
        .sort();
      expect(Object.keys(defaults).sort()).toEqual(fromSchema);
    });
  }
});

describe.skipIf(!schemaDir)("the theme document against theme/v1", () => {
  const read = (kind: string) =>
    JSON.parse(readFileSync(join(schemaDir ?? "", `theme/v1/${kind}.json`), "utf8")) as {
      properties: Record<string, unknown>;
      required?: string[];
    };
  it("ThemeDocument has every theme/v1 property and no other", () => {
    expect([...THEME_DOCUMENT_MEMBERS].sort()).toEqual(
      Object.keys(read("schema").properties).sort(),
    );
  });
  it("the record requires every member", () => {
    const record = read("record");
    expect([...(record.required ?? [])].sort()).toEqual([...THEME_DOCUMENT_MEMBERS].sort());
  });
});
