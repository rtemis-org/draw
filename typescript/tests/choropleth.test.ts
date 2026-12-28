import { existsSync, readFileSync } from "node:fs";
import { join } from "node:path";
import * as chromatic from "d3-scale-chromatic";
import { feature } from "topojson-client";
import { describe, expect, it } from "vitest";
import {
  buildChoroplethScale,
  CHOROPLETH_COLORS,
  type ChoroplethColormap,
  choroplethColor,
  choroplethFillExpression,
  choroplethView,
  coversRegion,
  drawnRegions,
  joinChoropleth,
  type MapClassification,
  type MapFeature,
  type MapModel,
  mapFeatures,
  mapInsetLayers,
  mapInsets,
} from "../src/charts/choropleth/config.ts";
import { type MapResolution, normalizeLocation } from "../src/charts/choropleth/locations.ts";

// Region keys and class breaks computed in rtemis.draw, on every key of its
// tables and on six value sets. A break at the maximum is kept, as the class
// of the values equal to it, and a break that closes a class of quantiles or
// Jenks without a value is dropped.
const parity = JSON.parse(
  readFileSync(join(__dirname, "fixtures/choropleth/r-parity.json"), "utf8"),
) as {
  locations: { raw: string | number | null; resolution: MapResolution; id: string | null }[];
  sets: Record<string, (number | null | "NaN")[]>;
  scales: {
    values: string;
    classification: MapClassification;
    colormap: ChoroplethColormap;
    num_classes: number;
    dark: boolean;
    error?: string;
    thresholds?: number[];
    colors?: string[];
    missingColor?: string;
    min?: number;
    max?: number;
  }[];
};

const valuesOf = (name: string) =>
  (parity.sets[name] ?? []).map((v) => (v === "NaN" ? Number.NaN : v));

describe("normalizeLocation", () => {
  it("reproduces rtemis.draw's keys at every resolution", () => {
    for (const { raw, resolution, id } of parity.locations) {
      expect(normalizeLocation(raw, resolution), `${String(raw)} ${resolution}`).toBe(id);
    }
  });
});

describe("buildChoroplethScale", () => {
  it("reproduces rtemis.draw's breaks and colors", () => {
    for (const c of parity.scales) {
      if (c.error) continue;
      const scale = buildChoroplethScale(
        valuesOf(c.values),
        { classification: c.classification, colormap: c.colormap, num_classes: c.num_classes },
        { scheme: c.dark ? "dark" : "light" },
        chromatic,
      );
      const name = `${c.values} ${c.classification} ${c.colormap} ${c.num_classes}`;
      const values = valuesOf(c.values).filter((v): v is number => Number.isFinite(v));
      const kept: number[] = [];
      for (const t of c.thresholds ?? []) {
        const low = kept.at(-1) ?? Number.NEGATIVE_INFINITY;
        const holds = values.some((v) => v >= low && v < t);
        if (c.classification === "equal" || holds) kept.push(t);
      }
      expect(scale.thresholds, name).toEqual(kept);
      // The classes that remain span the whole ramp.
      expect(scale.colors, name).toHaveLength(kept.length + 1);
      if (kept.length + 1 === c.num_classes) expect(scale.colors, name).toEqual(c.colors);
      expect(scale.colors[0], name).toBe(c.colors?.[0]);
      expect([scale.missingColor, scale.min, scale.max], name).toEqual([
        c.missingColor,
        c.min,
        c.max,
      ]);
    }
  });

  it("classifies tied values into fewer classes where rtemis.draw stopped", () => {
    const crashed = parity.scales.filter((c) => c.error);
    expect(crashed.length).toBeGreaterThan(0);
    for (const c of crashed) {
      const scale = buildChoroplethScale(
        valuesOf(c.values),
        { classification: c.classification, colormap: c.colormap, num_classes: c.num_classes },
        {},
        chromatic,
      );
      expect(scale.thresholds.length).toBeLessThan(c.num_classes - 1);
      expect(scale.colors).toHaveLength(scale.thresholds.length + 1);
    }
  });

  it("gives a value alone at the maximum a class of its own", () => {
    const scale = buildChoroplethScale(
      [1, 2, 3, 10, 11, 12, 100],
      { classification: "jenks", num_classes: 3 },
      {},
      chromatic,
    );
    expect(scale.thresholds).toEqual([10, 100]);
    expect(scale.legend.map((e) => e.label)).toEqual(["1 – 10", "10 – 100", "100"]);
    expect(choroplethColor(scale, 12)).toBe(scale.colors[1]);
    expect(choroplethColor(scale, 100)).toBe(scale.colors[2]);
  });

  it("draws no class of quantiles or Jenks without a region", () => {
    const labels = (values: number[], classification: MapClassification) =>
      buildChoroplethScale(values, { classification }, {}, chromatic).legend.map((e) => e.label);
    expect(labels([1, 2, 3, 9, 9, 9, 9], "quantile")).toEqual([
      "1 – 2.20",
      "2.20 – 5.40",
      "5.40 – 9",
    ]);
    // A quantile at a highest value of several regions gives them a class.
    expect(labels([1, 2, 3, 4, 5, 6, 7, 8, 9, 9, 9], "quantile").at(-1)).toBe("9");
    expect(labels([1, 100], "jenks")).toHaveLength(2);
    // Equal intervals state the scale, whether a region falls in each or not.
    expect(labels([1, 100], "equal")).toHaveLength(5);
  });

  it("gives the highest class the end of the ramp, however many classes remain", () => {
    const colors = (values: number[], classification: MapClassification) =>
      buildChoroplethScale(values, { classification }, {}, chromatic).colors;
    const full = colors([1, 100], "equal");
    expect(colors([1, 2, 3, 4], "quantile")).toHaveLength(4);
    for (const values of [
      [1, 100],
      [1, 2, 3, 4],
      [1, 2, 3, 9, 9, 9, 9],
    ]) {
      const used = colors(values, "quantile");
      expect([used[0], used.at(-1)]).toEqual([full[0], full.at(-1)]);
    }
    expect(colors([5, 5], "quantile")).toEqual([full[0]]);
  });

  it("labels the classes with their bounds to three significant digits", () => {
    const scale = buildChoroplethScale(
      [0.123456, 1.5, 2.75, 1234.5],
      { classification: "equal", num_classes: 2 },
      {},
      chromatic,
    );
    expect(scale.legend.map((e) => e.label)).toEqual(["0.123 – 617", "617 – 1,235"]);
    expect(scale.legend.map((e) => e.color)).toEqual(scale.colors);
  });

  it("gives no breaks and no legend without a finite value", () => {
    const scale = buildChoroplethScale([null, Number.NaN], {}, { scheme: "dark" }, chromatic);
    expect(scale).toMatchObject({ thresholds: [], legend: [], missingColor: "#3f3f46" });
  });
});

describe("choroplethColor and choroplethFillExpression", () => {
  const scale = buildChoroplethScale([1, 2, 3, 4], { num_classes: 2 }, {}, chromatic);

  it("colors a value by its class and a missing value with the missing color", () => {
    expect(scale.thresholds).toEqual([2.5]);
    expect(choroplethColor(scale, 1)).toBe(scale.colors[0]);
    expect(choroplethColor(scale, 2.5)).toBe(scale.colors[1]);
    expect(choroplethColor(scale, null)).toBe(CHOROPLETH_COLORS.missing.light);
  });

  it("steps over the breaks in MapLibre's expression", () => {
    expect(choroplethFillExpression(scale)).toEqual([
      "case",
      ["!=", ["feature-state", "v"], null],
      ["step", ["to-number", ["feature-state", "v"]], scale.colors[0], 2.5, scale.colors[1]],
      scale.missingColor,
    ]);
    const flat = buildChoroplethScale([5, 5], {}, {}, chromatic);
    expect(choroplethFillExpression(flat)[2]).toBe(flat.colors[0]);
  });
});

describe("joinChoropleth", () => {
  const ids = new Set(["06", "48", "36"]);
  const model: MapModel = {
    rows: [
      { location: "CA", value: 1.23456, extras: { name: "California", pop: 39538223.5 } },
      { location: "48", value: null },
      { location: "Atlantis", value: 3 },
      { location: "new york", value: 2 },
    ],
    resolution: "state",
    tooltipFields: ["name", "pop"],
  };

  it("joins rows to regions and reports the rows without one", () => {
    const join = joinChoropleth(model, ids);
    expect([...join.values]).toEqual([
      ["06", 1.23456],
      ["36", 2],
    ]);
    expect(join.extras.get("06")).toEqual([
      { label: "name", value: "California" },
      { label: "pop", value: "39538224" },
    ]);
    expect([join.matched, join.unmatched, join.unmatchedKeys]).toEqual([3, 1, ["Atlantis"]]);
  });

  it("stops on two rows naming one region without an aggregate", () => {
    const twice = { ...model, rows: [...model.rows, { location: "California", value: 9 }] };
    expect(() => joinChoropleth(twice, ids)).toThrow(
      "A region takes one value; rows 1 and 5 both name region '06' ('CA', 'California'). Set `aggregate` to sum, mean, or median to combine them.",
    );
  });

  it("combines the rows of a region by the aggregate", () => {
    const counties: MapModel = {
      rows: [
        { location: "CA", value: 1, extras: { state: "California", county: "Alameda" } },
        { location: "CA", value: 4, extras: { state: "California", county: "Butte" } },
        { location: "CA", value: null, extras: { state: "California", county: "Colusa" } },
        { location: "CA", value: 10, extras: { state: "California", county: "Del Norte" } },
        { location: "TX", value: 2 },
        { location: "NY", value: null },
        { location: "NY", value: Number.NaN },
      ],
      resolution: "state",
      tooltipFields: ["state", "county"],
    };
    const value = (aggregate: "sum" | "mean" | "median") =>
      joinChoropleth(counties, ids, aggregate).values.get("06");
    expect([value("sum"), value("mean"), value("median")]).toEqual([15, 5, 4]);
    const join = joinChoropleth(counties, ids, "mean");
    expect(join.values.get("48")).toBe(2);
    expect(join.values.has("36")).toBe(false);
    expect(join.extras.get("06")).toEqual([
      { label: "state", value: "California" },
      { label: "Rows", value: "4" },
    ]);
    expect([...join.rows]).toEqual([
      ["06", 4],
      ["48", 1],
      ["36", 2],
    ]);
    expect([join.matched, join.unmatched]).toEqual([7, 0]);
  });
});

const usAtlas = join(__dirname, "../../r/inst/htmlwidgets/lib/geo/us-10m.topo.json");

/** The distance in pixels of a point right of and below the center of a view. */
const offsetIn = ({ center, zoom }: ReturnType<typeof choroplethView>, [lon, lat]: number[]) => {
  const world = 512 * 2 ** zoom;
  const north = (v: number) => Math.asinh(Math.tan((v * Math.PI) / 180)) / (2 * Math.PI);
  return [
    (((lon as number) - center[0]) / 360) * world,
    (north(center[1]) - north(lat as number)) * world,
  ] as const;
};

const INSETS = { show_insets: true };

describe("choroplethView", () => {
  it("opens the world at its own zoom in a panel with room", () => {
    expect(choroplethView("country", 800, 600)).toEqual({ center: [0, 20], zoom: 0.4 });
  });

  it("fits the width of the world to a narrow panel, whatever its height", () => {
    for (const height of [100, 320]) {
      const view = choroplethView("country", 420, height);
      expect(offsetIn(view, [180, 0])[0]).toBeCloseTo(210, 6);
    }
  });

  it("keeps the own zoom in a panel without a size", () => {
    expect(choroplethView("state", 0, 0).zoom).toBe(2.6);
    expect(choroplethView("country", 0, 0).zoom).toBe(0.4);
  });

  it.skipIf(!existsSync(usAtlas))(
    "holds the 50 states and Washington, D.C., in the panel, with the insets",
    () => {
      const topology = JSON.parse(readFileSync(usAtlas, "utf8"));
      const states = mapFeatures(topology, "state", feature, INSETS);
      const pointsOf = (id: string) => {
        const region = states.features.features.find((f) => f.properties.joinId === id);
        const { coordinates } = (region as MapFeature).geometry as { coordinates: unknown[] };
        return coordinates.flat(3) as number[];
      };
      // The territories, by FIPS code.
      const far = new Set(["60", "66", "69", "72", "78"]);
      const near = [...states.ids].filter((id) => !far.has(id));
      expect(near).toHaveLength(51);
      for (const [width, height] of [
        [420, 320],
        [300, 600],
        [900, 150],
        [888, 827],
        [1600, 900],
      ] as const) {
        for (const resolution of ["state", "county"] as const) {
          const view = choroplethView(resolution, width, height, INSETS);
          let [across, up] = [0, 0];
          const frames = mapInsets(resolution, INSETS).features.map(
            ({ geometry }) => geometry.coordinates.flat() as number[],
          );
          for (const flat of [...near.map(pointsOf), ...frames]) {
            for (let i = 0; i < flat.length; i += 2) {
              const [x, y] = offsetIn(view, flat.slice(i, i + 2));
              across = Math.max(across, Math.abs(x));
              up = Math.max(up, Math.abs(y));
            }
          }
          expect(across).toBeLessThan(width / 2);
          expect(up).toBeLessThan(height / 2);
          // One side sets the zoom, up to the padding of 8 pixels.
          expect(Math.min(width / 2 - across, height / 2 - up)).toBeLessThan(11);
        }
      }
    },
  );
});

/** West, south, east, and north of a region. */
const boxOf = ({ geometry }: MapFeature) => {
  const flat = (geometry as { coordinates: unknown[] }).coordinates.flat(3) as number[];
  const [lon, lat] = [0, 1].map((k) => flat.filter((_, i) => i % 2 === k)) as [number[], number[]];
  return [Math.min(...lon), Math.min(...lat), Math.max(...lon), Math.max(...lat)] as const;
};

/** The points of a region. */
const pointsIn = ({ geometry }: MapFeature) => {
  const flat = (geometry as { coordinates: unknown[] }).coordinates.flat(3) as number[];
  return flat.flatMap((lon, i) => (i % 2 === 0 ? [[lon, flat[i + 1] as number]] : []));
};

/** The closed lines of a map's insets: Alaska's, then Hawaii's. */
const framesOf = (resolution: "state" | "county") =>
  mapInsets(resolution, INSETS)
    .features.filter((f) => f.geometry.type === "LineString")
    .map((f) => f.geometry.coordinates as unknown as number[][]);

/** A latitude in radians of the plane of the map. */
const upward = (lat: number) => Math.asinh(Math.tan((lat * Math.PI) / 180));

/** Whether a point lies in a closed line whose sides are straight on the map. */
const isInside = ([x, lat]: number[], frame: number[][]) => {
  const y = upward(lat as number);
  let inside = false;
  frame.slice(1).forEach(([x1, lat1], i) => {
    const [x0, lat0] = frame[i] as [number, number];
    const [y0, y1] = [upward(lat0), upward(lat1 as number)];
    if (y0 > y === y1 > y) return;
    const crossing = x0 + ((y - y0) / (y1 - y0)) * ((x1 as number) - x0);
    if ((x as number) < crossing) inside = !inside;
  });
  return inside;
};

/** The area of a ring whose points `up` places by their latitude, longitudes counted west of 180°. */
const ringArea = (ring: number[][], up: (lat: number) => number) => {
  const plane = ring.map(([lon, lat]) => {
    const west = (lon as number) > 0 ? (lon as number) - 360 : (lon as number);
    return [(west * Math.PI) / 180, up(lat as number)] as const;
  });
  let twice = 0;
  plane.slice(1).forEach(([x1, y1], i) => {
    const [x0, y0] = plane[i] as readonly [number, number];
    twice += (x1 - x0) * (y0 + y1);
  });
  return Math.abs(twice) / 2;
};
/** The area of a ring on the map, in squares of its equator's radius. */
const mapArea = (ring: number[][]) => ringArea(ring, upward);
/** The area of a ring on the ground, in squares of the Earth's radius. */
const groundArea = (ring: number[][]) => ringArea(ring, (lat) => Math.sin((lat * Math.PI) / 180));

describe.skipIf(!existsSync(usAtlas))("coversRegion", () => {
  it("finds Florida under the legend of a narrow panel, and no state under that of a wide one", () => {
    const topology = JSON.parse(readFileSync(usAtlas, "utf8"));
    const features = drawnRegions(mapFeatures(topology, "state", feature), "state", new Map());
    const covers = (width: number, height: number, x: number, y: number) =>
      coversRegion(features, "state", width, height, { x, y, width: 125, height: 130 });
    expect(covers(420, 320, 283, 178)).toBe(true);
    expect(covers(720, 420, 583, 278)).toBe(false);
  });

  it("finds the frame of an inset under a legend that covers no state", () => {
    const topology = JSON.parse(readFileSync(usAtlas, "utf8"));
    const features = mapFeatures(topology, "state", feature, INSETS).features;
    // The corner that Alaska leaves empty, by its place in the panel.
    const view = choroplethView("state", 900, 500, INSETS);
    const [x, y] = offsetIn(view, [-124.5, 27]);
    const box = { x: 450 + x, y: 250 + y, width: 20, height: 20 };
    expect(coversRegion(features, "state", 900, 500, box, INSETS)).toBe(true);
    expect(coversRegion(features, "state", 900, 500, { ...box, x: 700, y: 440 }, INSETS)).toBe(
      false,
    );
  });
});

describe.skipIf(!existsSync(usAtlas))("drawnRegions", () => {
  it("draws a territory where it has a value, which a legend then covers", () => {
    const regions = mapFeatures(JSON.parse(readFileSync(usAtlas, "utf8")), "state", feature);
    const drawn = (values: [string, number][]) => drawnRegions(regions, "state", new Map(values));
    expect(regions.features.features.length - drawn([["06", 1]]).features.length).toBe(5);
    // Puerto Rico, under the legend at the right of a tall panel.
    const box = { x: 663, y: 690, width: 125, height: 130 };
    expect(coversRegion(drawn([["06", 1]]), "state", 800, 900, box)).toBe(false);
    expect(coversRegion(drawn([["72", 1]]), "state", 800, 900, box)).toBe(true);
  });
});

describe.skipIf(!existsSync(usAtlas))("mapFeatures", () => {
  it("draws Alaska and Hawaii inside their frames, clear of each other and of every state", () => {
    const topology = JSON.parse(readFileSync(usAtlas, "utf8"));
    for (const resolution of ["state", "county"] as const) {
      const { features } = mapFeatures(topology, resolution, feature, INSETS).features;
      const frames = framesOf(resolution);
      expect(frames).toHaveLength(2);
      const idOf = (f: MapFeature) => f.properties.joinId.slice(0, 2);
      ["02", "15"].forEach((state, i) => {
        const parts = features.filter((f) => idOf(f) === state);
        expect(parts.length > 1).toBe(resolution === "county");
        const inside = parts.flatMap(pointsIn).every((p) => isInside(p, frames[i] as number[][]));
        expect(inside).toBe(true);
      });
      const others = features
        .filter((f) => !["02", "15", "60", "66", "69", "72", "78"].includes(idOf(f)))
        .flatMap(pointsIn);
      expect(others.some((p) => frames.some((frame) => isInside(p, frame)))).toBe(false);
      const [alaska, hawaii] = frames as [number[][], number[][]];
      expect(hawaii.some((p) => isInside(p, alaska))).toBe(false);
    }
  });

  it("draws each inset at the share of the map's scale that its frame states", () => {
    const topology = JSON.parse(readFileSync(usAtlas, "utf8"));
    const areaOf = (id: string, area: (ring: number[][]) => number, config = {}) => {
      const { features } = mapFeatures(topology, "state", feature, config).features;
      const { geometry } = features.find((f) => f.properties.joinId === id) as MapFeature;
      const { coordinates } = geometry as { coordinates: number[][][][] };
      return coordinates.reduce(
        (sum, [outer, ...holes]) =>
          sum +
          area(outer as number[][]) -
          holes.reduce((holed, hole) => holed + area(hole as number[][]), 0),
        0,
      );
    };
    const labels = mapInsets("state", INSETS).features.flatMap((f) => f.properties.label ?? []);
    expect(labels).toEqual(["Alaska\n1/2 scale", "Hawaii"]);
    ["02", "15"].forEach((id, i) => {
      const [, share = 1] = /1\/(\d+) scale/.exec(labels[i] as string)?.map(Number) ?? [];
      // A length at 38° N is drawn 1 / cos(38°) times as long as at the equator.
      const drawn = areaOf(id, mapArea, INSETS) * Math.cos((38 * Math.PI) / 180) ** 2;
      expect(Math.sqrt(drawn / areaOf(id, groundArea)) * share).toBeCloseTo(1, 2);
    });
  });

  it("has no inset without the member, nor in a map of the world", () => {
    expect(mapInsets("state").features).toEqual([]);
    expect(mapInsets("country", INSETS).features).toEqual([]);
    for (const resolution of ["state", "country"] as const) {
      expect(choroplethView(resolution, 700, 400, { show_insets: false })).toEqual(
        choroplethView(resolution, 700, 400),
      );
    }
    expect(choroplethView("country", 700, 400, INSETS)).toEqual(
      choroplethView("country", 700, 400),
    );
  });

  it("names the insets in the fonts and the colors of the theme", () => {
    const theme = {
      background: "#ffffff",
      foreground: "#1a1a1a",
      font_family: "Inter, sans-serif",
    };
    const [frame, label] = mapInsetLayers("insets", theme);
    expect(frame).toMatchObject({ type: "line", paint: { "line-color": "#1a1a1a" } });
    expect(label).toMatchObject({
      type: "symbol",
      layout: { "text-font": ["Inter", "sans-serif"] },
      paint: { "text-color": "#1a1a1a", "text-halo-color": "#ffffff" },
    });
  });

  it("leaves Alaska and Hawaii at their places by default", () => {
    const topology = JSON.parse(readFileSync(usAtlas, "utf8"));
    const { features } = mapFeatures(topology, "state", feature).features;
    const [alaska, hawaii] = ["02", "15"].map((id) =>
      boxOf(features.find((f) => f.properties.joinId === id) as MapFeature),
    );
    expect(alaska?.[3]).toBeCloseTo(71.4, 0);
    expect(hawaii?.[2]).toBeCloseTo(-154.8, 0);
    // Neither lies in the view on which a panel opens.
    const view = choroplethView("state", 800, 600);
    expect(offsetIn(view, [-154.8, 19.5])[0]).toBeLessThan(-400);
  });

  it("decodes a resolution's regions with their join ids", () => {
    const topology = JSON.parse(readFileSync(usAtlas, "utf8"));
    const states = mapFeatures(topology, "state", feature);
    expect(states.ids.has("06")).toBe(true);
    const ca = states.features.features.find((f) => f.properties.joinId === "06");
    expect(ca?.properties.name).toBe("California");
    // California stays at its place.
    expect(boxOf(ca as MapFeature)[0]).toBeCloseTo(-124.4, 1);
    expect(() => mapFeatures(topology, "country", feature)).toThrow(
      "The map geometry has no object 'countries'.",
    );
  });
});
