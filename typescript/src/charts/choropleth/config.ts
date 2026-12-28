import { formatNumber } from "../../shared/format.ts";
import { type MapResolution, normalizeLocation } from "./locations.ts";

/** A corner of the map an overlay is anchored to. */
export type MapCorner = "top-left" | "top-right" | "bottom-left" | "bottom-right";

/** How the values of several rows naming one region combine. */
export type MapAggregate = "none" | "sum" | "mean" | "median";

/** How values are binned into classes: equal counts, equal intervals, or Jenks natural breaks. */
export type MapClassification = "quantile" | "equal" | "jenks";

/** The color schemes of a choropleth: five sequential, then four diverging. */
export const CHOROPLETH_COLORMAPS = Object.freeze([
  "blues",
  "viridis",
  "ylorrd",
  "greens",
  "magma",
  "rdbu",
  "rdylgn",
  "spectral",
  "brbg",
] as const);

/** A color scheme of a choropleth. */
export type ChoroplethColormap = (typeof CHOROPLETH_COLORMAPS)[number];

/**
 * An instance of the `chart/choropleth/v1` schema, written by rtemis.draw's
 * `ChoroplethConfig` class. Every member is optional. `location`, `value`,
 * and `tooltip` name the columns the host builds the map model from.
 */
export interface ChoroplethChartConfig {
  readonly type?: "choropleth";
  readonly title?: string | null;
  readonly location?: string | null;
  readonly value?: string | null;
  readonly tooltip?: string | null;
  /** Default `"country"`. */
  readonly resolution?: MapResolution;
  /**
   * How the values of rows naming one region combine into the region's value.
   * A region takes one value, so with `"none"` two such rows are an error.
   * Default `"none"`.
   */
  readonly aggregate?: MapAggregate;
  /** Default `"quantile"`. */
  readonly classification?: MapClassification;
  /** Number of classes, rounded to a whole number within [2, 12]. Default 5. */
  readonly num_classes?: number;
  /** Default `"blues"`. */
  readonly colormap?: ChoroplethColormap;
  /** Region fill opacity. Default 1. */
  readonly opacity?: number;
  /** Draw region outlines. Default `true`. */
  readonly show_boundaries?: boolean;
  /** Outline width in pixels. Default 0.2. */
  readonly outline_width?: number;
  /**
   * Draw Alaska, reduced in size, and Hawaii as insets at the lower left of a
   * map of states or counties, and not at their own places. Default `false`.
   */
  readonly show_insets?: boolean;
  /** Draw the legend. Default `true`. */
  readonly show_legend?: boolean;
  /** Default `"bottom-right"`. */
  readonly legend_position?: MapCorner;
  /** Default `"top-right"`. */
  readonly tooltip_position?: MapCorner;
  /** Heading of the legend and label of the tooltip value; unset uses the model's. */
  readonly value_label?: string | null;
}

/** Every member of {@link ChoroplethChartConfig}, checked against `chart/choropleth/v1`. */
export const CHOROPLETH_CHART_CONFIG_MEMBERS = Object.freeze([
  "type",
  "title",
  "location",
  "value",
  "tooltip",
  "resolution",
  "aggregate",
  "classification",
  "num_classes",
  "colormap",
  "opacity",
  "show_boundaries",
  "outline_width",
  "show_insets",
  "show_legend",
  "legend_position",
  "tooltip_position",
  "value_label",
] as const satisfies readonly (keyof ChoroplethChartConfig)[]);

type Missing = Exclude<
  keyof ChoroplethChartConfig,
  (typeof CHOROPLETH_CHART_CONFIG_MEMBERS)[number]
>;
const _everyMember: Missing extends never ? true : never = true;
void _everyMember;

/** One region's datum: its location key as the data holds it, its value, and tooltip fields. */
export interface MapRow {
  readonly location: string;
  readonly value: number | null;
  readonly extras?: Readonly<Record<string, string | number | null>> | null;
}

/** A choropleth as the host builds it from its data. */
export interface MapModel {
  readonly rows: readonly MapRow[];
  readonly resolution?: MapResolution | null;
  /** Label of the value; the legend's heading and the tooltip's value label. */
  readonly valueLabel?: string | null;
  /** The `extras` keys the tooltip lists, in order. */
  readonly tooltipFields?: readonly string[] | null;
}

/** What a resolution draws, and where its map opens. */
export interface MapGeometry {
  /** The TopoJSON object. */
  readonly object: string;
  /** The initial center (longitude, latitude). */
  readonly center: readonly [number, number];
  /** The zoom of a panel without a size, and the closest at which the world opens. */
  readonly zoom: number;
  /** West, south, east, and north of the regions that open in view. */
  readonly bounds: readonly [number, number, number, number];
}

// The bounds are those of the contiguous United States, within which the
// insets of Alaska and Hawaii lie as well (`US_INSETS`).
const UNITED_STATES = {
  center: [-96, 38],
  zoom: 2.6,
  bounds: [-124.8, 24.5, -66.9, 49.4],
} as const;

/** The TopoJSON object and the initial view of each resolution. */
export const CHOROPLETH_GEOMETRY: Readonly<Record<MapResolution, MapGeometry>> = Object.freeze({
  country: {
    object: "countries",
    center: [0, 20],
    zoom: 0.4,
    // Without Antarctica, which a map of values can leave behind its legend.
    bounds: [-180, -56, 180, 84],
  },
  state: { object: "states", ...UNITED_STATES },
  county: { object: "counties", ...UNITED_STATES },
});

/** The width in pixels of the Web Mercator world at zoom 0 (MapLibre's tile size). */
const WORLD_SIZE = 512;
/** Pixels between the regions in view and the edges of the panel. */
const VIEW_PADDING = 8;

/** A latitude in Web Mercator, as a share of the world's width north of the equator. */
const mercator = (latitude: number) =>
  Math.asinh(Math.tan((latitude * Math.PI) / 180)) / (2 * Math.PI);

/**
 * The initial view of a map in a panel of `width` by `height` pixels, at the
 * center of the resolution. The contiguous United States, with the insets of
 * Alaska and Hawaii inside its bounds, fills the panel up to
 * {@link VIEW_PADDING}. The world opens at its own zoom, or fitted to the width
 * of a panel that would cut it, since a view of its whole height would repeat
 * countries beside it.
 */
export function choroplethView(
  resolution: MapResolution,
  width: number,
  height: number,
): { center: [number, number]; zoom: number } {
  const { center, zoom, bounds } = CHOROPLETH_GEOMETRY[resolution];
  const [x, y] = center;
  // The largest world, in pixels, that leaves the regions in the panel.
  let world = width;
  if (resolution !== "country") {
    const [west, south, east, north] = bounds;
    const across = Math.max(x - west, east - x) / 360;
    const up = Math.max(mercator(north) - mercator(y), mercator(y) - mercator(south));
    world = Math.min((width / 2 - VIEW_PADDING) / across, (height / 2 - VIEW_PADDING) / up);
  }
  // A panel without a size, such as one of a hidden tab, takes the initial zoom.
  const fitted = world > 0 ? Math.log2(world / WORLD_SIZE) : zoom;
  return { center: [x, y], zoom: resolution === "country" ? Math.min(zoom, fitted) : fitted };
}

/** A rectangle in pixels of a panel. */
export interface PanelBox {
  readonly x: number;
  readonly y: number;
  readonly width: number;
  readonly height: number;
}

/**
 * Whether `box`, such as that of a legend, covers a region of a map as it
 * opens in a panel of `width` by `height` pixels ({@link choroplethView}). A
 * region counts by the points of its boundary, which lie closer together than
 * the sides of a legend. Antarctica, south of the bounds of the world, does not
 * count.
 */
export function coversRegion(
  { features }: MapFeatures["features"],
  resolution: MapResolution,
  width: number,
  height: number,
  box: PanelBox,
): boolean {
  const { center, zoom } = choroplethView(resolution, width, height);
  const south = resolution === "country" ? CHOROPLETH_GEOMETRY.country.bounds[1] : -90;
  // MapLibre fills the height of a panel with the world.
  const world = Math.max(WORLD_SIZE * 2 ** zoom, height);
  const covers = (coordinates: unknown[]): boolean => {
    if (typeof coordinates[0] !== "number") return (coordinates as unknown[][]).some(covers);
    const [lon, lat] = coordinates as [number, number];
    if (lat < south) return false;
    const x = width / 2 + ((lon - center[0]) / 360) * world - box.x;
    const y = height / 2 + (mercator(center[1]) - mercator(lat)) * world - box.y;
    return x > 0 && x < box.width && y > 0 && y < box.height;
  };
  return features.some((f) => covers((f.geometry as { coordinates: unknown[] }).coordinates));
}

/** The latitude of a share of the world's width north of the equator, {@link mercator} inverted. */
const latitudeOf = (share: number) => (Math.atan(Math.sinh(2 * Math.PI * share)) * 180) / Math.PI;

/** Where a map of the United States draws a state that lies far from the others. */
interface Inset {
  /** The size on the map, as a share of that at the state's own place. */
  readonly scale: number;
  /** The north-west corner of the state (longitude, latitude), west of -180 beyond the antimeridian. */
  readonly from: readonly [number, number];
  /** The north-west corner of the inset. */
  readonly to: readonly [number, number];
}

// Alaska and Hawaii, by FIPS code, south of California and Arizona and west of
// Texas, as in d3's `geoAlbersUsa()`.
const US_INSETS: Readonly<Record<string, Inset>> = {
  "02": { scale: 0.17, from: [-188, 71.5], to: [-124.6, 31.4] },
  "15": { scale: 1, from: [-160.4, 22.3], to: [-113.4, 28.3] },
};

/** Moves and scales GeoJSON coordinates of any depth in the plane of the map. */
function moveToInset(coordinates: unknown[], inset: Inset): unknown[] {
  if (typeof coordinates[0] !== "number") {
    return coordinates.map((part) => moveToInset(part as unknown[], inset));
  }
  const [longitude, latitude] = coordinates as [number, number];
  const { scale, from, to } = inset;
  // The western Aleutian Islands lie beyond the antimeridian.
  const east = (longitude > 0 ? longitude - 360 : longitude) - from[0];
  const south = mercator(from[1]) - mercator(latitude);
  return [to[0] + scale * east, latitudeOf(mercator(to[1]) - scale * south)];
}

/** A GeoJSON feature of the map, its geometry id copied to `properties.joinId`. */
export interface MapFeature {
  readonly type: "Feature";
  readonly id?: string | number;
  properties: Record<string, unknown> & { joinId: string };
  readonly geometry: unknown;
}

/** The map's regions and the ids that have one. */
export interface MapFeatures {
  readonly features: { readonly type: "FeatureCollection"; readonly features: MapFeature[] };
  readonly ids: ReadonlySet<string>;
}

/**
 * The regions of a resolution from a TopoJSON topology, decoded by the host's
 * `feature` from `topojson-client`. Each feature carries its geometry id as
 * `properties.joinId`, the key a MapLibre source promotes and a join matches.
 * With `show_insets` of `config`, Alaska and Hawaii are insets at the lower left
 * of a map of states or counties: their coordinates are those of the inset and
 * not of the state.
 */
export function mapFeatures(
  topology: { readonly objects: Readonly<Record<string, unknown>> },
  resolution: MapResolution,
  feature: (topology: never, object: never) => unknown,
  { show_insets = false }: Pick<ChoroplethChartConfig, "show_insets"> = {},
): MapFeatures {
  const hasInsets = show_insets && resolution !== "country";
  const name = CHOROPLETH_GEOMETRY[resolution].object;
  const object = topology.objects[name];
  if (!object) throw new Error(`The map geometry has no object '${name}'.`);
  const collection = feature(topology as never, object as never) as {
    type: "FeatureCollection";
    features: MapFeature[];
  };
  const ids = new Set<string>();
  for (const f of collection.features) {
    const id = f.id === undefined || f.id === null ? "" : String(f.id);
    f.properties = { ...(f.properties ?? {}), joinId: id };
    if (id) ids.add(id);
    // A county's id begins with that of its state.
    const inset = hasInsets ? US_INSETS[id.slice(0, 2)] : undefined;
    if (inset) {
      const geometry = f.geometry as { coordinates: unknown[] };
      geometry.coordinates = moveToInset(geometry.coordinates, inset);
    }
  }
  return { features: collection, ids };
}

// The FIPS codes of American Samoa, Guam, the Northern Mariana Islands, Puerto
// Rico, and the U.S. Virgin Islands.
const US_TERRITORIES: ReadonlySet<string> = new Set(["60", "66", "69", "72", "78"]);

/**
 * The regions that a map draws: all of a resolution, except a territory of the
 * United States without a value in `values`, the joined values by region id.
 * The map opens on the contiguous United States, and a territory that is
 * drawn counts as a region that a legend covers ({@link coversRegion}).
 */
export function drawnRegions(
  { features }: MapFeatures,
  resolution: MapResolution,
  values: ReadonlyMap<string, number>,
): MapFeatures["features"] {
  if (resolution === "country") return features;
  // A county's id begins with that of its state.
  const isDrawn = ({ properties: { joinId } }: MapFeature) =>
    values.has(joinId) || !US_TERRITORIES.has(joinId.slice(0, 2));
  return { ...features, features: features.features.filter(isDrawn) };
}

/** A tooltip line: a field's name and its value as text. */
export interface MapTooltipField {
  readonly label: string;
  readonly value: string;
}

/** The rows of a model joined to the regions. */
export interface ChoroplethJoin {
  /** The value of each region that has one. */
  readonly values: ReadonlyMap<string, number>;
  /** The tooltip fields of each region, in `tooltipFields` order. */
  readonly extras: ReadonlyMap<string, readonly MapTooltipField[]>;
  /** The number of rows naming each region. */
  readonly rows: ReadonlyMap<string, number>;
  /** Rows naming a region. */
  readonly matched: number;
  /** Rows naming no region. */
  readonly unmatched: number;
  /** The first 12 location keys without a region. */
  readonly unmatchedKeys: readonly string[];
}

const fieldText = (v: string | number) => (typeof v === "number" ? String(formatNumber(v)) : v);

/** The combination of a region's finite values by `aggregate`. */
function combine(values: readonly number[], aggregate: Exclude<MapAggregate, "none">): number {
  if (aggregate === "sum") return values.reduce((a, b) => a + b, 0);
  if (aggregate === "mean") return values.reduce((a, b) => a + b, 0) / values.length;
  const sorted = [...values].sort((a, b) => a - b);
  const mid = Math.floor(sorted.length / 2);
  return sorted.length % 2 === 1
    ? (sorted[mid] as number)
    : ((sorted[mid - 1] as number) + (sorted[mid] as number)) / 2;
}

/**
 * The rows of a model joined to the regions by {@link normalizeLocation}.
 * Rows naming no region count as unmatched. A region's value combines the
 * finite values of its rows by `aggregate` (default `"none"`); a region with
 * no finite value has none. With `"none"`, two rows naming one region stop
 * with an error naming both rows and the `aggregate` member. A region keeps
 * each tooltip field on which its rows agree, numbers in
 * {@link formatNumber}, and a region of several rows adds a "Rows" field
 * with their number.
 */
export function joinChoropleth(
  model: MapModel,
  ids: ReadonlySet<string>,
  aggregate: MapAggregate = "none",
): ChoroplethJoin {
  const resolution = model.resolution ?? "country";
  const fields = model.tooltipFields ?? [];
  const members = new Map<string, number[]>();
  const unmatchedKeys: string[] = [];
  let unmatched = 0;
  model.rows.forEach((row, i) => {
    const id = normalizeLocation(row.location, resolution);
    if (!id || !ids.has(id)) {
      unmatched++;
      if (unmatchedKeys.length < 12) unmatchedKeys.push(row.location);
      return;
    }
    const rows = members.get(id);
    if (!rows) {
      members.set(id, [i]);
      return;
    }
    if (aggregate === "none") {
      const first = rows[0] as number;
      throw new Error(
        `A region takes one value; rows ${first + 1} and ${i + 1} both name region '${id}' ('${model.rows[first]?.location}', '${row.location}'). Set \`aggregate\` to sum, mean, or median to combine them.`,
      );
    }
    rows.push(i);
  });
  const values = new Map<string, number>();
  const extras = new Map<string, MapTooltipField[]>();
  const counts = new Map<string, number>();
  let matched = 0;
  for (const [id, indices] of members) {
    const rows = indices.map((i) => model.rows[i] as MapRow);
    matched += rows.length;
    counts.set(id, rows.length);
    const finite = rows
      .map((r) => r.value)
      .filter((v): v is number => typeof v === "number" && Number.isFinite(v));
    if (finite.length > 0) {
      values.set(id, aggregate === "none" ? (finite[0] as number) : combine(finite, aggregate));
    }
    const lines: MapTooltipField[] = [];
    for (const f of fields) {
      const shown = new Set(rows.map((r) => r.extras?.[f] ?? null));
      const [v] = shown;
      if (shown.size === 1 && v !== null && v !== undefined) {
        lines.push({ label: f, value: fieldText(v) });
      }
    }
    if (rows.length > 1) lines.push({ label: "Rows", value: String(rows.length) });
    if (lines.length > 0) extras.set(id, lines);
  }
  return { values, extras, rows: counts, matched, unmatched, unmatchedKeys };
}

/** A color interpolator over [0, 1]. */
export type ColorInterpolator = (t: number) => string;

/** The `d3-scale-chromatic` interpolators of the color schemes, as the host loads them. */
export interface ChoroplethInterpolators {
  readonly interpolateBlues: ColorInterpolator;
  readonly interpolateViridis: ColorInterpolator;
  readonly interpolateYlOrRd: ColorInterpolator;
  readonly interpolateGreens: ColorInterpolator;
  readonly interpolateMagma: ColorInterpolator;
  readonly interpolateRdBu: ColorInterpolator;
  readonly interpolateRdYlGn: ColorInterpolator;
  readonly interpolateSpectral: ColorInterpolator;
  readonly interpolateBrBG: ColorInterpolator;
}

const INTERPOLATOR: Readonly<Record<ChoroplethColormap, keyof ChoroplethInterpolators>> = {
  blues: "interpolateBlues",
  viridis: "interpolateViridis",
  ylorrd: "interpolateYlOrRd",
  greens: "interpolateGreens",
  magma: "interpolateMagma",
  rdbu: "interpolateRdBu",
  rdylgn: "interpolateRdYlGn",
  spectral: "interpolateSpectral",
  brbg: "interpolateBrBG",
};

const DIVERGING = new Set<ChoroplethColormap>(["rdbu", "rdylgn", "spectral", "brbg"]);

/** Theme values the scale needs. */
export interface ChoroplethAppearance {
  /** Default `"light"`. */
  readonly scheme?: "light" | "dark";
}

/** Fill of a region without a value, and outline colors, by scheme. */
export const CHOROPLETH_COLORS = Object.freeze({
  missing: Object.freeze({ light: "#e4e4e7", dark: "#3f3f46" }),
  outline: Object.freeze({ light: "#cbd5e1", dark: "#3f3f46" }),
});

/** A choropleth's classes: interior breaks, a color per class, and their legend. */
export interface ChoroplethScale {
  /** Interior breaks, ascending, strictly between `min` and `max`. */
  readonly thresholds: readonly number[];
  /** One color per class, `thresholds.length + 1` of them. */
  readonly colors: readonly string[];
  readonly missingColor: string;
  readonly min: number;
  readonly max: number;
  /** One entry per class, labeled with its bounds. */
  readonly legend: readonly { readonly color: string; readonly label: string }[];
}

/** `n` colors sampled evenly from a scheme; a sequential scheme skips its lightest and darkest ends. */
function rampColors(interp: ColorInterpolator, n: number, dark: boolean, diverging: boolean) {
  // A sequential scheme skips its near-white end, and in the dark scheme more
  // of it, so the lowest class stays visible on the background.
  const t0 = diverging ? 0 : dark ? 0.3 : 0.12;
  const t1 = diverging ? 1 : dark ? 1 : 0.95;
  return Array.from({ length: n }, (_, i) => interp(t0 + ((t1 - t0) * i) / Math.max(1, n - 1)));
}

/** Breaks at the i/classes quantiles, by linear interpolation between order statistics. */
function quantileBreaks(sorted: readonly number[], classes: number): number[] {
  const breaks: number[] = [];
  for (let i = 1; i < classes; i++) {
    const q = (sorted.length - 1) * (i / classes);
    const lo = sorted[Math.floor(q)] as number;
    const hi = sorted[Math.ceil(q)] as number;
    breaks.push(lo + (hi - lo) * (q - Math.floor(q)));
  }
  return breaks;
}

function equalBreaks(min: number, max: number, classes: number): number[] {
  const step = (max - min) / classes;
  return Array.from({ length: classes - 1 }, (_, i) => min + step * (i + 1));
}

/** The largest number of values the Jenks dynamic program runs on; larger inputs are sampled evenly. */
const JENKS_CAP = 1500;

/**
 * Jenks natural breaks by the Fisher–Jenks dynamic program over sorted
 * values, each break the lowest value of a class; at most
 * {@link JENKS_CAP} values, sampled evenly from larger inputs, and quantile
 * breaks for no more values than classes. Tied values can leave classes
 * empty, which gives fewer breaks.
 */
function jenksBreaks(values: readonly number[], classes: number): number[] {
  let data = values;
  if (data.length > JENKS_CAP) {
    const step = data.length / JENKS_CAP;
    data = Array.from({ length: JENKS_CAP }, (_, i) => values[Math.floor(i * step)] as number);
  }
  const n = data.length;
  if (n <= classes) return quantileBreaks(values, classes);
  const lower: number[][] = Array.from({ length: n + 1 }, () => new Array(classes + 1).fill(0));
  const cost: number[][] = Array.from({ length: n + 1 }, () => new Array(classes + 1).fill(0));
  for (let j = 1; j <= classes; j++) {
    (lower[1] as number[])[j] = 1;
    for (let i = 2; i <= n; i++) (cost[i] as number[])[j] = Number.POSITIVE_INFINITY;
  }
  for (let l = 2; l <= n; l++) {
    const lowerL = lower[l] as number[];
    const costL = cost[l] as number[];
    let s1 = 0;
    let s2 = 0;
    for (let m = 1; m <= l; m++) {
      const i3 = l - m + 1;
      const val = data[i3 - 1] as number;
      s1 += val;
      s2 += val * val;
      const variance = s2 - (s1 * s1) / m;
      const i4 = i3 - 1;
      if (i4 === 0) continue;
      const costI4 = cost[i4] as number[];
      for (let j = 2; j <= classes; j++) {
        const candidate = variance + (costI4[j - 1] as number);
        if ((costL[j] as number) >= candidate) {
          lowerL[j] = i3;
          costL[j] = candidate;
        }
      }
    }
    lowerL[1] = 1;
    costL[1] = s2 - (s1 * s1) / l;
  }
  const breaks: number[] = [];
  let k = n;
  // With fewer distinct values than classes, the walk reaches the first value
  // before the last class; the remaining classes are empty.
  for (let j = classes; j >= 2 && k >= 1; j--) {
    const start = ((lower[k] as number[])[j] as number) - 1;
    breaks.push(data[start] as number);
    k = start;
  }
  return breaks.reverse();
}

// Thousands are separated as on the axes of the other charts ("18,076").
const boundText = (v: number) =>
  String(formatNumber(v)).replace(/^-?\d+$/, (n) => Number(n).toLocaleString("en-US"));

/**
 * The classes of a choropleth over the values of its joined regions:
 * `num_classes` (default 5, rounded, within [2, 12]) classes by
 * `classification`, repeated breaks and breaks outside (min, max] dropped,
 * so ties can leave fewer classes. A break of quantiles or Jenks that would
 * close a class without a region is dropped as well; equal intervals keep
 * theirs, whose widths state the scale. A class holds its lower break, so a break
 * at the maximum is the class of the values equal to it, such as one outlying
 * region; colors sampled from `colormap` (default `"blues"`) over the classes
 * that remain, so the highest class takes the end of the scheme: a sequential
 * scheme over [0.12, 0.95], or [0.3, 1] in the dark scheme, a diverging one over
 * [0, 1]; the missing color of the scheme; and
 * one legend entry per class labeled "low – high", bounds in
 * {@link formatNumber}. No finite value gives no breaks and no legend.
 */
export function buildChoroplethScale(
  values: Iterable<number | null | undefined>,
  config: ChoroplethChartConfig,
  appearance: ChoroplethAppearance,
  interpolators: ChoroplethInterpolators,
): ChoroplethScale {
  const dark = appearance.scheme === "dark";
  const missingColor = CHOROPLETH_COLORS.missing[dark ? "dark" : "light"];
  const colormap = config.colormap ?? "blues";
  const interp = interpolators[INTERPOLATOR[colormap] ?? "interpolateBlues"];
  const classes = Math.max(2, Math.min(12, Math.round(config.num_classes ?? 5)));
  const colorsOf = (n: number) => rampColors(interp, n, dark, DIVERGING.has(colormap));
  const sorted = [...values]
    .filter((v): v is number => typeof v === "number" && Number.isFinite(v))
    .sort((a, b) => a - b);
  if (sorted.length === 0) {
    return { thresholds: [], colors: colorsOf(1), missingColor, min: 0, max: 0, legend: [] };
  }
  const min = sorted[0] as number;
  const max = sorted[sorted.length - 1] as number;
  const method = config.classification ?? "quantile";
  const raw =
    min === max
      ? []
      : method === "equal"
        ? equalBreaks(min, max, classes)
        : method === "jenks"
          ? jenksBreaks(sorted, classes)
          : quantileBreaks(sorted, classes);
  const thresholds: number[] = [];
  for (const t of raw) {
    const low = thresholds.at(-1) ?? min;
    const holds = method === "equal" || sorted.some((v) => v >= low && v < t);
    if (t > low && t <= max && holds) thresholds.push(t);
  }
  const bounds = [min, ...thresholds, max];
  const used = colorsOf(thresholds.length + 1);
  return {
    thresholds,
    colors: used,
    missingColor,
    min,
    max,
    legend: used.map((color, i) => {
      const [low, high] = [boundText(bounds[i] as number), boundText(bounds[i + 1] as number)];
      return { color, label: bounds[i] === bounds[i + 1] ? low : `${low} – ${high}` };
    }),
  };
}

/** The fill of a value: its class's color, the missing color for a missing or non-finite value. */
export function choroplethColor(scale: ChoroplethScale, value: number | null | undefined): string {
  if (typeof value !== "number" || !Number.isFinite(value)) return scale.missingColor;
  let i = 0;
  while (i < scale.thresholds.length && value >= (scale.thresholds[i] as number)) i++;
  return scale.colors[Math.min(i, scale.colors.length - 1)] ?? scale.missingColor;
}

/**
 * The MapLibre `fill-color` expression of a scale over the feature state `v`:
 * a step over the breaks, or the one color without breaks, and the missing
 * color where a region has no value.
 */
export function choroplethFillExpression(scale: ChoroplethScale): unknown[] {
  const matched =
    scale.thresholds.length === 0
      ? (scale.colors[0] ?? scale.missingColor)
      : [
          "step",
          ["to-number", ["feature-state", "v"]],
          scale.colors[0],
          ...scale.thresholds.flatMap((t, i) => [t, scale.colors[i + 1]]),
        ];
  return ["case", ["!=", ["feature-state", "v"], null], matched, scale.missingColor];
}
