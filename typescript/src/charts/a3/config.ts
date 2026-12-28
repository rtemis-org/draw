import type { A3Data } from "@rtemis/a3";
import { A3_DEFAULTS } from "../../options/defaults.ts";
import { type A3ThemeTokens, a3ThemeTokens } from "../../theme/tokens.ts";
import { createA3EChartsOption } from "./echarts.ts";
import { createA3LayoutModel, resolveA3VisualizationHeight } from "./layout.ts";
import type { A3EChartsOption, A3PtmPlacement, A3VisualizationOptions } from "./types.ts";

/**
 * An instance of the `chart/a3/v1` schema, written by rtemis.draw's `A3Config`
 * class. Every member is optional; an absent member takes the default below.
 * `annotation_gap` and `position_label_gap` are members the R class gains
 * with this package.
 */
export interface A3ChartConfig {
  readonly type?: "a3";
  /** Residues per row. Default 21. */
  readonly n_per_row?: number;
  /** Label every nth position; `null` draws no position labels. Default 10. */
  readonly position_every?: number | null;
  /** How modifications are placed relative to the backbone. Default `"radial"`. */
  readonly ptm_placement?: A3PtmPlacement;
  /** Shift+wheel zoom and drag panning along the sequence. Default `true`. */
  readonly zoom?: boolean;
  /** Gap between residues. Default 0.3. */
  readonly residue_spacing?: number;
  /** Residue marker size in pixels. Default 28. */
  readonly marker_size?: number;
  /** Residue label font size in pixels. Default 18. */
  readonly font_size?: number;
  /** Backbone line width in pixels. Default 2. */
  readonly line_width?: number;
  /** Draw residue markers. Default `true`. */
  readonly show_markers?: boolean;
  /** Draw residue labels. Default `true`. */
  readonly show_labels?: boolean;
  /** Gap in pixels between residue anchors and processing overlays. Default 16. */
  readonly annotation_gap?: number;
  /** Gap in pixels between residue anchors and position labels. Default 16. */
  readonly position_label_gap?: number;
  /** Region band opacity in [0, 1]. Default 0.3. */
  readonly region_opacity?: number;
  /** Residue marker fill; `null` selects the theme's A3 color. */
  readonly residue_fill?: string | null;
  /** Residue marker outline; `null` selects the theme's A3 color. */
  readonly residue_stroke?: string | null;
  /** Residue label color; `null` selects the theme's A3 color. */
  readonly label_color?: string | null;
  /** Position label color; `null` selects the theme's A3 color. */
  readonly pos_label_color?: string | null;
  /** Variant label color; `null` selects the theme's A3 color. */
  readonly variant_color?: string | null;
  /** Disease-associated variant label color; `null` selects the theme's A3 color. */
  readonly disease_variant_color?: string | null;
  /** Chart title. */
  readonly title?: string | null;
}

/** Every member of {@link A3ChartConfig}, checked against `chart/a3/v1`. */
export const A3_CHART_CONFIG_MEMBERS = Object.freeze([
  "type",
  "n_per_row",
  "position_every",
  "ptm_placement",
  "zoom",
  "residue_spacing",
  "marker_size",
  "font_size",
  "line_width",
  "show_markers",
  "show_labels",
  "annotation_gap",
  "position_label_gap",
  "region_opacity",
  "residue_fill",
  "residue_stroke",
  "label_color",
  "pos_label_color",
  "variant_color",
  "disease_variant_color",
  "title",
] as const satisfies readonly (keyof A3ChartConfig)[]);

// Fails to compile when A3ChartConfig gains a member the list omits.
type MissingMember = Exclude<keyof A3ChartConfig, (typeof A3_CHART_CONFIG_MEMBERS)[number]>;
const _everyMember: MissingMember extends never ? true : never = true;
void _everyMember;

/**
 * The host's input to the A3 builder: the theme's scheme and A3 colors, and
 * the legend and title placement. Fonts, the legend's and title's text, and
 * the background come from the registered theme.
 */
export interface A3Appearance {
  /** Select the dark theme. Default `false`. */
  readonly dark?: boolean;
  /** The theme's A3 colors (`a3` of the theme document); unset members are the scheme's. */
  readonly a3?: Partial<A3ThemeTokens> | null;
  /** Vertical inset of the title in pixels. */
  readonly titleTop?: number;
  /** Gap in pixels between the plot and the legend rail. Default 90. */
  readonly legendGap?: number;
  /** Animate the first render and updates. Default `true`. */
  readonly animation?: boolean;
}

/**
 * Build the ECharts option of an A3 diagram from an A3 document and its
 * `chart/a3/v1` config.
 */
export function buildA3Option(
  document: A3Data,
  config: A3ChartConfig = {},
  appearance: A3Appearance = {},
): A3EChartsOption {
  const option = createA3EChartsOption(document, visualizationOptions(config, appearance));
  return (config.zoom ?? A3_DEFAULTS.zoom)
    ? Object.freeze({ ...option, dataZoom: A3_ZOOM })
    : option;
}

/** The sizes a renderer needs to fit an A3 option to its surface. */
export interface A3SurfaceHints {
  /** Chart height in pixels that keeps the row spacing of the layout. */
  readonly height: number;
  /** Height in pixels of the plot body, from the first row to the last. */
  readonly bodyHeight: number;
  /** Residue marker size in pixels. */
  readonly markerSize: number;
  /** Residue label font size in pixels. */
  readonly fontSize: number;
  /** Gap between residues. */
  readonly residueSpacing: number;
  /** Gap in pixels between the plot and the legend rail. */
  readonly legendGap: number;
}

/**
 * The height and glyph sizes of an A3 diagram, for a renderer that sizes its
 * surface before drawing (rtemislive's chart container, rtemis.draw's widget
 * and SVG export).
 */
export function a3SurfaceHints(
  document: A3Data,
  config: A3ChartConfig = {},
  appearance: A3Appearance = {},
): A3SurfaceHints {
  const options = visualizationOptions(config, appearance);
  const model = createA3LayoutModel(document, options);
  const markerSize = options.markerSize ?? A3_DEFAULTS.marker_size;
  return Object.freeze({
    height: resolveA3VisualizationHeight(document, options),
    bodyHeight: markerSize * (2 * (model.bounds.maxY - model.bounds.minY) + 1),
    markerSize,
    fontSize: options.fontSize ?? A3_DEFAULTS.font_size,
    residueSpacing: options.residueSpacing ?? A3_DEFAULTS.residue_spacing,
    legendGap: options.legendGap ?? 90,
  });
}

function visualizationOptions(
  config: A3ChartConfig,
  appearance: A3Appearance,
): A3VisualizationOptions {
  const a3 = a3ThemeTokens(appearance.dark ? "dark" : "light", appearance.a3);
  // A config's color member replaces the theme's.
  const theme: A3ThemeTokens = Object.freeze({
    ...a3,
    ...present({
      residue_fill_color: config.residue_fill,
      residue_stroke_color: config.residue_stroke,
      label_color: config.label_color,
      position_label_color: config.pos_label_color,
      variant_color: config.variant_color,
      disease_variant_color: config.disease_variant_color,
    }),
  });
  return {
    nPerRow: config.n_per_row ?? A3_DEFAULTS.n_per_row,
    residueSpacing: config.residue_spacing ?? A3_DEFAULTS.residue_spacing,
    showMarkers: config.show_markers ?? A3_DEFAULTS.show_markers,
    showLabels: config.show_labels ?? A3_DEFAULTS.show_labels,
    positionEvery:
      config.position_every === undefined ? A3_DEFAULTS.position_every : config.position_every,
    markerSize: config.marker_size ?? A3_DEFAULTS.marker_size,
    fontSize: config.font_size ?? A3_DEFAULTS.font_size,
    lineWidth: config.line_width ?? A3_DEFAULTS.line_width,
    annotationGap: config.annotation_gap ?? A3_DEFAULTS.annotation_gap,
    positionLabelGap: config.position_label_gap ?? A3_DEFAULTS.position_label_gap,
    markerColor: theme.residue_fill_color,
    regionOpacity: config.region_opacity ?? A3_DEFAULTS.region_opacity,
    ptmPlacement: config.ptm_placement ?? A3_DEFAULTS.ptm_placement,
    legendGap: appearance.legendGap ?? 90,
    enableAnimation: appearance.animation ?? true,
    theme,
    ...(config.title ? { title: config.title } : {}),
    ...(appearance.titleTop === undefined ? {} : { titleTop: appearance.titleTop }),
  };
}

// Shift+wheel zooms the sequence axis and drag pans it, so the plain wheel
// scrolls the host page.
const A3_ZOOM: readonly Record<string, unknown>[] = Object.freeze([
  {
    type: "inside",
    xAxisIndex: 0,
    zoomOnMouseWheel: "shift",
    moveOnMouseMove: true,
    moveOnMouseWheel: true,
    preventDefaultMouseMove: false,
  },
  {
    type: "inside",
    yAxisIndex: 0,
    zoomOnMouseWheel: false,
    moveOnMouseWheel: false,
    moveOnMouseMove: false,
  },
]);

function present(entries: Record<string, string | null | undefined>): Record<string, string> {
  return Object.fromEntries(
    Object.entries(entries).filter((e): e is [string, string] => Boolean(e[1])),
  );
}
