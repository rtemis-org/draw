// Written by r/data-raw/generate_options.R from the config classes: run `just ts-options`.
import type { OptionFragment, ThemeToken } from "./types.ts";

/** What each token of a theme takes. */
export const THEME_TOKENS: Readonly<Record<ThemeToken, OptionFragment>> = {
  font_family: {
    type: ["string", "null"],
    minLength: 1,
    description: "Font family name or CSS font stack.",
  },
  base_font_size: {
    type: "number",
    exclusiveMinimum: 0,
    description: "Size in pixels of all text.",
  },
  title_font_size: {
    type: ["number", "null"],
    exclusiveMinimum: 0,
    description: "Title size in pixels.",
  },
  subtitle_font_size: {
    type: ["number", "null"],
    exclusiveMinimum: 0,
    description: "Subtitle size in pixels.",
  },
  axis_label_font_size: {
    type: ["number", "null"],
    exclusiveMinimum: 0,
    description: "Axis label size in pixels.",
  },
  legend_font_size: {
    type: ["number", "null"],
    exclusiveMinimum: 0,
    description: "Legend text size in pixels.",
  },
  tooltip_font_size: {
    type: ["number", "null"],
    exclusiveMinimum: 0,
    description: "Tooltip text size in pixels.",
  },
  color_scale_font_size: {
    type: ["number", "null"],
    exclusiveMinimum: 0,
    description: "Color scale label size in pixels.",
  },
  font_weight: {
    type: ["number", "null"],
    minimum: 1,
    maximum: 1000,
    description: "Weight of all text.",
  },
  title_font_weight: {
    type: ["number", "null"],
    minimum: 1,
    maximum: 1000,
    description: "Weight of titles.",
  },
  title_position: {
    type: "string",
    enum: ["left", "center", "right"],
    minLength: 1,
    description: "Where the title of a chart stands, at its top.",
  },
  title_align_to: {
    type: "string",
    enum: ["plot_area", "chart"],
    minLength: 1,
    description:
      "What the title aligns with: the area that the axes bound, or everything that the chart draws.",
  },
  palette: {
    type: "array",
    items: { type: "string", minLength: 1 },
    minItems: 1,
    description: "Categorical palette.",
  },
  bg_color: { type: "string", minLength: 1, description: "Chart background color." },
  fg_color: { type: "string", minLength: 1, description: "Text color." },
  title_color: { type: ["string", "null"], minLength: 1, description: "Title color." },
  subtitle_color: { type: ["string", "null"], minLength: 1, description: "Subtitle color." },
  legend_color: { type: ["string", "null"], minLength: 1, description: "Legend text color." },
  axis_color: { type: ["string", "null"], minLength: 1, description: "Axis line color." },
  grid_color: { type: ["string", "null"], minLength: 1, description: "Gridline color." },
  grid_opacity: {
    type: ["number", "null"],
    minimum: 0,
    maximum: 1,
    description: "Opacity of gridlines.",
  },
  grid_style: {
    type: ["string", "null"],
    enum: ["solid", "dashed", "dotted", null],
    minLength: 1,
    description: "Dash style of gridlines.",
  },
  tooltip_bg: { type: ["string", "null"], minLength: 1, description: "Tooltip background." },
  tooltip_border_color: {
    type: ["string", "null"],
    minLength: 1,
    description: "Tooltip border color.",
  },
  tooltip_color: { type: ["string", "null"], minLength: 1, description: "Tooltip text color." },
  negative_color: { type: "string", minLength: 1, description: "Color of negative values." },
  neutral_color: { type: "string", minLength: 1, description: "Color of values of neither sign." },
  positive_color: { type: "string", minLength: 1, description: "Color of positive values." },
  axis_label_gap: {
    type: ["number", "null"],
    minimum: 0,
    description: "Distance from the plot to the tick labels, in em.",
  },
  axis_name_gap: {
    type: ["number", "null"],
    minimum: 0,
    description: "Margin around an axis name, in em.",
  },
  axis_name_location: {
    type: ["string", "null"],
    enum: ["start", "middle", "end", null],
    minLength: 1,
    description: "Where every axis name sits along its axis.",
  },
  axis_line_show: { type: ["boolean", "null"], description: "Whether axis lines show." },
  legend_item_gap: {
    type: ["number", "null"],
    minimum: 0,
    description: "Gap between legend items, in em of the legend font size.",
  },
  a3: {
    type: "object",
    description:
      "The annotation colors of A3 diagrams; an unset member is that of the theme's scheme.",
    properties: {
      region_palette: {
        type: ["array", "null"],
        items: { type: "string", minLength: 1 },
        minItems: 1,
        description: "Colors recycled for regions.",
      },
      site_palette: {
        type: ["array", "null"],
        items: { type: "string", minLength: 1 },
        minItems: 1,
        description: "Colors recycled for sites.",
      },
      ptm_palette: {
        type: ["array", "null"],
        items: { type: "string", minLength: 1 },
        minItems: 1,
        description: "Colors recycled for post-translational modifications.",
      },
      processing_palette: {
        type: ["array", "null"],
        items: { type: "string", minLength: 1 },
        minItems: 1,
        description: "Colors recycled for processing annotations.",
      },
      residue_fill_color: {
        type: ["string", "null"],
        minLength: 1,
        description: "Residue marker fill.",
      },
      residue_stroke_color: {
        type: ["string", "null"],
        minLength: 1,
        description: "Residue marker outline and backbone line.",
      },
      label_color: { type: ["string", "null"], minLength: 1, description: "Residue label color." },
      position_label_color: {
        type: ["string", "null"],
        minLength: 1,
        description: "Position label color.",
      },
      variant_color: {
        type: ["string", "null"],
        minLength: 1,
        description: "Variant label color.",
      },
      disease_variant_color: {
        type: ["string", "null"],
        minLength: 1,
        description: "Disease-associated variant label color.",
      },
    },
    additionalProperties: false,
  },
  echarts: {
    type: ["object", "null"],
    propertyNames: { minLength: 1 },
    additionalProperties: {},
    minProperties: 1,
    description: "ECharts theme-object patch merged over the projection.",
  },
};
