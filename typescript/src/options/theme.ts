// Written by r/data-raw/generate_options.R from the config classes: run `just ts-options`.
import type { OptionFragment, ThemeToken } from "./types.ts";

/** What each token of a theme takes. */
export const THEME_TOKENS: Readonly<Record<ThemeToken, OptionFragment>> = {
  font_family: {
    type: ["string", "null"],
    minLength: 1,
    description: "Font family name or CSS font stack. Unset uses the system's interface font.",
  },
  base_font_size: {
    type: "number",
    exclusiveMinimum: 0,
    description: "Size in pixels of all text.",
  },
  title_font_size: {
    type: ["number", "null"],
    exclusiveMinimum: 0,
    description: "Title size in pixels. Unset is 1.2 times the size of all text.",
  },
  subtitle_font_size: {
    type: ["number", "null"],
    exclusiveMinimum: 0,
    description: "Subtitle size in pixels. Unset is the size of all text.",
  },
  axis_label_font_size: {
    type: ["number", "null"],
    exclusiveMinimum: 0,
    description: "Axis label size in pixels. Unset is the size of all text.",
  },
  legend_font_size: {
    type: ["number", "null"],
    exclusiveMinimum: 0,
    description: "Legend text size in pixels. Unset is the size of all text.",
  },
  tooltip_font_size: {
    type: ["number", "null"],
    exclusiveMinimum: 0,
    description: "Tooltip text size in pixels. Unset is the size of all text.",
  },
  colorbar_font_size: {
    type: ["number", "null"],
    exclusiveMinimum: 0,
    description: "Color scale label size in pixels. Unset is the size of all text.",
  },
  font_weight: {
    type: ["number", "null"],
    minimum: 1,
    maximum: 1000,
    description: "Weight of all text. Unset is 400, normal.",
  },
  title_font_weight: {
    type: ["number", "null"],
    minimum: 1,
    maximum: 1000,
    description: "Weight of titles. Unset is 700, bold.",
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
  title_coordinates: {
    type: ["array", "null"],
    items: { type: "number", minimum: 0, maximum: 1 },
    minItems: 2,
    maxItems: 2,
    description:
      "Place of the title on the whole chart, from the left and from the bottom: [0, 0] is the bottom left corner and [1, 1] the top right. The plot takes its room. Unset places the title by its position.",
  },
  legend_coordinates: {
    type: ["array", "null"],
    items: { type: "number", minimum: 0, maximum: 1 },
    minItems: 2,
    maxItems: 2,
    description:
      "Place of the legend on the whole chart, from the left and from the bottom: [0, 0] is the bottom left corner and [1, 1] the top right. The plot keeps no room for it. On a chart with a legend and keys of size or color, the legend moves and the keys stay at the right of the plot. Unset places the legend by its position.",
  },
  palette: {
    type: "array",
    items: { type: "string", minLength: 1 },
    minItems: 1,
    description: "Categorical palette.",
  },
  bg_color: { type: "string", minLength: 1, description: "Chart background color." },
  fg_color: { type: "string", minLength: 1, description: "Text color." },
  title_color: {
    type: ["string", "null"],
    minLength: 1,
    description: "Title color. Unset is the text color.",
  },
  subtitle_color: {
    type: ["string", "null"],
    minLength: 1,
    description: "Subtitle color. Unset is the text color.",
  },
  legend_color: {
    type: ["string", "null"],
    minLength: 1,
    description: "Legend text color. Unset is the text color.",
  },
  axis_color: {
    type: ["string", "null"],
    minLength: 1,
    description: "Axis line color. Unset uses the chart library's default.",
  },
  grid_color: {
    type: ["string", "null"],
    minLength: 1,
    description: "Gridline color. Unset uses the chart library's default.",
  },
  grid_opacity: {
    type: ["number", "null"],
    minimum: 0,
    maximum: 1,
    description: "Opacity of gridlines. Unset uses the chart library's default.",
  },
  grid_style: {
    type: ["string", "null"],
    enum: ["solid", "dashed", "dotted", null],
    minLength: 1,
    description: "Dash style of gridlines. Unset uses the chart library's default.",
  },
  tooltip_bg: {
    type: ["string", "null"],
    minLength: 1,
    description: "Tooltip background. Unset uses the chart library's default.",
  },
  tooltip_border_color: {
    type: ["string", "null"],
    minLength: 1,
    description: "Tooltip border color. Unset uses the chart library's default.",
  },
  tooltip_color: {
    type: ["string", "null"],
    minLength: 1,
    description: "Tooltip text color. Unset is the text color.",
  },
  negative_color: { type: "string", minLength: 1, description: "Color of negative values." },
  neutral_color: { type: "string", minLength: 1, description: "Color of values of neither sign." },
  positive_color: { type: "string", minLength: 1, description: "Color of positive values." },
  axis_label_gap: {
    type: ["number", "null"],
    minimum: 0,
    description:
      "Distance from the plot to the tick labels, in em of their size. Unset is 8 pixels.",
  },
  axis_name_gap: {
    type: ["number", "null"],
    minimum: 0,
    description:
      "Margin around an axis name, in em of the size of all text. Unset uses the chart library's default.",
  },
  axis_name_location: {
    type: ["string", "null"],
    enum: ["start", "middle", "end", null],
    minLength: 1,
    description: "Where every axis name sits along its axis. Unset leaves it to each chart.",
  },
  show_axis_lines: {
    type: ["boolean", "null"],
    description: "Whether axis lines show. Unset follows the type of each axis.",
  },
  legend_item_gap: {
    type: ["number", "null"],
    minimum: 0,
    description: "Gap between legend items, in em of the legend font size. Unset is 10 pixels.",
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
