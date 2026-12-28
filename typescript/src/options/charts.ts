// Written by r/data-raw/generate_options.R from the config classes: run `just ts-options`.
import {
  A3_DEFAULTS,
  BAR_DEFAULTS,
  BOXPLOT_DEFAULTS,
  CALIBRATION_DEFAULTS,
  CHOROPLETH_DEFAULTS,
  CONFUSION_DEFAULTS,
  DENSITY_DEFAULTS,
  FUNNEL_DEFAULTS,
  GANTT_DEFAULTS,
  HEATMAP_DEFAULTS,
  HISTOGRAM_DEFAULTS,
  LINE_DEFAULTS,
  NETWORK_DEFAULTS,
  PAIRS_DEFAULTS,
  PIE_DEFAULTS,
  PR_DEFAULTS,
  RADAR_DEFAULTS,
  ROC_DEFAULTS,
  SANKEY_DEFAULTS,
  SCATTER_DEFAULTS,
  SCATTER3D_DEFAULTS,
  SIGNIFICANCE_DEFAULTS,
  SPECTROGRAM_DEFAULTS,
  SUNBURST_DEFAULTS,
  SURVIVAL_DEFAULTS,
  TIMESERIES_DEFAULTS,
  TREEMAP_DEFAULTS,
} from "./defaults.ts";
import type { ChartOptions } from "./types.ts";

/** The options of every chart, by its `type` and by the name of the member. */
export const CHART_OPTIONS: ChartOptions = {
  a3: {
    title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Chart title. Unset draws none.",
      default: A3_DEFAULTS.title,
    },
    n_per_row: {
      type: "integer",
      minimum: 2,
      description: "Residues per row.",
      default: A3_DEFAULTS.n_per_row,
    },
    position_every: {
      type: ["integer", "null"],
      minimum: 1,
      description: "Label every nth position. Unset draws no position labels.",
      default: A3_DEFAULTS.position_every,
    },
    ptm_placement: {
      type: "string",
      enum: ["radial", "innerRadial", "outerRadial"],
      minLength: 1,
      description: "How modifications are placed relative to the backbone.",
      default: A3_DEFAULTS.ptm_placement,
    },
    zoom: {
      type: "boolean",
      description: "Enable Shift+wheel zoom, and wheel and drag panning, along the sequence.",
      default: A3_DEFAULTS.zoom,
    },
    residue_spacing: {
      type: "number",
      exclusiveMinimum: 0,
      description: "Gap between residues.",
      default: A3_DEFAULTS.residue_spacing,
    },
    marker_size: {
      type: "number",
      minimum: 0,
      description: "Residue marker size.",
      default: A3_DEFAULTS.marker_size,
    },
    font_size: {
      type: "number",
      minimum: 0,
      description: "Residue label font size.",
      default: A3_DEFAULTS.font_size,
    },
    line_width: {
      type: "number",
      minimum: 0,
      description: "Backbone line width.",
      default: A3_DEFAULTS.line_width,
    },
    annotation_gap: {
      type: "number",
      minimum: 0,
      description: "Gap in pixels between residue anchors and processing overlays.",
      default: A3_DEFAULTS.annotation_gap,
    },
    position_label_gap: {
      type: "number",
      minimum: 0,
      description: "Gap in pixels between residue anchors and position labels.",
      default: A3_DEFAULTS.position_label_gap,
    },
    show_markers: {
      type: "boolean",
      description: "Draw residue markers.",
      default: A3_DEFAULTS.show_markers,
    },
    show_labels: {
      type: "boolean",
      description: "Draw residue labels.",
      default: A3_DEFAULTS.show_labels,
    },
    region_opacity: {
      type: "number",
      minimum: 0,
      maximum: 1,
      description: "Region band opacity.",
      default: A3_DEFAULTS.region_opacity,
    },
    residue_fill: {
      type: ["string", "null"],
      minLength: 1,
      description: "Residue marker fill. Unset uses the theme's.",
      default: A3_DEFAULTS.residue_fill,
    },
    residue_stroke: {
      type: ["string", "null"],
      minLength: 1,
      description: "Residue marker outline. Unset uses the theme's.",
      default: A3_DEFAULTS.residue_stroke,
    },
    label_color: {
      type: ["string", "null"],
      minLength: 1,
      description: "Residue label color. Unset uses the theme's.",
      default: A3_DEFAULTS.label_color,
    },
    pos_label_color: {
      type: ["string", "null"],
      minLength: 1,
      description: "Position label color. Unset uses the theme's.",
      default: A3_DEFAULTS.pos_label_color,
    },
    variant_color: {
      type: ["string", "null"],
      minLength: 1,
      description: "Variant marker color. Unset uses the theme's.",
      default: A3_DEFAULTS.variant_color,
    },
    disease_variant_color: {
      type: ["string", "null"],
      minLength: 1,
      description: "Disease-variant marker color. Unset uses the theme's.",
      default: A3_DEFAULTS.disease_variant_color,
    },
  },
  bar: {
    title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Chart title. Unset draws none.",
      default: BAR_DEFAULTS.title,
    },
    legend_position: {
      type: "string",
      enum: [
        "top",
        "bottom",
        "left",
        "right",
        "top-left",
        "top-right",
        "bottom-left",
        "bottom-right",
      ],
      minLength: 1,
      description: "Legend anchor: an edge or corner of the plotting area.",
      default: BAR_DEFAULTS.legend_position,
    },
    legend_placement: {
      type: "string",
      enum: ["outside", "inside"],
      minLength: 1,
      description: "Place the legend outside or inside the plotting area.",
      default: BAR_DEFAULTS.legend_placement,
    },
    legend_orientation: {
      type: ["string", "null"],
      enum: ["horizontal", "vertical", null],
      minLength: 1,
      description:
        "Entries of the legend in rows (horizontal) or in a column (vertical), and the direction of a color scale's bar. Unset follows the position: vertical at the left or right, horizontal elsewhere. The keys of a scatter chart follow the position.",
      default: BAR_DEFAULTS.legend_orientation,
    },
    legend_title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Legend title. Unset draws no title.",
      default: BAR_DEFAULTS.legend_title,
    },
    show_x_grid: {
      type: ["boolean", "null"],
      description:
        "Draw the gridlines at the ticks of the x axis. Unset follows the type of the axis: drawn for numbers, and not for categories or times.",
      default: BAR_DEFAULTS.show_x_grid,
    },
    show_y_grid: {
      type: ["boolean", "null"],
      description:
        "Draw the gridlines at the ticks of the y axis. Unset follows the type of the axis: drawn for numbers, and not for categories or times.",
      default: BAR_DEFAULTS.show_y_grid,
    },
    caption: {
      type: ["string", "null"],
      minLength: 1,
      description:
        "Text drawn below the plot, at the left, wrapped to the chart's width. Unset draws no caption.",
      default: BAR_DEFAULTS.caption,
    },
    category_label_angle: {
      type: "number",
      enum: [45, 90],
      description:
        "Angle in degrees of the labels of a horizontal category axis where they do not all fit level.",
      default: BAR_DEFAULTS.category_label_angle,
    },
    x: {
      type: ["string", "null"],
      minLength: 1,
      description: "Column holding the categories.",
      default: BAR_DEFAULTS.x,
    },
    y: {
      type: ["array", "null"],
      items: { type: "string", minLength: 1 },
      minItems: 1,
      description: "Columns holding the values, one series each.",
      default: BAR_DEFAULTS.y,
    },
    group: {
      type: ["string", "null"],
      minLength: 1,
      description:
        "Column whose values split each value column into one series per group, over the distinct categories.",
      default: BAR_DEFAULTS.group,
    },
    aggregate: {
      type: "string",
      enum: ["none", "sum", "mean", "median"],
      minLength: 1,
      description:
        "How the y values of rows sharing a category and group combine into one bar: none draws one bar per row.",
      default: BAR_DEFAULTS.aggregate,
    },
    order: {
      type: "string",
      enum: ["input", "increasing", "decreasing"],
      minLength: 1,
      description: "Category ordering by total value across series.",
      default: BAR_DEFAULTS.order,
    },
    stack: {
      type: "boolean",
      description: "Stack the series instead of grouping them.",
      default: BAR_DEFAULTS.stack,
    },
    horizontal: {
      type: "boolean",
      description: "Draw the bars horizontally.",
      default: BAR_DEFAULTS.horizontal,
    },
    zoom: {
      type: "boolean",
      description: "Enable a slider, Shift+wheel zoom, and drag panning on the category axis.",
      default: BAR_DEFAULTS.zoom,
    },
    bar_width: {
      type: ["number", "null"],
      exclusiveMinimum: 0,
      description: "Bar thickness in pixels. Unset uses automatic category spacing.",
      default: BAR_DEFAULTS.bar_width,
    },
    palette: {
      type: ["array", "null"],
      items: { type: "string", minLength: 1 },
      minItems: 1,
      description: "Series colors, overriding the theme palette. Unset uses the theme's.",
      default: BAR_DEFAULTS.palette,
    },
    ylim: {
      type: ["array", "null"],
      items: { type: ["number", "null"] },
      minItems: 2,
      maxItems: 2,
      contains: { type: "number" },
      description:
        "Value axis limits, minimum and maximum. Unset fits the data. An end of null follows the data.",
      default: BAR_DEFAULTS.ylim,
    },
    xlab: {
      type: ["string", "null"],
      description:
        "X axis label. Unset names what the axis measures, and an empty string draws no label.",
      default: BAR_DEFAULTS.xlab,
    },
    ylab: {
      type: ["string", "null"],
      description:
        "Y axis label. Unset names what the axis measures, and an empty string draws no label.",
      default: BAR_DEFAULTS.ylab,
    },
    margin_top: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Top margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: BAR_DEFAULTS.margin_top,
    },
    margin_right: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Right margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: BAR_DEFAULTS.margin_right,
    },
    margin_bottom: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Bottom margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: BAR_DEFAULTS.margin_bottom,
    },
    margin_left: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Left margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: BAR_DEFAULTS.margin_left,
    },
  },
  boxplot: {
    title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Chart title. Unset draws none.",
      default: BOXPLOT_DEFAULTS.title,
    },
    legend_position: {
      type: "string",
      enum: [
        "top",
        "bottom",
        "left",
        "right",
        "top-left",
        "top-right",
        "bottom-left",
        "bottom-right",
      ],
      minLength: 1,
      description: "Legend anchor: an edge or corner of the plotting area.",
      default: BOXPLOT_DEFAULTS.legend_position,
    },
    legend_placement: {
      type: "string",
      enum: ["outside", "inside"],
      minLength: 1,
      description: "Place the legend outside or inside the plotting area.",
      default: BOXPLOT_DEFAULTS.legend_placement,
    },
    legend_orientation: {
      type: ["string", "null"],
      enum: ["horizontal", "vertical", null],
      minLength: 1,
      description:
        "Entries of the legend in rows (horizontal) or in a column (vertical), and the direction of a color scale's bar. Unset follows the position: vertical at the left or right, horizontal elsewhere. The keys of a scatter chart follow the position.",
      default: BOXPLOT_DEFAULTS.legend_orientation,
    },
    legend_title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Legend title. Unset draws no title.",
      default: BOXPLOT_DEFAULTS.legend_title,
    },
    show_x_grid: {
      type: ["boolean", "null"],
      description:
        "Draw the gridlines at the ticks of the x axis. Unset follows the type of the axis: drawn for numbers, and not for categories or times.",
      default: BOXPLOT_DEFAULTS.show_x_grid,
    },
    show_y_grid: {
      type: ["boolean", "null"],
      description:
        "Draw the gridlines at the ticks of the y axis. Unset follows the type of the axis: drawn for numbers, and not for categories or times.",
      default: BOXPLOT_DEFAULTS.show_y_grid,
    },
    caption: {
      type: ["string", "null"],
      minLength: 1,
      description:
        "Text drawn below the plot, at the left, wrapped to the chart's width. Unset draws no caption.",
      default: BOXPLOT_DEFAULTS.caption,
    },
    category_label_angle: {
      type: "number",
      enum: [45, 90],
      description:
        "Angle in degrees of the labels of a horizontal category axis where they do not all fit level.",
      default: BOXPLOT_DEFAULTS.category_label_angle,
    },
    x: {
      type: ["array", "null"],
      items: { type: "string", minLength: 1 },
      minItems: 1,
      description: "Columns to summarize, one box each.",
      default: BOXPLOT_DEFAULTS.x,
    },
    group: {
      type: ["string", "null"],
      minLength: 1,
      description: "Column that splits each box into one per level.",
      default: BOXPLOT_DEFAULTS.group,
    },
    observation: {
      type: ["string", "null"],
      minLength: 1,
      description: "Column identifying observations in point tooltips.",
      default: BOXPLOT_DEFAULTS.observation,
    },
    order: {
      type: "string",
      enum: ["input", "mean", "median"],
      minLength: 1,
      description: "Order categories by descending mean or median; empty categories last.",
      default: BOXPLOT_DEFAULTS.order,
    },
    transform: {
      type: "string",
      enum: ["none", "scale", "minmax"],
      minLength: 1,
      description: "Transform each input column before grouping; constant columns become zero.",
      default: BOXPLOT_DEFAULTS.transform,
    },
    geometry: {
      type: "string",
      enum: ["box", "violin", "both"],
      minLength: 1,
      description: "Distribution geometry.",
      default: BOXPLOT_DEFAULTS.geometry,
    },
    bandwidth: {
      type: ["number", "null"],
      exclusiveMinimum: 0,
      description: "Gaussian density bandwidth. Unset uses Silverman's rule of thumb.",
      default: BOXPLOT_DEFAULTS.bandwidth,
    },
    adjust: {
      type: "number",
      exclusiveMinimum: 0,
      description: "Multiplier for the density bandwidth.",
      default: BOXPLOT_DEFAULTS.adjust,
    },
    density_points: {
      type: "integer",
      minimum: 16,
      maximum: 4096,
      description: "Number of density evaluation points.",
      default: BOXPLOT_DEFAULTS.density_points,
    },
    paired: {
      type: "boolean",
      description: "Connect matching observation IDs in adjacent categories.",
      default: BOXPLOT_DEFAULTS.paired,
    },
    pair_alpha: {
      type: "number",
      minimum: 0,
      maximum: 1,
      description: "Paired line opacity.",
      default: BOXPLOT_DEFAULTS.pair_alpha,
    },
    pair_width: {
      type: "number",
      exclusiveMinimum: 0,
      description: "Paired line width in pixels.",
      default: BOXPLOT_DEFAULTS.pair_width,
    },
    comparisons: {
      type: ["string", "null"],
      minLength: 1,
      description: "Data entry containing comparison endpoint and label records.",
      default: BOXPLOT_DEFAULTS.comparisons,
    },
    quartiles: {
      type: "string",
      enum: ["linear", "hinges"],
      minLength: 1,
      description: "Linear type-7 quartiles or Tukey hinges.",
      default: BOXPLOT_DEFAULTS.quartiles,
    },
    whisker: {
      type: "number",
      minimum: 0,
      description: "IQR multiplier for whisker fences; zero uses the full range.",
      default: BOXPLOT_DEFAULTS.whisker,
    },
    boxpoints: {
      type: "string",
      enum: ["none", "all", "outliers"],
      minLength: 1,
      description:
        "Which observed values to overlay, at most 10,000. Unset draws the outliers of a box and no points of a violin alone.",
      default: BOXPLOT_DEFAULTS.boxpoints,
    },
    point_size: {
      type: "number",
      exclusiveMinimum: 0,
      description: "Point diameter in pixels.",
      default: BOXPLOT_DEFAULTS.point_size,
    },
    point_alpha: {
      type: "number",
      minimum: 0,
      maximum: 1,
      description: "Point opacity.",
      default: BOXPLOT_DEFAULTS.point_alpha,
    },
    point_spread: {
      type: "number",
      minimum: 0,
      maximum: 1,
      description: "Fraction of box width occupied by deterministic point offsets.",
      default: BOXPLOT_DEFAULTS.point_spread,
    },
    mean_marker: {
      type: "boolean",
      description: "Mark each box's mean with a diamond.",
      default: BOXPLOT_DEFAULTS.mean_marker,
    },
    horizontal: {
      type: "boolean",
      description: "Draw the boxes horizontally.",
      default: BOXPLOT_DEFAULTS.horizontal,
    },
    zoom: {
      type: "boolean",
      description: "Enable a slider, Shift+wheel zoom, and drag panning on the category axis.",
      default: BOXPLOT_DEFAULTS.zoom,
    },
    na_rm: {
      type: "boolean",
      description: "Drop missing values before summarizing; false rejects missing input.",
      default: BOXPLOT_DEFAULTS.na_rm,
    },
    labels: {
      type: ["array", "null"],
      items: { type: "string", minLength: 1 },
      minItems: 1,
      description: "Box labels. Unset uses the bound column names.",
      default: BOXPLOT_DEFAULTS.labels,
    },
    palette: {
      type: ["array", "null"],
      items: { type: "string", minLength: 1 },
      minItems: 1,
      description: "Box colors. Unset uses the theme palette.",
      default: BOXPLOT_DEFAULTS.palette,
    },
    fill_alpha: {
      type: "number",
      minimum: 0,
      maximum: 1,
      description: "Box fill opacity.",
      default: BOXPLOT_DEFAULTS.fill_alpha,
    },
    group_layout: {
      type: "string",
      enum: ["auto", "x-axis", "legend"],
      minLength: 1,
      description:
        "Where group levels go: x-axis makes them the categories with one series per column; legend makes the columns the categories with one series per level; auto is x-axis for one column, legend for several.",
      default: BOXPLOT_DEFAULTS.group_layout,
    },
    color_by_group: {
      type: "boolean",
      description: "Color each box of a one-series chart by its category.",
      default: BOXPLOT_DEFAULTS.color_by_group,
    },
    ylim: {
      type: ["array", "null"],
      items: { type: ["number", "null"] },
      minItems: 2,
      maxItems: 2,
      contains: { type: "number" },
      description:
        "Value axis limits. Unset fits the drawn marks. An end of null follows the data.",
      default: BOXPLOT_DEFAULTS.ylim,
    },
    xlab: {
      type: ["string", "null"],
      description:
        "X axis label. Unset, a horizontal chart of one column whose group levels are the categories names the axis after the column, and any other chart draws no label. An empty string draws no label.",
      default: BOXPLOT_DEFAULTS.xlab,
    },
    ylab: {
      type: ["string", "null"],
      description:
        "Y axis label. Unset, a vertical chart of one column whose group levels are the categories names the axis after the column, and any other chart draws no label. An empty string draws no label.",
      default: BOXPLOT_DEFAULTS.ylab,
    },
    margin_top: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Top margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: BOXPLOT_DEFAULTS.margin_top,
    },
    margin_right: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Right margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: BOXPLOT_DEFAULTS.margin_right,
    },
    margin_bottom: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Bottom margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: BOXPLOT_DEFAULTS.margin_bottom,
    },
    margin_left: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Left margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: BOXPLOT_DEFAULTS.margin_left,
    },
  },
  calibration: {
    title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Chart title. Unset draws none.",
      default: CALIBRATION_DEFAULTS.title,
    },
    legend_position: {
      type: "string",
      enum: [
        "top",
        "bottom",
        "left",
        "right",
        "top-left",
        "top-right",
        "bottom-left",
        "bottom-right",
      ],
      minLength: 1,
      description: "Legend anchor: an edge or corner of the plotting area.",
      default: CALIBRATION_DEFAULTS.legend_position,
    },
    legend_placement: {
      type: "string",
      enum: ["outside", "inside"],
      minLength: 1,
      description: "Place the legend outside or inside the plotting area.",
      default: CALIBRATION_DEFAULTS.legend_placement,
    },
    legend_orientation: {
      type: ["string", "null"],
      enum: ["horizontal", "vertical", null],
      minLength: 1,
      description:
        "Entries of the legend in rows (horizontal) or in a column (vertical), and the direction of a color scale's bar. Unset follows the position: vertical at the left or right, horizontal elsewhere. The keys of a scatter chart follow the position.",
      default: CALIBRATION_DEFAULTS.legend_orientation,
    },
    legend_title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Legend title. Unset draws no title.",
      default: CALIBRATION_DEFAULTS.legend_title,
    },
    show_x_grid: {
      type: ["boolean", "null"],
      description:
        "Draw the gridlines at the ticks of the x axis. Unset follows the type of the axis: drawn for numbers, and not for categories or times.",
      default: CALIBRATION_DEFAULTS.show_x_grid,
    },
    show_y_grid: {
      type: ["boolean", "null"],
      description:
        "Draw the gridlines at the ticks of the y axis. Unset follows the type of the axis: drawn for numbers, and not for categories or times.",
      default: CALIBRATION_DEFAULTS.show_y_grid,
    },
    caption: {
      type: ["string", "null"],
      minLength: 1,
      description:
        "Text drawn below the plot, at the left, wrapped to the chart's width. Unset draws no caption.",
      default: CALIBRATION_DEFAULTS.caption,
    },
    observed: {
      type: "string",
      minLength: 1,
      description: "Column containing binary outcomes, zero or one.",
      default: CALIBRATION_DEFAULTS.observed,
    },
    probability: {
      type: "string",
      minLength: 1,
      description: "Column containing predicted probabilities.",
      default: CALIBRATION_DEFAULTS.probability,
    },
    group: {
      type: ["string", "null"],
      minLength: 1,
      description: "Column identifying samples or models.",
      default: CALIBRATION_DEFAULTS.group,
    },
    n_bins: {
      type: "integer",
      minimum: 1,
      description: "Requested number of bins per group.",
      default: CALIBRATION_DEFAULTS.n_bins,
    },
    bin_method: {
      type: "string",
      enum: ["quantile", "equidistant"],
      minLength: 1,
      description:
        "Binning rule: type-7 quantiles with tied boundaries collapsed, or equal-width intervals.",
      default: CALIBRATION_DEFAULTS.bin_method,
    },
    na_rm: {
      type: "boolean",
      description: "Remove incomplete observation and probability pairs.",
      default: CALIBRATION_DEFAULTS.na_rm,
    },
    mode: {
      type: "string",
      enum: ["lines", "markers", "lines+markers"],
      minLength: 1,
      description: "Curve display; a single bin always retains a visible marker.",
      default: CALIBRATION_DEFAULTS.mode,
    },
    show_brier: {
      type: "boolean",
      description: "Include each sample's Brier score in its legend label.",
      default: CALIBRATION_DEFAULTS.show_brier,
    },
    rug: {
      type: "boolean",
      description: "Show individual probabilities along the lower plotting edge.",
      default: CALIBRATION_DEFAULTS.rug,
    },
    rug_size: {
      type: "number",
      exclusiveMinimum: 0,
      description: "Rug tick height in pixels.",
      default: CALIBRATION_DEFAULTS.rug_size,
    },
    rug_opacity: {
      type: "number",
      minimum: 0,
      maximum: 1,
      description: "Rug tick opacity.",
      default: CALIBRATION_DEFAULTS.rug_opacity,
    },
    point_size: {
      type: "number",
      exclusiveMinimum: 0,
      description: "Calibration marker diameter in pixels.",
      default: CALIBRATION_DEFAULTS.point_size,
    },
    line_width: {
      type: "number",
      exclusiveMinimum: 0,
      description: "Curve stroke width in pixels.",
      default: CALIBRATION_DEFAULTS.line_width,
    },
    digits: {
      type: "integer",
      minimum: 0,
      maximum: 8,
      description: "Decimal places for displayed probabilities and Brier scores.",
      default: CALIBRATION_DEFAULTS.digits,
    },
    diagonal: {
      type: "boolean",
      description: "Show the perfect-calibration diagonal.",
      default: CALIBRATION_DEFAULTS.diagonal,
    },
    diagonal_color: {
      type: ["string", "null"],
      minLength: 1,
      description: "Perfect-calibration line color. Unset uses the theme's neutral color.",
      default: CALIBRATION_DEFAULTS.diagonal_color,
    },
    palette: {
      type: ["array", "null"],
      items: { type: "string", minLength: 1 },
      minItems: 1,
      description: "Group colors; unset uses the chart theme.",
      default: CALIBRATION_DEFAULTS.palette,
    },
    legend: {
      type: "boolean",
      description: "Show group labels and optional Brier scores.",
      default: CALIBRATION_DEFAULTS.legend,
    },
    square: {
      type: "boolean",
      description: "Keep the plotting grid square.",
      default: CALIBRATION_DEFAULTS.square,
    },
    xlab: {
      type: "string",
      minLength: 1,
      description: "Horizontal axis label.",
      default: CALIBRATION_DEFAULTS.xlab,
    },
    ylab: {
      type: "string",
      minLength: 1,
      description: "Vertical axis label.",
      default: CALIBRATION_DEFAULTS.ylab,
    },
  },
  choropleth: {
    title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Chart title. Unset draws none.",
      default: CHOROPLETH_DEFAULTS.title,
    },
    location: {
      type: ["string", "null"],
      minLength: 1,
      description: "Column holding the region identifiers.",
      default: CHOROPLETH_DEFAULTS.location,
    },
    value: {
      type: ["string", "null"],
      minLength: 1,
      description: "Column holding the value to shade by.",
      default: CHOROPLETH_DEFAULTS.value,
    },
    tooltip: {
      type: ["string", "null"],
      minLength: 1,
      description: "Column holding per-region tooltip text.",
      default: CHOROPLETH_DEFAULTS.tooltip,
    },
    resolution: {
      type: "string",
      enum: ["country", "state", "county"],
      minLength: 1,
      description: "Which boundary set the locations refer to.",
      default: CHOROPLETH_DEFAULTS.resolution,
    },
    aggregate: {
      type: "string",
      enum: ["none", "sum", "mean", "median"],
      minLength: 1,
      description:
        "How the values of rows naming one region combine into the region's value: none requires one row per region.",
      default: CHOROPLETH_DEFAULTS.aggregate,
    },
    classification: {
      type: "string",
      enum: ["quantile", "equal", "jenks"],
      minLength: 1,
      description: "How values are binned into classes.",
      default: CHOROPLETH_DEFAULTS.classification,
    },
    num_classes: {
      type: "number",
      minimum: 2,
      maximum: 12,
      description: "Number of color classes.",
      default: CHOROPLETH_DEFAULTS.num_classes,
    },
    colormap: {
      type: "string",
      enum: ["blues", "viridis", "ylorrd", "greens", "magma", "rdbu", "rdylgn", "spectral", "brbg"],
      minLength: 1,
      description: "Continuous color scheme for the classes.",
      default: CHOROPLETH_DEFAULTS.colormap,
    },
    opacity: {
      type: "number",
      minimum: 0,
      maximum: 1,
      description: "Fill opacity.",
      default: CHOROPLETH_DEFAULTS.opacity,
    },
    show_boundaries: {
      type: "boolean",
      description: "Draw region boundaries.",
      default: CHOROPLETH_DEFAULTS.show_boundaries,
    },
    outline_width: {
      type: "number",
      minimum: 0,
      description: "Boundary line width.",
      default: CHOROPLETH_DEFAULTS.outline_width,
    },
    show_insets: {
      type: "boolean",
      description: "Draw Alaska and Hawaii as insets of a map of the United States.",
      default: CHOROPLETH_DEFAULTS.show_insets,
    },
    show_legend: {
      type: "boolean",
      description: "Draw the legend.",
      default: CHOROPLETH_DEFAULTS.show_legend,
    },
    legend_position: {
      type: "string",
      enum: ["top-left", "top-right", "bottom-left", "bottom-right"],
      minLength: 1,
      description: "Corner the legend is anchored to.",
      default: CHOROPLETH_DEFAULTS.legend_position,
    },
    tooltip_position: {
      type: "string",
      enum: ["top-left", "top-right", "bottom-left", "bottom-right"],
      minLength: 1,
      description: "Corner the tooltip is anchored to.",
      default: CHOROPLETH_DEFAULTS.tooltip_position,
    },
    value_label: {
      type: ["string", "null"],
      minLength: 1,
      description: "Label for the value. Unset derives it from the bound column.",
      default: CHOROPLETH_DEFAULTS.value_label,
    },
  },
  confusion: {
    title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Chart title. Unset draws none.",
      default: CONFUSION_DEFAULTS.title,
    },
    reference: {
      type: "string",
      minLength: 1,
      description: "Column containing reference class labels.",
      default: CONFUSION_DEFAULTS.reference,
    },
    predicted: {
      type: "string",
      minLength: 1,
      description: "Column containing predicted class labels.",
      default: CONFUSION_DEFAULTS.predicted,
    },
    count: {
      type: "string",
      minLength: 1,
      description: "Column containing nonnegative integer frequencies.",
      default: CONFUSION_DEFAULTS.count,
    },
    panel: {
      type: ["string", "null"],
      minLength: 1,
      description: "Optional panel-label column; unset draws one matrix.",
      default: CONFUSION_DEFAULTS.panel,
    },
    classes: {
      type: ["array", "null"],
      items: { type: "string", minLength: 1 },
      minItems: 1,
      uniqueItems: true,
      description: "Ordered class labels shared by every panel; unset preserves first appearance.",
      default: CONFUSION_DEFAULTS.classes,
    },
    show_metrics: {
      type: "boolean",
      description: "Show per-class rates, accuracy, and balanced accuracy.",
      default: CONFUSION_DEFAULTS.show_metrics,
    },
    digits: {
      type: "integer",
      minimum: 0,
      maximum: 8,
      description: "Decimal places for rates in cells and hover text.",
      default: CONFUSION_DEFAULTS.digits,
    },
    ncol: {
      type: "integer",
      minimum: 1,
      description: "Maximum number of panels per row.",
      default: CONFUSION_DEFAULTS.ncol,
    },
    correct_color: {
      type: ["string", "null"],
      minLength: 1,
      description:
        "Six-digit hex color at unit fraction for correct predictions; unset uses the theme's negative sign color.",
      default: CONFUSION_DEFAULTS.correct_color,
    },
    incorrect_color: {
      type: ["string", "null"],
      minLength: 1,
      description:
        "Six-digit hex color at unit fraction for incorrect predictions; unset uses the theme's positive sign color.",
      default: CONFUSION_DEFAULTS.incorrect_color,
    },
    low_color: {
      type: ["string", "null"],
      minLength: 1,
      description:
        "Six-digit hex color at zero row fraction; unset uses the active theme background.",
      default: CONFUSION_DEFAULTS.low_color,
    },
    summary_color: {
      type: ["string", "null"],
      minLength: 1,
      description:
        "Six-digit hex background for metric cells; unset uses a faint neutral theme tint.",
      default: CONFUSION_DEFAULTS.summary_color,
    },
    font_size: {
      type: "number",
      exclusiveMinimum: 0,
      description: "Cell-label font size in pixels.",
      default: CONFUSION_DEFAULTS.font_size,
    },
    xlab: {
      type: "string",
      minLength: 1,
      description: "Predicted-class axis label.",
      default: CONFUSION_DEFAULTS.xlab,
    },
    ylab: {
      type: "string",
      minLength: 1,
      description: "Reference-class axis label.",
      default: CONFUSION_DEFAULTS.ylab,
    },
  },
  density: {
    title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Chart title. Unset draws none.",
      default: DENSITY_DEFAULTS.title,
    },
    legend_position: {
      type: "string",
      enum: [
        "top",
        "bottom",
        "left",
        "right",
        "top-left",
        "top-right",
        "bottom-left",
        "bottom-right",
      ],
      minLength: 1,
      description: "Legend anchor: an edge or corner of the plotting area.",
      default: DENSITY_DEFAULTS.legend_position,
    },
    legend_placement: {
      type: "string",
      enum: ["outside", "inside"],
      minLength: 1,
      description: "Place the legend outside or inside the plotting area.",
      default: DENSITY_DEFAULTS.legend_placement,
    },
    legend_orientation: {
      type: ["string", "null"],
      enum: ["horizontal", "vertical", null],
      minLength: 1,
      description:
        "Entries of the legend in rows (horizontal) or in a column (vertical), and the direction of a color scale's bar. Unset follows the position: vertical at the left or right, horizontal elsewhere. The keys of a scatter chart follow the position.",
      default: DENSITY_DEFAULTS.legend_orientation,
    },
    legend_title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Legend title. Unset draws no title.",
      default: DENSITY_DEFAULTS.legend_title,
    },
    show_x_grid: {
      type: ["boolean", "null"],
      description:
        "Draw the gridlines at the ticks of the x axis. Unset follows the type of the axis: drawn for numbers, and not for categories or times.",
      default: DENSITY_DEFAULTS.show_x_grid,
    },
    show_y_grid: {
      type: ["boolean", "null"],
      description:
        "Draw the gridlines at the ticks of the y axis. Unset follows the type of the axis: drawn for numbers, and not for categories or times.",
      default: DENSITY_DEFAULTS.show_y_grid,
    },
    caption: {
      type: ["string", "null"],
      minLength: 1,
      description:
        "Text drawn below the plot, at the left, wrapped to the chart's width. Unset draws no caption.",
      default: DENSITY_DEFAULTS.caption,
    },
    xlim: {
      type: ["array", "null"],
      items: { type: ["number", "null"] },
      minItems: 2,
      maxItems: 2,
      contains: { type: "number" },
      description:
        "X axis limits. Unset derives them from the data. An end of null follows the data.",
      default: DENSITY_DEFAULTS.xlim,
    },
    ylim: {
      type: ["array", "null"],
      items: { type: ["number", "null"] },
      minItems: 2,
      maxItems: 2,
      contains: { type: "number" },
      description:
        "Y axis limits. Unset derives them from the data. An end of null follows the data.",
      default: DENSITY_DEFAULTS.ylim,
    },
    x: {
      type: ["array", "null"],
      items: { type: "string", minLength: 1 },
      minItems: 1,
      description: "Columns to estimate the density of.",
      default: DENSITY_DEFAULTS.x,
    },
    group: {
      type: ["string", "null"],
      minLength: 1,
      description: "Column to split the estimate by, one curve per level.",
      default: DENSITY_DEFAULTS.group,
    },
    mode: {
      type: "string",
      enum: ["overlap", "ridge"],
      minLength: 1,
      description: "Overlay samples or align them in separate rows.",
      default: DENSITY_DEFAULTS.mode,
    },
    order: {
      type: "string",
      enum: ["input", "mean", "median"],
      minLength: 1,
      description: "Sample order; mean and median sort decreasingly, empty samples last.",
      default: DENSITY_DEFAULTS.order,
    },
    zoom: {
      type: "boolean",
      description:
        "Enable a slider, Shift+wheel zoom, and drag panning on the x-axis. Ridge rows zoom together, without a slider.",
      default: DENSITY_DEFAULTS.zoom,
    },
    n: {
      type: "integer",
      minimum: 2,
      description: "Points at which the density is estimated.",
      default: DENSITY_DEFAULTS.n,
    },
    bw: {
      type: "string",
      enum: ["nrd0", "nrd", "ucv", "bcv", "SJ", "SJ-ste", "SJ-dpi"],
      minLength: 1,
      description: "Bandwidth selector, used when bandwidth is unset.",
      default: DENSITY_DEFAULTS.bw,
    },
    bandwidth: {
      type: ["number", "null"],
      exclusiveMinimum: 0,
      description:
        "Density bandwidth in measurement units. Unset derives it from the data by the selector.",
      default: DENSITY_DEFAULTS.bandwidth,
    },
    kernel: {
      type: "string",
      enum: [
        "gaussian",
        "epanechnikov",
        "rectangular",
        "triangular",
        "biweight",
        "cosine",
        "optcosine",
      ],
      minLength: 1,
      description: "Density smoothing kernel.",
      default: DENSITY_DEFAULTS.kernel,
    },
    adjust: {
      type: "number",
      exclusiveMinimum: 0,
      description: "Bandwidth multiplier.",
      default: DENSITY_DEFAULTS.adjust,
    },
    fill_alpha: {
      type: "number",
      minimum: 0,
      maximum: 1,
      description: "Distribution fill opacity.",
      default: DENSITY_DEFAULTS.fill_alpha,
    },
    na_rm: {
      type: "boolean",
      description: "Drop missing values before estimating.",
      default: DENSITY_DEFAULTS.na_rm,
    },
    palette: {
      type: ["array", "null"],
      items: { type: "string", minLength: 1 },
      minItems: 1,
      description: "Series colors, overriding the theme palette. Unset uses the theme's.",
      default: DENSITY_DEFAULTS.palette,
    },
    xlab: {
      type: ["string", "null"],
      description:
        "X axis label. Unset names what the axis measures, and an empty string draws no label.",
      default: DENSITY_DEFAULTS.xlab,
    },
    ylab: {
      type: ["string", "null"],
      description:
        "Y axis label. Unset names what the axis measures, and an empty string draws no label.",
      default: DENSITY_DEFAULTS.ylab,
    },
    margin_top: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Top margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: DENSITY_DEFAULTS.margin_top,
    },
    margin_right: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Right margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: DENSITY_DEFAULTS.margin_right,
    },
    margin_bottom: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Bottom margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: DENSITY_DEFAULTS.margin_bottom,
    },
    margin_left: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Left margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: DENSITY_DEFAULTS.margin_left,
    },
  },
  funnel: {
    title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Chart title. Unset draws none.",
      default: FUNNEL_DEFAULTS.title,
    },
    legend_position: {
      type: "string",
      enum: [
        "top",
        "bottom",
        "left",
        "right",
        "top-left",
        "top-right",
        "bottom-left",
        "bottom-right",
      ],
      minLength: 1,
      description: "Legend anchor: an edge or corner of the plotting area.",
      default: FUNNEL_DEFAULTS.legend_position,
    },
    legend_placement: {
      type: "string",
      enum: ["outside", "inside"],
      minLength: 1,
      description: "Place the legend outside or inside the plotting area.",
      default: FUNNEL_DEFAULTS.legend_placement,
    },
    legend_orientation: {
      type: ["string", "null"],
      enum: ["horizontal", "vertical", null],
      minLength: 1,
      description:
        "Entries of the legend in rows (horizontal) or in a column (vertical), and the direction of a color scale's bar. Unset follows the position: vertical at the left or right, horizontal elsewhere. The keys of a scatter chart follow the position.",
      default: FUNNEL_DEFAULTS.legend_orientation,
    },
    legend_title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Legend title. Unset draws no title.",
      default: FUNNEL_DEFAULTS.legend_title,
    },
    values: {
      type: ["string", "null"],
      minLength: 1,
      description: "Column holding the stage values.",
      default: FUNNEL_DEFAULTS.values,
    },
    labels: {
      type: ["string", "null"],
      minLength: 1,
      description: "Column holding the stage labels.",
      default: FUNNEL_DEFAULTS.labels,
    },
    sort: {
      type: "string",
      enum: ["descending", "ascending", "none"],
      minLength: 1,
      description: "Stage order: by value, largest or smallest first, or the order of the data.",
      default: FUNNEL_DEFAULTS.sort,
    },
    show_labels: {
      type: "boolean",
      description: "Whether each stage carries its label.",
      default: FUNNEL_DEFAULTS.show_labels,
    },
    label_format: {
      type: "string",
      enum: ["name", "value", "name_value"],
      minLength: 1,
      description: "Stage label content.",
      default: FUNNEL_DEFAULTS.label_format,
    },
    palette: {
      type: ["array", "null"],
      items: { type: "string", minLength: 1 },
      minItems: 1,
      description: "Stage colors, overriding the theme palette. Unset uses the theme's.",
      default: FUNNEL_DEFAULTS.palette,
    },
  },
  gantt: {
    title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Chart title. Unset draws none.",
      default: GANTT_DEFAULTS.title,
    },
    legend_position: {
      type: "string",
      enum: [
        "top",
        "bottom",
        "left",
        "right",
        "top-left",
        "top-right",
        "bottom-left",
        "bottom-right",
      ],
      minLength: 1,
      description: "Legend anchor: an edge or corner of the plotting area.",
      default: GANTT_DEFAULTS.legend_position,
    },
    legend_placement: {
      type: "string",
      enum: ["outside", "inside"],
      minLength: 1,
      description: "Place the legend outside or inside the plotting area.",
      default: GANTT_DEFAULTS.legend_placement,
    },
    legend_orientation: {
      type: ["string", "null"],
      enum: ["horizontal", "vertical", null],
      minLength: 1,
      description:
        "Entries of the legend in rows (horizontal) or in a column (vertical), and the direction of a color scale's bar. Unset follows the position: vertical at the left or right, horizontal elsewhere. The keys of a scatter chart follow the position.",
      default: GANTT_DEFAULTS.legend_orientation,
    },
    legend_title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Legend title. Unset draws no title.",
      default: GANTT_DEFAULTS.legend_title,
    },
    show_x_grid: {
      type: ["boolean", "null"],
      description:
        "Draw the gridlines at the ticks of the x axis. Unset follows the type of the axis: drawn for numbers, and not for categories or times.",
      default: GANTT_DEFAULTS.show_x_grid,
    },
    show_y_grid: {
      type: ["boolean", "null"],
      description:
        "Draw the gridlines at the ticks of the y axis. Unset follows the type of the axis: drawn for numbers, and not for categories or times.",
      default: GANTT_DEFAULTS.show_y_grid,
    },
    label: {
      type: "string",
      minLength: 1,
      description: "Column naming each task.",
      default: GANTT_DEFAULTS.label,
    },
    start: {
      type: "string",
      minLength: 1,
      description: "Column holding each task's start.",
      default: GANTT_DEFAULTS.start,
    },
    end: {
      type: "string",
      minLength: 1,
      description: "Column holding each task's end.",
      default: GANTT_DEFAULTS.end,
    },
    group: {
      type: ["string", "null"],
      minLength: 1,
      description: "Column to color bars by.",
      default: GANTT_DEFAULTS.group,
    },
    tooltip: {
      type: ["string", "null"],
      minLength: 1,
      description: "Column holding per-bar tooltip text.",
      default: GANTT_DEFAULTS.tooltip,
    },
    border: {
      type: ["string", "null"],
      minLength: 1,
      description: "Column of true and false values; a true value outlines the bar.",
      default: GANTT_DEFAULTS.border,
    },
    axis_type: {
      type: "string",
      enum: ["value", "time"],
      minLength: 1,
      description: "How the time axis is scaled.",
      default: GANTT_DEFAULTS.axis_type,
    },
    zoom: {
      type: "boolean",
      description: "Enable Shift+wheel zoom, drag panning, and box-zoom controls on both axes.",
      default: GANTT_DEFAULTS.zoom,
    },
    guides: { type: "boolean", description: "Show guide lines.", default: GANTT_DEFAULTS.guides },
    bar_height: {
      type: "number",
      minimum: 0,
      maximum: 1,
      description: "Bar height as a fraction of the row.",
      default: GANTT_DEFAULTS.bar_height,
    },
    bar_radius: {
      type: "number",
      minimum: 0,
      description: "Bar corner radius in pixels.",
      default: GANTT_DEFAULTS.bar_radius,
    },
    border_color: {
      type: "string",
      minLength: 1,
      description: "Outline color for bordered bars.",
      default: GANTT_DEFAULTS.border_color,
    },
    border_width: {
      type: "number",
      minimum: 0,
      description: "Outline width in pixels.",
      default: GANTT_DEFAULTS.border_width,
    },
    palette: {
      type: ["array", "null"],
      items: { type: "string", minLength: 1 },
      minItems: 1,
      description: "Bar colors, overriding the theme palette. Unset uses the theme's.",
      default: GANTT_DEFAULTS.palette,
    },
    xlab: {
      type: ["string", "null"],
      minLength: 1,
      description: "Time axis label. Unset draws none.",
      default: GANTT_DEFAULTS.xlab,
    },
  },
  heatmap: {
    title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Chart title. Unset draws none.",
      default: HEATMAP_DEFAULTS.title,
    },
    legend_position: {
      type: "string",
      enum: [
        "top",
        "bottom",
        "left",
        "right",
        "top-left",
        "top-right",
        "bottom-left",
        "bottom-right",
      ],
      minLength: 1,
      description: "Legend anchor: an edge or corner of the plotting area.",
      default: HEATMAP_DEFAULTS.legend_position,
    },
    legend_placement: {
      type: "string",
      enum: ["outside", "inside"],
      minLength: 1,
      description: "Place the legend outside or inside the plotting area.",
      default: HEATMAP_DEFAULTS.legend_placement,
    },
    legend_orientation: {
      type: ["string", "null"],
      enum: ["horizontal", "vertical", null],
      minLength: 1,
      description:
        "Entries of the legend in rows (horizontal) or in a column (vertical), and the direction of a color scale's bar. Unset follows the position: vertical at the left or right, horizontal elsewhere. The keys of a scatter chart follow the position.",
      default: HEATMAP_DEFAULTS.legend_orientation,
    },
    legend_title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Legend title. Unset draws no title.",
      default: HEATMAP_DEFAULTS.legend_title,
    },
    caption: {
      type: ["string", "null"],
      minLength: 1,
      description:
        "Text drawn below the plot, at the left, wrapped to the chart's width. Unset draws no caption.",
      default: HEATMAP_DEFAULTS.caption,
    },
    category_label_angle: {
      type: "number",
      enum: [45, 90],
      description:
        "Angle in degrees of the labels of a horizontal category axis where they do not all fit level.",
      default: HEATMAP_DEFAULTS.category_label_angle,
    },
    row_names: {
      type: ["array", "null"],
      items: { type: "string", minLength: 1 },
      minItems: 1,
      description: "Row labels. Unset uses the names of the matrix's rows.",
      default: HEATMAP_DEFAULTS.row_names,
    },
    col_names: {
      type: ["array", "null"],
      items: { type: "string", minLength: 1 },
      minItems: 1,
      description: "Column labels. Unset uses the names of the matrix's columns.",
      default: HEATMAP_DEFAULTS.col_names,
    },
    triangle: {
      type: ["string", "null"],
      enum: ["lower", "upper", null],
      minLength: 1,
      description: "Show only one triangle of a symmetric matrix. Unset shows every cell.",
      default: HEATMAP_DEFAULTS.triangle,
    },
    cluster_rows: {
      type: "boolean",
      description: "Reorder rows by hierarchical clustering.",
      default: HEATMAP_DEFAULTS.cluster_rows,
    },
    cluster_cols: {
      type: "boolean",
      description: "Reorder columns by hierarchical clustering.",
      default: HEATMAP_DEFAULTS.cluster_cols,
    },
    dist_method: {
      type: "string",
      enum: ["euclidean", "maximum", "manhattan", "canberra", "binary", "minkowski"],
      minLength: 1,
      description: "Distance measure for clustering.",
      default: HEATMAP_DEFAULTS.dist_method,
    },
    hclust_method: {
      type: "string",
      enum: [
        "ward.D",
        "ward.D2",
        "single",
        "complete",
        "average",
        "mcquitty",
        "median",
        "centroid",
      ],
      minLength: 1,
      description: "Linkage method for clustering.",
      default: HEATMAP_DEFAULTS.hclust_method,
    },
    square_cells: {
      type: ["boolean", "null"],
      description:
        "Force square cells, sizing the container to match. Unset does so where the matrix has as many rows as columns.",
      default: HEATMAP_DEFAULTS.square_cells,
    },
    show_row_dendro: {
      type: "boolean",
      description: "Draw the row dendrogram.",
      default: HEATMAP_DEFAULTS.show_row_dendro,
    },
    show_col_dendro: {
      type: "boolean",
      description: "Draw the column dendrogram.",
      default: HEATMAP_DEFAULTS.show_col_dendro,
    },
    dendro_row_width: {
      type: "number",
      minimum: 0,
      description: "Row dendrogram panel width in pixels.",
      default: HEATMAP_DEFAULTS.dendro_row_width,
    },
    dendro_col_height: {
      type: "number",
      minimum: 0,
      description: "Column dendrogram panel height in pixels.",
      default: HEATMAP_DEFAULTS.dendro_col_height,
    },
    dendro_color: {
      type: ["string", "null"],
      minLength: 1,
      description: "Dendrogram line color. Unset uses a neutral gray.",
      default: HEATMAP_DEFAULTS.dendro_color,
    },
    dendro_uniform: {
      type: "boolean",
      description: "Draw dendrograms with uniform branch heights.",
      default: HEATMAP_DEFAULTS.dendro_uniform,
    },
    dendro_row_side: {
      type: "string",
      enum: ["left", "right"],
      minLength: 1,
      description: "Which side the row dendrogram is drawn on.",
      default: HEATMAP_DEFAULTS.dendro_row_side,
    },
    dendro_col_side: {
      type: "string",
      enum: ["top", "bottom"],
      minLength: 1,
      description: "Which side the column dendrogram is drawn on.",
      default: HEATMAP_DEFAULTS.dendro_col_side,
    },
    colormap: {
      type: ["array", "null"],
      items: { type: "string", minLength: 1 },
      minItems: 1,
      description:
        "Name of a color scheme (magma, inferno, plasma, viridis, cividis, rocket, mako, turbo), or two or more colors defining the continuous scale. Unset derives a theme-aware diverging or sequential scale.",
      default: HEATMAP_DEFAULTS.colormap,
    },
    reverse_colormap: {
      type: "boolean",
      description: "Reverse the color scale, one from the theme as well.",
      default: HEATMAP_DEFAULTS.reverse_colormap,
    },
    value_limits: {
      type: ["array", "null"],
      items: { type: "number" },
      minItems: 2,
      maxItems: 2,
      description: "Limits of the color scale. Unset spans the values drawn.",
      default: HEATMAP_DEFAULTS.value_limits,
    },
    show_notes: {
      type: "boolean",
      description: "Print supplied cell notes instead of numeric values.",
      default: HEATMAP_DEFAULTS.show_notes,
    },
    row_cut: {
      type: ["integer", "null"],
      minimum: 1,
      description:
        "Number of clusters whose branches of the row tree take a color each. Unset draws one color.",
      default: HEATMAP_DEFAULTS.row_cut,
    },
    col_cut: {
      type: ["integer", "null"],
      minimum: 1,
      description:
        "Number of clusters whose branches of the column tree take a color each. Unset draws one color.",
      default: HEATMAP_DEFAULTS.col_cut,
    },
    show_values: {
      type: "boolean",
      description: "Print each cell's value.",
      default: HEATMAP_DEFAULTS.show_values,
    },
    value_digits: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Decimals of the values, the tooltip, and the color scale. Unset is 0 where the values and the scale's limits are whole numbers, else 2.",
      default: HEATMAP_DEFAULTS.value_digits,
    },
    show_colorbar: {
      type: "boolean",
      description: "Draw the color bar.",
      default: HEATMAP_DEFAULTS.show_colorbar,
    },
    xlab: {
      type: ["string", "null"],
      description: "Name of the columns' axis. Unset or empty draws none.",
      default: HEATMAP_DEFAULTS.xlab,
    },
    ylab: {
      type: ["string", "null"],
      description: "Name of the rows' axis. Unset or empty draws none.",
      default: HEATMAP_DEFAULTS.ylab,
    },
    margin_top: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Top margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: HEATMAP_DEFAULTS.margin_top,
    },
    margin_right: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Right margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: HEATMAP_DEFAULTS.margin_right,
    },
    margin_bottom: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Bottom margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: HEATMAP_DEFAULTS.margin_bottom,
    },
    margin_left: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Left margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: HEATMAP_DEFAULTS.margin_left,
    },
  },
  histogram: {
    title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Chart title. Unset draws none.",
      default: HISTOGRAM_DEFAULTS.title,
    },
    legend_position: {
      type: "string",
      enum: [
        "top",
        "bottom",
        "left",
        "right",
        "top-left",
        "top-right",
        "bottom-left",
        "bottom-right",
      ],
      minLength: 1,
      description: "Legend anchor: an edge or corner of the plotting area.",
      default: HISTOGRAM_DEFAULTS.legend_position,
    },
    legend_placement: {
      type: "string",
      enum: ["outside", "inside"],
      minLength: 1,
      description: "Place the legend outside or inside the plotting area.",
      default: HISTOGRAM_DEFAULTS.legend_placement,
    },
    legend_orientation: {
      type: ["string", "null"],
      enum: ["horizontal", "vertical", null],
      minLength: 1,
      description:
        "Entries of the legend in rows (horizontal) or in a column (vertical), and the direction of a color scale's bar. Unset follows the position: vertical at the left or right, horizontal elsewhere. The keys of a scatter chart follow the position.",
      default: HISTOGRAM_DEFAULTS.legend_orientation,
    },
    legend_title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Legend title. Unset draws no title.",
      default: HISTOGRAM_DEFAULTS.legend_title,
    },
    show_x_grid: {
      type: ["boolean", "null"],
      description:
        "Draw the gridlines at the ticks of the x axis. Unset follows the type of the axis: drawn for numbers, and not for categories or times.",
      default: HISTOGRAM_DEFAULTS.show_x_grid,
    },
    show_y_grid: {
      type: ["boolean", "null"],
      description:
        "Draw the gridlines at the ticks of the y axis. Unset follows the type of the axis: drawn for numbers, and not for categories or times.",
      default: HISTOGRAM_DEFAULTS.show_y_grid,
    },
    caption: {
      type: ["string", "null"],
      minLength: 1,
      description:
        "Text drawn below the plot, at the left, wrapped to the chart's width. Unset draws no caption.",
      default: HISTOGRAM_DEFAULTS.caption,
    },
    xlim: {
      type: ["array", "null"],
      items: { type: ["number", "null"] },
      minItems: 2,
      maxItems: 2,
      contains: { type: "number" },
      description:
        "X axis limits. Unset derives them from the data. On a time axis, epoch milliseconds. An end of null follows the data.",
      default: HISTOGRAM_DEFAULTS.xlim,
    },
    ylim: {
      type: ["array", "null"],
      items: { type: ["number", "null"] },
      minItems: 2,
      maxItems: 2,
      contains: { type: "number" },
      description:
        "Y axis limits. Unset derives them from the data. An end of null follows the data.",
      default: HISTOGRAM_DEFAULTS.ylim,
    },
    mode: {
      type: "string",
      enum: ["overlap", "ridge"],
      minLength: 1,
      description: "Overlay samples or align them in separate rows.",
      default: HISTOGRAM_DEFAULTS.mode,
    },
    order: {
      type: "string",
      enum: ["input", "mean", "median"],
      minLength: 1,
      description: "Sample order; mean and median sort decreasingly, empty samples last.",
      default: HISTOGRAM_DEFAULTS.order,
    },
    n: {
      type: "integer",
      minimum: 2,
      description: "Points at which the density is estimated.",
      default: HISTOGRAM_DEFAULTS.n,
    },
    bw: {
      type: "string",
      enum: ["nrd0", "nrd", "ucv", "bcv", "SJ", "SJ-ste", "SJ-dpi"],
      minLength: 1,
      description: "Bandwidth selector, used when bandwidth is unset.",
      default: HISTOGRAM_DEFAULTS.bw,
    },
    bandwidth: {
      type: ["number", "null"],
      exclusiveMinimum: 0,
      description:
        "Density bandwidth in measurement units. Unset derives it from the data by the selector.",
      default: HISTOGRAM_DEFAULTS.bandwidth,
    },
    kernel: {
      type: "string",
      enum: [
        "gaussian",
        "epanechnikov",
        "rectangular",
        "triangular",
        "biweight",
        "cosine",
        "optcosine",
      ],
      minLength: 1,
      description: "Density smoothing kernel.",
      default: HISTOGRAM_DEFAULTS.kernel,
    },
    adjust: {
      type: "number",
      exclusiveMinimum: 0,
      description: "Bandwidth multiplier.",
      default: HISTOGRAM_DEFAULTS.adjust,
    },
    na_rm: {
      type: "boolean",
      description: "Drop missing values before estimating.",
      default: HISTOGRAM_DEFAULTS.na_rm,
    },
    x: {
      type: ["array", "null"],
      items: { type: "string", minLength: 1 },
      minItems: 1,
      description: "Columns to bin.",
      default: HISTOGRAM_DEFAULTS.x,
    },
    group: {
      type: ["string", "null"],
      minLength: 1,
      description: "Column to split the bins by, one series per level.",
      default: HISTOGRAM_DEFAULTS.group,
    },
    breaks: {
      type: ["string", "null"],
      enum: ["Sturges", "Scott", "FD", "Freedman-Diaconis", null],
      minLength: 1,
      description:
        "Class-count rule. Unset puts the edges at multiples of a round width, 1, 2, or 5 times a power of ten, in at most 20 bins.",
      default: HISTOGRAM_DEFAULTS.breaks,
    },
    bins: {
      type: ["integer", "null"],
      minimum: 2,
      maximum: 1000000,
      description:
        "The most bins. The edges are at multiples of the smallest width, 1, 2, or 5 times a power of ten, that gives at most this many.",
      default: HISTOGRAM_DEFAULTS.bins,
    },
    bin_edges: {
      type: ["array", "null"],
      items: { type: "number" },
      minItems: 2,
      description: "Strictly increasing bin edges spanning every retained value.",
      default: HISTOGRAM_DEFAULTS.bin_edges,
    },
    normalization: {
      type: "string",
      enum: ["count", "probability", "percent", "density", "count_density"],
      minLength: 1,
      description: "Histogram height normalization within each sample.",
      default: HISTOGRAM_DEFAULTS.normalization,
    },
    bin_stat: {
      type: "string",
      enum: ["count", "sum", "mean", "min", "max"],
      minLength: 1,
      description: "Statistic of the x observations falling in each bin.",
      default: HISTOGRAM_DEFAULTS.bin_stat,
    },
    bar_mode: {
      type: "string",
      enum: ["overlay", "group", "stack"],
      minLength: 1,
      description:
        "Overlay, dodge, or stack histogram groups; stacks separate positive and negative values.",
      default: HISTOGRAM_DEFAULTS.bar_mode,
    },
    zoom: {
      type: "boolean",
      description:
        "Enable a slider, Shift+wheel zoom, and drag panning on the x-axis. Ridge rows zoom together, without a slider.",
      default: HISTOGRAM_DEFAULTS.zoom,
    },
    density: {
      type: "boolean",
      description: "Overlay a kernel density on the histogram scale.",
      default: HISTOGRAM_DEFAULTS.density,
    },
    fill_alpha: {
      type: ["number", "null"],
      minimum: 0,
      maximum: 1,
      description:
        "Bar fill opacity. Unset uses 0.5 when overlaid groups overlap and 0.75 otherwise.",
      default: HISTOGRAM_DEFAULTS.fill_alpha,
    },
    border_alpha: {
      type: "number",
      minimum: 0,
      maximum: 1,
      description: "Bar border opacity. 0 draws no border.",
      default: HISTOGRAM_DEFAULTS.border_alpha,
    },
    palette: {
      type: ["array", "null"],
      items: { type: "string", minLength: 1 },
      minItems: 1,
      description: "Series colors, overriding the theme palette. Unset uses the theme's.",
      default: HISTOGRAM_DEFAULTS.palette,
    },
    xlab: {
      type: ["string", "null"],
      description:
        "X axis label. Unset names what the axis measures, and an empty string draws no label.",
      default: HISTOGRAM_DEFAULTS.xlab,
    },
    ylab: {
      type: ["string", "null"],
      description:
        "Y axis label. Unset names what the axis measures, and an empty string draws no label.",
      default: HISTOGRAM_DEFAULTS.ylab,
    },
    margin_top: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Top margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: HISTOGRAM_DEFAULTS.margin_top,
    },
    margin_right: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Right margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: HISTOGRAM_DEFAULTS.margin_right,
    },
    margin_bottom: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Bottom margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: HISTOGRAM_DEFAULTS.margin_bottom,
    },
    margin_left: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Left margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: HISTOGRAM_DEFAULTS.margin_left,
    },
  },
  line: {
    title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Chart title. Unset draws none.",
      default: LINE_DEFAULTS.title,
    },
    legend_position: {
      type: "string",
      enum: [
        "top",
        "bottom",
        "left",
        "right",
        "top-left",
        "top-right",
        "bottom-left",
        "bottom-right",
      ],
      minLength: 1,
      description: "Legend anchor: an edge or corner of the plotting area.",
      default: LINE_DEFAULTS.legend_position,
    },
    legend_placement: {
      type: "string",
      enum: ["outside", "inside"],
      minLength: 1,
      description: "Place the legend outside or inside the plotting area.",
      default: LINE_DEFAULTS.legend_placement,
    },
    legend_orientation: {
      type: ["string", "null"],
      enum: ["horizontal", "vertical", null],
      minLength: 1,
      description:
        "Entries of the legend in rows (horizontal) or in a column (vertical), and the direction of a color scale's bar. Unset follows the position: vertical at the left or right, horizontal elsewhere. The keys of a scatter chart follow the position.",
      default: LINE_DEFAULTS.legend_orientation,
    },
    legend_title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Legend title. Unset draws no title.",
      default: LINE_DEFAULTS.legend_title,
    },
    show_x_grid: {
      type: ["boolean", "null"],
      description:
        "Draw the gridlines at the ticks of the x axis. Unset follows the type of the axis: drawn for numbers, and not for categories or times.",
      default: LINE_DEFAULTS.show_x_grid,
    },
    show_y_grid: {
      type: ["boolean", "null"],
      description:
        "Draw the gridlines at the ticks of the y axis. Unset follows the type of the axis: drawn for numbers, and not for categories or times.",
      default: LINE_DEFAULTS.show_y_grid,
    },
    caption: {
      type: ["string", "null"],
      minLength: 1,
      description:
        "Text drawn below the plot, at the left, wrapped to the chart's width. Unset draws no caption.",
      default: LINE_DEFAULTS.caption,
    },
    category_label_angle: {
      type: "number",
      enum: [45, 90],
      description:
        "Angle in degrees of the labels of a horizontal category axis where they do not all fit level.",
      default: LINE_DEFAULTS.category_label_angle,
    },
    fit: {
      type: ["string", "null"],
      minLength: 1,
      description:
        "Model fitted to each series: glm, polynomial, loess, gam, or an rtemis supervised learning algorithm name. Unset draws no fit.",
      default: LINE_DEFAULTS.fit,
    },
    fit_params: {
      type: ["object", "null"],
      propertyNames: { minLength: 1 },
      additionalProperties: {},
      minProperties: 1,
      description:
        "Arguments of the model: degree for polynomial, span for loess, k and engine (mgcv, pygam, statsmodels) for gam, those of the generalized linear model for glm, or the hyperparameters of an rtemis algorithm. Unset uses the model's defaults.",
      default: LINE_DEFAULTS.fit_params,
    },
    fit_per_group: {
      type: "boolean",
      description: "Fit each series. False fits one curve over every group of a y column.",
      default: LINE_DEFAULTS.fit_per_group,
    },
    se: {
      type: "boolean",
      description: "Shade the confidence interval of the fit.",
      default: LINE_DEFAULTS.se,
    },
    se_times: {
      type: ["number", "null"],
      minimum: 0,
      description:
        "Multiplier of the standard error bounding the interval. Unset gives the pointwise 95% confidence interval.",
      default: LINE_DEFAULTS.se_times,
    },
    rsq: {
      type: "boolean",
      description: "Add each fit's R-squared to its legend entry.",
      default: LINE_DEFAULTS.rsq,
    },
    n_fit: {
      type: "integer",
      minimum: 2,
      description: "Points each fitted curve is evaluated at.",
      default: LINE_DEFAULTS.n_fit,
    },
    fit_alpha: {
      type: "number",
      minimum: 0,
      maximum: 1,
      description: "Opacity of the interval.",
      default: LINE_DEFAULTS.fit_alpha,
    },
    fit_name: {
      type: ["string", "null"],
      minLength: 1,
      description: "Text added to the legend entry of each fitted series.",
      default: LINE_DEFAULTS.fit_name,
    },
    x: {
      type: ["string", "null"],
      minLength: 1,
      description:
        "Column along the horizontal axis. Numeric gets a value axis, date or date-time a time axis, anything else a category axis.",
      default: LINE_DEFAULTS.x,
    },
    y: {
      type: ["array", "null"],
      items: { type: "string", minLength: 1 },
      minItems: 1,
      description: "Columns to plot, one line each.",
      default: LINE_DEFAULTS.y,
    },
    group: {
      type: ["string", "null"],
      minLength: 1,
      description: "Column to group and color lines by.",
      default: LINE_DEFAULTS.group,
    },
    aggregate: {
      type: "string",
      enum: ["none", "sum", "mean", "median"],
      minLength: 1,
      description:
        "How the y values of rows sharing an x and group combine into one point: none requires one row per x in each line.",
      default: LINE_DEFAULTS.aggregate,
    },
    blocks: {
      type: ["string", "null"],
      minLength: 1,
      description:
        "Column whose contiguous runs shade vertical background bands. Missing entries produce no band.",
      default: LINE_DEFAULTS.blocks,
    },
    smooth: { type: "boolean", description: "Draw smoothed lines.", default: LINE_DEFAULTS.smooth },
    area: {
      type: "boolean",
      description: "Fill the area under each line; derived y limits hold zero.",
      default: LINE_DEFAULTS.area,
    },
    points: {
      type: "boolean",
      description:
        "Show a marker at each data value. Without markers, a value with no neighbor to join keeps its marker.",
      default: LINE_DEFAULTS.points,
    },
    stack: {
      type: "boolean",
      description: "Stack the lines, each on the sum of those before it. Requires area.",
      default: LINE_DEFAULTS.stack,
    },
    zoom: {
      type: "boolean",
      description: "Enable an x-axis slider, Shift+wheel zoom, and drag panning.",
      default: LINE_DEFAULTS.zoom,
    },
    palette: {
      type: ["array", "null"],
      items: { type: "string", minLength: 1 },
      minItems: 1,
      description: "Series colors, overriding the theme palette. Unset uses the theme's.",
      default: LINE_DEFAULTS.palette,
    },
    line_style: {
      type: ["array", "null"],
      items: { type: "string", enum: ["solid", "dashed", "dotted"], minLength: 1 },
      minItems: 1,
      description: "Dash pattern of each line, recycled. Unset draws solid lines.",
      default: LINE_DEFAULTS.line_style,
    },
    block_color: {
      type: ["array", "null"],
      items: { type: "string", minLength: 1 },
      minItems: 1,
      description: "Band colors, one per level of the blocks column, in level order.",
      default: LINE_DEFAULTS.block_color,
    },
    block_opacity: {
      type: "number",
      minimum: 0,
      maximum: 1,
      description: "Band opacity.",
      default: LINE_DEFAULTS.block_opacity,
    },
    square: {
      type: "boolean",
      description:
        "Draw the plotting box square: equal height and width in pixels, excluding axis labels and margins.",
      default: LINE_DEFAULTS.square,
    },
    equal_axes: {
      type: "boolean",
      description:
        "Give one data unit the same size in pixels on both axes. In a square plotting box, both axes span the same interval.",
      default: LINE_DEFAULTS.equal_axes,
    },
    pad: {
      type: "number",
      minimum: 0,
      description:
        "Fraction of the data range to extend each axis by when the limits are not given.",
      default: LINE_DEFAULTS.pad,
    },
    xlim: {
      type: ["array", "null"],
      items: { type: ["number", "null"] },
      minItems: 2,
      maxItems: 2,
      contains: { type: "number" },
      description:
        "X axis limits. Unset derives them from the data. On a time axis, epoch milliseconds. An end of null follows the data.",
      default: LINE_DEFAULTS.xlim,
    },
    ylim: {
      type: ["array", "null"],
      items: { type: ["number", "null"] },
      minItems: 2,
      maxItems: 2,
      contains: { type: "number" },
      description:
        "Y axis limits. Unset derives them from the data. An end of null follows the data.",
      default: LINE_DEFAULTS.ylim,
    },
    xlab: {
      type: ["string", "null"],
      description:
        "X axis label. Unset names what the axis measures, and an empty string draws no label.",
      default: LINE_DEFAULTS.xlab,
    },
    ylab: {
      type: ["string", "null"],
      description:
        "Y axis label. Unset names what the axis measures, and an empty string draws no label.",
      default: LINE_DEFAULTS.ylab,
    },
    margin_top: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Top margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: LINE_DEFAULTS.margin_top,
    },
    margin_right: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Right margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: LINE_DEFAULTS.margin_right,
    },
    margin_bottom: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Bottom margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: LINE_DEFAULTS.margin_bottom,
    },
    margin_left: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Left margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: LINE_DEFAULTS.margin_left,
    },
  },
  network: {
    title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Chart title. Unset draws none.",
      default: NETWORK_DEFAULTS.title,
    },
    directed: {
      type: "boolean",
      description: "Treat the matrix as directed.",
      default: NETWORK_DEFAULTS.directed,
    },
    threshold: {
      type: ["number", "null"],
      description: "Drop edges weaker than this. Unset keeps every edge.",
      default: NETWORK_DEFAULTS.threshold,
    },
    self_loops: {
      type: "boolean",
      description: "Keep self-edges.",
      default: NETWORK_DEFAULTS.self_loops,
    },
    layout: {
      type: "string",
      enum: ["force", "circular", "circlepack", "random"],
      minLength: 1,
      description: "Layout algorithm. 'force' is ForceAtlas2.",
      default: NETWORK_DEFAULTS.layout,
    },
    seed: {
      type: "integer",
      minimum: 0,
      description:
        "Seed of the random number generator behind community detection, the force layout's starting positions, and the random layout.",
      default: NETWORK_DEFAULTS.seed,
    },
    cluster_resolution: {
      type: "number",
      minimum: 0,
      description: "Community-detection resolution. Higher values find more, smaller communities.",
      default: NETWORK_DEFAULTS.cluster_resolution,
    },
    scale_by_degree: {
      type: "boolean",
      description: "Size nodes by their degree.",
      default: NETWORK_DEFAULTS.scale_by_degree,
    },
    color_by_group: {
      type: "boolean",
      description: "Color nodes by detected community.",
      default: NETWORK_DEFAULTS.color_by_group,
    },
    blend_edges: {
      type: "boolean",
      description: "Color each edge as the mean of its two nodes' colors instead of by sign.",
      default: NETWORK_DEFAULTS.blend_edges,
    },
    show_labels: {
      type: "boolean",
      description: "Draw node labels.",
      default: NETWORK_DEFAULTS.show_labels,
    },
    node_size: {
      type: "number",
      minimum: 0,
      description: "Base node size.",
      default: NETWORK_DEFAULTS.node_size,
    },
    edge_scale: {
      type: "number",
      minimum: 0,
      description: "Edge width multiplier.",
      default: NETWORK_DEFAULTS.edge_scale,
    },
    node_opacity: {
      type: "number",
      minimum: 0,
      maximum: 1,
      description: "Node opacity.",
      default: NETWORK_DEFAULTS.node_opacity,
    },
    edge_opacity: {
      type: "number",
      minimum: 0,
      maximum: 1,
      description: "Edge opacity.",
      default: NETWORK_DEFAULTS.edge_opacity,
    },
    palette: {
      type: ["array", "null"],
      items: { type: "string", minLength: 1 },
      minItems: 1,
      description: "Community colors, overriding the theme palette. Unset uses the theme's.",
      default: NETWORK_DEFAULTS.palette,
    },
    node_color: {
      type: ["string", "null"],
      minLength: 1,
      description:
        "Node color when not colored by group. Unset uses the first color of the palette.",
      default: NETWORK_DEFAULTS.node_color,
    },
    positive_color: {
      type: ["string", "null"],
      minLength: 1,
      description: "Color for positive-weight edges. Unset uses the theme's positive color.",
      default: NETWORK_DEFAULTS.positive_color,
    },
    negative_color: {
      type: ["string", "null"],
      minLength: 1,
      description: "Color for negative-weight edges. Unset uses the theme's negative color.",
      default: NETWORK_DEFAULTS.negative_color,
    },
  },
  pairs: {
    title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Chart title. Unset draws none.",
      default: PAIRS_DEFAULTS.title,
    },
    legend_position: {
      type: "string",
      enum: [
        "top",
        "bottom",
        "left",
        "right",
        "top-left",
        "top-right",
        "bottom-left",
        "bottom-right",
      ],
      minLength: 1,
      description: "Legend anchor: an edge or corner of the plotting area.",
      default: PAIRS_DEFAULTS.legend_position,
    },
    legend_placement: {
      type: "string",
      enum: ["outside", "inside"],
      minLength: 1,
      description: "Place the legend outside or inside the plotting area.",
      default: PAIRS_DEFAULTS.legend_placement,
    },
    legend_orientation: {
      type: ["string", "null"],
      enum: ["horizontal", "vertical", null],
      minLength: 1,
      description:
        "Entries of the legend in rows (horizontal) or in a column (vertical), and the direction of a color scale's bar. Unset follows the position: vertical at the left or right, horizontal elsewhere. The keys of a scatter chart follow the position.",
      default: PAIRS_DEFAULTS.legend_orientation,
    },
    legend_title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Legend title. Unset draws no title.",
      default: PAIRS_DEFAULTS.legend_title,
    },
    show_x_grid: {
      type: ["boolean", "null"],
      description:
        "Draw the gridlines at the ticks of the x axis. Unset follows the type of the axis: drawn for numbers, and not for categories or times.",
      default: PAIRS_DEFAULTS.show_x_grid,
    },
    show_y_grid: {
      type: ["boolean", "null"],
      description:
        "Draw the gridlines at the ticks of the y axis. Unset follows the type of the axis: drawn for numbers, and not for categories or times.",
      default: PAIRS_DEFAULTS.show_y_grid,
    },
    variables: {
      type: ["array", "null"],
      items: { type: "string", minLength: 1 },
      minItems: 1,
      description:
        "Columns to draw, one row and one column of cells each. Unset draws every column other than group.",
      default: PAIRS_DEFAULTS.variables,
    },
    group: {
      type: ["string", "null"],
      minLength: 1,
      description: "Column whose levels color the scatterplots, densities, and correlations.",
      default: PAIRS_DEFAULTS.group,
    },
    upper_panel: {
      type: "string",
      enum: ["association", "mirror"],
      minLength: 1,
      description:
        "Cells above the diagonal: the association of the two variables, or the cells below the diagonal mirrored.",
      default: PAIRS_DEFAULTS.upper_panel,
    },
    cor_method: {
      type: "string",
      enum: ["pearson", "spearman", "kendall"],
      minLength: 1,
      description: "Correlation coefficient of two numeric variables.",
      default: PAIRS_DEFAULTS.cor_method,
    },
    point_size: {
      type: "number",
      exclusiveMinimum: 0,
      description: "Symbol diameter in pixels.",
      default: PAIRS_DEFAULTS.point_size,
    },
    point_alpha: {
      type: ["number", "null"],
      minimum: 0,
      maximum: 1,
      description: "Point opacity. Unset sets it from the number of rows drawn.",
      default: PAIRS_DEFAULTS.point_alpha,
    },
    palette: {
      type: ["array", "null"],
      items: { type: "string", minLength: 1 },
      minItems: 1,
      description: "Group colors, overriding the theme palette. Unset uses the theme's.",
      default: PAIRS_DEFAULTS.palette,
    },
    pad: {
      type: "number",
      minimum: 0,
      description: "Fraction of the data range each axis extends by.",
      default: PAIRS_DEFAULTS.pad,
    },
    margin_top: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Top margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: PAIRS_DEFAULTS.margin_top,
    },
    margin_right: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Right margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: PAIRS_DEFAULTS.margin_right,
    },
    margin_bottom: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Bottom margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: PAIRS_DEFAULTS.margin_bottom,
    },
    margin_left: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Left margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: PAIRS_DEFAULTS.margin_left,
    },
  },
  pie: {
    title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Chart title. Unset draws none.",
      default: PIE_DEFAULTS.title,
    },
    legend_position: {
      type: "string",
      enum: [
        "top",
        "bottom",
        "left",
        "right",
        "top-left",
        "top-right",
        "bottom-left",
        "bottom-right",
      ],
      minLength: 1,
      description: "Legend anchor: an edge or corner of the plotting area.",
      default: PIE_DEFAULTS.legend_position,
    },
    legend_placement: {
      type: "string",
      enum: ["outside", "inside"],
      minLength: 1,
      description: "Place the legend outside or inside the plotting area.",
      default: PIE_DEFAULTS.legend_placement,
    },
    legend_orientation: {
      type: ["string", "null"],
      enum: ["horizontal", "vertical", null],
      minLength: 1,
      description:
        "Entries of the legend in rows (horizontal) or in a column (vertical), and the direction of a color scale's bar. Unset follows the position: vertical at the left or right, horizontal elsewhere. The keys of a scatter chart follow the position.",
      default: PIE_DEFAULTS.legend_orientation,
    },
    legend_title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Legend title. Unset draws no title.",
      default: PIE_DEFAULTS.legend_title,
    },
    values: {
      type: ["string", "null"],
      minLength: 1,
      description: "Column holding the slice values.",
      default: PIE_DEFAULTS.values,
    },
    labels: {
      type: ["string", "null"],
      minLength: 1,
      description: "Column holding the slice labels.",
      default: PIE_DEFAULTS.labels,
    },
    label_format: {
      type: "string",
      enum: ["name", "value", "percent", "name_value", "name_percent"],
      minLength: 1,
      description: "What the label of a slice holds.",
      default: PIE_DEFAULTS.label_format,
    },
    percent_digits: {
      type: "integer",
      minimum: 0,
      maximum: 6,
      description: "Decimal places of the percents.",
      default: PIE_DEFAULTS.percent_digits,
    },
    show_labels: {
      type: "boolean",
      description: "Whether each slice carries its label.",
      default: PIE_DEFAULTS.show_labels,
    },
    rose_type: {
      type: ["string", "null"],
      enum: ["radius", "area", null],
      minLength: 1,
      description: "Draw as a Nightingale rose chart. Unset draws a plain pie.",
      default: PIE_DEFAULTS.rose_type,
    },
    radius: {
      type: "string",
      minLength: 1,
      description: "Outer radius, as a CSS length or percentage.",
      default: PIE_DEFAULTS.radius,
    },
    inner_radius: {
      type: ["string", "null"],
      minLength: 1,
      description:
        "Inner radius of a donut, as a CSS length or percentage. Unset draws a full pie.",
      default: PIE_DEFAULTS.inner_radius,
    },
    palette: {
      type: ["array", "null"],
      items: { type: "string", minLength: 1 },
      minItems: 1,
      description: "Slice colors, overriding the theme palette. Unset uses the theme's.",
      default: PIE_DEFAULTS.palette,
    },
  },
  pr: {
    title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Chart title. Unset draws none.",
      default: PR_DEFAULTS.title,
    },
    legend_position: {
      type: "string",
      enum: [
        "top",
        "bottom",
        "left",
        "right",
        "top-left",
        "top-right",
        "bottom-left",
        "bottom-right",
      ],
      minLength: 1,
      description: "Legend anchor: an edge or corner of the plotting area.",
      default: PR_DEFAULTS.legend_position,
    },
    legend_placement: {
      type: "string",
      enum: ["outside", "inside"],
      minLength: 1,
      description: "Place the legend outside or inside the plotting area.",
      default: PR_DEFAULTS.legend_placement,
    },
    legend_orientation: {
      type: ["string", "null"],
      enum: ["horizontal", "vertical", null],
      minLength: 1,
      description:
        "Entries of the legend in rows (horizontal) or in a column (vertical), and the direction of a color scale's bar. Unset follows the position: vertical at the left or right, horizontal elsewhere. The keys of a scatter chart follow the position.",
      default: PR_DEFAULTS.legend_orientation,
    },
    legend_title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Legend title. Unset draws no title.",
      default: PR_DEFAULTS.legend_title,
    },
    show_x_grid: {
      type: ["boolean", "null"],
      description:
        "Draw the gridlines at the ticks of the x axis. Unset follows the type of the axis: drawn for numbers, and not for categories or times.",
      default: PR_DEFAULTS.show_x_grid,
    },
    show_y_grid: {
      type: ["boolean", "null"],
      description:
        "Draw the gridlines at the ticks of the y axis. Unset follows the type of the axis: drawn for numbers, and not for categories or times.",
      default: PR_DEFAULTS.show_y_grid,
    },
    caption: {
      type: ["string", "null"],
      minLength: 1,
      description:
        "Text drawn below the plot, at the left, wrapped to the chart's width. Unset draws no caption.",
      default: PR_DEFAULTS.caption,
    },
    recall: {
      type: "string",
      minLength: 1,
      description: "Column containing recall values.",
      default: PR_DEFAULTS.recall,
    },
    precision: {
      type: "string",
      minLength: 1,
      description: "Column containing precision values.",
      default: PR_DEFAULTS.precision,
    },
    ap: {
      type: ["string", "null"],
      minLength: 1,
      description:
        "Optional supplied average precision column; unset computes it from the supplied vertices.",
      default: PR_DEFAULTS.ap,
    },
    prevalence: {
      type: ["string", "null"],
      minLength: 1,
      description: "Optional positive-class prevalence column, constant within each curve.",
      default: PR_DEFAULTS.prevalence,
    },
    class_label: {
      type: ["string", "null"],
      minLength: 1,
      description: "Optional positive-class label column.",
      default: PR_DEFAULTS.class_label,
    },
    split: {
      type: ["string", "null"],
      minLength: 1,
      description: "Optional sample or model label column.",
      default: PR_DEFAULTS.split,
    },
    fold: {
      type: ["string", "null"],
      minLength: 1,
      description: "Optional resample column; aggregate identifies pooled curves.",
      default: PR_DEFAULTS.fold,
    },
    omitted: {
      type: ["string", "null"],
      minLength: 1,
      description: "Optional omitted-observation count column, constant within each curve.",
      default: PR_DEFAULTS.omitted,
    },
    variant: {
      type: "string",
      enum: ["aggregate", "per_resample"],
      minLength: 1,
      description: "Draw pooled curves or separate resample curves.",
      default: PR_DEFAULTS.variant,
    },
    digits: {
      type: "integer",
      minimum: 0,
      maximum: 8,
      description: "Decimal places for average precision labels and tooltip values.",
      default: PR_DEFAULTS.digits,
    },
    baseline: {
      type: "boolean",
      description: "Show the prevalence baseline of each curve group.",
      default: PR_DEFAULTS.baseline,
    },
    palette: {
      type: ["array", "null"],
      items: { type: "string", minLength: 1 },
      minItems: 1,
      description: "Group colors; unset uses the chart theme.",
      default: PR_DEFAULTS.palette,
    },
    legend: {
      type: "boolean",
      description: "Show group labels and average precision summaries.",
      default: PR_DEFAULTS.legend,
    },
    square: {
      type: "boolean",
      description: "Keep the plotting grid square.",
      default: PR_DEFAULTS.square,
    },
    line_width: {
      type: "number",
      exclusiveMinimum: 0,
      description: "Curve stroke width in pixels.",
      default: PR_DEFAULTS.line_width,
    },
    fold_opacity: {
      type: "number",
      minimum: 0,
      maximum: 1,
      description: "Opacity of individual resample curves.",
      default: PR_DEFAULTS.fold_opacity,
    },
    xlab: {
      type: "string",
      minLength: 1,
      description: "Horizontal axis label.",
      default: PR_DEFAULTS.xlab,
    },
    ylab: {
      type: "string",
      minLength: 1,
      description: "Vertical axis label.",
      default: PR_DEFAULTS.ylab,
    },
  },
  radar: {
    title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Chart title. Unset draws none.",
      default: RADAR_DEFAULTS.title,
    },
    legend_position: {
      type: "string",
      enum: [
        "top",
        "bottom",
        "left",
        "right",
        "top-left",
        "top-right",
        "bottom-left",
        "bottom-right",
      ],
      minLength: 1,
      description: "Legend anchor: an edge or corner of the plotting area.",
      default: RADAR_DEFAULTS.legend_position,
    },
    legend_placement: {
      type: "string",
      enum: ["outside", "inside"],
      minLength: 1,
      description: "Place the legend outside or inside the plotting area.",
      default: RADAR_DEFAULTS.legend_placement,
    },
    legend_orientation: {
      type: ["string", "null"],
      enum: ["horizontal", "vertical", null],
      minLength: 1,
      description:
        "Entries of the legend in rows (horizontal) or in a column (vertical), and the direction of a color scale's bar. Unset follows the position: vertical at the left or right, horizontal elsewhere. The keys of a scatter chart follow the position.",
      default: RADAR_DEFAULTS.legend_orientation,
    },
    legend_title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Legend title. Unset draws no title.",
      default: RADAR_DEFAULTS.legend_title,
    },
    indicators: {
      type: ["array", "null"],
      items: { type: "string", minLength: 1 },
      minItems: 1,
      description: "Numeric columns, one axis each, clockwise from the top.",
      default: RADAR_DEFAULTS.indicators,
    },
    group: {
      type: ["string", "null"],
      minLength: 1,
      description: "Column whose values name the series. Unset draws one series of every row.",
      default: RADAR_DEFAULTS.group,
    },
    aggregate: {
      type: "string",
      enum: ["none", "sum", "mean", "median"],
      minLength: 1,
      description:
        "How the values of the rows of one series combine: none requires one row per series.",
      default: RADAR_DEFAULTS.aggregate,
    },
    area_opacity: {
      type: "number",
      minimum: 0,
      maximum: 1,
      description: "Fill opacity of each polygon.",
      default: RADAR_DEFAULTS.area_opacity,
    },
    line_width: {
      type: "number",
      minimum: 0,
      description: "Polygon line width in pixels.",
      default: RADAR_DEFAULTS.line_width,
    },
    palette: {
      type: ["array", "null"],
      items: { type: "string", minLength: 1 },
      minItems: 1,
      description: "Series colors, overriding the theme palette. Unset uses the theme's.",
      default: RADAR_DEFAULTS.palette,
    },
  },
  roc: {
    title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Chart title. Unset draws none.",
      default: ROC_DEFAULTS.title,
    },
    legend_position: {
      type: "string",
      enum: [
        "top",
        "bottom",
        "left",
        "right",
        "top-left",
        "top-right",
        "bottom-left",
        "bottom-right",
      ],
      minLength: 1,
      description: "Legend anchor: an edge or corner of the plotting area.",
      default: ROC_DEFAULTS.legend_position,
    },
    legend_placement: {
      type: "string",
      enum: ["outside", "inside"],
      minLength: 1,
      description: "Place the legend outside or inside the plotting area.",
      default: ROC_DEFAULTS.legend_placement,
    },
    legend_orientation: {
      type: ["string", "null"],
      enum: ["horizontal", "vertical", null],
      minLength: 1,
      description:
        "Entries of the legend in rows (horizontal) or in a column (vertical), and the direction of a color scale's bar. Unset follows the position: vertical at the left or right, horizontal elsewhere. The keys of a scatter chart follow the position.",
      default: ROC_DEFAULTS.legend_orientation,
    },
    legend_title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Legend title. Unset draws no title.",
      default: ROC_DEFAULTS.legend_title,
    },
    show_x_grid: {
      type: ["boolean", "null"],
      description:
        "Draw the gridlines at the ticks of the x axis. Unset follows the type of the axis: drawn for numbers, and not for categories or times.",
      default: ROC_DEFAULTS.show_x_grid,
    },
    show_y_grid: {
      type: ["boolean", "null"],
      description:
        "Draw the gridlines at the ticks of the y axis. Unset follows the type of the axis: drawn for numbers, and not for categories or times.",
      default: ROC_DEFAULTS.show_y_grid,
    },
    caption: {
      type: ["string", "null"],
      minLength: 1,
      description:
        "Text drawn below the plot, at the left, wrapped to the chart's width. Unset draws no caption.",
      default: ROC_DEFAULTS.caption,
    },
    fpr: {
      type: "string",
      minLength: 1,
      description: "Column containing false positive rates.",
      default: ROC_DEFAULTS.fpr,
    },
    tpr: {
      type: "string",
      minLength: 1,
      description: "Column containing true positive rates.",
      default: ROC_DEFAULTS.tpr,
    },
    auc: {
      type: ["string", "null"],
      minLength: 1,
      description: "Optional supplied AUC column; unset integrates the supplied vertices.",
      default: ROC_DEFAULTS.auc,
    },
    class_label: {
      type: ["string", "null"],
      minLength: 1,
      description: "Optional positive-class label column.",
      default: ROC_DEFAULTS.class_label,
    },
    split: {
      type: ["string", "null"],
      minLength: 1,
      description: "Optional sample or model label column.",
      default: ROC_DEFAULTS.split,
    },
    fold: {
      type: ["string", "null"],
      minLength: 1,
      description: "Optional resample column; aggregate identifies pooled curves.",
      default: ROC_DEFAULTS.fold,
    },
    omitted: {
      type: ["string", "null"],
      minLength: 1,
      description: "Optional omitted-observation count column, constant within each curve.",
      default: ROC_DEFAULTS.omitted,
    },
    variant: {
      type: "string",
      enum: ["aggregate", "per_resample"],
      minLength: 1,
      description: "Draw pooled curves or separate resample curves.",
      default: ROC_DEFAULTS.variant,
    },
    digits: {
      type: "integer",
      minimum: 0,
      maximum: 8,
      description: "Decimal places for AUC labels and tooltip values.",
      default: ROC_DEFAULTS.digits,
    },
    diagonal: {
      type: "boolean",
      description: "Show an independent chance diagonal.",
      default: ROC_DEFAULTS.diagonal,
    },
    diagonal_color: {
      type: ["string", "null"],
      minLength: 1,
      description: "Chance-line color. Unset uses the theme's neutral color.",
      default: ROC_DEFAULTS.diagonal_color,
    },
    palette: {
      type: ["array", "null"],
      items: { type: "string", minLength: 1 },
      minItems: 1,
      description: "Group colors; unset uses the chart theme.",
      default: ROC_DEFAULTS.palette,
    },
    legend: {
      type: "boolean",
      description: "Show group labels and AUC summaries.",
      default: ROC_DEFAULTS.legend,
    },
    square: {
      type: "boolean",
      description: "Keep the plotting grid square.",
      default: ROC_DEFAULTS.square,
    },
    line_width: {
      type: "number",
      exclusiveMinimum: 0,
      description: "Curve stroke width in pixels.",
      default: ROC_DEFAULTS.line_width,
    },
    fold_opacity: {
      type: "number",
      minimum: 0,
      maximum: 1,
      description: "Opacity of individual resample curves.",
      default: ROC_DEFAULTS.fold_opacity,
    },
    xlab: {
      type: "string",
      minLength: 1,
      description: "Horizontal axis label.",
      default: ROC_DEFAULTS.xlab,
    },
    ylab: {
      type: "string",
      minLength: 1,
      description: "Vertical axis label.",
      default: ROC_DEFAULTS.ylab,
    },
  },
  sankey: {
    title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Chart title. Unset draws none.",
      default: SANKEY_DEFAULTS.title,
    },
    source: {
      type: "string",
      minLength: 1,
      description: "Column naming each link's source node.",
      default: SANKEY_DEFAULTS.source,
    },
    target: {
      type: "string",
      minLength: 1,
      description: "Column naming each link's target node.",
      default: SANKEY_DEFAULTS.target,
    },
    value: {
      type: "string",
      minLength: 1,
      description: "Column holding each link's magnitude.",
      default: SANKEY_DEFAULTS.value,
    },
    orientation: {
      type: "string",
      enum: ["horizontal", "vertical"],
      minLength: 1,
      description: "Layout direction.",
      default: SANKEY_DEFAULTS.orientation,
    },
    node_align: {
      type: ["string", "null"],
      enum: ["left", "right", "justify", null],
      minLength: 1,
      description:
        "How nodes are aligned along the flow. Unset stretches the flow over the whole extent.",
      default: SANKEY_DEFAULTS.node_align,
    },
    node_width: {
      type: ["number", "null"],
      minimum: 0,
      description: "Node thickness in pixels. Unset is 20.",
      default: SANKEY_DEFAULTS.node_width,
    },
    node_gap: {
      type: ["number", "null"],
      minimum: 0,
      description: "Gap between nodes in pixels. Unset is 8.",
      default: SANKEY_DEFAULTS.node_gap,
    },
    palette: {
      type: ["array", "null"],
      items: { type: "string", minLength: 1 },
      minItems: 1,
      description: "Node colors, overriding the theme palette. Unset uses the theme's.",
      default: SANKEY_DEFAULTS.palette,
    },
    link_color: {
      type: "string",
      minLength: 1,
      description:
        "Link color: 'gradient' from the source node's color to the target's, 'source', 'target', or a color.",
      default: SANKEY_DEFAULTS.link_color,
    },
    link_opacity: {
      type: "number",
      minimum: 0,
      maximum: 1,
      description: "Link opacity.",
      default: SANKEY_DEFAULTS.link_opacity,
    },
    label_font_size: {
      type: "number",
      exclusiveMinimum: 0,
      description: "Node label font size in pixels.",
      default: SANKEY_DEFAULTS.label_font_size,
    },
    margin_top: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Top margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: SANKEY_DEFAULTS.margin_top,
    },
    margin_right: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Right margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: SANKEY_DEFAULTS.margin_right,
    },
    margin_bottom: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Bottom margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: SANKEY_DEFAULTS.margin_bottom,
    },
    margin_left: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Left margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: SANKEY_DEFAULTS.margin_left,
    },
  },
  scatter: {
    title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Chart title. Unset draws none.",
      default: SCATTER_DEFAULTS.title,
    },
    legend_position: {
      type: "string",
      enum: [
        "top",
        "bottom",
        "left",
        "right",
        "top-left",
        "top-right",
        "bottom-left",
        "bottom-right",
      ],
      minLength: 1,
      description: "Legend anchor: an edge or corner of the plotting area.",
      default: SCATTER_DEFAULTS.legend_position,
    },
    legend_placement: {
      type: "string",
      enum: ["outside", "inside"],
      minLength: 1,
      description: "Place the legend outside or inside the plotting area.",
      default: SCATTER_DEFAULTS.legend_placement,
    },
    legend_orientation: {
      type: ["string", "null"],
      enum: ["horizontal", "vertical", null],
      minLength: 1,
      description:
        "Entries of the legend in rows (horizontal) or in a column (vertical), and the direction of a color scale's bar. Unset follows the position: vertical at the left or right, horizontal elsewhere. The keys of a scatter chart follow the position.",
      default: SCATTER_DEFAULTS.legend_orientation,
    },
    legend_title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Legend title. Unset draws no title.",
      default: SCATTER_DEFAULTS.legend_title,
    },
    show_x_grid: {
      type: ["boolean", "null"],
      description:
        "Draw the gridlines at the ticks of the x axis. Unset follows the type of the axis: drawn for numbers, and not for categories or times.",
      default: SCATTER_DEFAULTS.show_x_grid,
    },
    show_y_grid: {
      type: ["boolean", "null"],
      description:
        "Draw the gridlines at the ticks of the y axis. Unset follows the type of the axis: drawn for numbers, and not for categories or times.",
      default: SCATTER_DEFAULTS.show_y_grid,
    },
    caption: {
      type: ["string", "null"],
      minLength: 1,
      description:
        "Text drawn below the plot, at the left, wrapped to the chart's width. Unset draws no caption.",
      default: SCATTER_DEFAULTS.caption,
    },
    fit: {
      type: ["string", "null"],
      minLength: 1,
      description:
        "Model fitted to each series: glm, polynomial, loess, gam, or an rtemis supervised learning algorithm name. Unset draws no fit.",
      default: SCATTER_DEFAULTS.fit,
    },
    fit_params: {
      type: ["object", "null"],
      propertyNames: { minLength: 1 },
      additionalProperties: {},
      minProperties: 1,
      description:
        "Arguments of the model: degree for polynomial, span for loess, k and engine (mgcv, pygam, statsmodels) for gam, those of the generalized linear model for glm, or the hyperparameters of an rtemis algorithm. Unset uses the model's defaults.",
      default: SCATTER_DEFAULTS.fit_params,
    },
    fit_per_group: {
      type: "boolean",
      description: "Fit each series. False fits one curve over every group of a y column.",
      default: SCATTER_DEFAULTS.fit_per_group,
    },
    se: {
      type: "boolean",
      description: "Shade the confidence interval of the fit.",
      default: SCATTER_DEFAULTS.se,
    },
    se_times: {
      type: ["number", "null"],
      minimum: 0,
      description:
        "Multiplier of the standard error bounding the interval. Unset gives the pointwise 95% confidence interval.",
      default: SCATTER_DEFAULTS.se_times,
    },
    rsq: {
      type: "boolean",
      description: "Add each fit's R-squared to its legend entry.",
      default: SCATTER_DEFAULTS.rsq,
    },
    n_fit: {
      type: "integer",
      minimum: 2,
      description: "Points each fitted curve is evaluated at.",
      default: SCATTER_DEFAULTS.n_fit,
    },
    fit_alpha: {
      type: "number",
      minimum: 0,
      maximum: 1,
      description: "Opacity of the interval.",
      default: SCATTER_DEFAULTS.fit_alpha,
    },
    fit_name: {
      type: ["string", "null"],
      minLength: 1,
      description: "Text added to the legend entry of each fitted series.",
      default: SCATTER_DEFAULTS.fit_name,
    },
    x: {
      type: ["string", "null"],
      minLength: 1,
      description: "Column drawn on the x axis: numeric, or a date or date-time.",
      default: SCATTER_DEFAULTS.x,
    },
    y: {
      type: ["array", "null"],
      items: { type: "string", minLength: 1 },
      minItems: 1,
      description: "Numeric columns drawn on the y axis, one series each.",
      default: SCATTER_DEFAULTS.y,
    },
    size: {
      type: ["string", "null"],
      minLength: 1,
      description:
        "Nonnegative numeric column that sets each symbol's area in proportion to its value.",
      default: SCATTER_DEFAULTS.size,
    },
    group: {
      type: ["string", "null"],
      minLength: 1,
      description: "Column to group and color points by.",
      default: SCATTER_DEFAULTS.group,
    },
    color: {
      type: ["string", "null"],
      minLength: 1,
      description: "Numeric column mapped to a continuous color scale. Excludes group.",
      default: SCATTER_DEFAULTS.color,
    },
    hover: {
      type: ["string", "null"],
      minLength: 1,
      description: "Column containing literal observation tooltip labels.",
      default: SCATTER_DEFAULTS.hover,
    },
    rug: {
      type: "boolean",
      description: "Show marginal marks on both axes.",
      default: SCATTER_DEFAULTS.rug,
    },
    diagonal: {
      type: "boolean",
      description: "Draw the identity line within the axis limits.",
      default: SCATTER_DEFAULTS.diagonal,
    },
    diagonal_color: {
      type: ["string", "null"],
      minLength: 1,
      description: "Identity-line color. Unset uses a neutral gray.",
      default: SCATTER_DEFAULTS.diagonal_color,
    },
    zoom: {
      type: "boolean",
      description:
        "Enable Shift+wheel zoom, drag panning, and box-zoom controls on both axes. Square or equally scaled plots omit box zoom.",
      default: SCATTER_DEFAULTS.zoom,
    },
    color_scale_type: {
      type: "string",
      enum: ["sequential", "diverging"],
      minLength: 1,
      description:
        "Color scale of color: sequential from the lowest to the highest value, or diverging, centered on zero.",
      default: SCATTER_DEFAULTS.color_scale_type,
    },
    colormap: {
      type: ["array", "null"],
      items: { type: "string", minLength: 1 },
      minItems: 1,
      description:
        "Name of a color scheme (magma, inferno, plasma, viridis, cividis, rocket, mako, turbo), or two or more colors of the color scale, low to high. Unset uses the theme's sign colors.",
      default: SCATTER_DEFAULTS.colormap,
    },
    reverse_colormap: {
      type: "boolean",
      description: "Reverse the color scale, one from the theme as well.",
      default: SCATTER_DEFAULTS.reverse_colormap,
    },
    color_title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Title of the color scale. Unset uses the color column's name.",
      default: SCATTER_DEFAULTS.color_title,
    },
    size_title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Title of the size key. Unset uses the size column's name.",
      default: SCATTER_DEFAULTS.size_title,
    },
    point_size: {
      type: "number",
      exclusiveMinimum: 0,
      description:
        "Symbol diameter in pixels of points without size; with size, the largest value's symbol is five times it across.",
      default: SCATTER_DEFAULTS.point_size,
    },
    point_alpha: {
      type: ["number", "null"],
      minimum: 0,
      maximum: 1,
      description:
        "Point opacity. Unset sets it from the number of points drawn, so that overlapping points stay visible.",
      default: SCATTER_DEFAULTS.point_alpha,
    },
    palette: {
      type: ["array", "null"],
      items: { type: "string", minLength: 1 },
      minItems: 1,
      description: "Series colors, overriding the theme palette. Unset uses the theme's.",
      default: SCATTER_DEFAULTS.palette,
    },
    square: {
      type: "boolean",
      description:
        "Draw the plotting box square: equal height and width in pixels, excluding axis labels and margins.",
      default: SCATTER_DEFAULTS.square,
    },
    equal_axes: {
      type: "boolean",
      description:
        "Give one data unit the same size in pixels on both axes. In a square plotting box, both axes span the same interval.",
      default: SCATTER_DEFAULTS.equal_axes,
    },
    pad: {
      type: "number",
      minimum: 0,
      description:
        "Fraction of the data range to extend each axis by when the limits are not given.",
      default: SCATTER_DEFAULTS.pad,
    },
    xlim: {
      type: ["array", "null"],
      items: { type: ["number", "null"] },
      minItems: 2,
      maxItems: 2,
      contains: { type: "number" },
      description:
        "X axis limits. Unset derives them from the data. An end of null follows the data.",
      default: SCATTER_DEFAULTS.xlim,
    },
    ylim: {
      type: ["array", "null"],
      items: { type: ["number", "null"] },
      minItems: 2,
      maxItems: 2,
      contains: { type: "number" },
      description:
        "Y axis limits. Unset derives them from the data. An end of null follows the data.",
      default: SCATTER_DEFAULTS.ylim,
    },
    xlab: {
      type: ["string", "null"],
      description:
        "X axis label. Unset names what the axis measures, and an empty string draws no label.",
      default: SCATTER_DEFAULTS.xlab,
    },
    ylab: {
      type: ["string", "null"],
      description:
        "Y axis label. Unset names what the axis measures, and an empty string draws no label.",
      default: SCATTER_DEFAULTS.ylab,
    },
    margin_top: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Top margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: SCATTER_DEFAULTS.margin_top,
    },
    margin_right: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Right margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: SCATTER_DEFAULTS.margin_right,
    },
    margin_bottom: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Bottom margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: SCATTER_DEFAULTS.margin_bottom,
    },
    margin_left: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Left margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: SCATTER_DEFAULTS.margin_left,
    },
  },
  scatter3d: {
    title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Chart title. Unset draws none.",
      default: SCATTER3D_DEFAULTS.title,
    },
    show_x_grid: {
      type: ["boolean", "null"],
      description:
        "Draw the gridlines at the ticks of the x axis. Unset follows the type of the axis: drawn for numbers, and not for categories or times.",
      default: SCATTER3D_DEFAULTS.show_x_grid,
    },
    show_y_grid: {
      type: ["boolean", "null"],
      description:
        "Draw the gridlines at the ticks of the y axis. Unset follows the type of the axis: drawn for numbers, and not for categories or times.",
      default: SCATTER3D_DEFAULTS.show_y_grid,
    },
    show_z_grid: {
      type: ["boolean", "null"],
      description:
        "Draw the gridlines at the ticks of the z axis. Unset follows the type of the axis: drawn for numbers, and not for categories or times.",
      default: SCATTER3D_DEFAULTS.show_z_grid,
    },
    xlim: {
      type: ["array", "null"],
      items: { type: ["number", "null"] },
      minItems: 2,
      maxItems: 2,
      contains: { type: "number" },
      description:
        "X axis limits. Unset derives them from the data. An end of null follows the data.",
      default: SCATTER3D_DEFAULTS.xlim,
    },
    ylim: {
      type: ["array", "null"],
      items: { type: ["number", "null"] },
      minItems: 2,
      maxItems: 2,
      contains: { type: "number" },
      description:
        "Y axis limits. Unset derives them from the data. An end of null follows the data.",
      default: SCATTER3D_DEFAULTS.ylim,
    },
    zlim: {
      type: ["array", "null"],
      items: { type: ["number", "null"] },
      minItems: 2,
      maxItems: 2,
      contains: { type: "number" },
      description:
        "Z axis limits. Unset derives them from the data. An end of null follows the data.",
      default: SCATTER3D_DEFAULTS.zlim,
    },
    x: {
      type: ["string", "null"],
      minLength: 1,
      description: "Column of x values.",
      default: SCATTER3D_DEFAULTS.x,
    },
    y: {
      type: ["string", "null"],
      minLength: 1,
      description: "Column of y values.",
      default: SCATTER3D_DEFAULTS.y,
    },
    z: {
      type: ["string", "null"],
      minLength: 1,
      description: "Column of z values.",
      default: SCATTER3D_DEFAULTS.z,
    },
    group: {
      type: ["string", "null"],
      minLength: 1,
      description: "Column whose values split the observations into one series per group.",
      default: SCATTER3D_DEFAULTS.group,
    },
    alpha: {
      type: "number",
      minimum: -80,
      maximum: 80,
      description: "Camera elevation in degrees.",
      default: SCATTER3D_DEFAULTS.alpha,
    },
    beta: {
      type: "number",
      minimum: -180,
      maximum: 180,
      description: "Camera azimuth in degrees.",
      default: SCATTER3D_DEFAULTS.beta,
    },
    projection: {
      type: "string",
      enum: ["perspective", "orthographic"],
      minLength: 1,
      description:
        "Camera projection: perspective scales by camera depth; orthographic keeps parallel lines parallel.",
      default: SCATTER3D_DEFAULTS.projection,
    },
    distance: {
      type: "number",
      minimum: 100,
      maximum: 400,
      description:
        "Perspective camera distance from the center of the 100-unit cube, increased for narrow and portrait layouts.",
      default: SCATTER3D_DEFAULTS.distance,
    },
    view_size: {
      type: "number",
      minimum: 175,
      maximum: 400,
      description: "Orthographic viewing extent for the 100-unit cube.",
      default: SCATTER3D_DEFAULTS.view_size,
    },
    point_size: {
      type: "number",
      maximum: 100,
      exclusiveMinimum: 0,
      description: "Marker diameter in pixels.",
      default: SCATTER3D_DEFAULTS.point_size,
    },
    opacity: {
      type: ["number", "null"],
      minimum: 0,
      maximum: 1,
      description:
        "Point and line opacity. Unset sets it from the number of complete observations, or draws paths alone opaque.",
      default: SCATTER3D_DEFAULTS.opacity,
    },
    mode: {
      type: "string",
      enum: ["points", "lines", "both"],
      minLength: 1,
      description: "Draw points, paths, or both.",
      default: SCATTER3D_DEFAULTS.mode,
    },
    order: {
      type: "string",
      enum: ["input", "x"],
      minLength: 1,
      description: "Order observations within complete path runs.",
      default: SCATTER3D_DEFAULTS.order,
    },
    line_width: {
      type: "number",
      maximum: 100,
      exclusiveMinimum: 0,
      description: "Path width in pixels.",
      default: SCATTER3D_DEFAULTS.line_width,
    },
    xlab: {
      type: ["string", "null"],
      minLength: 1,
      description: "X axis name. Unset uses the name of the x column.",
      default: SCATTER3D_DEFAULTS.xlab,
    },
    ylab: {
      type: ["string", "null"],
      minLength: 1,
      description: "Y axis name. Unset uses the name of the y column.",
      default: SCATTER3D_DEFAULTS.ylab,
    },
    zlab: {
      type: ["string", "null"],
      minLength: 1,
      description: "Z axis name. Unset uses the name of the z column.",
      default: SCATTER3D_DEFAULTS.zlab,
    },
    palette: {
      type: ["array", "null"],
      items: { type: "string", minLength: 1 },
      minItems: 1,
      description: "Group colors, overriding the theme palette. Unset uses the theme's.",
      default: SCATTER3D_DEFAULTS.palette,
    },
    fit: {
      type: ["string", "null"],
      minLength: 1,
      description:
        "Surface of z on x and y to overlay: glm, polynomial, loess, gam, or an rtemis supervised learning algorithm name. Unset draws no surface.",
      default: SCATTER3D_DEFAULTS.fit,
    },
    fit_params: {
      type: ["object", "null"],
      propertyNames: { minLength: 1 },
      additionalProperties: {},
      minProperties: 1,
      description:
        "Arguments of the model: degree for polynomial, span for loess, those of the generalized linear model for glm, those of the additive model for gam, where k sets each smooth's basis dimension, or the hyperparameters of an rtemis algorithm. Unset uses the model's defaults.",
      default: SCATTER3D_DEFAULTS.fit_params,
    },
    fit_per_group: {
      type: "boolean",
      description: "Fit each group. False fits one surface over every group.",
      default: SCATTER3D_DEFAULTS.fit_per_group,
    },
    n_fit: {
      type: "integer",
      minimum: 2,
      description: "Grid points per axis for fitted surfaces.",
      default: SCATTER3D_DEFAULTS.n_fit,
    },
    fit_alpha: {
      type: "number",
      minimum: 0,
      maximum: 1,
      description: "Opacity of fitted surfaces.",
      default: SCATTER3D_DEFAULTS.fit_alpha,
    },
  },
  significance: {
    title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Chart title. Unset draws none.",
      default: SIGNIFICANCE_DEFAULTS.title,
    },
    legend_position: {
      type: "string",
      enum: [
        "top",
        "bottom",
        "left",
        "right",
        "top-left",
        "top-right",
        "bottom-left",
        "bottom-right",
      ],
      minLength: 1,
      description: "Legend anchor: an edge or corner of the plotting area.",
      default: SIGNIFICANCE_DEFAULTS.legend_position,
    },
    legend_placement: {
      type: "string",
      enum: ["outside", "inside"],
      minLength: 1,
      description: "Place the legend outside or inside the plotting area.",
      default: SIGNIFICANCE_DEFAULTS.legend_placement,
    },
    legend_orientation: {
      type: ["string", "null"],
      enum: ["horizontal", "vertical", null],
      minLength: 1,
      description:
        "Entries of the legend in rows (horizontal) or in a column (vertical), and the direction of a color scale's bar. Unset follows the position: vertical at the left or right, horizontal elsewhere. The keys of a scatter chart follow the position.",
      default: SIGNIFICANCE_DEFAULTS.legend_orientation,
    },
    legend_title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Legend title. Unset draws no title.",
      default: SIGNIFICANCE_DEFAULTS.legend_title,
    },
    show_x_grid: {
      type: ["boolean", "null"],
      description:
        "Draw the gridlines at the ticks of the x axis. Unset follows the type of the axis: drawn for numbers, and not for categories or times.",
      default: SIGNIFICANCE_DEFAULTS.show_x_grid,
    },
    show_y_grid: {
      type: ["boolean", "null"],
      description:
        "Draw the gridlines at the ticks of the y axis. Unset follows the type of the axis: drawn for numbers, and not for categories or times.",
      default: SIGNIFICANCE_DEFAULTS.show_y_grid,
    },
    caption: {
      type: ["string", "null"],
      minLength: 1,
      description:
        "Text drawn below the plot, at the left, wrapped to the chart's width. Unset draws no caption.",
      default: SIGNIFICANCE_DEFAULTS.caption,
    },
    view: {
      type: "string",
      enum: ["volcano", "manhattan"],
      minLength: 1,
      description: "Scatter or categorical bar view.",
      default: SIGNIFICANCE_DEFAULTS.view,
    },
    estimate: {
      type: "string",
      minLength: 1,
      description: "Column containing coefficients or other signed effects.",
      default: SIGNIFICANCE_DEFAULTS.estimate,
    },
    p_value: {
      type: "string",
      minLength: 1,
      description: "Column containing unadjusted p-values.",
      default: SIGNIFICANCE_DEFAULTS.p_value,
    },
    label: {
      type: ["string", "null"],
      minLength: 1,
      description: "Outcome-label column. Unset generates row labels.",
      default: SIGNIFICANCE_DEFAULTS.label,
    },
    group: {
      type: ["string", "null"],
      minLength: 1,
      description: "Optional display-group column, independent of significance.",
      default: SIGNIFICANCE_DEFAULTS.group,
    },
    palette: {
      type: ["array", "null"],
      items: { type: "string", minLength: 1 },
      minItems: 1,
      description: "Display-group colors in first-appearance order; unset uses the theme.",
      default: SIGNIFICANCE_DEFAULTS.palette,
    },
    p_adjust_method: {
      type: "string",
      enum: ["holm", "hochberg", "hommel", "bonferroni", "BH", "BY", "fdr", "none"],
      minLength: 1,
      description: "Multiple-testing adjustment method. Adjustment precedes transformation.",
      default: SIGNIFICANCE_DEFAULTS.p_adjust_method,
    },
    n_tests: {
      type: ["integer", "null"],
      minimum: 1,
      description:
        "Hypothesis-family size, at least the number of supplied rows. Unset counts all rows, including missing p-values.",
      default: SIGNIFICANCE_DEFAULTS.n_tests,
    },
    p_transform: {
      type: "string",
      enum: ["neg_log10", "identity", "one_minus"],
      minLength: 1,
      description: "Named display transform of adjusted p-values.",
      default: SIGNIFICANCE_DEFAULTS.p_transform,
    },
    p_thresh: {
      type: "number",
      maximum: 1,
      exclusiveMinimum: 0,
      description: "Significance threshold on adjusted p-values; the comparison is strict.",
      default: SIGNIFICANCE_DEFAULTS.p_thresh,
    },
    x_thresh: {
      type: "number",
      description: "Effect threshold separating low and high significant results.",
      default: SIGNIFICANCE_DEFAULTS.x_thresh,
    },
    zero_cap: {
      type: ["number", "null"],
      exclusiveMinimum: 0,
      description:
        "Finite display height for zero p-values under neg_log10; must exceed all finite heights and the significance reference. Unset computes a cap one unit above their rounded-up maximum.",
      default: SIGNIFICANCE_DEFAULTS.zero_cap,
    },
    annotate_n: {
      type: "integer",
      minimum: 0,
      description:
        "Maximum significant feature labels per side in the volcano view, ranked by raw p-value with input-order ties.",
      default: SIGNIFICANCE_DEFAULTS.annotate_n,
    },
    reference: {
      type: "boolean",
      description:
        "Show the transformed significance threshold and, for volcanoes, the effect threshold.",
      default: SIGNIFICANCE_DEFAULTS.reference,
    },
    legend: {
      type: "boolean",
      description: "Show the nonempty significance groups.",
      default: SIGNIFICANCE_DEFAULTS.legend,
    },
    zoom: {
      type: "boolean",
      description:
        "Enable Shift+wheel zoom and drag panning: on both axes with box-zoom controls for volcano plots, with a slider on the outcome axis for Manhattan plots.",
      default: SIGNIFICANCE_DEFAULTS.zoom,
    },
    negative_color: {
      type: ["string", "null"],
      minLength: 1,
      description:
        "Color for significant effects below x_thresh. Unset uses the theme's negative color.",
      default: SIGNIFICANCE_DEFAULTS.negative_color,
    },
    neutral_color: {
      type: ["string", "null"],
      minLength: 1,
      description:
        "Color for results that are not significant. Unset uses the theme's neutral color.",
      default: SIGNIFICANCE_DEFAULTS.neutral_color,
    },
    positive_color: {
      type: ["string", "null"],
      minLength: 1,
      description:
        "Color for significant effects at or above x_thresh. Unset uses the theme's positive color.",
      default: SIGNIFICANCE_DEFAULTS.positive_color,
    },
    alpha: {
      type: "number",
      minimum: 0,
      maximum: 1,
      description: "Mark opacity.",
      default: SIGNIFICANCE_DEFAULTS.alpha,
    },
    point_size: {
      type: "number",
      exclusiveMinimum: 0,
      description: "Scatter symbol size in pixels.",
      default: SIGNIFICANCE_DEFAULTS.point_size,
    },
    xlab: {
      type: ["string", "null"],
      minLength: 1,
      description:
        "X axis label. Unset names what the axis measures, and an empty string draws no label.",
      default: SIGNIFICANCE_DEFAULTS.xlab,
    },
    ylab: {
      type: ["string", "null"],
      minLength: 1,
      description:
        "Y axis label. Unset names what the axis measures, and an empty string draws no label.",
      default: SIGNIFICANCE_DEFAULTS.ylab,
    },
    xlim: {
      type: ["array", "null"],
      items: { type: ["number", "null"] },
      minItems: 2,
      maxItems: 2,
      contains: { type: "number" },
      description:
        "X axis limits of the volcano view, two increasing numbers. Unset derives them from the data. An end of null follows the data.",
      default: SIGNIFICANCE_DEFAULTS.xlim,
    },
    ylim: {
      type: ["array", "null"],
      items: { type: ["number", "null"] },
      minItems: 2,
      maxItems: 2,
      contains: { type: "number" },
      description:
        "Y axis limits, two increasing numbers. Unset derives them from the data. An end of null follows the data.",
      default: SIGNIFICANCE_DEFAULTS.ylim,
    },
    margin_top: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Top margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: SIGNIFICANCE_DEFAULTS.margin_top,
    },
    margin_right: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Right margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: SIGNIFICANCE_DEFAULTS.margin_right,
    },
    margin_bottom: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Bottom margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: SIGNIFICANCE_DEFAULTS.margin_bottom,
    },
    margin_left: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Left margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: SIGNIFICANCE_DEFAULTS.margin_left,
    },
  },
  spectrogram: {
    title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Chart title. Unset draws none.",
      default: SPECTROGRAM_DEFAULTS.title,
    },
    legend_position: {
      type: "string",
      enum: [
        "top",
        "bottom",
        "left",
        "right",
        "top-left",
        "top-right",
        "bottom-left",
        "bottom-right",
      ],
      minLength: 1,
      description: "Legend anchor: an edge or corner of the plotting area.",
      default: SPECTROGRAM_DEFAULTS.legend_position,
    },
    legend_placement: {
      type: "string",
      enum: ["outside", "inside"],
      minLength: 1,
      description: "Place the legend outside or inside the plotting area.",
      default: SPECTROGRAM_DEFAULTS.legend_placement,
    },
    legend_orientation: {
      type: ["string", "null"],
      enum: ["horizontal", "vertical", null],
      minLength: 1,
      description:
        "Entries of the legend in rows (horizontal) or in a column (vertical), and the direction of a color scale's bar. Unset follows the position: vertical at the left or right, horizontal elsewhere. The keys of a scatter chart follow the position.",
      default: SPECTROGRAM_DEFAULTS.legend_orientation,
    },
    legend_title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Legend title. Unset draws no title.",
      default: SPECTROGRAM_DEFAULTS.legend_title,
    },
    caption: {
      type: ["string", "null"],
      minLength: 1,
      description:
        "Text drawn below the plot, at the left, wrapped to the chart's width. Unset draws no caption.",
      default: SPECTROGRAM_DEFAULTS.caption,
    },
    sample_rate: {
      type: ["number", "null"],
      minimum: 0,
      description: "Signal sample rate in Hz.",
      default: SPECTROGRAM_DEFAULTS.sample_rate,
    },
    n_fft: {
      type: "integer",
      minimum: 2,
      description: "FFT window length.",
      default: SPECTROGRAM_DEFAULTS.n_fft,
    },
    window: {
      type: "string",
      minLength: 1,
      description: "Window function.",
      default: SPECTROGRAM_DEFAULTS.window,
    },
    overlap: {
      type: ["number", "null"],
      minimum: 0,
      exclusiveMaximum: 1,
      description: "Fractional window overlap. Unset is half a window.",
      default: SPECTROGRAM_DEFAULTS.overlap,
    },
    power: {
      type: "boolean",
      description: "Use the power spectrum rather than magnitude.",
      default: SPECTROGRAM_DEFAULTS.power,
    },
    db: { type: "boolean", description: "Convert to decibels.", default: SPECTROGRAM_DEFAULTS.db },
    db_range: {
      type: "number",
      minimum: 0,
      description: "Dynamic range in dB below the peak.",
      default: SPECTROGRAM_DEFAULTS.db_range,
    },
    freq_scale: {
      type: "string",
      enum: ["linear", "log", "mel"],
      minLength: 1,
      description: "Frequency axis scale.",
      default: SPECTROGRAM_DEFAULTS.freq_scale,
    },
    freq_range: {
      type: ["array", "null"],
      items: { type: "number" },
      minItems: 2,
      maxItems: 2,
      description: "Frequencies to draw, lowest and highest, in Hz. Unset draws every one.",
      default: SPECTROGRAM_DEFAULTS.freq_range,
    },
    time_range: {
      type: ["array", "null"],
      items: { type: "number" },
      minItems: 2,
      maxItems: 2,
      description: "Times to draw, first and last, in seconds. Unset draws every one.",
      default: SPECTROGRAM_DEFAULTS.time_range,
    },
    freq_unit: {
      type: "string",
      enum: ["Hz", "kHz"],
      minLength: 1,
      description: "Frequency axis unit.",
      default: SPECTROGRAM_DEFAULTS.freq_unit,
    },
    time_unit: {
      type: "string",
      enum: ["s", "ms"],
      minLength: 1,
      description: "Time axis unit.",
      default: SPECTROGRAM_DEFAULTS.time_unit,
    },
    colormap: {
      type: "array",
      items: { type: "string", minLength: 1 },
      minItems: 1,
      description: "Continuous color scheme, or two or more hex colors defining one.",
      default: SPECTROGRAM_DEFAULTS.colormap,
    },
    reverse_colormap: {
      type: "boolean",
      description: "Reverse the color scheme.",
      default: SPECTROGRAM_DEFAULTS.reverse_colormap,
    },
    n_colors: {
      type: "integer",
      minimum: 2,
      description: "Number of discrete colors.",
      default: SPECTROGRAM_DEFAULTS.n_colors,
    },
    value_limits: {
      type: ["array", "null"],
      items: { type: "number" },
      minItems: 2,
      maxItems: 2,
      description: "Limits of the color scale. Unset spans the values drawn.",
      default: SPECTROGRAM_DEFAULTS.value_limits,
    },
    show_colorbar: {
      type: "boolean",
      description: "Draw the color bar.",
      default: SPECTROGRAM_DEFAULTS.show_colorbar,
    },
    colorbar_title: {
      type: ["string", "null"],
      minLength: 1,
      description:
        "Title of the color scale. Unset names what it measures: dB, Power, or Amplitude.",
      default: SPECTROGRAM_DEFAULTS.colorbar_title,
    },
    xlab: {
      type: ["string", "null"],
      minLength: 1,
      description: "X axis label. Unset writes Time and its unit.",
      default: SPECTROGRAM_DEFAULTS.xlab,
    },
    ylab: {
      type: ["string", "null"],
      minLength: 1,
      description: "Y axis label. Unset writes Frequency and its unit.",
      default: SPECTROGRAM_DEFAULTS.ylab,
    },
    margin_top: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Top margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: SPECTROGRAM_DEFAULTS.margin_top,
    },
    margin_right: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Right margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: SPECTROGRAM_DEFAULTS.margin_right,
    },
    margin_bottom: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Bottom margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: SPECTROGRAM_DEFAULTS.margin_bottom,
    },
    margin_left: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Left margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: SPECTROGRAM_DEFAULTS.margin_left,
    },
  },
  sunburst: {
    title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Chart title. Unset draws none.",
      default: SUNBURST_DEFAULTS.title,
    },
    levels: {
      type: ["array", "null"],
      items: { type: "string", minLength: 1 },
      minItems: 1,
      description: "Columns naming each row's node at each depth, outermost first.",
      default: SUNBURST_DEFAULTS.levels,
    },
    value: {
      type: ["string", "null"],
      minLength: 1,
      description: "Column holding each row's value. Unset counts each row as 1.",
      default: SUNBURST_DEFAULTS.value,
    },
    label_depth: {
      type: "integer",
      minimum: 0,
      description: "Rings that carry labels, from the center out. 0 labels none.",
      default: SUNBURST_DEFAULTS.label_depth,
    },
    min_angle: {
      type: "number",
      minimum: 0,
      maximum: 360,
      description: "Smallest angle, in degrees, of a sector that carries a label.",
      default: SUNBURST_DEFAULTS.min_angle,
    },
    label_rotate: {
      type: "string",
      enum: ["radial", "tangential", "horizontal"],
      minLength: 1,
      description: "Label direction.",
      default: SUNBURST_DEFAULTS.label_rotate,
    },
    radius: {
      type: "string",
      minLength: 1,
      description: "Outer radius, as a CSS length or percentage.",
      default: SUNBURST_DEFAULTS.radius,
    },
    inner_radius: {
      type: "string",
      minLength: 1,
      description: "Radius of the empty center, as a CSS length or percentage.",
      default: SUNBURST_DEFAULTS.inner_radius,
    },
    border_width: {
      type: "number",
      minimum: 0,
      description: "Width of the border between sectors, in pixels.",
      default: SUNBURST_DEFAULTS.border_width,
    },
    palette: {
      type: ["array", "null"],
      items: { type: "string", minLength: 1 },
      minItems: 1,
      description:
        "Colors of the innermost ring, overriding the theme palette. Unset uses the theme's.",
      default: SUNBURST_DEFAULTS.palette,
    },
  },
  survival: {
    title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Chart title. Unset draws none.",
      default: SURVIVAL_DEFAULTS.title,
    },
    legend_position: {
      type: "string",
      enum: [
        "top",
        "bottom",
        "left",
        "right",
        "top-left",
        "top-right",
        "bottom-left",
        "bottom-right",
      ],
      minLength: 1,
      description: "Legend anchor: an edge or corner of the plotting area.",
      default: SURVIVAL_DEFAULTS.legend_position,
    },
    legend_placement: {
      type: "string",
      enum: ["outside", "inside"],
      minLength: 1,
      description: "Place the legend outside or inside the plotting area.",
      default: SURVIVAL_DEFAULTS.legend_placement,
    },
    legend_orientation: {
      type: ["string", "null"],
      enum: ["horizontal", "vertical", null],
      minLength: 1,
      description:
        "Entries of the legend in rows (horizontal) or in a column (vertical), and the direction of a color scale's bar. Unset follows the position: vertical at the left or right, horizontal elsewhere. The keys of a scatter chart follow the position.",
      default: SURVIVAL_DEFAULTS.legend_orientation,
    },
    legend_title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Legend title. Unset draws no title.",
      default: SURVIVAL_DEFAULTS.legend_title,
    },
    show_x_grid: {
      type: ["boolean", "null"],
      description:
        "Draw the gridlines at the ticks of the x axis. Unset follows the type of the axis: drawn for numbers, and not for categories or times.",
      default: SURVIVAL_DEFAULTS.show_x_grid,
    },
    show_y_grid: {
      type: ["boolean", "null"],
      description:
        "Draw the gridlines at the ticks of the y axis. Unset follows the type of the axis: drawn for numbers, and not for categories or times.",
      default: SURVIVAL_DEFAULTS.show_y_grid,
    },
    caption: {
      type: ["string", "null"],
      minLength: 1,
      description:
        "Text drawn below the plot, at the left, wrapped to the chart's width. Unset draws no caption.",
      default: SURVIVAL_DEFAULTS.caption,
    },
    margin_top: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Top margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: SURVIVAL_DEFAULTS.margin_top,
    },
    margin_right: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Right margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: SURVIVAL_DEFAULTS.margin_right,
    },
    margin_bottom: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Bottom margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: SURVIVAL_DEFAULTS.margin_bottom,
    },
    margin_left: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Left margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: SURVIVAL_DEFAULTS.margin_left,
    },
    time: {
      type: "string",
      minLength: 1,
      description: "Time column in the curve records.",
      default: SURVIVAL_DEFAULTS.time,
    },
    survival: {
      type: "string",
      minLength: 1,
      description: "Survival probability column.",
      default: SURVIVAL_DEFAULTS.survival,
    },
    group: {
      type: ["string", "null"],
      minLength: 1,
      description: "Optional curve group column.",
      default: SURVIVAL_DEFAULTS.group,
    },
    lower: {
      type: ["string", "null"],
      minLength: 1,
      description: "Optional lower confidence bound column.",
      default: SURVIVAL_DEFAULTS.lower,
    },
    upper: {
      type: ["string", "null"],
      minLength: 1,
      description: "Optional upper confidence bound column.",
      default: SURVIVAL_DEFAULTS.upper,
    },
    n_censor: {
      type: ["string", "null"],
      minLength: 1,
      description: "Optional censor count column.",
      default: SURVIVAL_DEFAULTS.n_censor,
    },
    n_risk: {
      type: ["string", "null"],
      minLength: 1,
      description: "Optional risk count column at recorded times.",
      default: SURVIVAL_DEFAULTS.n_risk,
    },
    show_ci: {
      type: "boolean",
      description: "Draw available pointwise confidence bands.",
      default: SURVIVAL_DEFAULTS.show_ci,
    },
    show_censors: {
      type: "boolean",
      description: "Draw ticks at recorded censoring times.",
      default: SURVIVAL_DEFAULTS.show_censors,
    },
    show_median: {
      type: "boolean",
      description: "Draw each curve's median survival dropline, labeled, when estimable.",
      default: SURVIVAL_DEFAULTS.show_median,
    },
    landmarks: {
      type: ["array", "null"],
      items: { type: "number" },
      minItems: 1,
      description: "Optional times for labeled survival landmarks.",
      default: SURVIVAL_DEFAULTS.landmarks,
    },
    risk_table: {
      type: "boolean",
      description: "Draw supplied risk records beneath the curve.",
      default: SURVIVAL_DEFAULTS.risk_table,
    },
    show_risk_names: {
      type: "boolean",
      description: "Write each group's name at the left of its row of the risk table.",
      default: SURVIVAL_DEFAULTS.show_risk_names,
    },
    ci_opacity: {
      type: "number",
      minimum: 0,
      maximum: 1,
      description: "Confidence band opacity.",
      default: SURVIVAL_DEFAULTS.ci_opacity,
    },
    line_width: {
      type: "number",
      exclusiveMinimum: 0,
      description: "Survival curve stroke width in pixels.",
      default: SURVIVAL_DEFAULTS.line_width,
    },
    censor_size: {
      type: "number",
      exclusiveMinimum: 0,
      description: "Censor tick height in pixels.",
      default: SURVIVAL_DEFAULTS.censor_size,
    },
    digits: {
      type: "integer",
      minimum: 0,
      maximum: 8,
      description: "Decimal places for displayed probabilities.",
      default: SURVIVAL_DEFAULTS.digits,
    },
    palette: {
      type: ["array", "null"],
      items: { type: "string", minLength: 1 },
      minItems: 1,
      description: "Group colors; unset uses the chart theme.",
      default: SURVIVAL_DEFAULTS.palette,
    },
    legend: {
      type: "boolean",
      description: "Show curve labels.",
      default: SURVIVAL_DEFAULTS.legend,
    },
    xlab: {
      type: "string",
      minLength: 1,
      description: "Horizontal axis label.",
      default: SURVIVAL_DEFAULTS.xlab,
    },
    ylab: {
      type: "string",
      minLength: 1,
      description: "Vertical axis label.",
      default: SURVIVAL_DEFAULTS.ylab,
    },
  },
  timeseries: {
    title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Chart title. Unset draws none.",
      default: TIMESERIES_DEFAULTS.title,
    },
    legend_position: {
      type: "string",
      enum: [
        "top",
        "bottom",
        "left",
        "right",
        "top-left",
        "top-right",
        "bottom-left",
        "bottom-right",
      ],
      minLength: 1,
      description: "Legend anchor: an edge or corner of the plotting area.",
      default: TIMESERIES_DEFAULTS.legend_position,
    },
    legend_placement: {
      type: "string",
      enum: ["outside", "inside"],
      minLength: 1,
      description: "Place the legend outside or inside the plotting area.",
      default: TIMESERIES_DEFAULTS.legend_placement,
    },
    legend_orientation: {
      type: ["string", "null"],
      enum: ["horizontal", "vertical", null],
      minLength: 1,
      description:
        "Entries of the legend in rows (horizontal) or in a column (vertical), and the direction of a color scale's bar. Unset follows the position: vertical at the left or right, horizontal elsewhere. The keys of a scatter chart follow the position.",
      default: TIMESERIES_DEFAULTS.legend_orientation,
    },
    legend_title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Legend title. Unset draws no title.",
      default: TIMESERIES_DEFAULTS.legend_title,
    },
    show_x_grid: {
      type: ["boolean", "null"],
      description:
        "Draw the gridlines at the ticks of the x axis. Unset follows the type of the axis: drawn for numbers, and not for categories or times.",
      default: TIMESERIES_DEFAULTS.show_x_grid,
    },
    show_y_grid: {
      type: ["boolean", "null"],
      description:
        "Draw the gridlines at the ticks of the y axis. Unset follows the type of the axis: drawn for numbers, and not for categories or times.",
      default: TIMESERIES_DEFAULTS.show_y_grid,
    },
    xlim: {
      type: ["array", "null"],
      items: { type: ["number", "null"] },
      minItems: 2,
      maxItems: 2,
      contains: { type: "number" },
      description:
        "X axis limits. Unset derives them from the data. On a time axis, epoch milliseconds. An end of null follows the data.",
      default: TIMESERIES_DEFAULTS.xlim,
    },
    ylim: {
      type: ["array", "null"],
      items: { type: ["number", "null"] },
      minItems: 2,
      maxItems: 2,
      contains: { type: "number" },
      description:
        "Y axis limits. Unset derives them from the data. An end of null follows the data.",
      default: TIMESERIES_DEFAULTS.ylim,
    },
    margin_top: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Top margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: TIMESERIES_DEFAULTS.margin_top,
    },
    margin_right: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Right margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: TIMESERIES_DEFAULTS.margin_right,
    },
    margin_bottom: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Bottom margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: TIMESERIES_DEFAULTS.margin_bottom,
    },
    margin_left: {
      type: ["integer", "null"],
      minimum: 0,
      description:
        "Left margin in pixels. Unset leaves room for the title, labels, and legend at that side.",
      default: TIMESERIES_DEFAULTS.margin_left,
    },
    x: {
      type: ["string", "null"],
      minLength: 1,
      description:
        "Column along the horizontal axis. Numeric gets a value axis, date or date-time a time axis, anything else a category axis.",
      default: TIMESERIES_DEFAULTS.x,
    },
    y: {
      type: ["array", "null"],
      items: { type: "string", minLength: 1 },
      minItems: 1,
      description: "Columns to plot, one line each.",
      default: TIMESERIES_DEFAULTS.y,
    },
    group: {
      type: ["string", "null"],
      minLength: 1,
      description: "Column to group and color lines by.",
      default: TIMESERIES_DEFAULTS.group,
    },
    xlab: {
      type: ["string", "null"],
      description:
        "X axis label. Unset names what the axis measures, and an empty string draws no label.",
      default: TIMESERIES_DEFAULTS.xlab,
    },
    ylab: {
      type: ["string", "null"],
      description:
        "Y axis label. Unset names what the axis measures, and an empty string draws no label.",
      default: TIMESERIES_DEFAULTS.ylab,
    },
    palette: {
      type: ["array", "null"],
      items: { type: "string", minLength: 1 },
      minItems: 1,
      description: "Series colors, overriding the theme palette. Unset uses the theme's.",
      default: TIMESERIES_DEFAULTS.palette,
    },
    zoom: {
      type: "boolean",
      description: "Enable an x-axis slider, Shift+wheel zoom, and drag panning.",
      default: TIMESERIES_DEFAULTS.zoom,
    },
    x2: {
      type: ["string", "null"],
      minLength: 1,
      description: "Time column of the right axis's series. Unset uses x.",
      default: TIMESERIES_DEFAULTS.x2,
    },
    zt: {
      type: ["string", "null"],
      minLength: 1,
      description: "Column of zeitgeber labels, which replace the labels of the time axis.",
      default: TIMESERIES_DEFAULTS.zt,
    },
    shade_bin: {
      type: ["string", "null"],
      minLength: 1,
      description: "Column of zero/one flags. Runs of ones are shaded.",
      default: TIMESERIES_DEFAULTS.shade_bin,
    },
    show_zt_every: {
      type: "integer",
      minimum: 1,
      description: "Every how many times a zeitgeber label is written. Phase zero always is.",
      default: TIMESERIES_DEFAULTS.show_zt_every,
    },
    y2: {
      type: ["array", "null"],
      items: { type: "string", minLength: 1 },
      minItems: 1,
      description: "Value columns on the right axis.",
      default: TIMESERIES_DEFAULTS.y2,
    },
    y2lab: {
      type: ["string", "null"],
      description:
        "Name of the right axis. Unset uses the name of its column where it has one alone, and an empty string draws no name.",
      default: TIMESERIES_DEFAULTS.y2lab,
    },
    window: {
      type: "integer",
      minimum: 1,
      description: "Observations per rolling window.",
      default: TIMESERIES_DEFAULTS.window,
    },
    roll_fn: {
      type: "string",
      enum: ["none", "mean", "median", "min", "max", "sum"],
      minLength: 1,
      description: "Rolling summary. none draws the observations alone.",
      default: TIMESERIES_DEFAULTS.roll_fn,
    },
    align: {
      type: "string",
      enum: ["center", "left", "right"],
      minLength: 1,
      description: "Position of a summary in its window.",
      default: TIMESERIES_DEFAULTS.align,
    },
    min_obs: {
      type: ["integer", "null"],
      minimum: 1,
      description:
        "Fewest values present that a window needs. Unset is a majority, and the whole window for sum.",
      default: TIMESERIES_DEFAULTS.min_obs,
    },
    roll_width: {
      type: "number",
      exclusiveMinimum: 0,
      description: "Rolling line width in pixels.",
      default: TIMESERIES_DEFAULTS.roll_width,
    },
    roll_color: {
      type: ["string", "null"],
      minLength: 1,
      description: "Rolling line color. Unset uses the series' color.",
      default: TIMESERIES_DEFAULTS.roll_color,
    },
    raw_opacity: {
      type: "number",
      minimum: 0,
      maximum: 1,
      description: "Opacity of the observations.",
      default: TIMESERIES_DEFAULTS.raw_opacity,
    },
    points: {
      type: "boolean",
      description: "Draw the observations as points; false draws lines.",
      default: TIMESERIES_DEFAULTS.points,
    },
  },
  treemap: {
    title: {
      type: ["string", "null"],
      minLength: 1,
      description: "Chart title. Unset draws none.",
      default: TREEMAP_DEFAULTS.title,
    },
    levels: {
      type: ["array", "null"],
      items: { type: "string", minLength: 1 },
      minItems: 1,
      description: "Columns naming each row's node at each depth, outermost first.",
      default: TREEMAP_DEFAULTS.levels,
    },
    value: {
      type: ["string", "null"],
      minLength: 1,
      description: "Column holding each row's value. Unset counts each row as 1.",
      default: TREEMAP_DEFAULTS.value,
    },
    show_labels: {
      type: "boolean",
      description: "Whether each tile carries its name.",
      default: TREEMAP_DEFAULTS.show_labels,
    },
    border_width: {
      type: "number",
      minimum: 0,
      description: "Width of the border between tiles, in pixels.",
      default: TREEMAP_DEFAULTS.border_width,
    },
    palette: {
      type: ["array", "null"],
      items: { type: "string", minLength: 1 },
      minItems: 1,
      description:
        "Colors of the top-level nodes, overriding the theme palette. Unset uses the theme's.",
      default: TREEMAP_DEFAULTS.palette,
    },
  },
};
