"use strict";
var RtemisDraw = (() => {
  var __defProp = Object.defineProperty;
  var __getOwnPropDesc = Object.getOwnPropertyDescriptor;
  var __getOwnPropNames = Object.getOwnPropertyNames;
  var __hasOwnProp = Object.prototype.hasOwnProperty;
  var __export = (target, all) => {
    for (var name in all)
      __defProp(target, name, { get: all[name], enumerable: true });
  };
  var __copyProps = (to, from, except, desc) => {
    if (from && typeof from === "object" || typeof from === "function") {
      for (let key of __getOwnPropNames(from))
        if (!__hasOwnProp.call(to, key) && key !== except)
          __defProp(to, key, { get: () => from[key], enumerable: !(desc = __getOwnPropDesc(from, key)) || desc.enumerable });
    }
    return to;
  };
  var __toCommonJS = (mod) => __copyProps(__defProp({}, "__esModule", { value: true }), mod);

  // src/index.ts
  var index_exports = {};
  __export(index_exports, {
    A3_CHART_CONFIG_MEMBERS: () => A3_CHART_CONFIG_MEMBERS,
    ASSOCIATION_SYMBOLS: () => ASSOCIATION_SYMBOLS,
    AXIS_LABEL_INSET_EM: () => AXIS_LABEL_INSET_EM,
    BAR_CHART_CONFIG_MEMBERS: () => BAR_CHART_CONFIG_MEMBERS,
    BOXPLOT_CHART_CONFIG_MEMBERS: () => BOXPLOT_CHART_CONFIG_MEMBERS,
    CALIBRATION_CHART_CONFIG_MEMBERS: () => CALIBRATION_CHART_CONFIG_MEMBERS,
    CHOROPLETH_CHART_CONFIG_MEMBERS: () => CHOROPLETH_CHART_CONFIG_MEMBERS,
    CHOROPLETH_COLORMAPS: () => CHOROPLETH_COLORMAPS,
    CHOROPLETH_COLORS: () => CHOROPLETH_COLORS,
    CHOROPLETH_GEOMETRY: () => CHOROPLETH_GEOMETRY,
    COLORMAPS: () => COLORMAPS,
    CONFUSION_CHART_CONFIG_MEMBERS: () => CONFUSION_CHART_CONFIG_MEMBERS,
    DEFAULT_FONT_FAMILY: () => DEFAULT_FONT_FAMILY,
    DEFAULT_MARGIN: () => DEFAULT_MARGIN,
    DEFAULT_PAD: () => DEFAULT_PAD,
    DEFAULT_PAIRS_POINT_SIZE: () => DEFAULT_PAIRS_POINT_SIZE,
    DEFAULT_POINT_SIZE: () => DEFAULT_POINT_SIZE,
    DENSITY_CHART_CONFIG_MEMBERS: () => DENSITY_CHART_CONFIG_MEMBERS,
    DIAGRAM_GRAYS: () => DIAGRAM_GRAYS,
    DIAGRAM_SERIES: () => DIAGRAM_SERIES,
    FIT_EVENTS: () => FIT_EVENTS,
    FIT_MEMBERS: () => FIT_MEMBERS,
    FUNNEL_CHART_CONFIG_MEMBERS: () => FUNNEL_CHART_CONFIG_MEMBERS,
    GANTT_CHART_CONFIG_MEMBERS: () => GANTT_CHART_CONFIG_MEMBERS,
    GANTT_ROW_PX: () => GANTT_ROW_PX,
    HEATMAP_CHART_CONFIG_MEMBERS: () => HEATMAP_CHART_CONFIG_MEMBERS,
    HISTOGRAM_CHART_CONFIG_MEMBERS: () => HISTOGRAM_CHART_CONFIG_MEMBERS,
    KEY_GAP: () => KEY_GAP,
    LEGEND_TITLE_ID: () => LEGEND_TITLE_ID,
    LINE_CHART_CONFIG_MEMBERS: () => LINE_CHART_CONFIG_MEMBERS,
    MAP_INSET_STYLE: () => MAP_INSET_STYLE,
    MAP_LEGEND_FONT_SIZE: () => MAP_LEGEND_FONT_SIZE,
    MAX_SYMBOL_SIZE: () => MAX_SYMBOL_SIZE,
    NETWORK_CHART_CONFIG_MEMBERS: () => NETWORK_CHART_CONFIG_MEMBERS,
    NEUTRAL_EDGE_COLOR: () => NEUTRAL_EDGE_COLOR,
    OBSERVATIONS: () => OBSERVATIONS,
    PAIRS_CHART_CONFIG_MEMBERS: () => PAIRS_CHART_CONFIG_MEMBERS,
    PIE_CHART_CONFIG_MEMBERS: () => PIE_CHART_CONFIG_MEMBERS,
    PR_CHART_CONFIG_MEMBERS: () => PR_CHART_CONFIG_MEMBERS,
    RADAR_ALL_ROWS: () => RADAR_ALL_ROWS,
    RADAR_CHART_CONFIG_MEMBERS: () => RADAR_CHART_CONFIG_MEMBERS,
    RENDERER_NAMES: () => RENDERER_NAMES,
    ROC_CHART_CONFIG_MEMBERS: () => ROC_CHART_CONFIG_MEMBERS,
    RTEMIS_PALETTE: () => RTEMIS_PALETTE,
    SANKEY_CHART_CONFIG_MEMBERS: () => SANKEY_CHART_CONFIG_MEMBERS,
    SCATTER3D_CHART_CONFIG_MEMBERS: () => SCATTER3D_CHART_CONFIG_MEMBERS,
    SCATTER_CHART_CONFIG_MEMBERS: () => SCATTER_CHART_CONFIG_MEMBERS,
    SERIES_THEME: () => SERIES_THEME,
    SIGNIFICANCE_CHART_CONFIG_MEMBERS: () => SIGNIFICANCE_CHART_CONFIG_MEMBERS,
    SIGNIFICANT_DIGITS: () => SIGNIFICANT_DIGITS,
    SIGN_COLORS: () => SIGN_COLORS,
    SIZE_KEY_ID: () => SIZE_KEY_ID,
    SPECTROGRAM_CHART_CONFIG_MEMBERS: () => SPECTROGRAM_CHART_CONFIG_MEMBERS,
    SUNBURST_CHART_CONFIG_MEMBERS: () => SUNBURST_CHART_CONFIG_MEMBERS,
    SURVIVAL_CHART_CONFIG_MEMBERS: () => SURVIVAL_CHART_CONFIG_MEMBERS,
    THEME_DOCUMENT_MEMBERS: () => THEME_DOCUMENT_MEMBERS,
    TIMESERIES_CHART_CONFIG_MEMBERS: () => TIMESERIES_CHART_CONFIG_MEMBERS,
    TREEMAP_CHART_CONFIG_MEMBERS: () => TREEMAP_CHART_CONFIG_MEMBERS,
    ZOOM_SLIDER_IDS: () => ZOOM_SLIDER_IDS,
    a3SurfaceHints: () => a3SurfaceHints,
    anchorOf: () => anchorOf,
    appendLayers: () => appendLayers,
    applyRepelLabels: () => applyRepelLabels,
    aspectHints: () => aspectHints,
    attachLabelLayouts: () => attachLabelLayouts,
    attachNetworkLabels: () => attachNetworkLabels,
    autoAlpha: () => autoAlpha,
    axisLabelInset: () => axisLabelInset,
    axisTooltip: () => axisTooltip,
    boxplotStats: () => boxplotStats,
    branchColors: () => branchColors,
    buildA3Option: () => buildA3Option,
    buildBarOption: () => buildBarOption,
    buildBoxplotOption: () => buildBoxplotOption,
    buildCalibrationOption: () => buildCalibrationOption,
    buildChoroplethScale: () => buildChoroplethScale,
    buildConfusionOption: () => buildConfusionOption,
    buildDensityOption: () => buildDensityOption,
    buildFunnelOption: () => buildFunnelOption,
    buildGanttOption: () => buildGanttOption,
    buildHeatmapOption: () => buildHeatmapOption,
    buildHistogramOption: () => buildHistogramOption,
    buildLineOption: () => buildLineOption,
    buildNetworkGraph: () => buildNetworkGraph,
    buildPairsOption: () => buildPairsOption,
    buildPieOption: () => buildPieOption,
    buildPrOption: () => buildPrOption,
    buildRadarOption: () => buildRadarOption,
    buildRocOption: () => buildRocOption,
    buildSankeyOption: () => buildSankeyOption,
    buildScatter3DOption: () => buildScatter3DOption,
    buildScatterOption: () => buildScatterOption,
    buildSignificanceOption: () => buildSignificanceOption,
    buildSpectrogramOption: () => buildSpectrogramOption,
    buildSunburstOption: () => buildSunburstOption,
    buildSurvivalOption: () => buildSurvivalOption,
    buildTimeSeriesOption: () => buildTimeSeriesOption,
    buildTreemapOption: () => buildTreemapOption,
    builders: () => builders,
    calcLimits: () => calcLimits,
    calcLimitsFromZero: () => calcLimitsFromZero,
    canvasTitle: () => canvasTitle,
    centerColorScales: () => centerColorScales,
    choroplethColor: () => choroplethColor,
    choroplethFillExpression: () => choroplethFillExpression,
    choroplethTheme: () => choroplethTheme,
    choroplethView: () => choroplethView,
    classCount: () => classCount,
    colorRamp: () => colorRamp,
    confusionHeight: () => confusionHeight,
    confusionLayout: () => confusionLayout,
    confusionRates: () => confusionRates,
    coversRegion: () => coversRegion,
    curveAspect: () => curveAspect,
    curveLabel: () => curveLabel,
    curveLegendTitle: () => curveLegendTitle,
    dark3: () => dark3,
    darkThemeTokens: () => darkThemeTokens,
    ddSci: () => ddSci,
    diagramTheme: () => diagramTheme,
    divergingRamp: () => divergingRamp,
    drawLegendTitle: () => drawLegendTitle,
    drawnRegions: () => drawnRegions,
    fit: () => fit,
    fitA3: () => fitA3,
    fitAspectAxes: () => fitAspectAxes,
    fitAspectBox: () => fitAspectBox,
    fitConfusion: () => fitConfusion,
    fitEndpointLabels: () => fitEndpointLabels,
    fitGantt: () => fitGantt,
    fitHeatmap: () => fitHeatmap,
    fitKeys: () => fitKeys,
    fitLabel: () => fitLabel,
    fitLegend: () => fitLegend,
    fitPairs: () => fitPairs,
    fitPieLabels: () => fitPieLabels,
    fitSankey: () => fitSankey,
    fitSquareCells: () => fitSquareCells,
    fitState: () => fitState,
    fitSurfaceAxes: () => fitSurfaceAxes,
    flattenColor: () => flattenColor,
    fontStack: () => fontStack,
    formatNumber: () => formatNumber,
    funnelStages: () => funnelStages,
    ganttHeight: () => ganttHeight,
    hcl: () => hcl,
    heatmapHints: () => heatmapHints,
    heatmapMargins: () => heatmapMargins,
    hierarchyBorder: () => hierarchyBorder,
    hierarchyDepth: () => hierarchyDepth,
    hierarchyFromTable: () => hierarchyFromTable,
    hierarchyOf: () => hierarchyOf,
    hierarchyPalette: () => hierarchyPalette,
    histogramEdges: () => histogramEdges,
    joinChoropleth: () => joinChoropleth,
    kernelDensity: () => kernelDensity,
    keyPlacement: () => keyPlacement,
    keyState: () => keyState,
    labeledSums: () => labeledSums,
    layoutColorScale: () => layoutColorScale,
    layoutLegend: () => layoutLegend,
    layoutMapLegend: () => layoutMapLegend,
    layoutSurvivalRisk: () => layoutSurvivalRisk,
    legendOrientation: () => legendOrientation,
    lightThemeTokens: () => lightThemeTokens,
    lineAspect: () => lineAspect,
    mapFeatures: () => mapFeatures,
    mapInsetLayers: () => mapInsetLayers,
    mapInsets: () => mapInsets,
    measureLayout: () => measureLayout,
    measureLegendTitle: () => measureLegendTitle,
    mergePatch: () => mergePatch,
    networkLabels: () => networkLabels,
    networkReducers: () => networkReducers,
    networkSettings: () => networkSettings,
    networkTheme: () => networkTheme,
    normalizeLocation: () => normalizeLocation,
    pieSlices: () => pieSlices,
    placeCanvasTitle: () => placeCanvasTitle,
    placeColorScale: () => placeColorScale,
    placeOf: () => placeOf,
    placeZoomSlider: () => placeZoomSlider,
    pretty: () => pretty,
    radarSeries: () => radarSeries,
    radicalInverse: () => radicalInverse,
    registerRenderers: () => registerRenderers,
    repelLabels: () => repelLabels,
    resolveTheme: () => resolveTheme,
    rollingValues: () => rollingValues,
    ruleBandwidth: () => ruleBandwidth,
    sankeyLinks: () => sankeyLinks,
    scatterAspect: () => lineAspect,
    significanceAxisNames: () => significanceAxisNames,
    significanceGroupNames: () => significanceGroupNames,
    sizeKeyValues: () => sizeKeyValues,
    spectrogramColors: () => spectrogramColors,
    surfaceSeries: () => surfaceSeries,
    survivalMedian: () => survivalMedian,
    themeFontSizes: () => themeFontSizes,
    themeObject: () => themeObject,
    themeOption: () => themeOption,
    timeLabel: () => timeLabel,
    timeMs: () => timeMs,
    zoomSliderStyle: () => zoomSliderStyle
  });

  // src/options/defaults.ts
  var A3_DEFAULTS = /* @__PURE__ */ Object.freeze({
    type: "a3",
    title: null,
    n_per_row: 21,
    position_every: 10,
    ptm_placement: "radial",
    zoom: true,
    residue_spacing: 0.3,
    marker_size: 28,
    font_size: 18,
    line_width: 2,
    annotation_gap: 16,
    position_label_gap: 16,
    show_markers: true,
    show_labels: true,
    region_opacity: 0.3,
    residue_fill: null,
    residue_stroke: null,
    label_color: null,
    pos_label_color: null,
    variant_color: null,
    disease_variant_color: null
  });
  var BAR_DEFAULTS = /* @__PURE__ */ Object.freeze({
    type: "bar",
    title: null,
    legend_position: "top-right",
    legend_placement: "outside",
    legend_orientation: null,
    legend_title: null,
    show_x_grid: null,
    show_y_grid: null,
    caption: null,
    category_label_angle: 90,
    x: null,
    y: null,
    group: null,
    aggregate: "none",
    order: "input",
    stack: false,
    horizontal: false,
    zoom: false,
    bar_width: null,
    palette: null,
    ylim: null,
    xlab: null,
    ylab: null,
    margin_top: null,
    margin_right: null,
    margin_bottom: null,
    margin_left: null
  });
  var BOXPLOT_DEFAULTS = /* @__PURE__ */ Object.freeze({
    type: "boxplot",
    title: null,
    legend_position: "top-right",
    legend_placement: "outside",
    legend_orientation: null,
    legend_title: null,
    show_x_grid: null,
    show_y_grid: null,
    caption: null,
    category_label_angle: 90,
    x: null,
    group: null,
    observation: null,
    order: "input",
    transform: "none",
    geometry: "box",
    bandwidth: null,
    adjust: 1,
    density_points: 512,
    paired: false,
    pair_alpha: 0.35,
    pair_width: 1,
    comparisons: null,
    quartiles: "linear",
    whisker: 1.5,
    boxpoints: "outliers",
    point_size: 5,
    point_alpha: 0.6,
    point_spread: 0.5,
    mean_marker: false,
    horizontal: false,
    zoom: false,
    na_rm: true,
    labels: null,
    palette: null,
    fill_alpha: 0.25,
    group_layout: "auto",
    color_by_group: false,
    ylim: null,
    xlab: null,
    ylab: null,
    margin_top: null,
    margin_right: null,
    margin_bottom: null,
    margin_left: null
  });
  var CALIBRATION_DEFAULTS = /* @__PURE__ */ Object.freeze({
    type: "calibration",
    title: null,
    legend_position: "top-right",
    legend_placement: "outside",
    legend_orientation: null,
    legend_title: null,
    show_x_grid: null,
    show_y_grid: null,
    caption: null,
    observed: "observed",
    probability: "probability",
    group: null,
    n_bins: 10,
    bin_method: "quantile",
    na_rm: true,
    mode: "lines+markers",
    show_brier: true,
    rug: true,
    rug_size: 8,
    rug_opacity: 0.3,
    point_size: 7,
    line_width: 2,
    digits: 3,
    diagonal: true,
    diagonal_color: null,
    palette: null,
    legend: true,
    square: true,
    xlab: "Mean predicted probability",
    ylab: "Observed proportion"
  });
  var CHOROPLETH_DEFAULTS = /* @__PURE__ */ Object.freeze({
    type: "choropleth",
    title: null,
    location: null,
    value: null,
    tooltip: null,
    resolution: "country",
    aggregate: "none",
    classification: "quantile",
    num_classes: 5,
    colormap: "blues",
    opacity: 1,
    show_boundaries: true,
    outline_width: 0.2,
    show_insets: false,
    show_legend: true,
    legend_position: "bottom-right",
    tooltip_position: "top-right",
    value_label: null
  });
  var CONFUSION_DEFAULTS = /* @__PURE__ */ Object.freeze({
    type: "confusion",
    title: null,
    reference: "reference",
    predicted: "predicted",
    count: "n",
    panel: null,
    classes: null,
    show_metrics: true,
    digits: 2,
    ncol: 2,
    correct_color: null,
    incorrect_color: null,
    low_color: null,
    summary_color: null,
    font_size: 14,
    xlab: "Predicted",
    ylab: "Reference"
  });
  var DENSITY_DEFAULTS = /* @__PURE__ */ Object.freeze({
    type: "density",
    title: null,
    legend_position: "top-right",
    legend_placement: "outside",
    legend_orientation: null,
    legend_title: null,
    show_x_grid: null,
    show_y_grid: null,
    caption: null,
    xlim: null,
    ylim: null,
    x: null,
    group: null,
    mode: "overlap",
    order: "input",
    zoom: false,
    n: 512,
    bw: "nrd0",
    bandwidth: null,
    kernel: "gaussian",
    adjust: 1,
    fill_alpha: 0.25,
    na_rm: true,
    palette: null,
    xlab: null,
    ylab: null,
    margin_top: null,
    margin_right: null,
    margin_bottom: null,
    margin_left: null
  });
  var FUNNEL_DEFAULTS = /* @__PURE__ */ Object.freeze({
    type: "funnel",
    title: null,
    legend_position: "top-right",
    legend_placement: "outside",
    legend_orientation: null,
    legend_title: null,
    values: null,
    labels: null,
    sort: "descending",
    show_labels: true,
    label_format: "name",
    palette: null
  });
  var GANTT_DEFAULTS = /* @__PURE__ */ Object.freeze({
    type: "gantt",
    title: null,
    legend_position: "top-right",
    legend_placement: "outside",
    legend_orientation: null,
    legend_title: null,
    show_x_grid: null,
    show_y_grid: null,
    label: "label",
    start: "start",
    end: "end",
    group: null,
    tooltip: null,
    border: null,
    axis_type: "value",
    zoom: true,
    guides: true,
    bar_height: 0.6,
    bar_radius: 0,
    border_color: "#E53935",
    border_width: 1.5,
    palette: null,
    xlab: null
  });
  var HEATMAP_DEFAULTS = /* @__PURE__ */ Object.freeze({
    type: "heatmap",
    title: null,
    legend_position: "right",
    legend_placement: "outside",
    legend_orientation: null,
    legend_title: null,
    caption: null,
    category_label_angle: 90,
    row_names: null,
    col_names: null,
    triangle: null,
    cluster_rows: false,
    cluster_cols: false,
    dist_method: "euclidean",
    hclust_method: "complete",
    square_cells: null,
    show_row_dendro: true,
    show_col_dendro: true,
    dendro_row_width: 60,
    dendro_col_height: 60,
    dendro_color: null,
    dendro_uniform: false,
    dendro_row_side: "right",
    dendro_col_side: "top",
    colormap: null,
    reverse_colormap: false,
    value_limits: null,
    show_notes: false,
    row_cut: null,
    col_cut: null,
    show_values: false,
    value_digits: null,
    show_colorbar: true,
    xlab: null,
    ylab: null,
    margin_top: null,
    margin_right: null,
    margin_bottom: null,
    margin_left: null
  });
  var HISTOGRAM_DEFAULTS = /* @__PURE__ */ Object.freeze({
    type: "histogram",
    title: null,
    legend_position: "top-right",
    legend_placement: "outside",
    legend_orientation: null,
    legend_title: null,
    show_x_grid: null,
    show_y_grid: null,
    caption: null,
    xlim: null,
    ylim: null,
    mode: "overlap",
    order: "input",
    n: 512,
    bw: "nrd0",
    bandwidth: null,
    kernel: "gaussian",
    adjust: 1,
    na_rm: true,
    x: null,
    group: null,
    breaks: null,
    bins: null,
    bin_edges: null,
    normalization: "count",
    bin_stat: "count",
    bar_mode: "overlay",
    zoom: false,
    density: false,
    fill_alpha: null,
    border_alpha: 1,
    palette: null,
    xlab: null,
    ylab: null,
    margin_top: null,
    margin_right: null,
    margin_bottom: null,
    margin_left: null
  });
  var LINE_DEFAULTS = /* @__PURE__ */ Object.freeze({
    type: "line",
    title: null,
    legend_position: "top-right",
    legend_placement: "outside",
    legend_orientation: null,
    legend_title: null,
    show_x_grid: null,
    show_y_grid: null,
    caption: null,
    category_label_angle: 90,
    fit: null,
    fit_params: null,
    fit_per_group: true,
    se: true,
    se_times: null,
    rsq: false,
    n_fit: 200,
    fit_alpha: 0.25,
    fit_name: null,
    x: null,
    y: null,
    group: null,
    aggregate: "none",
    blocks: null,
    smooth: false,
    area: false,
    points: false,
    stack: false,
    zoom: false,
    palette: null,
    line_style: null,
    block_color: null,
    block_opacity: 0.2,
    square: false,
    equal_axes: false,
    pad: 0.04,
    xlim: null,
    ylim: null,
    xlab: null,
    ylab: null,
    margin_top: null,
    margin_right: null,
    margin_bottom: null,
    margin_left: null
  });
  var NETWORK_DEFAULTS = /* @__PURE__ */ Object.freeze({
    type: "network",
    title: null,
    directed: false,
    threshold: null,
    self_loops: false,
    layout: "force",
    seed: 1,
    cluster_resolution: 1,
    scale_by_degree: true,
    color_by_group: false,
    blend_edges: false,
    show_labels: true,
    node_size: 10,
    edge_scale: 3,
    node_opacity: 0.95,
    edge_opacity: 0.4,
    palette: null,
    node_color: null,
    positive_color: null,
    negative_color: null
  });
  var PAIRS_DEFAULTS = /* @__PURE__ */ Object.freeze({
    type: "pairs",
    title: null,
    legend_position: "top-right",
    legend_placement: "outside",
    legend_orientation: null,
    legend_title: null,
    show_x_grid: null,
    show_y_grid: null,
    variables: null,
    group: null,
    upper_panel: "association",
    cor_method: "pearson",
    point_size: 3,
    point_alpha: null,
    palette: null,
    pad: 0.04,
    margin_top: null,
    margin_right: null,
    margin_bottom: null,
    margin_left: null
  });
  var PIE_DEFAULTS = /* @__PURE__ */ Object.freeze({
    type: "pie",
    title: null,
    legend_position: "top-right",
    legend_placement: "outside",
    legend_orientation: null,
    legend_title: null,
    values: null,
    labels: null,
    label_format: "name",
    percent_digits: 1,
    show_labels: true,
    rose_type: null,
    radius: "75%",
    inner_radius: null,
    palette: null
  });
  var PR_DEFAULTS = /* @__PURE__ */ Object.freeze({
    type: "pr",
    title: null,
    legend_position: "top-right",
    legend_placement: "outside",
    legend_orientation: null,
    legend_title: null,
    show_x_grid: null,
    show_y_grid: null,
    caption: null,
    recall: "recall",
    precision: "precision",
    ap: null,
    prevalence: null,
    class_label: null,
    split: null,
    fold: null,
    omitted: null,
    variant: "aggregate",
    digits: 2,
    baseline: true,
    palette: null,
    legend: true,
    square: true,
    line_width: 2,
    fold_opacity: 0.45,
    xlab: "Recall",
    ylab: "Precision"
  });
  var RADAR_DEFAULTS = /* @__PURE__ */ Object.freeze({
    type: "radar",
    title: null,
    legend_position: "top-right",
    legend_placement: "outside",
    legend_orientation: null,
    legend_title: null,
    indicators: null,
    group: null,
    aggregate: "none",
    area_opacity: 0.12,
    line_width: 2,
    palette: null
  });
  var ROC_DEFAULTS = /* @__PURE__ */ Object.freeze({
    type: "roc",
    title: null,
    legend_position: "top-right",
    legend_placement: "outside",
    legend_orientation: null,
    legend_title: null,
    show_x_grid: null,
    show_y_grid: null,
    caption: null,
    fpr: "fpr",
    tpr: "tpr",
    auc: null,
    class_label: null,
    split: null,
    fold: null,
    omitted: null,
    variant: "aggregate",
    digits: 2,
    diagonal: true,
    diagonal_color: null,
    palette: null,
    legend: true,
    square: true,
    line_width: 2,
    fold_opacity: 0.45,
    xlab: "False positive rate",
    ylab: "True positive rate"
  });
  var SANKEY_DEFAULTS = /* @__PURE__ */ Object.freeze({
    type: "sankey",
    title: null,
    source: "source",
    target: "target",
    value: "value",
    orientation: "horizontal",
    node_align: null,
    node_width: null,
    node_gap: null,
    palette: null,
    link_color: "gradient",
    link_opacity: 0.2,
    label_font_size: 14,
    margin_top: null,
    margin_right: null,
    margin_bottom: null,
    margin_left: null
  });
  var SCATTER_DEFAULTS = /* @__PURE__ */ Object.freeze({
    type: "scatter",
    title: null,
    legend_position: "top-right",
    legend_placement: "outside",
    legend_orientation: null,
    legend_title: null,
    show_x_grid: null,
    show_y_grid: null,
    caption: null,
    fit: null,
    fit_params: null,
    fit_per_group: true,
    se: true,
    se_times: null,
    rsq: false,
    n_fit: 200,
    fit_alpha: 0.25,
    fit_name: null,
    x: null,
    y: null,
    size: null,
    group: null,
    color: null,
    hover: null,
    rug: false,
    diagonal: false,
    diagonal_color: null,
    zoom: false,
    color_scale_type: "sequential",
    colormap: null,
    reverse_colormap: false,
    color_title: null,
    size_title: null,
    point_size: 6,
    point_alpha: null,
    palette: null,
    square: false,
    equal_axes: false,
    pad: 0.04,
    xlim: null,
    ylim: null,
    xlab: null,
    ylab: null,
    margin_top: null,
    margin_right: null,
    margin_bottom: null,
    margin_left: null
  });
  var SCATTER3D_DEFAULTS = /* @__PURE__ */ Object.freeze({
    type: "scatter3d",
    title: null,
    show_x_grid: null,
    show_y_grid: null,
    show_z_grid: null,
    xlim: null,
    ylim: null,
    zlim: null,
    x: null,
    y: null,
    z: null,
    group: null,
    alpha: 20,
    beta: 40,
    projection: "perspective",
    distance: 250,
    view_size: 190,
    point_size: 8,
    opacity: null,
    mode: "points",
    order: "input",
    line_width: 2,
    xlab: null,
    ylab: null,
    zlab: null,
    palette: null,
    fit: null,
    fit_params: null,
    fit_per_group: true,
    n_fit: 25,
    fit_alpha: 0.35
  });
  var SIGNIFICANCE_DEFAULTS = /* @__PURE__ */ Object.freeze({
    type: "significance",
    title: null,
    legend_position: "top-right",
    legend_placement: "outside",
    legend_orientation: null,
    legend_title: null,
    show_x_grid: null,
    show_y_grid: null,
    caption: null,
    view: "volcano",
    estimate: "estimate",
    p_value: "p_value",
    label: null,
    group: null,
    palette: null,
    p_adjust_method: "holm",
    n_tests: null,
    p_transform: "neg_log10",
    p_thresh: 0.05,
    x_thresh: 0,
    zero_cap: null,
    annotate_n: 7,
    reference: true,
    legend: true,
    zoom: false,
    negative_color: null,
    neutral_color: null,
    positive_color: null,
    alpha: 0.8,
    point_size: 8,
    xlab: null,
    ylab: null,
    xlim: null,
    ylim: null,
    margin_top: null,
    margin_right: null,
    margin_bottom: null,
    margin_left: null
  });
  var SPECTROGRAM_DEFAULTS = /* @__PURE__ */ Object.freeze({
    type: "spectrogram",
    title: null,
    legend_position: "right",
    legend_placement: "outside",
    legend_orientation: null,
    legend_title: null,
    caption: null,
    sample_rate: null,
    n_fft: 256,
    window: "hanning",
    overlap: null,
    power: true,
    db: true,
    db_range: 80,
    freq_scale: "linear",
    freq_range: null,
    time_range: null,
    freq_unit: "Hz",
    time_unit: "s",
    colormap: ["magma"],
    reverse_colormap: false,
    n_colors: 256,
    value_limits: null,
    show_colorbar: true,
    colorbar_title: null,
    xlab: null,
    ylab: null,
    margin_top: null,
    margin_right: null,
    margin_bottom: null,
    margin_left: null
  });
  var SUNBURST_DEFAULTS = /* @__PURE__ */ Object.freeze({
    type: "sunburst",
    title: null,
    levels: null,
    value: null,
    label_depth: 2,
    min_angle: 0,
    label_rotate: "radial",
    radius: "85%",
    inner_radius: "18%",
    border_width: 1,
    palette: null
  });
  var SURVIVAL_DEFAULTS = /* @__PURE__ */ Object.freeze({
    type: "survival",
    title: null,
    legend_position: "top-right",
    legend_placement: "outside",
    legend_orientation: null,
    legend_title: null,
    show_x_grid: null,
    show_y_grid: null,
    caption: null,
    margin_top: null,
    margin_right: null,
    margin_bottom: null,
    margin_left: null,
    time: "time",
    survival: "survival",
    group: null,
    lower: null,
    upper: null,
    n_censor: null,
    n_risk: null,
    show_ci: true,
    show_censors: true,
    show_median: true,
    landmarks: null,
    risk_table: false,
    show_risk_names: false,
    ci_opacity: 0.15,
    line_width: 2,
    censor_size: 8,
    digits: 3,
    palette: null,
    legend: true,
    xlab: "Time",
    ylab: "Survival probability"
  });
  var TIMESERIES_DEFAULTS = /* @__PURE__ */ Object.freeze({
    type: "timeseries",
    title: null,
    legend_position: "top-right",
    legend_placement: "outside",
    legend_orientation: null,
    legend_title: null,
    show_x_grid: null,
    show_y_grid: null,
    xlim: null,
    ylim: null,
    margin_top: null,
    margin_right: null,
    margin_bottom: null,
    margin_left: null,
    x: null,
    y: null,
    group: null,
    xlab: null,
    ylab: null,
    palette: null,
    zoom: false,
    x2: null,
    zt: null,
    shade_bin: null,
    show_zt_every: 1,
    y2: null,
    y2lab: null,
    window: 7,
    roll_fn: "mean",
    align: "center",
    min_obs: null,
    roll_width: 2,
    roll_color: null,
    raw_opacity: 0.5,
    points: true
  });
  var TREEMAP_DEFAULTS = /* @__PURE__ */ Object.freeze({
    type: "treemap",
    title: null,
    levels: null,
    value: null,
    show_labels: true,
    border_width: 1,
    palette: null
  });
  var LIGHT_THEME_DEFAULTS = /* @__PURE__ */ Object.freeze({
    scheme: "light",
    font_family: null,
    base_font_size: 14,
    title_font_size: null,
    subtitle_font_size: null,
    axis_label_font_size: null,
    legend_font_size: null,
    tooltip_font_size: null,
    colorbar_font_size: null,
    font_weight: null,
    title_font_weight: null,
    title_position: "left",
    title_align_to: "plot_area",
    title_coordinates: null,
    legend_coordinates: null,
    palette: Object.freeze([
      "#6CA3A0",
      "#F08904",
      "#BE2E5F",
      "#B3CFE8",
      "#0F6A66",
      "#FDB808",
      "#EA384A",
      "#466D96",
      "#526551",
      "#F384FF",
      "#7D0830",
      "#375D86",
      "#B1A7B3",
      "#7364F2",
      "#895140",
      "#C5A267"
    ]),
    bg_color: "#ffffff",
    fg_color: "rgba(0, 0, 0, 0.7)",
    title_color: null,
    subtitle_color: "rgba(0, 0, 0, 0.54)",
    legend_color: null,
    axis_color: null,
    grid_color: null,
    grid_opacity: null,
    grid_style: null,
    tooltip_bg: null,
    tooltip_border_color: null,
    tooltip_color: null,
    negative_color: "#2D83D3",
    neutral_color: "#808080",
    positive_color: "#C55E28",
    axis_label_gap: 0.6666666666666666,
    axis_name_gap: 0.625,
    axis_name_location: "middle",
    show_axis_lines: null,
    legend_item_gap: null,
    a3: Object.freeze({
      region_palette: Object.freeze([
        "#0F766E",
        "#2563EB",
        "#D97706",
        "#7C3AED",
        "#DC2626",
        "#0891B2"
      ]),
      site_palette: Object.freeze(["#0EA5E9", "#14B8A6", "#E11D48", "#A855F7", "#F97316", "#16A34A"]),
      ptm_palette: Object.freeze(["#0284C7", "#F59E0B", "#10B981", "#8B5CF6", "#EF4444", "#14B8A6"]),
      processing_palette: Object.freeze([
        "#D97706",
        "#DC2626",
        "#0EA5E9",
        "#9333EA",
        "#16A34A",
        "#DB2777"
      ]),
      residue_fill_color: "#efefef",
      residue_stroke_color: "#44403C",
      label_color: "#1C1917",
      position_label_color: "#78716C",
      variant_color: "#FA6E1E",
      disease_variant_color: "#E266AE"
    }),
    echarts: null
  });
  var DARK_THEME_DEFAULTS = /* @__PURE__ */ Object.freeze({
    scheme: "dark",
    font_family: null,
    base_font_size: 14,
    title_font_size: null,
    subtitle_font_size: null,
    axis_label_font_size: null,
    legend_font_size: null,
    tooltip_font_size: null,
    colorbar_font_size: null,
    font_weight: null,
    title_font_weight: null,
    title_position: "left",
    title_align_to: "plot_area",
    title_coordinates: null,
    legend_coordinates: null,
    palette: Object.freeze([
      "#6CA3A0",
      "#F08904",
      "#BE2E5F",
      "#B3CFE8",
      "#0F6A66",
      "#FDB808",
      "#EA384A",
      "#466D96",
      "#526551",
      "#F384FF",
      "#7D0830",
      "#375D86",
      "#B1A7B3",
      "#7364F2",
      "#895140",
      "#C5A267"
    ]),
    bg_color: "#181818",
    fg_color: "rgba(255, 255, 255, 0.7)",
    title_color: "rgba(255, 255, 255, 0.9)",
    subtitle_color: "rgba(255, 255, 255, 0.5)",
    legend_color: null,
    axis_color: "rgba(255, 255, 255, 0.3)",
    grid_color: "rgba(255, 255, 255, 0.1)",
    grid_opacity: null,
    grid_style: null,
    tooltip_bg: "rgba(20, 20, 20, 0.9)",
    tooltip_border_color: "rgba(255, 255, 255, 0.1)",
    tooltip_color: null,
    negative_color: "#2D83D3",
    neutral_color: "#808080",
    positive_color: "#C55E28",
    axis_label_gap: 0.6666666666666666,
    axis_name_gap: 0.625,
    axis_name_location: "middle",
    show_axis_lines: null,
    legend_item_gap: null,
    a3: Object.freeze({
      region_palette: Object.freeze([
        "#0F766E",
        "#2563EB",
        "#D97706",
        "#7C3AED",
        "#DC2626",
        "#0891B2"
      ]),
      site_palette: Object.freeze(["#0EA5E9", "#14B8A6", "#E11D48", "#A855F7", "#F97316", "#16A34A"]),
      ptm_palette: Object.freeze(["#0284C7", "#F59E0B", "#10B981", "#8B5CF6", "#EF4444", "#14B8A6"]),
      processing_palette: Object.freeze([
        "#D97706",
        "#DC2626",
        "#0EA5E9",
        "#9333EA",
        "#16A34A",
        "#DB2777"
      ]),
      residue_fill_color: "#181818",
      residue_stroke_color: "#a1a1aa",
      label_color: "#fafafa",
      position_label_color: "#a1a1aa",
      variant_color: "#fb923c",
      disease_variant_color: "#f472b6"
    }),
    echarts: null
  });

  // src/options/members.ts
  function membersOf(defaults) {
    return Object.freeze(Object.keys(defaults));
  }

  // src/shared/caption.ts
  var CAPTION_ID = "rtemis-caption";
  var CAPTION_MARGIN = 8;
  function titleAndCaption(title, { caption }) {
    if (!caption) return title ? { title } : {};
    const line = {
      id: CAPTION_ID,
      // An empty text would take a line of its own over the subtext.
      text: "",
      textStyle: { lineHeight: 0 },
      subtext: caption,
      itemGap: 0,
      left: "left",
      bottom: "bottom",
      textAlign: "left",
      textVerticalAlign: "top",
      padding: [0, CAPTION_MARGIN, CAPTION_MARGIN, CAPTION_MARGIN]
    };
    return { title: title ? [title, line] : [line] };
  }

  // src/shared/layout.ts
  var DEFAULT_MARGIN = 36;
  var SIDES = ["top", "right", "bottom", "left"];
  var DEFAULT_SIDES = Symbol("sides with the default margin");
  function hasDefaultMargin(grid, side) {
    return grid[DEFAULT_SIDES]?.includes(side) ?? false;
  }
  var HEADER_GAP = 12;
  var HEADER_TOP = 6;
  var AUTO_TOP = Symbol("top margin of the header");
  function withAutoTop(grid, isAuto = true) {
    return isAuto ? Object.assign(grid, { [AUTO_TOP]: true }) : grid;
  }
  function hasAutoTop(grid) {
    return AUTO_TOP in grid;
  }
  var LEAST_MARGIN = 8;
  var NARROW_WIDTH = 300;
  var FULL_WIDTH = 600;
  var SHORT_HEIGHT = 150;
  var FULL_HEIGHT = 300;
  function marginBetween(extent3, from, to) {
    const within = Math.max(0, Math.min(1, (extent3 - from) / (to - from)));
    return Math.round(LEAST_MARGIN + within * (DEFAULT_MARGIN - LEAST_MARGIN));
  }
  function sideMargin(width) {
    return marginBetween(width, NARROW_WIDTH, FULL_WIDTH);
  }
  function endMargin(height) {
    return marginBetween(height, SHORT_HEIGHT, FULL_HEIGHT);
  }
  var TIME_AXIS_LABEL = Object.freeze({ hideOverlap: true });
  var AXIS_LABEL_INSET_EM = 0.09;
  function axisLabelInset(fontSize) {
    return fontSize * AXIS_LABEL_INSET_EM;
  }
  function cartesianGrid(config, axisNames) {
    const unset = SIDES.filter((side) => typeof config[`margin_${side}`] !== "number");
    const margins = SIDES.map((side) => [side, config[`margin_${side}`] ?? DEFAULT_MARGIN]);
    const grid = {
      ...Object.fromEntries(margins),
      [DEFAULT_SIDES]: unset,
      outerBoundsMode: "same",
      outerBoundsContain: axisNames ? "all" : "axisLabel"
    };
    return withAutoTop(grid, unset.includes("top"));
  }
  var ZOOM_SLIDER_IDS = Object.freeze({
    x: "rtemis-zoom-slider-x",
    y: "rtemis-zoom-slider-y"
  });
  var SLIDER_SIZE = 30;
  var SLIDER_HANDLE = 7;
  var SLIDER_GAP = 8;
  function axisZoom(axis, grid, options = {}) {
    const side = axis === "x" ? "bottom" : "right";
    const current = grid[side];
    const margin = typeof current === "number" ? current : axis === "x" ? 80 : 15;
    const index = axis === "x" ? { xAxisIndex: 0 } : { yAxisIndex: 0 };
    grid[side] = margin + SLIDER_HANDLE + SLIDER_SIZE + SLIDER_GAP;
    return [
      {
        type: "slider",
        id: ZOOM_SLIDER_IDS[axis],
        start: 0,
        end: 100,
        ...index,
        ...options,
        [side]: margin + SLIDER_HANDLE,
        ...axis === "x" ? { height: SLIDER_SIZE } : { width: SLIDER_SIZE }
      },
      { type: "inside", ...index, ...options, zoomOnMouseWheel: "shift", moveOnMouseMove: true }
    ];
  }
  function placeZoomSlider(option) {
    const zooms = [option.dataZoom ?? []].flat();
    const ids = Object.values(ZOOM_SLIDER_IDS);
    const slider = zooms.find((z) => ids.includes(z?.id));
    const grid = [option.grid ?? []].flat()[0];
    if (!slider || !grid) return;
    const side = slider.yAxisIndex !== void 0 ? "right" : "bottom";
    const current = grid[side];
    const margin = typeof current === "number" ? current : side === "bottom" ? 80 : 15;
    slider[side] = margin + SLIDER_HANDLE;
    grid[side] = margin + SLIDER_HANDLE + SLIDER_SIZE + SLIDER_GAP;
  }
  function xyZoom(boxZoom) {
    const inside = (index) => ({
      type: "inside",
      ...index,
      filterMode: "none",
      zoomOnMouseWheel: "shift",
      moveOnMouseMove: true
    });
    return {
      dataZoom: [inside({ xAxisIndex: 0 }), inside({ yAxisIndex: 0 })],
      toolbox: {
        show: true,
        right: 12,
        top: 8,
        itemSize: 14,
        showTitle: false,
        iconStyle: { borderColor: "#808080" },
        emphasis: { iconStyle: { borderColor: "#3F6FB5" } },
        feature: {
          ...boxZoom ? {
            dataZoom: {
              filterMode: "none",
              brushStyle: {
                color: "rgba(128,128,128,0.2)",
                borderColor: "rgba(128,128,128,0.6)",
                borderWidth: 1
              },
              title: { zoom: "Box zoom", back: "Undo zoom" }
            }
          } : {},
          restore: { title: "Reset" }
        }
      }
    };
  }

  // src/theme/tokens.ts
  var A3_THEME_MEMBERS = /* @__PURE__ */ membersOf(LIGHT_THEME_DEFAULTS.a3);
  var A3_THEME_TOKENS = Object.freeze({
    light: LIGHT_THEME_DEFAULTS.a3,
    dark: DARK_THEME_DEFAULTS.a3
  });
  function a3ThemeTokens(scheme, a3) {
    const defaults = A3_THEME_TOKENS[scheme === "dark" ? "dark" : "light"];
    return Object.freeze({ ...defaults, ...present(a3 ?? {}) });
  }
  var RTEMIS_PALETTE = LIGHT_THEME_DEFAULTS.palette;
  var SIGN_COLORS = Object.freeze({
    negative: LIGHT_THEME_DEFAULTS.negative_color,
    neutral: LIGHT_THEME_DEFAULTS.neutral_color,
    positive: LIGHT_THEME_DEFAULTS.positive_color
  });
  function lightThemeTokens(overrides = {}) {
    return themeTokens(LIGHT_THEME_DEFAULTS, overrides);
  }
  function darkThemeTokens(overrides = {}) {
    return themeTokens(DARK_THEME_DEFAULTS, overrides);
  }
  function themeTokens(defaults, overrides) {
    return Object.freeze({ ...present(defaults), ...overrides });
  }
  var DEFAULT_FONT_FAMILY = "system-ui, -apple-system, BlinkMacSystemFont, 'Segoe UI', sans-serif";
  var GENERIC_FONT_FAMILIES = /* @__PURE__ */ new Set([
    "serif",
    "sans-serif",
    "monospace",
    "cursive",
    "fantasy",
    "math",
    "emoji",
    "fangsong",
    "system-ui",
    "ui-serif",
    "ui-sans-serif",
    "ui-monospace",
    "ui-rounded",
    "-apple-system",
    "blinkmacsystemfont"
  ]);
  function fontStack(fontFamily) {
    if (fontFamily === void 0 || fontFamily === null) return DEFAULT_FONT_FAMILY;
    const entries = fontFamily.split(",").map((e) => e.trim()).filter((e) => e.length > 0);
    if (entries.length === 0) throw new Error("`font_family` must be a nonempty font family.");
    const ident = /^-?[A-Za-z_][A-Za-z0-9_-]*( +-?[A-Za-z_][A-Za-z0-9_-]*)*$/;
    const quoted = /^(['"]).*\1$/;
    const variable = /^var\(.*\)$/i;
    const out = entries.map((e) => {
      const generic = GENERIC_FONT_FAMILIES.has(e.toLowerCase());
      return quoted.test(e) || generic || ident.test(e) || variable.test(e) ? e : `'${e.replaceAll("'", "\\'")}'`;
    });
    const last = entries[entries.length - 1] ?? "";
    if (!GENERIC_FONT_FAMILIES.has(last.toLowerCase())) out.push(DEFAULT_FONT_FAMILY);
    return out.join(", ");
  }
  function em(length, size) {
    return length === void 0 || length === null ? void 0 : length * size;
  }
  function roundHalfEven(x) {
    const floor = Math.floor(x);
    const diff = x - floor;
    if (Math.abs(diff - 0.5) > 1e-9) return Math.round(x);
    return floor % 2 === 0 ? floor : floor + 1;
  }
  function themeFontSizes(tokens) {
    const base = tokens.base_font_size;
    return {
      base,
      title: tokens.title_font_size ?? roundHalfEven(base * 1.2),
      subtitle: tokens.subtitle_font_size ?? base,
      axisLabel: tokens.axis_label_font_size ?? base,
      legend: tokens.legend_font_size ?? base,
      tooltip: tokens.tooltip_font_size ?? base
    };
  }
  function present(entries) {
    return Object.fromEntries(
      Object.entries(entries).filter(([, v]) => v !== void 0 && v !== null)
    );
  }
  function zoomSliderStyle(dark) {
    return {
      backgroundColor: "rgba(128,128,128,0.06)",
      borderColor: dark ? "#606060" : "#b0b0b0",
      fillerColor: "rgba(128,128,128,0.18)",
      dataBackground: {
        lineStyle: { color: "#808080" },
        areaStyle: { color: "#808080", opacity: 0.12 }
      },
      selectedDataBackground: {
        lineStyle: { color: dark ? "#b0b0b0" : "#707070" },
        areaStyle: { color: "#808080", opacity: 0.25 }
      },
      handleStyle: {
        color: dark ? "#303030" : "#ffffff",
        borderColor: dark ? "#909090" : "#808080"
      },
      moveHandleStyle: { color: "#909090", opacity: 0.6 },
      brushStyle: { color: "#808080", opacity: 0.3 },
      emphasis: {
        handleStyle: { borderColor: dark ? "#cccccc" : "#505050" },
        moveHandleStyle: { color: dark ? "#b0b0b0" : "#707070" }
      }
    };
  }
  var SERIES_THEME = Object.freeze({
    line: Object.freeze({ symbol: "circle" }),
    radar: Object.freeze({ symbol: "circle" })
  });
  function themeOption(tokens) {
    const sizes = themeFontSizes(tokens);
    const dark = tokens.scheme === "dark";
    const fg = tokens.fg_color;
    const textStyle = present({
      color: fg,
      fontFamily: fontStack(tokens.font_family),
      fontSize: sizes.base,
      fontWeight: tokens.font_weight
    });
    const withText = (style) => ({ ...textStyle, ...style });
    const axisLabelText = present({
      fontSize: sizes.axisLabel,
      color: fg,
      fontWeight: tokens.font_weight
    });
    const axisLabel = present({
      ...axisLabelText,
      margin: em(tokens.axis_label_gap, sizes.axisLabel)
    });
    const nameMargin = em(tokens.axis_name_gap, sizes.base);
    const nameTextStyle = nameMargin === void 0 ? void 0 : { textMargin: [nameMargin, 3, nameMargin, 3] };
    const axisLineStyle = tokens.axis_color ? { lineStyle: { color: tokens.axis_color } } : {};
    const axisLine = Object.keys(axisLineStyle).length > 0 || tokens.show_axis_lines !== void 0 && tokens.show_axis_lines !== null ? present({ show: tokens.show_axis_lines, ...axisLineStyle }) : void 0;
    const axisTick = { show: false };
    const gridLine = present({
      color: tokens.grid_color,
      opacity: tokens.grid_opacity,
      type: tokens.grid_style
    });
    const splitLine = Object.keys(gridLine).length > 0 ? { lineStyle: gridLine } : void 0;
    const axisName2 = present({ nameLocation: tokens.axis_name_location, nameTextStyle });
    const valueAxis3 = present({ ...axisName2, axisLabel, axisLine, axisTick, splitLine });
    const gridLine3D = present({ color: tokens.grid_color, opacity: tokens.grid_opacity });
    const axis3D = present({
      axisLabel: present({ ...axisLabelText, fontFamily: textStyle.fontFamily }),
      nameTextStyle: textStyle,
      axisLine: { lineStyle: { color: tokens.axis_color ?? tokens.neutral_color } },
      splitLine: Object.keys(gridLine3D).length > 0 ? { lineStyle: gridLine3D } : void 0
    });
    const radar = present({
      ...SERIES_THEME.radar,
      axisName: axisLabelText,
      axisLine,
      splitLine,
      splitArea: tokens.grid_color ? { areaStyle: { color: ["rgba(0, 0, 0, 0)", tokens.grid_color] } } : void 0
    });
    return {
      color: [...tokens.palette],
      backgroundColor: tokens.bg_color,
      textStyle,
      title: {
        left: tokens.title_position ?? "left",
        top: HEADER_TOP,
        // `fitTitle()` reads it.
        rtemisAlignTo: tokens.title_align_to ?? "plot_area",
        // `titlePlace()` reads it.
        ...present({ rtemisPlace: tokens.title_coordinates }),
        // The text is as far from the edge as that of a caption.
        padding: [5, CAPTION_MARGIN],
        textStyle: withText(
          present({
            color: tokens.title_color,
            fontSize: sizes.title,
            fontWeight: tokens.title_font_weight
          })
        ),
        subtextStyle: withText(present({ color: tokens.subtitle_color, fontSize: sizes.subtitle }))
      },
      legend: present({
        // `legendPlace()` reads it.
        rtemisPlace: tokens.legend_coordinates,
        itemGap: em(tokens.legend_item_gap, sizes.legend),
        textStyle: withText({ color: tokens.legend_color ?? fg, fontSize: sizes.legend })
      }),
      // The pointer line and its value label on an axis, in the neutral color.
      axisPointer: {
        lineStyle: { color: tokens.neutral_color },
        label: { backgroundColor: tokens.neutral_color }
      },
      tooltip: present({
        backgroundColor: tokens.tooltip_bg,
        borderColor: tokens.tooltip_border_color,
        textStyle: withText({ color: tokens.tooltip_color ?? fg, fontSize: sizes.tooltip })
      }),
      visualMap: {
        textStyle: present({ ...textStyle, fontSize: tokens.colorbar_font_size ?? sizes.base })
      },
      // Neutral controls leave the palette to encode data; every accent-bearing
      // slider state is set so ECharts' blue defaults cannot show.
      dataZoom: { ...zoomSliderStyle(dark), textStyle: axisLabelText },
      ...SERIES_THEME,
      radar,
      categoryAxis: present({
        ...axisName2,
        axisLabel,
        axisLine,
        axisTick,
        splitLine: { show: false }
      }),
      valueAxis: valueAxis3,
      logAxis: valueAxis3,
      timeAxis: valueAxis3,
      valueAxis3D: axis3D,
      categoryAxis3D: axis3D,
      logAxis3D: axis3D,
      timeAxis3D: axis3D
    };
  }
  var THEME_DOCUMENT_MEMBERS = /* @__PURE__ */ Object.freeze([
    ...membersOf(LIGHT_THEME_DEFAULTS),
    "origin",
    "writer"
  ]);
  function resolveTheme(doc) {
    const origin = { ...doc.origin ?? {} };
    const out = { ...doc };
    const derive = (name, value) => {
      if (out[name] === void 0 || out[name] === null) {
        out[name] = value;
        origin[name] = "derived";
      }
    };
    const base = doc.base_font_size;
    derive("title_font_size", roundHalfEven(base * 1.2));
    for (const name of [
      "subtitle_font_size",
      "axis_label_font_size",
      "legend_font_size",
      "tooltip_font_size",
      "colorbar_font_size"
    ]) {
      derive(name, base);
    }
    for (const name of ["title_color", "subtitle_color", "legend_color", "tooltip_color"]) {
      derive(name, doc.fg_color);
    }
    derive("font_family", DEFAULT_FONT_FAMILY);
    if (out.a3 === void 0 || out.a3 === null) {
      derive("a3", a3ThemeTokens(doc.scheme));
    } else {
      out.a3 = a3ThemeTokens(doc.scheme, doc.a3);
    }
    return { ...out, origin };
  }
  function mergePatch(target, patch) {
    const out = { ...target };
    for (const [key, value] of Object.entries(patch)) {
      if (value === null) {
        delete out[key];
      } else if (typeof value === "object" && !Array.isArray(value) && typeof out[key] === "object" && out[key] !== null && !Array.isArray(out[key])) {
        out[key] = mergePatch(out[key], value);
      } else {
        out[key] = value;
      }
    }
    return out;
  }
  function themeObject(doc) {
    const { echarts, ...tokens } = doc;
    const option = themeOption(tokens);
    return echarts ? mergePatch(option, echarts) : option;
  }

  // src/shared/color.ts
  function channelsOf(color) {
    const text = color.replace(/\s/g, "").replace(/^#(.)(.)(.)$/, "#$1$1$2$2$3$3");
    const rgb2 = /^rgba?\(([\d.]+),([\d.]+),([\d.]+)(?:,([\d.]+))?\)$/i.exec(text);
    if (rgb2) return [Number(rgb2[1]), Number(rgb2[2]), Number(rgb2[3]), Number(rgb2[4] ?? 1)];
    const hex = /^#([0-9a-f]{2})([0-9a-f]{2})([0-9a-f]{2})([0-9a-f]{2})?$/i.exec(text);
    if (!hex) return null;
    const [r, g, b, a] = hex.slice(1).map((h) => Number.parseInt(h ?? "ff", 16));
    return [r, g, b, a / 255];
  }
  function rgbOf(color) {
    const c = channelsOf(color);
    if (!c) throw new Error(`'${color}' is not a #rrggbb or rgb() color.`);
    return [c[0], c[1], c[2]];
  }
  function withAlpha(color, alpha) {
    const c = channelsOf(color);
    return c?.[3] === 1 ? `rgba(${c[0]}, ${c[1]}, ${c[2]}, ${alpha})` : color;
  }
  var hex2 = (v, round2 = Math.round) => round2(Math.min(255, Math.max(0, v))).toString(16).padStart(2, "0").toUpperCase();
  function colorRamp(colors, n) {
    const stops = colors.map(rgbOf);
    if (stops.length === 0) throw new Error("A color ramp needs at least one color.");
    if (stops.length === 1 || n === 1) {
      const [r, g, b] = stops[0];
      return Array.from({ length: n }, () => `#${hex2(r)}${hex2(g)}${hex2(b)}`);
    }
    const k = stops.length;
    const at = (i, m) => i * (1 / (m - 1));
    return Array.from({ length: n }, (_, i) => {
      const x = at(i, n);
      let j = 0;
      while (j < k - 2 && x > at(j + 1, k)) j++;
      const x0 = at(j, k);
      const x1 = at(j + 1, k);
      const a = stops[j];
      const b = stops[j + 1];
      const channel = (c) => {
        const y0 = a[c] / 255;
        const y1 = b[c] / 255;
        const y = y0 + (y1 - y0) * ((x - x0) / (x1 - x0));
        return Math.min(1, Math.max(0, y)) * 255;
      };
      return `#${[0, 1, 2].map((c) => hex2(channel(c), Math.trunc)).join("")}`;
    });
  }
  function divergingRamp(negative, mid, positive, limits, n = 101) {
    const span = limits[1] - limits[0];
    const nNeg = Math.max(2, Math.min(n - 1, Math.round(Math.abs(limits[0]) / span * (n - 1)) + 1));
    const nPos = Math.max(2, n - nNeg + 1);
    return [...colorRamp([negative, mid], nNeg), ...colorRamp([mid, positive], nPos).slice(1)];
  }
  var WHITE = [95.047, 100, 108.883];
  function hcl(h, c, l) {
    const rad = h * Math.PI / 180;
    const u = c * Math.cos(rad);
    const v = c * Math.sin(rad);
    const [xn, yn, zn] = WHITE;
    const y = l > 7.999592 ? yn * ((l + 16) / 116) ** 3 : yn * l / 903.3;
    const t = xn + 15 * yn + 3 * zn;
    const un = 4 * xn / t;
    const vn = 9 * yn / t;
    const uu = u / (13 * l) + un;
    const vv = v / (13 * l) + vn;
    const x = 9 * y * uu / (4 * vv);
    const z = -x / 3 - 5 * y + 3 * y / vv;
    const lin = [
      (3.240479 * x - 1.53715 * y - 0.498535 * z) / yn,
      (-0.969256 * x + 1.875992 * y + 0.041556 * z) / yn,
      (0.055648 * x - 0.204043 * y + 1.057311 * z) / yn
    ];
    const gamma = (u2) => u2 > 304e-5 ? 1.055 * u2 ** (1 / 2.4) - 0.055 : 12.92 * u2;
    return `#${lin.map((ch) => hex2(255 * Math.min(1, Math.max(0, gamma(ch))))).join("")}`;
  }
  function dark3(n) {
    return Array.from({ length: n }, (_, i) => hcl(360 * i / n, 80, 60));
  }

  // src/shared/format.ts
  var SIGNIFICANT_DIGITS = 3;
  function formatNumber(value, digits = SIGNIFICANT_DIGITS) {
    if (typeof value !== "number" || !Number.isFinite(value)) return value;
    if (Number.isInteger(value)) return String(value);
    const magnitude = Math.abs(value);
    if (magnitude < 1e-3 || magnitude >= 1e15) return value.toExponential(digits - 1);
    if (Math.floor(Math.log10(magnitude)) + 1 >= digits) return value.toFixed(0);
    const rounded2 = Number(value.toPrecision(digits));
    const decimals = Math.max(0, digits - 1 - Math.floor(Math.log10(Math.abs(rounded2))));
    return rounded2.toFixed(decimals);
  }
  function tooltipValue(value) {
    return formatNumber(value);
  }
  function ddSci(value, decimals = 2, hi = 1e6) {
    if (value === null || value === void 0 || !Number.isFinite(value)) return "NA";
    if (value === 0) return 0 .toFixed(decimals);
    if (Math.abs(value) >= hi) return scientific(Number(value.toFixed(decimals)), decimals);
    if (Number(value.toFixed(decimals)) === 0) return scientific(value, 2);
    return value.toFixed(decimals);
  }
  function scientific(value, digits) {
    const [mantissa = "", exponent = "0"] = value.toExponential(Math.max(0, digits - 1)).split("e");
    const trimmed = mantissa.includes(".") ? mantissa.replace(/\.?0+$/, "") : mantissa;
    const e = Number(exponent);
    return `${trimmed}e${e < 0 ? "-" : "+"}${String(Math.abs(e)).padStart(2, "0")}`;
  }
  function tickLabel(decimals) {
    return (value) => ddSci(typeof value === "number" ? value : Number(value), decimals);
  }
  var ENTITIES = Object.freeze({
    "&": "&amp;",
    "<": "&lt;",
    ">": "&gt;",
    '"': "&quot;",
    "'": "&#39;"
  });
  function escapeHtml(value) {
    return String(value).replace(/[&<>"']/g, (c) => ENTITIES[c]);
  }

  // src/charts/a3/layout.ts
  var AMINO_ACID_NAMES = Object.freeze({
    A: "Alanine",
    R: "Arginine",
    N: "Asparagine",
    D: "Aspartate",
    C: "Cysteine",
    Q: "Glutamine",
    E: "Glutamate",
    G: "Glycine",
    H: "Histidine",
    I: "Isoleucine",
    L: "Leucine",
    K: "Lysine",
    M: "Methionine",
    F: "Phenylalanine",
    P: "Proline",
    S: "Serine",
    T: "Threonine",
    W: "Tryptophan",
    Y: "Tyrosine",
    V: "Valine",
    B: "Aspartic acid or Asparagine",
    Z: "Glutamine or Glutamic acid",
    X: "(Any)",
    "*": "Termination codon"
  });
  var DEFAULT_MARGIN_TOP = 24;
  var DEFAULT_MARGIN_TOP_WITH_TITLE = 64;
  var DEFAULT_MARGIN_BOTTOM = 24;
  var DEFAULT_TITLE_TOP = 32;
  var DEFAULT_TITLE_BOTTOM_GAP = 14;
  function createA3LayoutModel(input, options = {}) {
    const data = input;
    const sequenceLength = data.sequence.length;
    const nPerRow = normalizeNPerRow(options.nPerRow ?? A3_DEFAULTS.n_per_row);
    const residueSpacing = normalizeResidueSpacing(
      options.residueSpacing ?? A3_DEFAULTS.residue_spacing
    );
    const coordinates2 = createSequenceCoordinates(sequenceLength, nPerRow);
    const residues = Array.from(data.sequence).map(
      (residue, index) => Object.freeze({
        position: index + 1,
        residue,
        residueName: AMINO_ACID_NAMES[residue] ?? residue,
        x: scaleResidueXCoordinate(coordinates2.xs[index] ?? 0, residueSpacing),
        y: coordinates2.ys[index] ?? 0
      })
    );
    return Object.freeze({
      data,
      nPerRow,
      residues: Object.freeze(residues),
      bounds: computeBounds(residues)
    });
  }
  function resolveA3VisualizationHeight(input, options = {}) {
    const model = createA3LayoutModel(input, options);
    return resolveA3VisualizationHeightFromModel(model, options);
  }
  function resolveA3TitleTop(options = {}) {
    return options.titleTop ?? DEFAULT_TITLE_TOP;
  }
  function resolveA3TitleMarginTop(options = {}) {
    if (options.title === void 0) {
      return DEFAULT_MARGIN_TOP;
    }
    const fontSize = options.fontSize ?? A3_DEFAULTS.font_size;
    return Math.max(
      DEFAULT_MARGIN_TOP_WITH_TITLE,
      resolveA3TitleTop(options) + fontSize + DEFAULT_TITLE_BOTTOM_GAP
    );
  }
  function createSequenceCoordinates(length, nPerRow) {
    if (!Number.isInteger(length) || length <= 0) {
      throw new RangeError("A3 layout length must be a positive integer.");
    }
    const xs = [];
    const ys = [];
    const xPattern = [...range(1, nPerRow), ...range(nPerRow - 1, 2)];
    const yPattern = [1];
    const nRows = Math.ceil((length - 1) / (nPerRow - 1));
    const repeated = repeatEach(stepSequence(1, nRows, 1), nPerRow - 1, Math.max(0, length - 1));
    yPattern.push(...repeated);
    for (let index = 0; index < length; index += 1) {
      xs.push(xPattern[index % xPattern.length] ?? 1);
      ys.push(yPattern[index] ?? 1);
    }
    const period = 2 * nPerRow - 2;
    const borderOffset = 1 - Math.sqrt(3) / 2;
    for (let index = nPerRow - 1; index < length; index += period) {
      ys[index] = (ys[index] ?? 0) + 0.5;
      xs[index] = (xs[index] ?? 0) - borderOffset;
    }
    for (let index = 2 * nPerRow - 2; index < length; index += period) {
      ys[index] = (ys[index] ?? 0) + 0.5;
      xs[index] = (xs[index] ?? 0) + borderOffset;
    }
    return Object.freeze({ xs: Object.freeze(xs), ys: Object.freeze(ys) });
  }
  function normalizeNPerRow(value) {
    if (!Number.isInteger(value) || value <= 1) {
      throw new RangeError("A3 visualization nPerRow must be an integer > 1.");
    }
    return value;
  }
  function normalizeResidueSpacing(value) {
    if (!Number.isFinite(value) || value <= 0) {
      throw new RangeError("A3 visualization residueSpacing must be > 0.");
    }
    return value;
  }
  function scaleResidueXCoordinate(x, residueSpacing) {
    if (residueSpacing === 1) {
      return x;
    }
    return 1 + (x - 1) * residueSpacing;
  }
  function resolveA3VisualizationHeightFromModel(model, options = {}) {
    if (options.height !== void 0) {
      return options.height;
    }
    const markerSize = options.markerSize ?? A3_DEFAULTS.marker_size;
    const topMargin = resolveA3TitleMarginTop(options);
    const bottomMargin = DEFAULT_MARGIN_BOTTOM;
    const verticalSpan = model.bounds.maxY - model.bounds.minY;
    const bodyHeight = markerSize * (2 * verticalSpan + 1);
    return Math.ceil(topMargin + bottomMargin + bodyHeight);
  }
  function computeBounds(residues) {
    const xs = residues.map((residue) => residue.x);
    const ys = residues.map((residue) => residue.y);
    return Object.freeze({
      minX: Math.min(...xs),
      maxX: Math.max(...xs),
      minY: Math.min(...ys),
      maxY: Math.max(...ys)
    });
  }
  function range(start, end) {
    if (start <= end) {
      return Array.from({ length: end - start + 1 }, (_, index) => start + index);
    }
    return Array.from({ length: start - end + 1 }, (_, index) => start - index);
  }
  function stepSequence(start, end, step) {
    const values = [];
    for (let value = start; value <= end; value += step) {
      values.push(value);
    }
    return values;
  }
  function repeatEach(values, repeatCount, outputLength) {
    const output = [];
    for (const value of values) {
      for (let index = 0; index < repeatCount && output.length < outputLength; index += 1) {
        output.push(value);
      }
    }
    return output;
  }

  // src/charts/a3/palette.ts
  function paletteColorAt(palette, index) {
    if (palette.length === 0) {
      throw new RangeError("A3 visualization palettes cannot be empty.");
    }
    return palette[index % palette.length] ?? palette[0] ?? "#000000";
  }

  // src/charts/a3/echarts.ts
  var X_AXIS_PADDING = 0.2;
  var Y_AXIS_PADDING_TOP = 0.7;
  var Y_AXIS_PADDING_BOTTOM = 0.4;
  var REGION_LEGEND_ICON = "path://M2 5 H22 V11 H2 Z";
  var LEGEND_HEADING_REGIONS = "__legend_heading_regions__";
  var LEGEND_HEADING_PTMS = "__legend_heading_ptms__";
  var LEGEND_HEADING_PROCESSING = "__legend_heading_processing__";
  var ANNOTATION_FAMILY_ORDER = [
    "Sites",
    "Regions",
    "PTMs",
    "Processing",
    "Variants"
  ];
  function createA3EChartsOption(input, options = {}) {
    const model = createA3LayoutModel(input, options);
    const theme = options.theme ?? A3_THEME_TOKENS.light;
    const markerSize = options.markerSize ?? A3_DEFAULTS.marker_size;
    const fontSize = options.fontSize ?? A3_DEFAULTS.font_size;
    const lineWidth = options.lineWidth ?? A3_DEFAULTS.line_width;
    const showMarkers = options.showMarkers ?? A3_DEFAULTS.show_markers;
    const showLabels = options.showLabels ?? A3_DEFAULTS.show_labels;
    const annotationGap = options.annotationGap ?? A3_DEFAULTS.annotation_gap;
    const ptmPlacement = options.ptmPlacement ?? A3_DEFAULTS.ptm_placement;
    const markerColor = options.markerColor ?? "transparent";
    const regionOpacity = clampOpacity(options.regionOpacity ?? A3_DEFAULTS.region_opacity);
    const legendRightInset = 16;
    const legendRailWidth = 196;
    const legendGap = options.legendGap ?? 90;
    const positionLabelGap = options.positionLabelGap ?? A3_DEFAULTS.position_label_gap;
    const enableAnimation = options.enableAnimation ?? true;
    const animationDuration = options.animationDuration ?? 220;
    const animationDurationUpdate = options.animationDurationUpdate ?? 140;
    const titleTop2 = resolveA3TitleTop(options);
    const titleMarginTop = resolveA3TitleMarginTop(options);
    const series = [];
    const annotationsByPosition = /* @__PURE__ */ new Map();
    const addAnnotationHit = (position, hit) => {
      const existing = annotationsByPosition.get(position);
      if (existing) {
        existing.push(hit);
      } else {
        annotationsByPosition.set(position, [hit]);
      }
    };
    const regionLegendEntries = [];
    const siteLegendEntries = [];
    const ptmLegendEntries = [];
    const processingLegendEntries = [];
    const labelColors = buildResidueLabelColors(model, options, theme);
    if (showMarkers) {
      series.push({
        type: "line",
        name: "Primary structure",
        z: 10,
        data: model.residues.map((residue) => ({
          value: [residue.x, residue.y],
          residue: residue.residue,
          residueName: residue.residueName,
          position: residue.position
        })),
        tooltip: {
          formatter: (params) => formatResidueTooltip(
            params.data?.position,
            params.data?.residueName,
            annotationsByPosition
          )
        },
        showSymbol: true,
        symbol: "circle",
        symbolSize: markerSize,
        lineStyle: {
          color: theme.residue_stroke_color,
          width: lineWidth
        },
        itemStyle: {
          color: markerColor,
          borderColor: theme.residue_stroke_color,
          borderWidth: 1
        }
      });
    }
    for (const [index, [name, entry]] of Object.entries(model.data.annotations.region).entries()) {
      const color = paletteColorAt(theme.region_palette, index);
      const data = [];
      for (const [start, end] of entry.index) {
        for (let position = start; position <= end; position += 1) {
          const residue = model.residues[position - 1];
          if (residue !== void 0) {
            data.push([residue.x, residue.y]);
            addAnnotationHit(position, { family: "Regions", name, color });
          }
        }
        data.push([null, null]);
      }
      series.push({
        type: "line",
        symbol: "circle",
        name,
        z: 15,
        // Purely visual: ignore pointer events so hovering the band falls through
        // to the residue circle beneath, which renders the unified tooltip.
        silent: true,
        data,
        connectNulls: false,
        showSymbol: false,
        itemStyle: {
          color: withAlpha(color, regionOpacity)
        },
        lineStyle: {
          color: withAlpha(color, regionOpacity),
          width: markerSize,
          cap: "round",
          join: "round"
        }
      });
      regionLegendEntries.push({
        name,
        icon: REGION_LEGEND_ICON
      });
    }
    for (const [index, [name, entry]] of Object.entries(model.data.annotations.site).entries()) {
      const color = paletteColorAt(theme.site_palette, index);
      series.push({
        type: "scatter",
        name,
        z: 20,
        // See region note: silent so the residue circle owns the tooltip.
        silent: true,
        data: entry.index.flatMap((position) => {
          const residue = model.residues[position - 1];
          if (residue === void 0) return [];
          addAnnotationHit(position, { family: "Sites", name, color });
          return [[residue.x, residue.y]];
        }),
        symbol: "circle",
        symbolSize: markerSize,
        itemStyle: {
          color: "rgba(0, 0, 0, 0)",
          borderColor: color,
          borderWidth: 1.5
        }
      });
      siteLegendEntries.push({
        name,
        icon: "circle",
        itemStyle: {
          color: "rgba(0,0,0,0)",
          borderColor: color,
          borderWidth: 2
        }
      });
    }
    for (const [index, [name, entry]] of Object.entries(model.data.annotations.ptm).entries()) {
      const color = paletteColorAt(theme.ptm_palette, index);
      const positions = extractPositionsFromFlexEntry(entry);
      const ptmSymbolSize = markerSize / 4.5;
      const offset = resolvePtmPixelOffset(
        index,
        Math.max(Object.keys(model.data.annotations.ptm).length, 1),
        ptmPlacement,
        markerSize,
        ptmSymbolSize
      );
      series.push({
        type: "scatter",
        name,
        z: 30,
        silent: true,
        data: positions.flatMap((position) => {
          const residue = model.residues[position - 1];
          if (residue === void 0) return [];
          addAnnotationHit(position, { family: "PTMs", name, color });
          return [[residue.x, residue.y]];
        }),
        symbol: "circle",
        symbolSize: ptmSymbolSize,
        symbolOffset: [offset.x, offset.y],
        itemStyle: {
          color,
          opacity: 1
        }
      });
      ptmLegendEntries.push({ name });
    }
    for (const [index, [name, entry]] of Object.entries(
      model.data.annotations.processing
    ).entries()) {
      const color = paletteColorAt(theme.processing_palette, index);
      const positions = extractPositionsFromFlexEntry(entry);
      const offset = circularPixelOffset(
        index + 1,
        Math.max(Object.keys(model.data.annotations.processing).length, 1),
        annotationGap
      );
      series.push({
        type: "scatter",
        name,
        z: 31,
        silent: true,
        data: positions.flatMap((position) => {
          const residue = model.residues[position - 1];
          if (residue === void 0) return [];
          addAnnotationHit(position, { family: "Processing", name, color });
          return [[residue.x, residue.y]];
        }),
        symbol: "triangle",
        symbolRotate: 180,
        symbolSize: markerSize / 4,
        symbolOffset: [offset.x, offset.y],
        itemStyle: {
          color
        }
      });
      processingLegendEntries.push({ name });
    }
    const variantSourcesByPosition = /* @__PURE__ */ new Map();
    for (const variant of model.data.annotations.variant) {
      const labels = variantSourcesByPosition.get(variant.position) ?? /* @__PURE__ */ new Map();
      variantSourcesByPosition.set(variant.position, labels);
      const label = describeVariant(variant);
      const sources = labels.get(label) ?? /* @__PURE__ */ new Set();
      labels.set(label, sources);
      for (const source of variantSources(variant)) sources.add(source);
    }
    for (const [position, labels] of variantSourcesByPosition) {
      for (const [label, sources] of labels) {
        addAnnotationHit(position, {
          family: "Variants",
          name: label,
          color: theme.variant_color,
          ...sources.size > 0 ? { detail: [...sources].join(", ") } : {}
        });
      }
    }
    if (regionLegendEntries.length > 0) {
      series.push(buildLegendHeadingSeries(LEGEND_HEADING_REGIONS));
    }
    if (ptmLegendEntries.length > 0) {
      series.push(buildLegendHeadingSeries(LEGEND_HEADING_PTMS));
    }
    if (processingLegendEntries.length > 0) {
      series.push(buildLegendHeadingSeries(LEGEND_HEADING_PROCESSING));
    }
    if (showLabels) {
      series.push({
        type: "scatter",
        name: "Residue labels",
        z: 40,
        data: model.residues.map((residue, index) => ({
          value: [residue.x, residue.y],
          label: {
            show: true,
            formatter: residue.residue,
            color: labelColors[index],
            fontSize
          }
        })),
        silent: true,
        symbolSize: 0,
        tooltip: {
          show: false
        }
      });
    }
    const positionEvery = options.positionEvery === void 0 ? A3_DEFAULTS.position_every : options.positionEvery;
    if (positionEvery !== null && model.data.sequence.length > positionEvery) {
      series.push({
        type: "scatter",
        name: "Position labels",
        z: 41,
        data: model.residues.filter((residue) => residue.position % positionEvery === 0).map((residue) => ({
          value: [residue.x, residue.y],
          label: {
            show: true,
            position: "top",
            distance: positionLabelGap,
            formatter: String(residue.position),
            color: theme.position_label_color,
            fontSize: Math.max(10, fontSize - 6)
          }
        })),
        symbolSize: 0,
        tooltip: {
          show: false
        }
      });
    }
    return Object.freeze({
      animation: enableAnimation,
      animationDuration,
      animationDurationUpdate,
      ...options.title ? {
        title: {
          text: options.title,
          top: titleTop2
        }
      } : {},
      grid: {
        left: 24,
        right: legendRightInset + legendRailWidth + legendGap,
        top: titleMarginTop,
        bottom: 24,
        containLabel: false
      },
      xAxis: {
        type: "value",
        min: model.bounds.minX - X_AXIS_PADDING,
        max: model.bounds.maxX + X_AXIS_PADDING,
        show: false
      },
      yAxis: {
        type: "value",
        min: model.bounds.minY - Y_AXIS_PADDING_TOP,
        max: model.bounds.maxY + Y_AXIS_PADDING_BOTTOM,
        inverse: true,
        show: false,
        scale: true
      },
      legend: {
        type: "plain",
        orient: "vertical",
        // Align the first legend item with the first sequence row. The y-axis
        // spans [minY - paddingTop, maxY + paddingBottom] over a grid of height
        // markerSize*(2*verticalSpan+1) px, so row 1's center sits
        // paddingTop / (verticalSpan + paddingTop + paddingBottom) down.
        top: (() => {
          const vSpan = model.bounds.maxY - model.bounds.minY;
          const gridH = markerSize * (2 * vSpan + 1);
          const yRange = vSpan + Y_AXIS_PADDING_TOP + Y_AXIS_PADDING_BOTTOM;
          return titleMarginTop + Math.round(gridH * Y_AXIS_PADDING_TOP / yRange);
        })(),
        right: legendRightInset,
        bottom: 24,
        width: legendRailWidth,
        data: buildLegendData(
          showMarkers,
          siteLegendEntries,
          regionLegendEntries,
          ptmLegendEntries,
          processingLegendEntries
        ),
        formatter: (name) => {
          if (name === LEGEND_HEADING_REGIONS) {
            return "{heading|Regions}";
          }
          if (name === LEGEND_HEADING_PTMS) {
            return "{heading|PTMs}";
          }
          if (name === LEGEND_HEADING_PROCESSING) {
            return "{heading|Processing}";
          }
          return name;
        },
        // The family headings: the legend's text, semibold, set off above.
        textStyle: {
          rich: {
            heading: {
              fontWeight: 600,
              padding: [12, 0, 2, 0]
            }
          }
        }
      },
      tooltip: {
        trigger: "item",
        confine: true
      },
      series: Object.freeze(series)
    });
  }
  function extractPositionsFromFlexEntry(entry) {
    const index = entry.index;
    if (index.length === 0) return [];
    if (Array.isArray(index[0])) {
      const ranges = index;
      const positions = [];
      for (const [start, end] of ranges) {
        for (let pos = start; pos <= end; pos++) {
          positions.push(pos);
        }
      }
      return positions;
    }
    return index;
  }
  function buildResidueLabelColors(model, options, theme) {
    const diseaseVariants = new Set(options.diseaseVariants ?? []);
    for (const [key, entry] of Object.entries(model.data.annotations.site)) {
      if (key.toLowerCase().replace(/[-\s]/g, "_") === "disease_associated_variant") {
        for (const position of entry.index) {
          diseaseVariants.add(position);
        }
      }
    }
    const variantPositions = new Set(
      model.data.annotations.variant.map((variant) => variant.position)
    );
    return model.residues.map((residue) => {
      if (diseaseVariants.has(residue.position)) {
        return theme.disease_variant_color;
      }
      if (variantPositions.has(residue.position)) {
        return theme.variant_color;
      }
      return theme.label_color;
    });
  }
  function circularPixelOffset(index, count2, gap) {
    const angle = 2 * Math.PI * index / count2;
    return Object.freeze({
      x: Math.sin(angle) * gap,
      y: Math.cos(angle) * gap
    });
  }
  function resolvePtmPixelOffset(index, count2, placement, markerSize, ptmSymbolSize) {
    const residueRadius = markerSize / 2;
    const ptmRadius = ptmSymbolSize / 2;
    const radialDistance = placement === "innerRadial" ? Math.max(0, residueRadius - ptmRadius) : placement === "radial" ? residueRadius : residueRadius + ptmRadius;
    return circularPixelOffset(index + 1, count2, radialDistance);
  }
  function clampOpacity(value) {
    if (Number.isNaN(value)) {
      return A3_DEFAULTS.region_opacity;
    }
    return Math.min(1, Math.max(0, value));
  }
  function buildLegendData(includePrimaryStructure, siteLegendEntries, regionLegendEntries, ptmLegendEntries, processingLegendEntries) {
    const entries = [];
    if (includePrimaryStructure) {
      entries.push("Primary structure");
    }
    entries.push(...siteLegendEntries);
    if (regionLegendEntries.length > 0) {
      entries.push({ name: LEGEND_HEADING_REGIONS, icon: "none" });
      entries.push(...regionLegendEntries);
    }
    if (ptmLegendEntries.length > 0) {
      entries.push({ name: LEGEND_HEADING_PTMS, icon: "none" });
      entries.push(...ptmLegendEntries);
    }
    if (processingLegendEntries.length > 0) {
      entries.push({ name: LEGEND_HEADING_PROCESSING, icon: "none" });
      entries.push(...processingLegendEntries);
    }
    return entries;
  }
  function describeVariant(variant) {
    const wild = variant.from ?? variant.wild_type ?? variant.wildType ?? variant.ref;
    const mutant = variant.to ?? variant.mutant ?? variant.alt ?? variant.variant;
    if (wild !== void 0 && variant.type === "deletion") {
      return `${String(wild)}${variant.position}del`;
    }
    if (wild !== void 0 && mutant !== void 0) {
      return `${String(wild)}${variant.position}${String(mutant)}`;
    }
    return `Variant @ ${variant.position}`;
  }
  function variantSources(variant) {
    const { source } = variant;
    if (typeof source === "string") return [source];
    if (Array.isArray(source)) {
      return source.filter((s) => typeof s === "string");
    }
    return [];
  }
  function formatResidueTooltip(position, residueName, annotationsByPosition) {
    const name = escapeHtml(residueName ?? "");
    const header = position === void 0 ? name : `<span style="opacity:0.6;font-weight:400">${position}</span> ${name}`;
    const headerHtml = `<div style="font-weight:600">${header}</div>`;
    const wrap = (inner) => `<div>${inner}</div>`;
    const hits = position === void 0 ? void 0 : annotationsByPosition.get(position);
    if (!hits || hits.length === 0) {
      return wrap(headerHtml);
    }
    const rows = [];
    for (const family of ANNOTATION_FAMILY_ORDER) {
      const familyHits = hits.filter((hit) => hit.family === family);
      if (familyHits.length === 0) {
        continue;
      }
      rows.push(
        `<div style="margin-top:4px;font-size:11px;opacity:0.6;text-transform:uppercase;letter-spacing:0.04em">${family}</div>`
      );
      for (const hit of familyHits) {
        rows.push(
          `<div style="display:flex;align-items:center;gap:6px"><span style="display:inline-block;width:8px;height:8px;border-radius:50%;background:${hit.color}"></span><span>${escapeHtml(hit.name)}</span>` + (hit.detail ? `<span style="opacity:0.6">${escapeHtml(hit.detail)}</span>` : "") + `</div>`
        );
      }
    }
    return wrap(headerHtml + rows.join(""));
  }
  function buildLegendHeadingSeries(name) {
    return {
      type: "scatter",
      name,
      data: [],
      symbolSize: 0,
      silent: true,
      tooltip: {
        show: false
      }
    };
  }

  // src/charts/a3/config.ts
  var A3_CHART_CONFIG_MEMBERS = /* @__PURE__ */ membersOf(A3_DEFAULTS);
  function buildA3Option(document, config = {}, appearance = {}) {
    const option = createA3EChartsOption(document, visualizationOptions(config, appearance));
    return config.zoom ?? A3_DEFAULTS.zoom ? Object.freeze({ ...option, dataZoom: A3_ZOOM }) : option;
  }
  function a3SurfaceHints(document, config = {}, appearance = {}) {
    const options = visualizationOptions(config, appearance);
    const model = createA3LayoutModel(document, options);
    const markerSize = options.markerSize ?? A3_DEFAULTS.marker_size;
    return Object.freeze({
      height: resolveA3VisualizationHeight(document, options),
      bodyHeight: markerSize * (2 * (model.bounds.maxY - model.bounds.minY) + 1),
      markerSize,
      fontSize: options.fontSize ?? A3_DEFAULTS.font_size,
      residueSpacing: options.residueSpacing ?? A3_DEFAULTS.residue_spacing,
      legendGap: options.legendGap ?? 90
    });
  }
  function visualizationOptions(config, appearance) {
    const a3 = a3ThemeTokens(appearance.dark ? "dark" : "light", appearance.a3);
    const theme = Object.freeze({
      ...a3,
      ...present2({
        residue_fill_color: config.residue_fill,
        residue_stroke_color: config.residue_stroke,
        label_color: config.label_color,
        position_label_color: config.pos_label_color,
        variant_color: config.variant_color,
        disease_variant_color: config.disease_variant_color
      })
    });
    return {
      nPerRow: config.n_per_row ?? A3_DEFAULTS.n_per_row,
      residueSpacing: config.residue_spacing ?? A3_DEFAULTS.residue_spacing,
      showMarkers: config.show_markers ?? A3_DEFAULTS.show_markers,
      showLabels: config.show_labels ?? A3_DEFAULTS.show_labels,
      positionEvery: config.position_every === void 0 ? A3_DEFAULTS.position_every : config.position_every,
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
      ...config.title ? { title: config.title } : {},
      ...appearance.titleTop === void 0 ? {} : { titleTop: appearance.titleTop }
    };
  }
  var A3_ZOOM = Object.freeze([
    {
      type: "inside",
      xAxisIndex: 0,
      zoomOnMouseWheel: "shift",
      moveOnMouseMove: true,
      moveOnMouseWheel: true,
      preventDefaultMouseMove: false
    },
    {
      type: "inside",
      yAxisIndex: 0,
      zoomOnMouseWheel: false,
      moveOnMouseWheel: false,
      moveOnMouseMove: false
    }
  ]);
  function present2(entries) {
    return Object.fromEntries(
      Object.entries(entries).filter((e) => Boolean(e[1]))
    );
  }

  // src/layout/hold.ts
  var DRAWS = ["render", "incrementalPrepareRender", "incrementalRender"];
  function holdSeries(chart, layout2) {
    if (typeof chart?.getViewOfSeriesModel !== "function") return layout2();
    const views = /* @__PURE__ */ new Set();
    chart.getModel().eachSeries((model) => {
      const view = chart.getViewOfSeriesModel(model);
      if (view) views.add(view);
    });
    const zr = chart.getZr();
    const flush = Object.getOwnPropertyDescriptor(zr, "flush");
    let held = false;
    for (const view of views) {
      for (const name of DRAWS) {
        if (typeof view[name] === "function") {
          view[name] = () => {
            held = true;
          };
        }
      }
    }
    zr.flush = () => {
    };
    try {
      return layout2();
    } finally {
      for (const view of views) for (const name of DRAWS) delete view[name];
      if (flush) Object.defineProperty(zr, "flush", flush);
      else delete zr.flush;
      if (held) chart.setOption({});
    }
  }
  function resizeSurface(chart, size) {
    const painter = chart.getZr?.().painter;
    if (!painter || chart.getDom?.()?.querySelector?.("canvas")) {
      chart.resize(size);
      return;
    }
    painter.refresh = () => {
    };
    try {
      chart.resize(size);
    } finally {
      delete painter.refresh;
    }
  }
  function hasGrids(chart, grids) {
    const drawn = [];
    chart.getModel().eachComponent("grid", (grid) => drawn.push(grid));
    return grids.every(
      (grid, i) => Object.entries(grid).every(
        ([key, value]) => drawn[i] && (drawn[i].get(key) ?? null) === (value ?? null)
      )
    );
  }

  // src/charts/a3/fit.ts
  function fitA3(chart, context) {
    const hint = context.hints;
    const bounded = context.bounded ?? true;
    const source = context.option;
    const width = chart.getWidth();
    const xRange = source.xAxis.max - source.xAxis.min;
    const yRange = source.yAxis.max - source.yAxis.min;
    const marker = hint.markerSize;
    const step = hint.residueSpacing;
    const glyph = Math.max(1, marker, hint.fontSize);
    if (![marker, hint.fontSize].every((v) => Number.isFinite(v) && v >= 0) || ![step, xRange, yRange].every((v) => Number.isFinite(v) && v > 0)) {
      throw new Error(
        "Supply nonnegative A3 glyph sizes, positive residue spacing, and increasing axis ranges."
      );
    }
    const grid = { ...source.grid };
    const selected = {};
    chart.getModel().eachComponent(
      "legend",
      (model2) => Object.assign(selected, model2.get("selected"))
    );
    chart.setOption({
      legend: {
        ...source.legend,
        selected,
        orient: "vertical",
        align: "left",
        left: null,
        bottom: null,
        width: null,
        height: 1e6
      }
    });
    const model = chart.getModel().getComponent("legend");
    const box = chart.getViewOfComponentModel(model).group.getBoundingRect();
    if (hint.autoGrid) grid.right = source.legend.right + box.width + (hint.legendGap ?? 40);
    if (hint.autoGrid && hint.autoHeight && !bounded) {
      grid.height = hint.bodyHeight ?? glyph * 2 * yRange;
      const height = Math.max(
        grid.top + grid.height + grid.bottom,
        source.legend.top + box.height + grid.bottom
      );
      resizeSurface(chart, { width, height: Math.ceil(height) });
    }
    chart.setOption({ grid });
    const area = chart.getModel().getComponent("grid").coordinateSystem.getRect();
    if (area.width <= 0 || area.height <= 0) {
      throw new Error("Increase A3 figure dimensions to leave room for residues and the legend.");
    }
    const dx = area.width / xRange * step;
    const dy = area.height / yRange;
    const turn = Math.hypot(Math.sqrt(3) / 2 * dx, dy / 2);
    const scale = Math.min(1, Math.min(dx, dy, turn) / (glyph + 4));
    const scaled = (object, keys) => {
      if (!object) return void 0;
      const update = {};
      for (const key of keys) {
        if (typeof object[key] === "number") update[key] = object[key] * scale;
        else if (Array.isArray(object[key])) {
          update[key] = object[key].map((v) => v * scale);
        }
      }
      return update;
    };
    chart.setOption({
      series: source.series.map((series) => ({
        ...scaled(series, ["symbolSize", "symbolOffset"]),
        lineStyle: { ...scaled(series.lineStyle, ["width"]) },
        itemStyle: { ...scaled(series.itemStyle, ["borderWidth"]) },
        data: series.data.map(
          (datum) => datum?.label ? {
            ...datum,
            label: { ...datum.label, ...scaled(datum.label, ["fontSize", "distance"]) }
          } : datum
        )
      }))
    });
  }

  // src/shared/category.ts
  var CATEGORY_LABEL_ANGLE = BAR_DEFAULTS.category_label_angle;
  function categoryLabels({ category_label_angle: angle }) {
    return angle == null || angle === CATEGORY_LABEL_ANGLE ? {} : { rtemisLabelAngle: angle };
  }

  // src/shared/gridlines.ts
  function withGridlines(axis, show) {
    if (typeof show !== "boolean") return axis;
    return { ...axis, splitLine: { ...axis.splitLine, show } };
  }

  // src/shared/source.ts
  function isTime(data, name) {
    return Boolean(data.types && Object.hasOwn(data.types, name) && data.types[name] === "time");
  }
  function levelsOf(data, name) {
    return data.levels && Object.hasOwn(data.levels, name) ? data.levels[name] : void 0;
  }
  var ISO_TIME = /^(\d{4})-(\d{2})-(\d{2})(?:[T ](\d{2}):(\d{2})(?::(\d{2})(?:\.(\d+))?)?)?/;
  function timeMs(value) {
    if (typeof value === "number") return Number.isFinite(value) ? value : null;
    if (typeof value !== "string") return null;
    const m = ISO_TIME.exec(value);
    if (!m) return null;
    const [, y, mo, d, h, mi, s, frac] = m;
    const ms = frac ? Math.round(Number(`0.${frac}`) * 1e3) : 0;
    return Date.UTC(
      Number(y),
      Number(mo) - 1,
      Number(d),
      Number(h ?? 0),
      Number(mi ?? 0),
      Number(s ?? 0),
      ms
    );
  }
  function timeLabel(ms) {
    const iso = new Date(ms).toISOString();
    if (ms % 864e5 === 0) return iso.slice(0, 10);
    return `${iso.slice(0, 10)} ${iso.slice(11, ms % 1e3 === 0 ? 19 : 23)}`;
  }
  var isMissing = (v) => v === null || v === void 0 || Number.isNaN(v);
  function chartNumber(v) {
    return isWhole(v) || !Number.isFinite(v) ? v : Number(v.toPrecision(15));
  }
  var isWhole = (v) => Number.isInteger(v) && Math.abs(v) <= 2 ** 53;
  var categoryText = (v) => String(typeof v === "number" ? chartNumber(v) : v);
  function textColumn(data, name, member) {
    const time = isTime(data, name);
    const known = /* @__PURE__ */ new Map();
    return column(data.columns, name, member).map((v) => {
      if (isMissing(v)) return null;
      if (typeof v === "number" && !time && !isWhole(v)) {
        let text = known.get(v);
        if (text === void 0) {
          text = categoryText(v);
          known.set(v, text);
        }
        return text;
      }
      const ms = time ? timeMs(v) : null;
      return ms === null ? String(v) : timeLabel(ms);
    });
  }
  function completeText(data, name, member, what) {
    return textColumn(data, name, member).map((v, i) => {
      if (v === null) {
        throw new Error(
          `Column '${name}' (config member '${member}') must hold ${what} in every row; row ${i + 1} is missing.`
        );
      }
      return v;
    });
  }
  function distinct(values, levels) {
    const seen = new Set(values.filter((v) => v !== null));
    const ordered = (levels ?? []).filter((level) => seen.has(level));
    const known = new Set(ordered);
    return [...ordered, ...[...seen].filter((v) => !known.has(v))];
  }
  function rowsByValue(values, rows = values.map((_, row) => row)) {
    const found = /* @__PURE__ */ new Map();
    for (const row of rows) {
      const value = values[row];
      const own = found.get(value);
      if (own) own.push(row);
      else found.set(value, [row]);
    }
    return found;
  }
  function column(source, name, member) {
    const values = Object.hasOwn(source, name) ? source[name] : void 0;
    if (values === void 0) {
      throw new Error(`Column '${name}' (config member '${member}') is not in the data.`);
    }
    return Array.isArray(values) ? values : Array.from(values);
  }
  function asArray(value) {
    if (value === null || value === void 0) return [];
    return Array.isArray(value) ? value : [value];
  }
  function numberOrNull(value) {
    return typeof value === "number" && Number.isFinite(value) ? value : null;
  }

  // src/shared/labels.ts
  function axisName(given, derived) {
    return (given ?? derived) || null;
  }
  function onlyColumn(names) {
    const columns = asArray(names);
    return columns.length === 1 ? columns[0] : null;
  }
  function valueLabel(config) {
    if (asArray(config.y).length === 0) return "Count";
    const only = onlyColumn(config.y);
    switch (config.aggregate ?? BAR_DEFAULTS.aggregate) {
      case "mean":
        return only === null ? "Mean" : `Mean ${only}`;
      case "median":
        return only === null ? "Median" : `Median ${only}`;
      case "sum":
        return only === null ? "Sum" : `Sum of ${only}`;
      default:
        return only;
    }
  }

  // src/shared/limits.ts
  function memberLimits(limits, member) {
    if (!limits || limits.length === 0) return null;
    const [min, max] = limits;
    if (limits.length !== 2 || !(min < max) || !Number.isFinite(max - min)) {
      throw new Error(
        `\`${member}\` must hold two increasing finite numbers, not [${limits.join(", ")}].`
      );
    }
    return [min, max];
  }
  function statedLimits(limits, member) {
    if (!limits || limits.length === 0) return null;
    const [min = null, max = null] = limits;
    if (limits.length !== 2 || min !== null && max !== null) {
      return memberLimits(limits, member);
    }
    if (min === null && max === null) {
      throw new Error(
        `\`${member}\` must hold at least one number, not [null, null]. Leave it out for limits that follow the data.`
      );
    }
    if (!Number.isFinite(min ?? max)) {
      throw new Error(`\`${member}\` must hold finite numbers, not [${min}, ${max}].`);
    }
    return [min, max];
  }
  function fillLimits(stated, derive, member) {
    if (!stated) return derive();
    const [from, to] = stated;
    if (from !== null && to !== null) return [from, to];
    const derived = derive();
    if (!derived) return null;
    const [min, max] = [from ?? derived[0], to ?? derived[1]];
    if (min < max) return [min, max];
    const [low, high] = [min, max].map((v) => Number(v.toPrecision(12)));
    throw new Error(
      from === null ? `\`${member}\` must end above ${low}, where the data set the start of the axis, not at ${high}.` : `\`${member}\` must start below ${high}, where the data set the end of the axis, not at ${low}.`
    );
  }
  function limitRange(limits, member, derive) {
    const stated = statedLimits(limits, member);
    if (!stated) return {};
    fillLimits(stated, derive, member);
    const [min, max] = stated;
    return { ...min === null ? {} : { min }, ...max === null ? {} : { max } };
  }
  var DEFAULT_PAD = SCATTER_DEFAULTS.pad;
  function finiteRange(values) {
    let min = Number.POSITIVE_INFINITY;
    let max = Number.NEGATIVE_INFINITY;
    for (const v of values) {
      if (typeof v !== "number" || !Number.isFinite(v)) continue;
      if (v < min) min = v;
      if (v > max) max = v;
    }
    return min > max ? null : [min, max];
  }
  function calcLimits(values, pad = DEFAULT_PAD) {
    const range2 = finiteRange(values);
    if (!range2) return null;
    const [min, max] = range2;
    if (min === max) {
      const room = (pad || DEFAULT_PAD) * (Math.abs(min) * 0.1 || 1);
      return [min - room, max + room];
    }
    const span = max - min;
    return [min - pad * span, max + pad * span];
  }
  function calcLimitsFromZero(values, pad = DEFAULT_PAD) {
    const range2 = finiteRange(values);
    if (!range2) return null;
    const min = Math.min(range2[0], 0);
    const max = Math.max(range2[1], 0);
    const span = max - min;
    if (span === 0) return [0, 1];
    return [min === 0 ? 0 : min - pad * span, max === 0 ? 0 : max + pad * span];
  }
  function equalAxisLimits(x, y, xlim, ylim, pad, square, equalAxes) {
    if (!square || !equalAxes) return { xlim, ylim };
    const [min, max] = [0, 1].map((i) => xlim?.[i] ?? ylim?.[i] ?? null);
    const agrees = (own) => [min, max].every((v, i) => {
      const end = own?.[i] ?? null;
      return v === null || end === null || Math.abs(v - end) <= 15e-9 * Math.max(1, Math.abs(v));
    });
    if (xlim && ylim && (!agrees(ylim) || min !== null && max !== null && min >= max)) {
      const text = (own) => own.map(String).join(", ");
      throw new Error(
        `\`square\` and \`equal_axes\` together require both axes to span the same interval, but \`xlim\` is [${text(xlim)}] and \`ylim\` is [${text(ylim)}]. Give them the same limits, or unset one of the two.`
      );
    }
    const stated = min === null && max === null ? null : [min, max];
    const pooled = () => calcLimits([...x ?? [], ...y], pad);
    const common = fillLimits(stated, pooled, xlim ? "xlim" : "ylim");
    return common ? { xlim: common, ylim: common } : { xlim, ylim };
  }
  function extent(values, low = Number.POSITIVE_INFINITY, high = Number.NEGATIVE_INFINITY) {
    let min = low;
    let max = high;
    for (const v of values) {
      if (v < min) min = v;
      if (v > max) max = v;
    }
    return [min, max];
  }
  function niceAxis(min, max, fewest = 3, most = 6) {
    let lo = min;
    let hi = max;
    if (lo === hi) {
      const r = Math.max(1, Math.abs(lo) * 0.05);
      lo -= r;
      hi += r;
    }
    const decimalsOf = (interval2) => {
      const text = Number(interval2.toPrecision(12)).toString();
      const [, frac = ""] = text.split(".");
      return text.includes("e-") ? Number(text.split("e-")[1]) + frac.length : frac.length;
    };
    let best = null;
    let bestSpan = Number.POSITIVE_INFINITY;
    const top = Math.floor(Math.log10((hi - lo) / fewest)) + 1;
    for (let e = top; e >= top - 2; e--) {
      for (const m of [1, 2, 2.5, 5]) {
        const interval2 = m * 10 ** e;
        const decimals = Math.max(0, decimalsOf(interval2));
        const clean = (v) => Number(v.toFixed(Math.min(20, decimals + 2)));
        const a = clean(Math.floor(lo / interval2 + 1e-9) * interval2);
        const b = clean(Math.ceil(hi / interval2 - 1e-9) * interval2);
        const n = Math.round((b - a) / interval2);
        if (n < fewest || n > most) continue;
        const span = b - a;
        const better = best === null || span < bestSpan - 1e-9 * span || Math.abs(span - bestSpan) <= 1e-9 * span && (decimals < best.decimals || decimals === best.decimals && Math.abs(n - 4) < Math.abs(Math.round((best.max - best.min) / best.interval) - 4));
        if (better) {
          best = { min: a, max: b, interval: clean(interval2), decimals };
          bestSpan = span;
        }
      }
    }
    if (best) return best;
    const interval = (hi - lo) / 4;
    return { min: lo, max: hi, interval, decimals: Math.max(0, decimalsOf(interval)) };
  }

  // src/charts/bar/config.ts
  var BAR_CHART_CONFIG_MEMBERS = /* @__PURE__ */ membersOf(BAR_DEFAULTS);
  function barAxisNames(config) {
    const measure = valueLabel(config);
    const horizontal = config.horizontal ?? BAR_DEFAULTS.horizontal;
    return {
      x: axisName(config.xlab, horizontal ? measure : config.x),
      y: axisName(config.ylab, horizontal ? config.x : measure)
    };
  }
  function buildBarOption(data, config, appearance = {}) {
    const source = data.columns;
    const yColumns = asArray(config.y);
    if (!config.x) {
      throw new Error("A bar chart needs `x` set to draw.");
    }
    const allX = textColumn(data, config.x, "x");
    const allGroups = config.group ? textColumn(data, config.group, "group") : null;
    const rows = allX.flatMap(
      (x, row) => x === null || allGroups && allGroups[row] === null ? [] : [row]
    );
    const kept = (values) => rows.map((row) => values[row]);
    const xs = kept(allX);
    const aggregate = config.aggregate ?? BAR_DEFAULTS.aggregate;
    const counting = yColumns.length === 0;
    if (counting && aggregate !== "none") {
      throw new Error(
        "`aggregate` combines the values of `y`, and `y` is unset: each bar counts the rows of its category."
      );
    }
    const frequency = data.frequency ? kept(column(source, data.frequency, "frequency")) : null;
    const valuesOf = (y) => y === null ? xs.map((_, row) => frequency ? numberOrNull(frequency[row]) : 1) : kept(column(source, y, "y")).map(numberOrNull);
    const measures = counting ? [null] : [...yColumns];
    const groupValues = allGroups ? kept(allGroups) : null;
    if (!counting) requireOneRowPer(xs, groupValues ?? void 0);
    let categories;
    let series;
    if (groupValues || counting) {
      categories = distinct(xs, levelsOf(data, config.x));
      const groups = groupValues ? distinct(groupValues, levelsOf(data, config.group)) : [null];
      const at = new Map(categories.map((c, i) => [c, i]));
      const rowsOf = rowsByValue(groupValues ?? xs.map(() => null));
      const measured = measures.map((y) => ({ y, values: valuesOf(y) }));
      series = groups.flatMap(
        (g) => measured.map(({ y, values }) => {
          const cells = categories.map(() => null);
          for (const row of rowsOf.get(g) ?? []) {
            const i = at.get(xs[row]);
            if (i === void 0) continue;
            const value2 = values[row] ?? null;
            cells[i] = counting ? (cells[i] ?? 0) + (value2 ?? 0) : value2;
          }
          const name = g !== null && groups.length > 1 ? measures.length > 1 ? `${y} / ${g}` : g : y ?? "Count";
          return { name, data: cells };
        })
      );
    } else {
      categories = xs;
      series = measures.map((y) => ({ name: y, data: valuesOf(y) }));
    }
    const permutation = order(categories, series, config.order ?? BAR_DEFAULTS.order);
    categories = permutation.map((i) => categories[i]);
    series = series.map((s) => ({ ...s, data: permutation.map((i) => s.data[i] ?? null) }));
    const palette = asArray(config.palette);
    const stack = config.stack ?? BAR_DEFAULTS.stack ? "total" : void 0;
    const barWidth = typeof config.bar_width === "number" ? config.bar_width : void 0;
    const builtSeries = series.map((s, i) => {
      const single = series.length === 1;
      const perBar = single && palette.length > 1;
      const color = perBar ? void 0 : palette.length > 0 ? palette[i % palette.length] : void 0;
      return {
        type: "bar",
        ...single ? {} : { name: s.name },
        data: perBar ? s.data.map((value2, j) => ({
          value: value2,
          itemStyle: { color: palette[(permutation[j] ?? j) % palette.length] }
        })) : s.data,
        ...stack ? { stack } : {},
        ...barWidth === void 0 ? {} : { barWidth },
        ...color === void 0 ? {} : { itemStyle: { color } }
      };
    });
    const horizontal = config.horizontal ?? BAR_DEFAULTS.horizontal;
    const category = {
      type: "category",
      data: categories,
      axisPointer: { type: "none" },
      ...horizontal ? { inverse: true } : categoryLabels(config)
    };
    const value = {
      type: "value",
      ...limitRange(config.ylim, "ylim", () => barRange(series, Boolean(stack)))
    };
    const xAxis = horizontal ? value : category;
    const yAxis = horizontal ? category : value;
    const names = barAxisNames(config);
    if (names.x) Object.assign(xAxis, { name: names.x });
    if (names.y) Object.assign(yAxis, { name: names.y });
    const grid = cartesianGrid(config, Boolean(names.x || names.y));
    const dataZoom = config.zoom ?? BAR_DEFAULTS.zoom ? axisZoom(horizontal ? "y" : "x", grid) : void 0;
    return {
      ...titleAndCaption(config.title ? { text: config.title } : null, config),
      tooltip: { trigger: "axis", valueFormatter: tooltipValue },
      ...series.length > 1 ? { legend: { data: series.map((s) => s.name) } } : {},
      xAxis: withGridlines(xAxis, config.show_x_grid),
      yAxis: withGridlines(yAxis, config.show_y_grid),
      grid,
      ...dataZoom ? { dataZoom } : {},
      series: builtSeries,
      ...appearance.animation === void 0 ? {} : { animation: appearance.animation }
    };
  }
  function barRange(series, isStacked) {
    const ends = (series[0]?.data ?? []).flatMap((_, i) => {
      const values = series.map((s) => s.data[i] ?? 0);
      if (!isStacked) return values;
      const sum = (sign) => values.reduce((a, v) => v * sign > 0 ? a + v : a, 0);
      return [sum(-1), sum(1)];
    });
    return calcLimitsFromZero(ends, 0);
  }
  function order(categories, series, how) {
    const index = categories.map((_, i) => i);
    if (how === "input") return index;
    const total = (i) => series.reduce((sum, s) => sum + (s.data[i] ?? 0), 0);
    const sign = how === "increasing" ? 1 : -1;
    return index.sort((a, b) => sign * (total(a) - total(b)) || a - b);
  }
  function requireOneRowPer(xs, groups) {
    const seen = /* @__PURE__ */ new Set();
    xs.forEach((x, row) => {
      const key = groups ? `${x}\0${groups[row]}` : x;
      if (seen.has(key)) {
        const where = groups ? `category '${x}' in group '${groups[row]}'` : `category '${x}'`;
        throw new Error(
          `Several rows hold ${where}. Combine them before building, as the \`aggregate\` member says (sum, mean, or median).`
        );
      }
      seen.add(key);
    });
  }

  // src/shared/progressive.ts
  var STEP_MIN = 1e4;
  var STEP_MAX = 5e4;
  var count = (items) => Array.isArray(items) ? items.length : 0;
  function progressive(holders) {
    const longest = holders.reduce((m, h) => Math.max(m, count(h.data), count(h.source)), 0);
    const step = Math.min(STEP_MAX, Math.max(STEP_MIN, Math.ceil(longest / 4)));
    return { progressive: step, progressiveThreshold: step, progressiveChunkMode: "sequential" };
  }

  // src/charts/boxplot/renderers.ts
  var BOXPLOT_POINTS = "rtemis.boxplot_points.v1";
  var BOXPLOT_VIOLIN = "rtemis.violin.v1";
  var BOXPLOT_PAIRS = "rtemis.boxplot_pairs.v1";
  var BOXPLOT_BRACKETS = "rtemis.boxplot_brackets.v1";
  var BOXPLOT_MEAN = "rtemis.boxplot_mean.v1";
  function boxPoint(settings, api, boxIndex, category, value, jitter) {
    const active = api.currentSeriesIndices();
    const boxes = settings.boxSeries.filter((i) => active.includes(i));
    const index = boxes.indexOf(boxIndex);
    if (index < 0) return null;
    const horizontal = settings.horizontal;
    const dim = horizontal ? 1 : 0;
    const point = api.coord(horizontal ? [value, category] : [category, value]);
    const band = Math.abs(api.size(horizontal ? [0, 1] : [1, 0])[dim]);
    const available = band * 0.8 - 2;
    const gap = available / boxes.length * 0.3;
    const width = (available - gap * (boxes.length - 1)) / boxes.length;
    const offset = width / 2 - available / 2 + index * (gap + width);
    const visibleWidth = Math.min(Math.max(width, 7), 50);
    point[dim] = point[dim] + offset + jitter * visibleWidth;
    return { point, width: visibleWidth };
  }
  var boxplotRenderers = {
    // Data: [category, value, observation, offset].
    [BOXPLOT_POINTS]: (params, api) => {
      const settings = params.itemPayload;
      const layout2 = boxPoint(
        settings,
        api,
        settings.boxIndex,
        api.value(0),
        api.value(1),
        api.value(3)
      );
      if (!layout2) return;
      return {
        type: "circle",
        shape: { cx: layout2.point[0], cy: layout2.point[1], r: settings.pointSize / 2 },
        style: { fill: api.visual("color"), opacity: settings.pointAlpha }
      };
    },
    // Profiles are density positions and relative widths; a one-position
    // profile is a constant sample, drawn as a crossbar.
    [BOXPLOT_VIOLIN]: (params, api) => {
      const settings = params.itemPayload;
      const profile = settings.profiles[params.dataIndex];
      if (!profile?.position || !profile.width) return;
      const dim = settings.horizontal ? 1 : 0;
      const left = [];
      const right = [];
      for (let i = 0; i < profile.position.length; i++) {
        const layout2 = boxPoint(
          settings,
          api,
          settings.boxIndex,
          api.value(0),
          profile.position[i],
          0
        );
        if (!layout2) return;
        const half = profile.width[i] * layout2.width / 2;
        const a = layout2.point.slice();
        const b = layout2.point.slice();
        a[dim] = a[dim] - half;
        b[dim] = b[dim] + half;
        left.push(a);
        right.push(b);
      }
      return {
        type: left.length === 1 ? "polyline" : "polygon",
        shape: { points: left.concat(right.reverse()) },
        style: {
          fill: left.length === 1 ? null : api.visual("color"),
          fillOpacity: settings.fillAlpha,
          stroke: api.visual("color"),
          lineWidth: 1
        }
      };
    },
    // Data: [from category, value, offset, to category, value, offset, observation].
    [BOXPLOT_PAIRS]: (params, api) => {
      const settings = params.itemPayload;
      const from = boxPoint(
        settings,
        api,
        settings.boxIndex,
        api.value(0),
        api.value(1),
        api.value(2)
      );
      const to = boxPoint(settings, api, settings.boxIndex, api.value(3), api.value(4), api.value(5));
      if (!from || !to) return;
      return {
        type: "polyline",
        shape: { points: [from.point, to.point] },
        style: {
          fill: null,
          stroke: api.visual("color"),
          opacity: settings.alpha,
          lineWidth: settings.width
        }
      };
    },
    // Data: [category, mean]. A diamond at the box's center line.
    [BOXPLOT_MEAN]: (params, api) => {
      const settings = params.itemPayload;
      const layout2 = boxPoint(settings, api, settings.boxIndex, api.value(0), api.value(1), 0);
      if (!layout2) return;
      const [x, y] = layout2.point;
      const r = settings.size / 2;
      return {
        type: "polygon",
        shape: {
          points: [
            [x, y - r],
            [x + r, y],
            [x, y + r],
            [x - r, y]
          ]
        },
        style: { fill: api.visual("color") }
      };
    },
    // Data: [from category, to category, value position, from series, to series, label].
    [BOXPLOT_BRACKETS]: (params, api) => {
      const settings = params.itemPayload;
      const from = boxPoint(settings, api, api.value(3), api.value(0), api.value(2), 0);
      const to = boxPoint(settings, api, api.value(4), api.value(1), api.value(2), 0);
      if (!from || !to) return;
      const a = from.point;
      const b = to.point;
      const dim = settings.horizontal ? 0 : 1;
      const tick = settings.horizontal ? -6 : 6;
      const endA = a.slice();
      const endB = b.slice();
      endA[dim] = endA[dim] + tick;
      endB[dim] = endB[dim] + tick;
      const center = [
        (a[0] + b[0]) / 2,
        (a[1] + b[1]) / 2
      ];
      center[dim] = center[dim] + (settings.horizontal ? 5 : -5);
      return {
        type: "group",
        children: [
          {
            type: "polyline",
            shape: { points: [endA, a, b, endB] },
            style: { fill: null, stroke: api.visual("color"), lineWidth: 1 }
          },
          {
            type: "text",
            rotation: settings.horizontal ? -Math.PI / 2 : 0,
            originX: center[0],
            originY: center[1],
            style: {
              x: center[0],
              y: center[1],
              text: String(api.value(5)),
              fill: api.visual("color"),
              font: api.font({}),
              align: "center",
              verticalAlign: "bottom"
            }
          }
        ]
      };
    }
  };

  // src/charts/boxplot/config.ts
  var BOXPLOT_CHART_CONFIG_MEMBERS = /* @__PURE__ */ membersOf(BOXPLOT_DEFAULTS);
  function boxplotAxisNames(config, column2) {
    const horizontal = config.horizontal ?? BOXPLOT_DEFAULTS.horizontal;
    return {
      x: axisName(config.xlab, horizontal ? column2 : null),
      y: axisName(config.ylab, horizontal ? null : column2)
    };
  }
  function buildBoxplotOption(data, config, appearance = {}) {
    const variables = data.variables;
    if (variables.length === 0) {
      throw new Error("A boxplot needs `x` set to one or more columns to draw.");
    }
    const labels = asArray(config.labels);
    if (labels.length > 0 && labels.length !== variables.length) {
      throw new Error(
        `\`labels\` must have one label per \`x\` column (${variables.length}); it has ${labels.length}.`
      );
    }
    const name = (variable) => labels[variables.indexOf(variable)] ?? variable;
    const levels = data.levels && data.levels.length > 0 ? data.levels : null;
    const groupLayout = config.group_layout ?? BOXPLOT_DEFAULTS.group_layout;
    const layout2 = !levels ? "none" : groupLayout === "auto" ? variables.length === 1 ? "x-axis" : "legend" : groupLayout;
    const cells = /* @__PURE__ */ new Map();
    for (const c of data.cells) {
      const own = cells.get(c.variable) ?? /* @__PURE__ */ new Map();
      cells.set(c.variable, own);
      const level = c.level ?? null;
      if (!own.has(level)) own.set(level, c);
    }
    const cell = (variable, level) => cells.get(variable)?.get(level) ?? null;
    let categories;
    let series;
    if (!levels) {
      categories = variables.map(name);
      series = [{ name: null, cells: variables.map((v) => cell(v, null)) }];
    } else if (layout2 === "x-axis") {
      categories = [...levels];
      series = variables.map((v) => ({
        name: variables.length > 1 ? name(v) : null,
        cells: levels.map((l) => cell(v, l))
      }));
    } else {
      categories = variables.map(name);
      series = levels.map((l) => ({ name: l, cells: variables.map((v) => cell(v, l)) }));
    }
    if (new Set(categories).size !== categories.length) {
      throw new Error("Use unique category labels for a boxplot.");
    }
    if (!data.cells.some((c) => c.n > 0)) {
      throw new Error("Supply at least one available boxplot value; missing groups are not zeros.");
    }
    const memberPalette = asArray(config.palette);
    const neutral = appearance.neutral ?? SIGN_COLORS.neutral;
    const palette = memberPalette.length > 0 ? memberPalette : appearance.palette ?? RTEMIS_PALETTE;
    const single = series.length === 1;
    const perBox = single && ((config.color_by_group ?? BOXPLOT_DEFAULTS.color_by_group) || memberPalette.length > 1);
    const colorOf = (s, j) => perBox ? palette[j % palette.length] : palette[s % palette.length];
    const fillAlpha = config.fill_alpha ?? BOXPLOT_DEFAULTS.fill_alpha;
    const geometry = config.geometry ?? BOXPLOT_DEFAULTS.geometry;
    const boxpoints = config.boxpoints ?? (geometry === "violin" ? "none" : BOXPLOT_DEFAULTS.boxpoints);
    const horizontal = config.horizontal ?? BOXPLOT_DEFAULTS.horizontal;
    const spread = config.point_spread ?? BOXPLOT_DEFAULTS.point_spread;
    const paired = config.paired ?? BOXPLOT_DEFAULTS.paired;
    const boxSeries2 = series.map((_, s) => s);
    const visible = [];
    const boxes = series.map((s, si) => {
      const values = s.cells.map((c, j) => {
        const stats = c?.stats ?? [null, null, null, null, null];
        for (const v of c?.stats ?? []) visible.push(v);
        if (!perBox) return stats;
        const color2 = colorOf(si, j);
        return {
          name: categories[j],
          value: stats,
          itemStyle: {
            color: withAlpha(color2, fillAlpha),
            borderColor: color2,
            ...geometry === "violin" ? { opacity: 0 } : {}
          }
        };
      });
      const color = colorOf(si, 0);
      return {
        type: "boxplot",
        ...s.name === null ? {} : { name: s.name },
        data: values,
        ...geometry === "both" ? { boxWidth: [7, 14] } : {},
        ...geometry === "violin" ? { silent: true } : {},
        itemStyle: {
          color: withAlpha(color, fillAlpha),
          borderColor: color,
          ...geometry === "violin" ? { opacity: 0 } : {}
        }
      };
    });
    const encodeOne = horizontal ? { x: 1, y: 0 } : { x: 0, y: 1 };
    const overlays = [];
    const offsetOf = (index) => radicalInverse(index) * spread;
    series.forEach((s, si) => {
      if (boxpoints === "none") return;
      const points = s.cells.flatMap(
        (c, j) => (c?.points ?? []).map((p) => {
          visible.push(p.value);
          return {
            value: [j, p.value, p.id, offsetOf(p.index)],
            itemStyle: {
              color: colorOf(si, j),
              opacity: config.point_alpha ?? BOXPLOT_DEFAULTS.point_alpha
            }
          };
        })
      );
      if (points.length === 0) return;
      overlays.push({
        type: "custom",
        ...s.name === null ? {} : { name: s.name },
        renderItem: BOXPLOT_POINTS,
        clip: true,
        z: 3,
        dimensions: ["Category", "Value", "Observation", "Offset"],
        encode: { ...encodeOne, tooltip: [1, 2] },
        itemPayload: {
          horizontal,
          boxSeries: boxSeries2,
          boxIndex: si,
          pointSize: config.point_size ?? BOXPLOT_DEFAULTS.point_size,
          pointAlpha: config.point_alpha ?? BOXPLOT_DEFAULTS.point_alpha
        },
        data: points
      });
    });
    if (config.mean_marker ?? BOXPLOT_DEFAULTS.mean_marker) {
      series.forEach((s, si) => {
        const means = s.cells.flatMap(
          (c, j) => typeof c?.mean === "number" ? [{ value: [j, c.mean], itemStyle: { color: colorOf(si, j) } }] : []
        );
        if (means.length === 0) return;
        overlays.push({
          type: "custom",
          ...s.name === null ? {} : { name: s.name },
          renderItem: BOXPLOT_MEAN,
          clip: true,
          z: 4,
          dimensions: ["Category", "Mean"],
          encode: { ...encodeOne, tooltip: [1] },
          itemPayload: { horizontal, boxSeries: boxSeries2, boxIndex: si, size: 9 },
          data: means
        });
      });
    }
    const layers = [];
    const rangeOf = (c) => c?.range ?? null;
    series.forEach((s, si) => {
      const payload = { horizontal, boxSeries: boxSeries2, boxIndex: si };
      if (geometry !== "box") {
        layers.push({
          type: "custom",
          ...s.name === null ? {} : { name: s.name },
          renderItem: BOXPLOT_VIOLIN,
          clip: true,
          z: 1,
          dimensions: ["Category", "Minimum", "Maximum"],
          encode: horizontal ? { x: [1, 2], y: 0 } : { x: 0, y: [1, 2] },
          itemPayload: {
            ...payload,
            profiles: s.cells.map((c) => c?.profile ?? {}),
            fillAlpha
          },
          data: s.cells.map((c, j) => {
            const range2 = rangeOf(c);
            return {
              value: [j, range2?.[0] ?? null, range2?.[1] ?? null],
              itemStyle: { color: colorOf(si, j) }
            };
          })
        });
      }
      if (paired) {
        const pairs = [];
        s.cells.forEach((from, j) => {
          const to = s.cells[j + 1];
          if (!from || !to) return;
          const shown = (c) => new Set((c.points ?? []).map((p) => p.id));
          const fromShown = shown(from);
          const toShown = shown(to);
          const target = new Map((to.observations ?? []).map((o) => [o.id, o]));
          for (const a of from.observations ?? []) {
            const b = target.get(a.id);
            if (!b) continue;
            pairs.push([
              j,
              a.value,
              fromShown.has(a.id) ? offsetOf(a.index) : 0,
              j + 1,
              b.value,
              toShown.has(b.id) ? offsetOf(b.index) : 0,
              a.id
            ]);
          }
        });
        layers.push({
          type: "custom",
          ...s.name === null ? {} : { name: s.name },
          renderItem: BOXPLOT_PAIRS,
          silent: true,
          clip: true,
          z: 2,
          dimensions: [
            "From",
            "From value",
            "From offset",
            "To",
            "To value",
            "To offset",
            "Observation"
          ],
          encode: horizontal ? { x: [1, 4], y: [0, 3] } : { x: [0, 3], y: [1, 4] },
          itemPayload: {
            ...payload,
            alpha: config.pair_alpha ?? BOXPLOT_DEFAULTS.pair_alpha,
            width: config.pair_width ?? BOXPLOT_DEFAULTS.pair_width
          },
          itemStyle: { color: s.name === null ? neutral : colorOf(si, 0) },
          data: pairs
        });
      }
    });
    if (geometry !== "box" || paired) {
      for (const s of series)
        for (const c of s.cells) for (const v of rangeOf(c) ?? []) visible.push(v);
    }
    let limits = finiteRange(visible) ?? [0, 1];
    const comparisons = data.comparisons ?? [];
    if (comparisons.length > 0) {
      const resolved = bracketRecords(comparisons, categories, series, limits);
      limits = resolved.limits;
      layers.push({
        type: "custom",
        renderItem: BOXPLOT_BRACKETS,
        // The renderer draws the brackets and their labels in the series color.
        itemStyle: { color: neutral },
        silent: true,
        clip: true,
        z: 4,
        dimensions: ["From", "To", "Position", "From series", "To series", "Label"],
        encode: horizontal ? { x: 2, y: [0, 1] } : { x: [0, 1], y: 2 },
        itemPayload: { horizontal, boxSeries: boxSeries2 },
        data: resolved.records
      });
    }
    const padded = overlays.some((o) => o.renderItem === BOXPLOT_POINTS) || geometry !== "box" || paired || comparisons.length > 0;
    const stated = statedLimits(config.ylim, "ylim");
    const derive = () => calcLimits(limits, padded ? 0.05 : 0);
    const axisLimits = stated || padded ? fillLimits(stated, derive, "ylim") ?? limits : limits;
    const valueRange = padded ? { min: axisLimits[0], max: axisLimits[1] } : limitRange(config.ylim, "ylim", derive);
    const categoryAxis2 = {
      type: "category",
      data: categories,
      // A horizontal chart lists its categories top to bottom, in reading order,
      // and labels every box; `fitCategoryLabels()` places the labels of a vertical one.
      ...horizontal ? { inverse: true, axisLabel: { interval: 0 } } : categoryLabels(config),
      axisLine: { show: axisLimits[0] <= 0 && axisLimits[1] >= 0, onZero: true }
    };
    const valueAxis3 = {
      type: "value",
      scale: true,
      ...valueRange
    };
    const xAxis = horizontal ? valueAxis3 : categoryAxis2;
    const yAxis = horizontal ? categoryAxis2 : valueAxis3;
    const names = boxplotAxisNames(
      config,
      layout2 === "x-axis" && variables.length === 1 ? name(variables[0]) : null
    );
    if (names.x) Object.assign(xAxis, { name: names.x });
    if (names.y) Object.assign(yAxis, { name: names.y });
    const grid = cartesianGrid(config, Boolean(names.x || names.y));
    const dataZoom = config.zoom ?? BOXPLOT_DEFAULTS.zoom ? axisZoom(horizontal ? "y" : "x", grid) : void 0;
    const named = series.filter((s) => s.name !== null);
    return {
      ...titleAndCaption(config.title ? { text: config.title } : null, config),
      tooltip: { trigger: "item", valueFormatter: tooltipValue },
      ...named.length > 0 ? {
        legend: {
          data: named.map((s) => s.name),
          ...geometry === "violin" ? { itemStyle: { opacity: 1 } } : {}
        }
      } : {},
      xAxis: withGridlines(xAxis, config.show_x_grid),
      yAxis: withGridlines(yAxis, config.show_y_grid),
      grid,
      ...dataZoom ? { dataZoom } : {},
      series: [...boxes, ...overlays, ...layers],
      ...progressive([...overlays, ...layers]),
      ...appearance.animation === void 0 ? {} : { animation: appearance.animation }
    };
  }
  function radicalInverse(index) {
    let x = index;
    let value = 0;
    let weight = 0.5;
    while (x > 0) {
      value += x % 2 * weight;
      x = Math.floor(x / 2);
      weight /= 2;
    }
    return value - 0.5;
  }
  function bracketRecords(comparisons, categories, series, limits) {
    const grouped = series.length > 1;
    const span = limits[1] - limits[0] === 0 ? Math.max(Math.abs(limits[1]), 1) : limits[1] - limits[0];
    const positions = [];
    const records = comparisons.map((c, i) => {
      if (!grouped && (c.from_group || c.to_group)) {
        throw new Error("Omit comparison group columns for a single series; use category names.");
      }
      const from = categories.indexOf(c.from);
      const to = categories.indexOf(c.to);
      const seriesIndex = (g) => grouped ? series.findIndex((s) => s.name === g) : 0;
      const fromSeries = seriesIndex(c.from_group);
      const toSeries = seriesIndex(c.to_group);
      if (from < 0 || to < 0 || fromSeries < 0 || toSeries < 0) {
        throw new Error("Use existing category and group names in comparison endpoints.");
      }
      if (from === to && fromSeries === toSeries) {
        throw new Error("Choose two distinct comparison endpoints.");
      }
      for (const [cat, s] of [
        [from, fromSeries],
        [to, toSeries]
      ]) {
        if (!((series[s]?.cells[cat]?.n ?? 0) > 0)) {
          throw new Error("Choose comparison endpoints with available observations.");
        }
      }
      const position = c.position ?? limits[1] + (i + 1) * span * 0.12;
      positions.push(position);
      return [from, to, position, fromSeries, toSeries, c.label];
    });
    const extended = finiteRange([
      ...limits,
      ...positions.map((p) => p - span * 0.04),
      ...positions.map((p) => p + span * 0.12)
    ]);
    return { records, limits: extended ?? limits };
  }

  // src/charts/boxplot/stats.ts
  function boxplotStats(values, options = {}) {
    const finite2 = values.filter((v) => Number.isFinite(v));
    if (finite2.length === 0) return null;
    const sorted = [...finite2].sort((a, b) => a - b);
    const [q1, q2, q3] = (options.quartiles ?? BOXPLOT_DEFAULTS.quartiles) === "hinges" ? hinges(sorted) : linear(sorted);
    const whisker = options.whisker ?? BOXPLOT_DEFAULTS.whisker;
    const iqr = q3 - q1;
    const inside = (v) => whisker === 0 || v >= q1 - whisker * iqr && v <= q3 + whisker * iqr;
    let low = Math.min(q1, q3);
    let high = Math.max(q1, q3);
    for (const v of finite2) {
      if (!inside(v)) continue;
      if (v < low) low = v;
      if (v > high) high = v;
    }
    return {
      stats: [low, q1, q2, q3, high],
      outlier: values.map((v) => Number.isFinite(v) && !inside(v))
    };
  }
  function linear(sorted) {
    const at = (p) => {
      const h = (sorted.length - 1) * p;
      const lo = Math.floor(h);
      const a = sorted[lo];
      const b = sorted[Math.min(lo + 1, sorted.length - 1)];
      return a + (h - lo) * (b - a);
    };
    return [at(0.25), at(0.5), at(0.75)];
  }
  function hinges(sorted) {
    const n = sorted.length;
    const n4 = Math.floor((n + 3) / 2) / 2;
    const at = (d) => 0.5 * (sorted[Math.floor(d) - 1] + sorted[Math.ceil(d) - 1]);
    return [at(n4), at((n + 1) / 2), at(n + 1 - n4)];
  }

  // src/shared/thin.ts
  var THIN_FROM = 1e4;
  var PLACE = 1 / 4e3;
  var TARGET = 1 / 1e4;
  function hoverVertices(x, y) {
    if (x.length <= THIN_FROM) return x.map((_, i) => i);
    const taken = [0];
    let last = 0;
    for (let i = 1; i < x.length - 1; i++) {
      const across = Math.abs(x[i] - x[last]);
      const up = Math.abs(y[i] - y[last]);
      if (across > TARGET || up > TARGET) {
        taken.push(i);
        last = i;
      }
    }
    taken.push(x.length - 1);
    return taken;
  }
  function rugTicks(values, opacity) {
    const all = values.map((_, i) => i);
    if (values.length <= THIN_FROM || !(opacity > 0)) return all;
    const most = opacity >= 1 ? 1 : Math.ceil(Math.log(1e-3) / Math.log(1 - opacity));
    const held = /* @__PURE__ */ new Map();
    return all.filter((i) => {
      const place = Math.round(values[i] / PLACE);
      const count2 = held.get(place) ?? 0;
      held.set(place, count2 + 1);
      return count2 < most;
    });
  }

  // src/charts/calibration/config.ts
  var CALIBRATION_CHART_CONFIG_MEMBERS = /* @__PURE__ */ membersOf(CALIBRATION_DEFAULTS);
  var TOOLTIP_DIMENSIONS = [
    "Mean probability",
    "Observed proportion",
    "Bin lower",
    "Bin upper",
    "Brier"
  ];
  function buildCalibrationOption(data, config, appearance = {}) {
    const digits = config.digits ?? CALIBRATION_DEFAULTS.digits;
    const fmt = (x) => ddSci(x, digits);
    const mode = config.mode ?? CALIBRATION_DEFAULTS.mode;
    const palette = asArray(config.palette);
    const color = (i) => palette.length > 0 ? palette[i % palette.length] : void 0;
    const labels = data.groups.map(
      (g) => `${g.name}${config.show_brier ?? CALIBRATION_DEFAULTS.show_brier ? ` (Brier ${fmt(g.brier)})` : ""}`
    );
    const series = [];
    if (config.diagonal ?? CALIBRATION_DEFAULTS.diagonal) {
      const diagonal = config.diagonal_color ?? appearance.neutral ?? SIGN_COLORS.neutral;
      series.push({
        data: [
          [0, 0],
          [1, 1]
        ],
        silent: true,
        legendHoverLink: false,
        z: 1,
        showSymbol: false,
        // A set color keeps the diagonal from taking a group's palette color.
        lineStyle: { color: diagonal, width: 1, type: "dashed" },
        itemStyle: { color: diagonal },
        type: "line"
      });
    }
    data.groups.forEach((g, i) => {
      const c = color(i);
      const b = g.bins;
      const nBins = b.probability.length;
      series.push({
        name: labels[i],
        data: b.probability.map((p, j) => [
          p,
          b.observed[j],
          b.n[j],
          fmt(p),
          fmt(b.observed[j]),
          fmt(b.lower[j]),
          fmt(b.upper[j]),
          fmt(g.brier),
          g.omitted
        ]),
        z: 3,
        smooth: false,
        connectNulls: false,
        clip: false,
        showSymbol: true,
        symbol: "circle",
        symbolSize: config.point_size ?? CALIBRATION_DEFAULTS.point_size,
        lineStyle: {
          ...c ? { color: c } : {},
          width: config.line_width ?? CALIBRATION_DEFAULTS.line_width,
          opacity: mode === "markers" ? 0 : 1
        },
        itemStyle: {
          ...c ? { color: c } : {},
          opacity: mode === "lines" && nBins > 1 ? 0 : 1
        },
        type: "line",
        emphasis: { itemStyle: { opacity: 1 } },
        dimensions: [
          "probability",
          "observed",
          "Count",
          ...TOOLTIP_DIMENSIONS.map((name) => ({ name, displayName: name, type: "ordinal" })),
          "Missing pairs"
        ],
        encode: { x: 0, y: 1, tooltip: [3, 4, 2, 5, 6, 7, 8] }
      });
      if (config.rug ?? CALIBRATION_DEFAULTS.rug) {
        const size = config.rug_size ?? CALIBRATION_DEFAULTS.rug_size;
        const opacity = config.rug_opacity ?? CALIBRATION_DEFAULTS.rug_opacity;
        series.push({
          name: labels[i],
          data: rugTicks(g.probability, opacity).map((row) => {
            const p = g.probability[row];
            return [p, 0, fmt(p)];
          }),
          z: 2,
          clip: false,
          symbol: "rect",
          symbolSize: [1, size],
          symbolOffset: [0, -size / 2],
          itemStyle: { ...c ? { color: c } : {}, opacity },
          type: "scatter",
          dimensions: ["probability", "baseline", { name: "Probability", type: "ordinal" }],
          encode: { x: 0, y: 1, tooltip: [2] }
        });
      }
    });
    return {
      ...progressive(series),
      ...titleAndCaption(config.title ? { text: config.title } : null, config),
      legend: {
        show: config.legend ?? CALIBRATION_DEFAULTS.legend,
        orient: "horizontal",
        padding: 0,
        itemStyle: { opacity: 1 },
        data: labels
      },
      grid: withAutoTop({
        left: 70,
        right: 24,
        top: config.title ? 50 : 25,
        bottom: 65,
        containLabel: false,
        outerBoundsMode: "none"
      }),
      xAxis: withGridlines(
        {
          type: "value",
          name: config.xlab ?? CALIBRATION_DEFAULTS.xlab,
          nameGap: 30,
          min: 0,
          max: 1
        },
        config.show_x_grid
      ),
      yAxis: withGridlines(
        {
          type: "value",
          name: config.ylab ?? CALIBRATION_DEFAULTS.ylab,
          nameGap: 45,
          min: 0,
          max: 1
        },
        config.show_y_grid
      ),
      tooltip: { trigger: "item", confine: true },
      series
    };
  }

  // src/charts/confusion/config.ts
  var CONFUSION_CHART_CONFIG_MEMBERS = /* @__PURE__ */ membersOf(CONFUSION_DEFAULTS);
  var ratio = (a, b) => b > 0 ? a / b : null;
  function confusionRates(counts) {
    const k = counts.length;
    const at = (r, c) => counts[r]?.[c] ?? 0;
    const actual = counts.map((row) => row.reduce((a, b) => a + b, 0));
    const predicted = counts[0]?.map((_, c) => counts.reduce((a, row) => a + (row[c] ?? 0), 0)) ?? [];
    const total = actual.reduce((a, b) => a + b, 0);
    const hits = Array.from({ length: k }, (_, i) => at(i, i));
    const tn = hits.map((h, i) => total - (actual[i] ?? 0) - (predicted[i] ?? 0) + h);
    const sensitivity = hits.map((h, i) => ratio(h, actual[i] ?? 0));
    return {
      total,
      fraction: counts.map((row, r) => row.map((v) => ratio(v, actual[r] ?? 0))),
      sensitivity,
      specificity: tn.map((t, i) => ratio(t, total - (actual[i] ?? 0))),
      ppv: hits.map((h, i) => ratio(h, predicted[i] ?? 0)),
      npv: tn.map((t, i) => ratio(t, total - (predicted[i] ?? 0))),
      accuracy: ratio(
        hits.reduce((a, b) => a + b, 0),
        total
      ),
      balancedAccuracy: sensitivity.some((s) => s === null) ? null : sensitivity.reduce((a, b) => a + b, 0) / k
    };
  }
  function confusionLayout(config) {
    return {
      metrics: config.show_metrics ?? CONFUSION_DEFAULTS.show_metrics,
      ncol: config.ncol ?? CONFUSION_DEFAULTS.ncol,
      fontSize: config.font_size ?? CONFUSION_DEFAULTS.font_size,
      ...config.low_color ? { lowColor: config.low_color } : {},
      ...config.summary_color ? { summaryColor: config.summary_color } : {}
    };
  }
  function percent(value) {
    return `${+value.toPrecision(15)}%`;
  }
  function channels(color) {
    return (channelsOf(color) ?? [255, 255, 255]).slice(0, 3);
  }
  function ramp(low, high, fraction) {
    const a = channels(low);
    const b = channels(high);
    return `#${a.map(
      (v, i) => Math.trunc(v + (b[i] - v) * fraction).toString(16).padStart(2, "0")
    ).join("")}`;
  }
  function contrast(color) {
    const luminance = channels(color).map((v) => {
      const c = v / 255;
      return c <= 0.04045 ? c / 12.92 : ((c + 0.055) / 1.055) ** 2.4;
    }).reduce((sum, v, i) => sum + v * [0.2126, 0.7152, 0.0722][i], 0);
    return luminance > 0.179 ? "#000000" : "#FFFFFF";
  }
  function buildConfusionOption(data, config, appearance = {}) {
    const { classes, panels } = data;
    const k = classes.length;
    if (k === 0) throw new Error("A confusion chart needs at least one class.");
    if (panels.length === 0) throw new Error("A confusion chart needs at least one panel.");
    for (const p of panels) {
      if (p.counts.length !== k || p.counts.some((row) => row.length !== k)) {
        throw new Error(`Panel '${p.name}' needs a ${k} by ${k} count matrix.`);
      }
    }
    const metrics = config.show_metrics ?? CONFUSION_DEFAULTS.show_metrics;
    const digits = config.digits ?? CONFUSION_DEFAULTS.digits;
    const fontSize = config.font_size ?? CONFUSION_DEFAULTS.font_size;
    const sign = appearance.signColors ?? SIGN_COLORS;
    const correctColor = config.correct_color ?? sign.negative;
    const incorrectColor = config.incorrect_color ?? sign.positive;
    const low = config.low_color ?? "#FFFFFF";
    const summary2 = config.summary_color ?? "#EFEFEF";
    const xlab = config.xlab === void 0 ? CONFUSION_DEFAULTS.xlab : config.xlab;
    const ylab = config.ylab === void 0 ? CONFUSION_DEFAULTS.ylab : config.ylab;
    const rate = (v) => ddSci(v, digits);
    const label = (text, color) => ({
      show: true,
      position: "inside",
      formatter: text,
      fontSize,
      color: contrast(color)
    });
    const cols = Math.min(config.ncol ?? CONFUSION_DEFAULTS.ncol, panels.length);
    const rows = Math.ceil(panels.length / cols);
    const topOffset = config.title ? 7 : 0;
    const titles = config.title ? [{ text: config.title, top: 0 }] : [];
    const grids = [];
    const xAxes = [];
    const yAxes = [];
    const maps = [];
    const series = [];
    const named = panels.length > 1 || Boolean(config.panel);
    panels.forEach((p, i) => {
      const r = confusionRates(p.counts);
      const left = 100 * (i % cols) / cols;
      const top = topOffset + (100 - topOffset) * Math.floor(i / cols) / rows;
      const pw = 100 / cols;
      const ph = (100 - topOffset) / rows;
      titles.push({
        ...named ? { text: p.name } : {},
        left: percent(left + pw / 2),
        top: percent(top),
        textAlign: "center"
      });
      const base = grids.length;
      const layouts = [
        [0.18, 0.2, metrics ? 0.56 : 0.76, metrics ? 0.6 : 0.74]
      ];
      const xLabels = [[...classes]];
      const yLabels = [[...classes]];
      if (metrics) {
        layouts.push([0.75, 0.2, 0.22, 0.6], [0.18, 0.82, 0.56, 0.15], [0.75, 0.82, 0.22, 0.15]);
        xLabels.push(["Sens.", "Spec."], [...classes], ["Summary"]);
        yLabels.push([...classes], ["PPV", "NPV"], ["Accuracy", "BA"]);
      }
      layouts.forEach((box, j) => {
        const index = base + j;
        grids.push({
          left: percent(left + pw * box[0]),
          top: percent(top + ph * box[1]),
          width: percent(pw * box[2]),
          height: percent(ph * box[3]),
          containLabel: false,
          outerBoundsMode: "none"
        });
        xAxes.push({
          type: "category",
          gridIndex: index,
          data: xLabels[j],
          position: "top",
          boundaryGap: true,
          ...j === 0 && xlab ? { name: xlab } : {},
          nameGap: 30,
          axisLine: { show: false },
          axisLabel: { show: j === 0 || j === 1, interval: 0, fontSize }
        });
        yAxes.push({
          type: "category",
          gridIndex: index,
          data: yLabels[j],
          inverse: true,
          boundaryGap: true,
          ...j === 0 && ylab ? { name: ylab } : {},
          nameGap: 50,
          axisLine: { show: false },
          axisLabel: { show: j === 0 || j === 2, interval: 0, fontSize }
        });
      });
      for (const correct of [true, false]) {
        const hue = correct ? correctColor : incorrectColor;
        const marks = [];
        for (let col = 0; col < k; col++) {
          for (let row = 0; row < k; row++) {
            if (row === col !== correct) continue;
            const fraction = r.fraction[row]?.[col] ?? null;
            const count2 = p.counts[row]?.[col] ?? 0;
            marks.push({
              value: [
                col,
                row,
                fraction ?? 0,
                count2,
                classes[row],
                classes[col],
                fraction,
                rate(fraction)
              ],
              label: label(
                Number.isInteger(count2) ? count2.toFixed(0) : String(count2),
                ramp(low, hue, fraction ?? 0)
              )
            });
          }
        }
        maps.push({
          type: "continuous",
          show: false,
          min: 0,
          max: 1,
          inRange: { color: [low, hue] },
          dimension: 2,
          seriesIndex: series.length
        });
        series.push({
          type: "heatmap",
          // ECharts draws every cell again at each render, and fades each new label in.
          animation: false,
          name: p.name,
          data: marks,
          xAxisIndex: base,
          yAxisIndex: base,
          itemStyle: { borderWidth: 1, borderColor: low },
          dimensions: [
            "Column",
            "Row",
            "Color fraction",
            "Count",
            "Reference",
            "Predicted",
            "Row fraction",
            // A display name and an ordinal type, so the tooltip reads the
            // fixed-decimal text without a formatter (DimensionDefinition).
            { name: "Row fraction label", displayName: "Row fraction", type: "ordinal" }
          ],
          encode: { x: 0, y: 1, tooltip: [4, 5, 3, 7] }
        });
      }
      if (metrics) {
        const right = [];
        const bottom = [];
        for (let j = 0; j < k; j++) {
          [r.sensitivity, r.specificity].forEach((values, m) => {
            right.push({ value: [m, j, 0], label: label(rate(values[j] ?? null), summary2) });
          });
          [r.ppv, r.npv].forEach((values, m) => {
            bottom.push({ value: [j, m, 0], label: label(rate(values[j] ?? null), summary2) });
          });
        }
        const overall = [
          { value: [0, 0, 0], label: label(`Accuracy
${rate(r.accuracy)}`, summary2) },
          { value: [0, 1, 0], label: label(`BA
${rate(r.balancedAccuracy)}`, summary2) }
        ];
        [right, bottom, overall].forEach((strip, j) => {
          maps.push({
            type: "continuous",
            show: false,
            min: 0,
            max: 1,
            inRange: { color: [summary2, summary2] },
            dimension: 2,
            seriesIndex: series.length
          });
          series.push({
            type: "heatmap",
            animation: false,
            data: strip,
            xAxisIndex: base + j + 1,
            yAxisIndex: base + j + 1,
            silent: true,
            itemStyle: { borderWidth: 1, borderColor: low }
          });
        });
      }
    });
    return {
      title: titles,
      grid: grids,
      xAxis: xAxes,
      yAxis: yAxes,
      visualMap: maps,
      series,
      legend: { show: false },
      tooltip: { trigger: "item", confine: true }
    };
  }

  // src/layout/wrap.ts
  var WORD_PART_END = /(?<=[,&?/;\]])/;
  function fill(parts, space, fits) {
    const lines = [];
    let current = "";
    for (const part of parts) {
      const next = current ? current + space + part : part;
      if (current && !fits(next)) {
        lines.push(current);
        current = part;
      } else {
        current = next;
      }
    }
    lines.push(current);
    return lines;
  }
  function wrapWords(text, measure, maxWidth) {
    return fill(text.split(/\s+/), " ", (line) => measure(line) <= maxWidth);
  }
  function breakLines(text, measure, maxWidth) {
    const fits = (line) => measure(line) <= maxWidth;
    const divide = (word) => fill(word.split(WORD_PART_END), "", fits).flatMap(
      (part) => fits(part) ? [part] : fill(Array.from(part), "", fits)
    );
    const lines = [];
    let current = "";
    for (const word of text.split(/\s+/)) {
      const next = current ? `${current} ${word}` : word;
      if (fits(next)) {
        current = next;
        continue;
      }
      if (current) lines.push(current);
      const parts = divide(word);
      lines.push(...parts.slice(0, -1));
      current = parts.at(-1);
    }
    lines.push(current);
    return lines;
  }

  // src/charts/confusion/fit.ts
  function rgb(echarts, color, fallback) {
    return color && echarts.color.parse(color) || echarts.color.parse(fallback) || [0, 0, 0];
  }
  function blend(echarts, low, high, fraction) {
    const a = rgb(echarts, low, "#ffffff");
    const b = rgb(echarts, high, "#000000");
    return `#${a.slice(0, 3).map(
      (v, i) => Math.round(v + (b[i] - v) * fraction).toString(16).padStart(2, "0")
    ).join("")}`;
  }
  function contrast2(echarts, color) {
    const luminance = rgb(echarts, color, "#ffffff").slice(0, 3).map((v) => {
      const c = v / 255;
      return c <= 0.04045 ? c / 12.92 : ((c + 0.055) / 1.055) ** 2.4;
    }).reduce((sum, v, i) => sum + v * [0.2126, 0.7152, 0.0722][i], 0);
    return luminance > 0.179 ? "#000000" : "#ffffff";
  }
  function dimensions(echarts, payload, theme, width, height = Number.POSITIVE_INFINITY) {
    const meta = payload.confusion;
    const option = payload.option;
    const family = option.textStyle?.fontFamily || theme?.textStyle?.fontFamily || "sans-serif";
    const step = meta.metrics ? 4 : 1;
    const panels = option.grid.length / step;
    const classes = option.yAxis[0].data;
    const cols = Math.max(1, Math.min(meta.ncol, panels, Math.floor(width / 360)));
    const rows = Math.ceil(panels / cols);
    const panelWidth = width / cols;
    const titleOffset = option.title.length - panels;
    const metricLabels = meta.metrics ? option.series.filter((_, i) => i % 5 >= 2).flatMap(
      (s) => s.data.map((d) => d.label.formatter)
    ) : [];
    for (let fontSize = meta.fontSize; ; fontSize = Math.max(8, fontSize - 1)) {
      const measure = (text) => echarts.format.getTextRect(String(text), `${fontSize}px ${family}`).width;
      const wrappedHeight = (text, w) => breakLines(String(text), measure, w).length * (fontSize + 2);
      const labelWidth = Math.min(
        Math.max(...classes.map(measure), meta.metrics ? measure("NPV") : 0),
        panelWidth * 0.26
      );
      const left = 12 + labelWidth + 10 + (option.yAxis[0].name ? fontSize + 16 : 0);
      const rateWidth = Math.max(
        0,
        ...metricLabels.map((text) => measure(String(text).split("\n").pop() ?? ""))
      );
      const strip = meta.metrics ? 2 * (Math.max(measure("Sens."), measure("Spec."), rateWidth) + 16) : 0;
      const header = option.title.slice(titleOffset).some((t) => t.text) ? meta.fontSize + 14 : 0;
      const bottom = meta.metrics ? 8 + 2 * (2 * fontSize + 12) : 0;
      const footer = 12;
      const globalTop = titleOffset ? meta.fontSize + 28 : 0;
      const availableWidth = panelWidth - left - strip - (strip ? 8 : 0) - 12;
      const panelHeight = (height - globalTop) / rows;
      let side = availableWidth;
      let top = 0;
      let columnLabelHeight = 0;
      let columnLabelWidth = 0;
      let columnRotation = 0;
      for (let pass = 0; pass < 20; pass++) {
        columnRotation = Math.max(...classes.map(measure)) > side / classes.length - 4 ? 90 : 0;
        columnLabelWidth = columnRotation ? Math.max(labelWidth, Math.min(180, panelHeight * 0.28)) : Math.max(1, side / classes.length - 4);
        columnLabelHeight = columnRotation ? Math.min(columnLabelWidth, Math.max(...classes.map(measure))) : fontSize + 2;
        top = 12 + header + (option.xAxis[0].name ? fontSize + 18 : 0) + columnLabelHeight + 12;
        const next = Math.max(1, Math.min(availableWidth, panelHeight - top - bottom - footer));
        if (Math.abs(next - side) < 0.01) break;
        side = next;
      }
      const rowHeight = Math.max(
        ...classes.map((t) => wrappedHeight(t, labelWidth)),
        ...columnRotation ? classes.map((t) => wrappedHeight(t, columnLabelWidth)) : []
      );
      if (Math.max(rowHeight + 2, rateWidth + 4) <= side / classes.length && side > 0) {
        return {
          fontSize,
          family,
          step,
          panels,
          cols,
          rows,
          titleOffset,
          header,
          left,
          strip,
          top,
          bottom,
          footer,
          labelWidth,
          columnLabelHeight,
          columnLabelWidth,
          columnRotation,
          globalTop
        };
      }
      if (fontSize <= Math.min(8, meta.fontSize)) {
        throw new Error(
          "Increase confusion figure dimensions or reduce panels per figure to keep class labels and metrics readable."
        );
      }
    }
  }
  function confusionHeight(echarts, payload, theme, width) {
    const d = dimensions(echarts, payload, theme, width);
    const side = Math.max(
      1,
      Math.min(400, width / d.cols - d.left - d.strip - (d.strip ? 8 : 0) - 12)
    );
    return Math.ceil(d.globalTop + d.rows * (d.top + side + d.bottom + d.footer));
  }
  function fitConfusion(echarts, payload, theme, width, height) {
    const option = payload.option;
    const meta = payload.confusion;
    const d = dimensions(echarts, payload, theme, width, height);
    const bg = option.backgroundColor || theme?.backgroundColor || "#ffffff";
    const fg = option.textStyle?.color || theme?.textStyle?.color || contrast2(echarts, bg);
    const low = meta.lowColor || bg;
    const neutral = contrast2(echarts, bg);
    const summary2 = meta.summaryColor || blend(echarts, bg, neutral, 0.05);
    const overall = meta.summaryColor || blend(echarts, bg, neutral, 0.025);
    const muted = blend(echarts, bg, fg, 0.72);
    const panelWidth = width / d.cols;
    const panelHeight = (height - d.globalTop) / d.rows;
    const side = Math.max(
      1,
      Math.min(
        panelWidth - d.left - d.strip - (d.strip ? 8 : 0) - 12,
        panelHeight - d.top - d.bottom - d.footer
      )
    );
    const wholeWidth = d.left + side + (d.strip ? 8 : 0) + d.strip + 12;
    const wholeHeight = d.top + side + d.bottom + d.footer;
    const seriesStep = meta.metrics ? 5 : 2;
    for (let i = 0; i < d.panels; i++) {
      const x = i % d.cols * panelWidth + (panelWidth - wholeWidth) / 2;
      const y = d.globalTop + Math.floor(i / d.cols) * panelHeight + (panelHeight - wholeHeight) / 2;
      const left = x + d.left;
      const top = y + d.top;
      const boxes = [[left, top, side, side]];
      if (meta.metrics) {
        boxes.push(
          [left + side + 8, top, d.strip, side],
          [left, top + side + 8, side, d.bottom - 8],
          [left + side + 8, top + side + 8, d.strip, d.bottom - 8]
        );
      }
      boxes.forEach((box, j) => {
        const index = i * d.step + j;
        Object.assign(option.grid[index], {
          left: box[0],
          top: box[1],
          width: box[2],
          height: box[3],
          containLabel: false,
          outerBoundsMode: "none"
        });
        for (const axis of [option.xAxis[index], option.yAxis[index]]) {
          Object.assign(axis.axisLabel, {
            color: muted,
            fontSize: d.fontSize,
            lineHeight: d.fontSize + 2
          });
          axis.axisTick = { show: false };
          axis.nameMoveOverlap = false;
          axis.nameTextStyle = { fontSize: d.fontSize, color: muted };
        }
        option.xAxis[index].nameGap = d.columnLabelHeight + 18;
        if (j === 0) {
          const measure = (text) => echarts.format.getTextRect(text, `${d.fontSize}px ${d.family}`).width;
          const within = (width2) => (name) => breakLines(name, measure, width2).join("\n");
          Object.assign(option.xAxis[index].axisLabel, {
            rotate: d.columnRotation,
            formatter: within(d.columnLabelWidth)
          });
          option.yAxis[index].axisLabel.formatter = within(d.labelWidth);
        }
        option.yAxis[index].nameGap = d.labelWidth + 20;
      });
      const title = option.title[i + d.titleOffset];
      Object.assign(title, { left: left + side / 2, top: y + 4, textAlign: "center" });
      title.textStyle = { ...title.textStyle, color: fg };
      for (let j = 0; j < seriesStep; j++) {
        const index = i * seriesStep + j;
        const series = option.series[index];
        const map = option.visualMap[index];
        const high = j < 2 ? map.inRange.color[1] : j === 4 ? overall : summary2;
        map.inRange.color = j < 2 ? [low, high] : [high, high];
        Object.assign(series.itemStyle, { borderColor: bg, borderWidth: 1 });
        for (const point of series.data) {
          point.label.color = j < 2 ? contrast2(echarts, blend(echarts, low, high, point.value[2])) : meta.summaryColor ? contrast2(echarts, high) : fg;
          point.label.fontWeight = j < 2 ? "bold" : "normal";
          point.label.fontSize = d.fontSize;
        }
      }
    }
  }

  // src/charts/curves/config.ts
  var ROC_CHART_CONFIG_MEMBERS = /* @__PURE__ */ membersOf(ROC_DEFAULTS);
  var PR_CHART_CONFIG_MEMBERS = /* @__PURE__ */ membersOf(PR_DEFAULTS);
  var ROC = {
    name: "ROC",
    summary: "AUC",
    x: "FPR",
    y: "TPR",
    defaults: ROC_DEFAULTS,
    step: false
  };
  var PR = {
    name: "PR",
    summary: "AP",
    x: "Recall",
    y: "Precision",
    defaults: PR_DEFAULTS,
    // Precision at a vertex holds back to the previous recall, so the drawn area
    // is the average precision; precision is not linear in recall in between.
    step: "start"
  };
  function makeUnique(names) {
    const seen = /* @__PURE__ */ new Map();
    const used = new Set(names);
    return names.map((name) => {
      if (!seen.has(name)) {
        seen.set(name, 0);
        return name;
      }
      let k = seen.get(name);
      let candidate;
      do {
        k += 1;
        candidate = `${name}.${k}`;
      } while (used.has(candidate));
      seen.set(name, k);
      used.add(candidate);
      return candidate;
    });
  }
  var capitalize = (s) => s ? s.charAt(0).toUpperCase() + s.slice(1) : s;
  function curveLabel(group, context) {
    const fmt = (v) => ddSci(v, context.digits);
    const multiclass = context.classes.length > 1;
    const parts = [];
    if (multiclass) parts.push(group.class);
    if ((context.splits.length > 1 || !multiclass) && group.split !== "Sample") {
      parts.push(capitalize(group.split));
    }
    if (parts.length === 0) parts.push(group.class);
    const summary2 = context.perResample ? `${fmt(group.mean)} (${fmt(group.sd)})` : fmt(group.mean);
    return `${parts.join(" \xB7 ")} ${summary2}`;
  }
  function curveLegendTitle(type, config) {
    if (config.legend_title) return config.legend_title;
    const summary2 = type === "roc" ? ROC.summary : PR.summary;
    return (config.variant ?? ROC_DEFAULTS.variant) === "per_resample" ? `${summary2}: mean (SD)` : summary2;
  }
  function buildCurveOption(kind, data, config, appearance, before, baselines) {
    const { groups, curves } = data;
    if (curves.length === 0) throw new Error(`A ${kind.name} chart needs at least one curve.`);
    for (const c of curves) {
      if (!groups[c.group]) throw new Error(`Curve group ${c.group} is not among the groups.`);
      if (c.x.length !== c.y.length) {
        throw new Error(`A ${kind.name} curve needs one ${kind.y} per ${kind.x}.`);
      }
    }
    const digits = config.digits ?? ROC_DEFAULTS.digits;
    const perResample = (config.variant ?? ROC_DEFAULTS.variant) === "per_resample";
    const fmt = (v) => ddSci(v, digits);
    const classes = [...new Set(groups.map((g) => g.class))];
    const splits = [...new Set(groups.map((g) => g.split))];
    const labels = makeUnique(
      groups.map((g) => curveLabel(g, { classes, splits, perResample, digits }))
    );
    const palette = asArray(config.palette);
    const colors = palette.length > 0 ? palette : appearance.palette ?? [];
    const colorOf = (g) => {
      const id = classes.length > 1 ? classes.indexOf(g.class) : splits.indexOf(g.split);
      return colors.length > 0 ? colors[id % colors.length] : void 0;
    };
    const lineTypes = ["solid", "dashed", "dotted"];
    const display = [kind.x, kind.y, kind.summary];
    const series = [...before];
    for (const c of curves) {
      const g = groups[c.group];
      const color = colorOf(g);
      const line = {
        type: "line",
        name: labels[c.group],
        smooth: false,
        step: kind.step,
        connectNulls: false,
        clip: true,
        lineStyle: {
          ...color ? { color } : {},
          width: config.line_width ?? ROC_DEFAULTS.line_width,
          opacity: perResample ? config.fold_opacity ?? ROC_DEFAULTS.fold_opacity : 1,
          type: lineTypes[splits.indexOf(g.split) % 3]
        },
        z: 3
      };
      const targets = {
        data: hoverVertices(c.x, c.y).map((j) => {
          const [x, y] = [c.x[j], c.y[j]];
          return [x, y, c.summary, c.fold, c.omitted ?? 0, fmt(x), fmt(y), fmt(c.summary)];
        }),
        symbol: "circle",
        symbolSize: 8,
        itemStyle: { ...color ? { color } : {}, opacity: 0 },
        emphasis: { itemStyle: { opacity: 1 } },
        // A display name and an ordinal type, so the tooltip reads each value's
        // `ddSci()` text without a formatter (DimensionDefinition).
        dimensions: [
          ...display,
          "Resample",
          "Missing pairs",
          ...display.map((label) => ({
            name: `${label} label`,
            displayName: label,
            type: "ordinal"
          }))
        ],
        encode: { x: 0, y: 1, tooltip: [5, 6, 7, 3] }
      };
      if (c.x.length <= THIN_FROM) {
        series.push({ ...line, ...targets, showSymbol: true });
      } else {
        series.push({
          ...line,
          data: c.x.map((x, j) => [x, c.y[j]]),
          symbol: targets.symbol,
          showSymbol: false,
          itemStyle: targets.itemStyle,
          silent: true
        });
        series.push({
          type: "scatter",
          name: line.name,
          ...targets,
          ...progressive([targets]),
          clip: true,
          z: 3
        });
      }
    }
    const active = [...new Set(curves.map((c) => c.group))];
    if (baselines) {
      for (const id of active) {
        const g = groups[id];
        const level = g.reference;
        if (level === null || level === void 0 || !Number.isFinite(level)) continue;
        const color = colorOf(g);
        series.push({
          type: "line",
          symbol: "circle",
          name: labels[id],
          data: [
            [0, level],
            [1, level]
          ],
          showSymbol: false,
          silent: true,
          legendHoverLink: false,
          lineStyle: { ...color ? { color } : {}, type: "dotted", width: 1 },
          z: 1
        });
      }
    }
    const xlab = config.xlab === void 0 ? kind.defaults.xlab : config.xlab;
    const ylab = config.ylab === void 0 ? kind.defaults.ylab : config.ylab;
    return {
      ...titleAndCaption(config.title ? { text: config.title } : null, config),
      grid: withAutoTop({
        left: 70,
        right: 24,
        top: 25 + (config.title ? 25 : 0),
        bottom: 65,
        containLabel: false,
        outerBoundsMode: "none"
      }),
      xAxis: withGridlines(
        {
          type: "value",
          min: 0,
          max: 1,
          ...xlab ? { name: xlab } : {},
          nameGap: 30
        },
        config.show_x_grid
      ),
      yAxis: withGridlines(
        {
          type: "value",
          min: 0,
          max: 1,
          ...ylab ? { name: ylab } : {},
          nameGap: 45
        },
        config.show_y_grid
      ),
      legend: {
        show: config.legend ?? ROC_DEFAULTS.legend,
        orient: "horizontal",
        padding: 0,
        icon: "roundRect",
        itemWidth: 20,
        itemHeight: 3,
        // Legend keys stay visible whatever the transparent hover targets.
        itemStyle: { opacity: 1 },
        data: active.map((id) => labels[id])
      },
      tooltip: { trigger: "item", confine: true },
      series,
      ...appearance.animation === void 0 ? {} : { animation: appearance.animation }
    };
  }
  function buildRocOption(data, config, appearance = {}) {
    const color = config.diagonal_color ?? appearance.neutral ?? SIGN_COLORS.neutral;
    const diagonal = config.diagonal ?? ROC_DEFAULTS.diagonal ? [
      {
        type: "line",
        symbol: "circle",
        data: [
          [0, 0],
          [1, 1]
        ],
        showSymbol: false,
        silent: true,
        legendHoverLink: false,
        // A reference line takes no palette color from the groups.
        itemStyle: { color },
        lineStyle: { color, type: "dashed", width: 1 },
        z: 1
      }
    ] : [];
    return buildCurveOption(ROC, data, config, appearance, diagonal, false);
  }
  function buildPrOption(data, config, appearance = {}) {
    return buildCurveOption(
      PR,
      data,
      config,
      appearance,
      [],
      config.baseline ?? PR_DEFAULTS.baseline
    );
  }
  function curveAspect(option, config) {
    if (!(config.square ?? ROC_DEFAULTS.square)) return null;
    const grid = option.grid;
    return {
      ratio: 1,
      leftPx: grid.left,
      rightPx: grid.right,
      topPx: grid.top,
      botPx: grid.bottom
    };
  }

  // src/shared/ridge.ts
  function ridgeOption(input) {
    const { names, xlab } = input;
    const rows = names.length;
    const [low, high] = input.y;
    const derived = [low < 0 ? low * 1.05 : 0, high > 0 ? high * 1.05 : 1];
    const [bottom, top] = fillLimits(input.ylim, () => derived, "ylim") ?? derived;
    return {
      ...input.common,
      legend: { show: false },
      grid: names.map(
        (_, i) => withAutoTop({
          left: 100,
          right: 30,
          top: `${8 + i * 80 / rows}%`,
          height: `${64 / rows}%`,
          outerBoundsMode: "none"
        })
      ),
      xAxis: names.map(
        (_, i) => withGridlines(
          {
            type: "value",
            ...input.xAxis,
            min: input.x[0],
            max: input.x[1],
            gridIndex: i,
            show: i === rows - 1,
            ...i === rows - 1 && xlab ? { name: xlab } : {}
          },
          input.gridlines.show_x_grid
        )
      ),
      yAxis: names.map(
        (name, i) => withGridlines(
          {
            type: "value",
            min: bottom,
            max: top,
            gridIndex: i,
            name,
            nameGap: 55,
            splitNumber: 2,
            axisLabel: { showMinLabel: false, showMaxLabel: false }
          },
          input.gridlines.show_y_grid
        )
      ),
      ...input.zoom ? {
        dataZoom: [
          {
            type: "inside",
            xAxisIndex: names.map((_, i) => i),
            filterMode: "none",
            zoomOnMouseWheel: "shift",
            moveOnMouseMove: true
          }
        ]
      } : {},
      series: input.series.map((s) => {
        const row = names.indexOf(s.name);
        return { ...s, xAxisIndex: row, yAxisIndex: row };
      })
    };
  }

  // src/charts/density/config.ts
  var DENSITY_CHART_CONFIG_MEMBERS = /* @__PURE__ */ membersOf(DENSITY_DEFAULTS);
  function densityAxisNames(config) {
    return {
      x: axisName(config.xlab, onlyColumn(config.x)),
      y: axisName(config.ylab, "Density")
    };
  }
  function buildDensityOption(data, config, appearance = {}) {
    const samples2 = data.samples;
    if (samples2.length === 0) {
      throw new Error("A density chart needs `x` set to one or more columns to draw.");
    }
    for (const s of samples2) {
      if (s.x.length !== s.y.length) {
        throw new Error(`Sample '${s.name ?? "x"}' needs one density per evaluation point.`);
      }
    }
    const names = samples2.map((s, i) => s.name ?? `Series ${i + 1}`);
    const series = samples2.map((s, i) => ({
      type: "line",
      symbol: "circle",
      name: names[i],
      showSymbol: false,
      areaStyle: { opacity: config.fill_alpha ?? DENSITY_DEFAULTS.fill_alpha },
      data: s.x.map((x, j) => [x, s.y[j]])
    }));
    const xs = samples2.flatMap((s) => s.x);
    const ys = samples2.flatMap((s) => s.y);
    const palette = asArray(config.palette);
    const colors = palette.length > 0 ? palette : appearance.palette;
    const { x: xlab, y: ylab } = densityAxisNames(config);
    const common = {
      ...titleAndCaption(config.title ? { text: config.title } : null, config),
      tooltip: { trigger: "axis", valueFormatter: tooltipValue },
      ...colors && colors.length > 0 ? { color: [...colors] } : {},
      ...appearance.animation === void 0 ? {} : { animation: appearance.animation }
    };
    if ((config.mode ?? DENSITY_DEFAULTS.mode) === "ridge" && samples2.length > 1) {
      return ridgeOption({
        common,
        series,
        names,
        x: fillLimits(statedLimits(config.xlim, "xlim"), () => extent(xs), "xlim") ?? extent(xs),
        y: extent(ys, 0, 0),
        ylim: statedLimits(config.ylim, "ylim"),
        xlab,
        zoom: config.zoom ?? DENSITY_DEFAULTS.zoom,
        gridlines: config
      });
    }
    const xAxis = {
      type: "value",
      scale: true,
      ...xlab ? { name: xlab } : {},
      ...limitRange(config.xlim, "xlim", () => extent(xs))
    };
    const yAxis = {
      type: "value",
      min: 0,
      ...ylab ? { name: ylab } : {},
      ...limitRange(config.ylim, "ylim", () => calcLimitsFromZero(ys, 0))
    };
    const grid = cartesianGrid(config, Boolean(xlab || ylab));
    const dataZoom = config.zoom ?? DENSITY_DEFAULTS.zoom ? axisZoom("x", grid, { filterMode: "none" }) : void 0;
    return {
      ...common,
      ...samples2.length > 1 ? { legend: { data: names } } : {},
      xAxis: withGridlines(xAxis, config.show_x_grid),
      yAxis: withGridlines(yAxis, config.show_y_grid),
      grid,
      ...dataZoom ? { dataZoom } : {},
      series
    };
  }

  // src/charts/density/kde.ts
  function ruleBandwidth(summary2, rule = DENSITY_DEFAULTS.bw) {
    const sd = summary2.sd ?? 0;
    const iqr = ((summary2.q3 ?? 0) - (summary2.q1 ?? 0)) / 1.34;
    const scale = summary2.n ** -0.2;
    switch (rule) {
      case "nrd0": {
        const lo = Math.min(sd, iqr) || sd || Math.abs(summary2.min) || 1;
        return 0.9 * lo * scale;
      }
      case "nrd":
        return 1.06 * Math.min(sd, iqr) * scale;
      default:
        throw new Error(
          `The bandwidth rule '${rule}' is computed in R; set \`bw\` to "nrd0" or "nrd", or set \`bandwidth\`.`
        );
    }
  }
  function kernelAt(kernel, u, bw) {
    const au = Math.abs(u);
    switch (kernel) {
      case "gaussian":
        return Math.exp(-0.5 * (u / bw) ** 2) / (bw * Math.sqrt(2 * Math.PI));
      case "rectangular": {
        const a = bw * Math.sqrt(3);
        return au < a ? 0.5 / a : 0;
      }
      case "triangular": {
        const a = bw * Math.sqrt(6);
        return au < a ? (1 - au / a) / a : 0;
      }
      case "epanechnikov": {
        const a = bw * Math.sqrt(5);
        return au < a ? 0.75 * (1 - (au / a) ** 2) / a : 0;
      }
      case "biweight": {
        const a = bw * Math.sqrt(7);
        return au < a ? 15 / 16 * (1 - (au / a) ** 2) ** 2 / a : 0;
      }
      case "cosine": {
        const a = bw / Math.sqrt(1 / 3 - 2 / Math.PI ** 2);
        return au < a ? (1 + Math.cos(Math.PI * u / a)) / (2 * a) : 0;
      }
      case "optcosine": {
        const a = bw / Math.sqrt(1 - 8 / Math.PI ** 2);
        return au < a ? Math.PI / 4 * Math.cos(Math.PI * u / (2 * a)) / a : 0;
      }
    }
  }
  function kernelDensity(summary2, counts, options = {}) {
    const { n: size, min, max } = summary2;
    const explicit = options.bandwidth ?? null;
    if (!(size > 0) || explicit === null && (size < 2 || max === min)) return null;
    const bw = (explicit ?? ruleBandwidth(summary2, options.bw ?? DENSITY_DEFAULTS.bw)) * (options.adjust ?? DENSITY_DEFAULTS.adjust);
    if (!(bw > 0) || !Number.isFinite(bw)) return null;
    const kernel = options.kernel ?? DENSITY_DEFAULTS.kernel;
    const points = options.n ?? DENSITY_DEFAULTS.n;
    const cut = options.cut ?? 3;
    const lo = min - cut * bw;
    const hi = max + cut * bw;
    const bins = counts.length;
    const step = (max - min) / bins;
    const centers = Array.from(
      { length: bins },
      (_, b) => max === min ? min : min + (b + 0.5) * step
    );
    const x = Array.from({ length: points }, (_, i) => lo + (hi - lo) * i / (points - 1));
    const y = x.map((at) => {
      let sum = 0;
      for (let b = 0; b < bins; b++) {
        const count2 = counts[b];
        if (count2 !== 0) sum += count2 * kernelAt(kernel, at - centers[b], bw);
      }
      return sum / size;
    });
    return { x, y, bw };
  }

  // src/charts/pie/config.ts
  var PIE_CHART_CONFIG_MEMBERS = /* @__PURE__ */ membersOf(PIE_DEFAULTS);
  var LABEL_TEMPLATES = {
    name: "{b}",
    value: (p) => String(formatNumber(p.value)),
    percent: "{d}%",
    name_value: (p) => `${p.name ?? ""}: ${formatNumber(p.value)}`,
    name_percent: "{b}: {d}%"
  };
  function pieSlices(data, config) {
    return labeledSums(data, config, "A pie chart");
  }
  function labeledSums(data, config, chart) {
    const valueName = config.values;
    const labelName = config.labels;
    if (!valueName || !labelName) {
      throw new Error(`${chart} needs the config members 'values' and 'labels' set.`);
    }
    const labels = completeText(data, labelName, "labels", "a label");
    const values = column(data.columns, valueName, "values");
    const sums = /* @__PURE__ */ new Map();
    labels.forEach((label, i) => {
      const v = values[i];
      if (typeof v !== "number" || !Number.isFinite(v) || v < 0) {
        throw new Error(
          `Column '${valueName}' (config member 'values') must hold a finite, nonnegative number in every row; row ${i + 1} holds '${String(v)}'.`
        );
      }
      sums.set(label, (sums.get(label) ?? 0) + v);
    });
    const names = distinct([...sums.keys()], levelsOf(data, labelName));
    const slices = names.map((name) => ({ name, value: sums.get(name) }));
    if (!slices.some((s) => s.value > 0)) {
      throw new Error(`${chart} needs a positive total; column '${valueName}' sums to 0.`);
    }
    return slices;
  }
  function buildPieOption(data, config, appearance = {}) {
    const slices = pieSlices(data, config);
    const memberPalette = asArray(config.palette);
    const palette = memberPalette.length > 0 ? memberPalette : appearance.palette ?? [];
    const items = slices.map(
      (slice, i) => palette.length > 0 ? { ...slice, itemStyle: { color: palette[i % palette.length] } } : { ...slice }
    );
    const outer = config.radius ?? PIE_DEFAULTS.radius;
    return {
      ...config.title ? { title: { text: config.title } } : {},
      tooltip: { trigger: "item", valueFormatter: tooltipValue },
      ...slices.length > 1 ? { legend: { data: slices.map((s) => s.name) } } : {},
      series: [
        {
          type: "pie",
          data: items,
          radius: config.inner_radius ? [config.inner_radius, outer] : outer,
          ...config.rose_type ? { roseType: config.rose_type } : {},
          percentPrecision: config.percent_digits ?? PIE_DEFAULTS.percent_digits,
          avoidLabelOverlap: true,
          // Edge alignment keeps outside labels within the chart at narrow widths.
          label: {
            show: config.show_labels ?? PIE_DEFAULTS.show_labels,
            alignTo: "edge",
            edgeDistance: 8,
            formatter: LABEL_TEMPLATES[config.label_format ?? PIE_DEFAULTS.label_format]
          }
        }
      ]
    };
  }

  // src/charts/funnel/config.ts
  var FUNNEL_CHART_CONFIG_MEMBERS = /* @__PURE__ */ membersOf(FUNNEL_DEFAULTS);
  var LABEL_TEMPLATES2 = {
    name: "{b}",
    value: (p) => String(formatNumber(p.value)),
    name_value: (p) => `${p.name ?? ""}: ${formatNumber(p.value)}`
  };
  function funnelStages(data, config) {
    return labeledSums(data, config, "A funnel");
  }
  function buildFunnelOption(data, config, appearance = {}) {
    const stages = funnelStages(data, config);
    const own = asArray(config.palette);
    const palette = own.length > 0 ? own : appearance.palette ?? [];
    return {
      ...config.title ? { title: { text: config.title } } : {},
      tooltip: { trigger: "item", valueFormatter: tooltipValue },
      ...stages.length > 1 ? { legend: { data: stages.map((s) => s.name) } } : {},
      series: [
        {
          type: "funnel",
          sort: config.sort ?? FUNNEL_DEFAULTS.sort,
          left: "10%",
          width: "80%",
          top: config.title ? 70 : 50,
          bottom: 20,
          minSize: "0%",
          maxSize: "100%",
          label: {
            show: config.show_labels ?? FUNNEL_DEFAULTS.show_labels,
            position: "inside",
            formatter: LABEL_TEMPLATES2[config.label_format ?? FUNNEL_DEFAULTS.label_format]
          },
          data: stages.map(
            (s, i) => palette.length > 0 ? { ...s, itemStyle: { color: palette[i % palette.length] } } : { ...s }
          )
        }
      ]
    };
  }

  // src/charts/gantt/renderers.ts
  var GANTT_BAR = "rtemis.gantt.v1";
  var ganttRenderers = {
    // Data: [row, start, end, flag]. A bar spans start to end on its row, at
    // least one pixel wide, filled in its series color; a flag of 1 outlines
    // it without changing the fill.
    [GANTT_BAR]: (params, api) => {
      const p = params.itemPayload;
      const row = api.value(0);
      const [x0, y] = api.coord([api.value(1), row]);
      const [x1] = api.coord([api.value(2), row]);
      const size = api.size([0, 1]);
      const band = Array.isArray(size) ? size[1] : size;
      const height = band * p.barHeight;
      const style = { fill: api.visual("color") };
      if (api.value(3)) {
        style.stroke = p.borderColor;
        style.lineWidth = p.borderWidth;
      }
      return {
        type: "rect",
        transition: ["shape"],
        shape: { x: x0, y: y - height / 2, width: Math.max(1, x1 - x0), height, r: p.barRadius },
        style
      };
    }
  };

  // src/charts/gantt/config.ts
  var GANTT_CHART_CONFIG_MEMBERS = /* @__PURE__ */ membersOf(GANTT_DEFAULTS);
  var GANTT_ROW_PX = 20;
  function ganttHeight(rows, rowPx = GANTT_ROW_PX) {
    return Math.max(rows * rowPx + 96, 220);
  }
  function buildGanttOption(data, config, appearance = {}) {
    const labelColumn = config.label ?? GANTT_DEFAULTS.label;
    const labels = completeText(data, labelColumn, "label", "a label");
    if (labels.length === 0) throw new Error("A Gantt chart needs at least one task.");
    const bound = (member) => {
      const name = config[member] ?? member;
      const time2 = isTime(data, name);
      return column(data.columns, name, member).map((v, i) => {
        const value = time2 ? timeMs(v) : typeof v === "number" && Number.isFinite(v) ? v : null;
        if (value === null) {
          throw new Error(
            `Column '${name}' (config member '${member}') must hold a number or time in every row; row ${i + 1} holds '${String(v)}'.`
          );
        }
        return value;
      });
    };
    const starts = bound("start");
    const ends = bound("end");
    const backward = starts.findIndex((start, i) => ends[i] < start);
    if (backward >= 0) {
      throw new Error(
        `Each task must end at or after its start; '${labels[backward]}' in row ${backward + 1} ended before it.`
      );
    }
    const tips = config.tooltip ? textColumn(data, config.tooltip, "tooltip").map((tip, i) => tip ?? labels[i]) : labels;
    const flags = config.border ? column(data.columns, config.border, "border").map((v) => v === true || v === 1 ? 1 : 0) : null;
    const rows = distinct(labels);
    const rowOf = new Map(rows.map((r, i) => [r, i]));
    const groups = config.group ? completeText(data, config.group, "group", "a group") : null;
    const levels = groups ? distinct(groups, levelsOf(data, config.group)) : [""];
    const palette = asArray(config.palette);
    const colors = palette.length > 0 ? palette : appearance.palette ?? [];
    const payload = {
      barHeight: config.bar_height ?? GANTT_DEFAULTS.bar_height,
      barRadius: config.bar_radius ?? GANTT_DEFAULTS.bar_radius,
      borderColor: config.border_color ?? GANTT_DEFAULTS.border_color,
      borderWidth: config.border_width ?? GANTT_DEFAULTS.border_width
    };
    const series = levels.map((level, k) => {
      const color = colors.length > 0 ? colors[k % colors.length] : void 0;
      const items = [];
      labels.forEach((label, i) => {
        if (groups && groups[i] !== level) return;
        const value = [rowOf.get(label), starts[i], ends[i]];
        items.push({ value: flags ? [...value, flags[i]] : value, name: tips[i] });
      });
      return {
        type: "custom",
        ...groups ? { name: level } : {},
        renderItem: GANTT_BAR,
        itemPayload: payload,
        encode: { x: [1, 2], y: 0 },
        clip: true,
        ...color ? { itemStyle: { color } } : {},
        data: items
      };
    });
    const zoom = config.zoom ?? GANTT_DEFAULTS.zoom;
    const time = (config.axis_type ?? GANTT_DEFAULTS.axis_type) === "time" || isTime(data, config.start ?? GANTT_DEFAULTS.start) || isTime(data, config.end ?? GANTT_DEFAULTS.end);
    const controls = zoom ? xyZoom(true) : null;
    return {
      ...config.title ? { title: { text: config.title } } : {},
      ...time ? { useUTC: true } : {},
      tooltip: { trigger: "item", confine: true, formatter: "{b}" },
      legend: { show: groups !== null, data: groups ? levels : [] },
      ...controls ? { toolbox: controls.toolbox } : {},
      grid: {
        left: 8,
        right: 16,
        // The toolbox icons take a row above the plot, ending about 40 pixels
        // from the top.
        top: Math.max(config.title ? 40 : 12, zoom ? 48 : 0),
        bottom: 8,
        outerBoundsMode: "same",
        outerBoundsContain: config.xlab ? "all" : "axisLabel"
      },
      xAxis: withGridlines(
        {
          type: time ? "time" : "value",
          ...config.xlab ? { name: config.xlab, nameGap: 28 } : {},
          ...config.guides ?? GANTT_DEFAULTS.guides ? {
            axisPointer: {
              show: true,
              type: "line",
              snap: false,
              label: { show: true }
            }
          } : {}
        },
        config.show_x_grid
      ),
      yAxis: withGridlines(
        {
          type: "category",
          // Leading spaces indent a label; the SVG renderer collapses them unless
          // they are no-break spaces.
          data: rows.map((r) => r.replace(/^ +/, (m) => "\xA0".repeat(m.length))),
          inverse: true,
          boundaryGap: true,
          // Every row is labeled; `ganttHeight()` gives each row its line.
          axisLabel: { interval: 0 }
        },
        config.show_y_grid
      ),
      ...controls ? { dataZoom: controls.dataZoom } : {},
      series
    };
  }

  // src/charts/gantt/fit.ts
  function fitGantt(echarts, chart, context) {
    const source = context.option;
    const series = Array.isArray(source?.series) ? source.series : [source?.series];
    if (!series.some((s) => s?.renderItem === GANTT_BAR) || !source.grid || Array.isArray(source.grid) || !source.xAxis || !source.yAxis || Array.isArray(source.xAxis) || Array.isArray(source.yAxis)) {
      return;
    }
    const width = chart.getWidth();
    const model = chart.getModel();
    const y = model.getComponent("yAxis");
    const font = y.getModel("axisLabel").getFont();
    const labelWidth = Math.min(
      width * 0.35,
      y.get("data").reduce(
        (max, label) => Math.max(max, echarts.format.getTextRect(String(label), font).width + 2),
        0
      )
    );
    const update = {
      grid: { ...source.grid },
      yAxis: { axisLabel: { width: labelWidth, overflow: "truncate", ...source.yAxis.axisLabel } }
    };
    const automatic = !context.legendPosition && source.legend?.orient === "vertical" && source.legend.right === 8 && source.legend.top === "middle" && source.legend.show !== false;
    let below = false;
    if (automatic) {
      const legend = model.getComponent("legend");
      const legendFont = legend.getModel("textStyle").getFont();
      const natural = Math.max(
        0,
        ...legend.getData().map(
          (item) => echarts.format.getTextRect(item.get("name"), legendFont).width
        )
      );
      const right = Math.max(source.grid.right, natural + legend.get("itemWidth") + 29);
      below = width - labelWidth - right - 32 < 240;
      const available = Math.max(24, width - legend.get("itemWidth") - 31);
      update.legend = {
        ...source.legend,
        selected: legend.get("selected"),
        left: below ? 8 : null,
        right: 8,
        top: below ? null : "middle",
        bottom: below ? 4 : null,
        orient: below ? "horizontal" : "vertical",
        textStyle: {
          ...source.legend.textStyle,
          width: below && natural > available ? available : null,
          overflow: "break"
        }
      };
      update.grid.right = below ? 16 : right;
    }
    if (source.toolbox?.show !== false && Number.isFinite(source.toolbox?.top)) {
      const title = model.getComponent("title");
      const toolbox = model.getComponent("toolbox");
      const bounds = (component) => {
        if (!component) return null;
        const group = chart.getViewOfComponentModel(component).group;
        const rect = group.getBoundingRect().clone();
        rect.applyTransform(group.getComputedTransform());
        return rect;
      };
      const titleBox = bounds(title);
      const toolsBox = bounds(toolbox);
      const overlap2 = titleBox && toolsBox && titleBox.x < toolsBox.x + toolsBox.width + 8 && toolsBox.x < titleBox.x + titleBox.width + 8;
      const top = overlap2 && titleBox ? Math.max(source.toolbox.top, titleBox.y + titleBox.height + 8) : source.toolbox.top;
      update.toolbox = { top };
      update.grid.top = Math.max(source.grid.top, top + (toolsBox?.height || 14) + 12);
    }
    chart.setOption(update);
    if (below) {
      const legend = chart.getModel().getComponent("legend");
      const height = chart.getViewOfComponentModel(legend).group.getBoundingRect().height;
      chart.setOption({ grid: { bottom: source.grid.bottom + height + 12 } });
    }
    const grid = chart.getModel().getComponent("grid").coordinateSystem.getRect();
    chart.setOption({
      xAxis: {
        splitNumber: source.xAxis.splitNumber ?? Math.max(2, Math.min(5, Math.floor(grid.width / 80))),
        axisLabel: { hideOverlap: true, ...source.xAxis.axisLabel }
      }
    });
  }

  // src/shared/colormaps.ts
  var COLORMAPS = {
    magma: [
      "#000004",
      "#010005",
      "#010106",
      "#010108",
      "#020109",
      "#02020B",
      "#02020D",
      "#03030F",
      "#030312",
      "#040414",
      "#050416",
      "#060518",
      "#06051A",
      "#07061C",
      "#08071E",
      "#090720",
      "#0A0822",
      "#0B0924",
      "#0C0926",
      "#0D0A29",
      "#0E0B2B",
      "#100B2D",
      "#110C2F",
      "#120D31",
      "#130D34",
      "#140E36",
      "#150E38",
      "#160F3B",
      "#180F3D",
      "#19103F",
      "#1A1042",
      "#1C1044",
      "#1D1147",
      "#1E1149",
      "#20114B",
      "#21114E",
      "#221150",
      "#241253",
      "#251255",
      "#271258",
      "#29115A",
      "#2A115C",
      "#2C115F",
      "#2D1161",
      "#2F1163",
      "#311165",
      "#331067",
      "#341069",
      "#36106B",
      "#38106C",
      "#390F6E",
      "#3B0F70",
      "#3D0F71",
      "#3F0F72",
      "#400F74",
      "#420F75",
      "#440F76",
      "#451077",
      "#471078",
      "#491078",
      "#4A1079",
      "#4C117A",
      "#4E117B",
      "#4F127B",
      "#51127C",
      "#52137C",
      "#54137D",
      "#56147D",
      "#57157E",
      "#59157E",
      "#5A167E",
      "#5C167F",
      "#5D177F",
      "#5F187F",
      "#601880",
      "#621980",
      "#641A80",
      "#651A80",
      "#671B80",
      "#681C81",
      "#6A1C81",
      "#6B1D81",
      "#6D1D81",
      "#6E1E81",
      "#701F81",
      "#721F81",
      "#732081",
      "#752181",
      "#762181",
      "#782281",
      "#792282",
      "#7B2382",
      "#7C2382",
      "#7E2482",
      "#802582",
      "#812581",
      "#832681",
      "#842681",
      "#862781",
      "#882781",
      "#892881",
      "#8B2981",
      "#8C2981",
      "#8E2A81",
      "#902A81",
      "#912B81",
      "#932B80",
      "#942C80",
      "#962C80",
      "#982D80",
      "#992D80",
      "#9B2E7F",
      "#9C2E7F",
      "#9E2F7F",
      "#A02F7F",
      "#A1307E",
      "#A3307E",
      "#A5317E",
      "#A6317D",
      "#A8327D",
      "#AA337D",
      "#AB337C",
      "#AD347C",
      "#AE347B",
      "#B0357B",
      "#B2357B",
      "#B3367A",
      "#B5367A",
      "#B73779",
      "#B83779",
      "#BA3878",
      "#BC3978",
      "#BD3977",
      "#BF3A77",
      "#C03A76",
      "#C23B75",
      "#C43C75",
      "#C53C74",
      "#C73D73",
      "#C83E73",
      "#CA3E72",
      "#CC3F71",
      "#CD4071",
      "#CF4070",
      "#D0416F",
      "#D2426F",
      "#D3436E",
      "#D5446D",
      "#D6456C",
      "#D8456C",
      "#D9466B",
      "#DB476A",
      "#DC4869",
      "#DE4968",
      "#DF4A68",
      "#E04C67",
      "#E24D66",
      "#E34E65",
      "#E44F64",
      "#E55064",
      "#E75263",
      "#E85362",
      "#E95462",
      "#EA5661",
      "#EB5760",
      "#EC5860",
      "#ED5A5F",
      "#EE5B5E",
      "#EF5D5E",
      "#F05F5E",
      "#F1605D",
      "#F2625D",
      "#F2645C",
      "#F3655C",
      "#F4675C",
      "#F4695C",
      "#F56B5C",
      "#F66C5C",
      "#F66E5C",
      "#F7705C",
      "#F7725C",
      "#F8745C",
      "#F8765C",
      "#F9785D",
      "#F9795D",
      "#F97B5D",
      "#FA7D5E",
      "#FA7F5E",
      "#FA815F",
      "#FB835F",
      "#FB8560",
      "#FB8761",
      "#FC8961",
      "#FC8A62",
      "#FC8C63",
      "#FC8E64",
      "#FC9065",
      "#FD9266",
      "#FD9467",
      "#FD9668",
      "#FD9869",
      "#FD9A6A",
      "#FD9B6B",
      "#FE9D6C",
      "#FE9F6D",
      "#FEA16E",
      "#FEA36F",
      "#FEA571",
      "#FEA772",
      "#FEA973",
      "#FEAA74",
      "#FEAC76",
      "#FEAE77",
      "#FEB078",
      "#FEB27A",
      "#FEB47B",
      "#FEB67C",
      "#FEB77E",
      "#FEB97F",
      "#FEBB81",
      "#FEBD82",
      "#FEBF84",
      "#FEC185",
      "#FEC287",
      "#FEC488",
      "#FEC68A",
      "#FEC88C",
      "#FECA8D",
      "#FECC8F",
      "#FECD90",
      "#FECF92",
      "#FED194",
      "#FED395",
      "#FED597",
      "#FED799",
      "#FED89A",
      "#FDDA9C",
      "#FDDC9E",
      "#FDDEA0",
      "#FDE0A1",
      "#FDE2A3",
      "#FDE3A5",
      "#FDE5A7",
      "#FDE7A9",
      "#FDE9AA",
      "#FDEBAC",
      "#FCECAE",
      "#FCEEB0",
      "#FCF0B2",
      "#FCF2B4",
      "#FCF4B6",
      "#FCF6B8",
      "#FCF7B9",
      "#FCF9BB",
      "#FCFBBD",
      "#FCFDBF"
    ],
    inferno: [
      "#000004",
      "#010005",
      "#010106",
      "#010108",
      "#02010A",
      "#02020C",
      "#02020E",
      "#030210",
      "#040312",
      "#040314",
      "#050417",
      "#060419",
      "#07051B",
      "#08051D",
      "#09061F",
      "#0A0722",
      "#0B0724",
      "#0C0826",
      "#0D0829",
      "#0E092B",
      "#10092D",
      "#110A30",
      "#120A32",
      "#140B34",
      "#150B37",
      "#160B39",
      "#180C3C",
      "#190C3E",
      "#1B0C41",
      "#1C0C43",
      "#1E0C45",
      "#1F0C48",
      "#210C4A",
      "#230C4C",
      "#240C4F",
      "#260C51",
      "#280B53",
      "#290B55",
      "#2B0B57",
      "#2D0B59",
      "#2F0A5B",
      "#310A5C",
      "#320A5E",
      "#340A5F",
      "#360961",
      "#380962",
      "#390963",
      "#3B0964",
      "#3D0965",
      "#3E0966",
      "#400A67",
      "#420A68",
      "#440A68",
      "#450A69",
      "#470B6A",
      "#490B6A",
      "#4A0C6B",
      "#4C0C6B",
      "#4D0D6C",
      "#4F0D6C",
      "#510E6C",
      "#520E6D",
      "#540F6D",
      "#550F6D",
      "#57106E",
      "#59106E",
      "#5A116E",
      "#5C126E",
      "#5D126E",
      "#5F136E",
      "#61136E",
      "#62146E",
      "#64156E",
      "#65156E",
      "#67166E",
      "#69166E",
      "#6A176E",
      "#6C186E",
      "#6D186E",
      "#6F196E",
      "#71196E",
      "#721A6E",
      "#741A6E",
      "#751B6E",
      "#771C6D",
      "#781C6D",
      "#7A1D6D",
      "#7C1D6D",
      "#7D1E6D",
      "#7F1E6C",
      "#801F6C",
      "#82206C",
      "#84206B",
      "#85216B",
      "#87216B",
      "#88226A",
      "#8A226A",
      "#8C2369",
      "#8D2369",
      "#8F2469",
      "#902568",
      "#922568",
      "#932667",
      "#952667",
      "#972766",
      "#982766",
      "#9A2865",
      "#9B2964",
      "#9D2964",
      "#9F2A63",
      "#A02A63",
      "#A22B62",
      "#A32C61",
      "#A52C60",
      "#A62D60",
      "#A82E5F",
      "#A92E5E",
      "#AB2F5E",
      "#AD305D",
      "#AE305C",
      "#B0315B",
      "#B1325A",
      "#B3325A",
      "#B43359",
      "#B63458",
      "#B73557",
      "#B93556",
      "#BA3655",
      "#BC3754",
      "#BD3853",
      "#BF3952",
      "#C03A51",
      "#C13A50",
      "#C33B4F",
      "#C43C4E",
      "#C63D4D",
      "#C73E4C",
      "#C83F4B",
      "#CA404A",
      "#CB4149",
      "#CC4248",
      "#CE4347",
      "#CF4446",
      "#D04545",
      "#D24644",
      "#D34743",
      "#D44842",
      "#D54A41",
      "#D74B3F",
      "#D84C3E",
      "#D94D3D",
      "#DA4E3C",
      "#DB503B",
      "#DD513A",
      "#DE5238",
      "#DF5337",
      "#E05536",
      "#E15635",
      "#E25734",
      "#E35933",
      "#E45A31",
      "#E55C30",
      "#E65D2F",
      "#E75E2E",
      "#E8602D",
      "#E9612B",
      "#EA632A",
      "#EB6429",
      "#EB6628",
      "#EC6726",
      "#ED6925",
      "#EE6A24",
      "#EF6C23",
      "#EF6E21",
      "#F06F20",
      "#F1711F",
      "#F1731D",
      "#F2741C",
      "#F3761B",
      "#F37819",
      "#F47918",
      "#F57B17",
      "#F57D15",
      "#F67E14",
      "#F68013",
      "#F78212",
      "#F78410",
      "#F8850F",
      "#F8870E",
      "#F8890C",
      "#F98B0B",
      "#F98C0A",
      "#F98E09",
      "#FA9008",
      "#FA9207",
      "#FA9407",
      "#FB9606",
      "#FB9706",
      "#FB9906",
      "#FB9B06",
      "#FB9D07",
      "#FC9F07",
      "#FCA108",
      "#FCA309",
      "#FCA50A",
      "#FCA60C",
      "#FCA80D",
      "#FCAA0F",
      "#FCAC11",
      "#FCAE12",
      "#FCB014",
      "#FCB216",
      "#FCB418",
      "#FBB61A",
      "#FBB81D",
      "#FBBA1F",
      "#FBBC21",
      "#FBBE23",
      "#FAC026",
      "#FAC228",
      "#FAC42A",
      "#FAC62D",
      "#F9C72F",
      "#F9C932",
      "#F9CB35",
      "#F8CD37",
      "#F8CF3A",
      "#F7D13D",
      "#F7D340",
      "#F6D543",
      "#F6D746",
      "#F5D949",
      "#F5DB4C",
      "#F4DD4F",
      "#F4DF53",
      "#F4E156",
      "#F3E35A",
      "#F3E55D",
      "#F2E661",
      "#F2E865",
      "#F2EA69",
      "#F1EC6D",
      "#F1ED71",
      "#F1EF75",
      "#F1F179",
      "#F2F27D",
      "#F2F482",
      "#F3F586",
      "#F3F68A",
      "#F4F88E",
      "#F5F992",
      "#F6FA96",
      "#F8FB9A",
      "#F9FC9D",
      "#FAFDA1",
      "#FCFFA4"
    ],
    plasma: [
      "#0D0887",
      "#100788",
      "#130789",
      "#16078A",
      "#19068C",
      "#1B068D",
      "#1D068E",
      "#20068F",
      "#220690",
      "#240691",
      "#260591",
      "#280592",
      "#2A0593",
      "#2C0594",
      "#2E0595",
      "#2F0596",
      "#310597",
      "#330597",
      "#350498",
      "#370499",
      "#38049A",
      "#3A049A",
      "#3C049B",
      "#3E049C",
      "#3F049C",
      "#41049D",
      "#43039E",
      "#44039E",
      "#46039F",
      "#48039F",
      "#4903A0",
      "#4B03A1",
      "#4C02A1",
      "#4E02A2",
      "#5002A2",
      "#5102A3",
      "#5302A3",
      "#5502A4",
      "#5601A4",
      "#5801A4",
      "#5901A5",
      "#5B01A5",
      "#5C01A6",
      "#5E01A6",
      "#6001A6",
      "#6100A7",
      "#6300A7",
      "#6400A7",
      "#6600A7",
      "#6700A8",
      "#6900A8",
      "#6A00A8",
      "#6C00A8",
      "#6E00A8",
      "#6F00A8",
      "#7100A8",
      "#7201A8",
      "#7401A8",
      "#7501A8",
      "#7701A8",
      "#7801A8",
      "#7A02A8",
      "#7B02A8",
      "#7D03A8",
      "#7E03A8",
      "#8004A8",
      "#8104A7",
      "#8305A7",
      "#8405A7",
      "#8606A6",
      "#8707A6",
      "#8808A6",
      "#8A09A5",
      "#8B0AA5",
      "#8D0BA5",
      "#8E0CA4",
      "#8F0DA4",
      "#910EA3",
      "#920FA3",
      "#9410A2",
      "#9511A1",
      "#9613A1",
      "#9814A0",
      "#99159F",
      "#9A169F",
      "#9C179E",
      "#9D189D",
      "#9E199D",
      "#A01A9C",
      "#A11B9B",
      "#A21D9A",
      "#A31E9A",
      "#A51F99",
      "#A62098",
      "#A72197",
      "#A82296",
      "#AA2395",
      "#AB2494",
      "#AC2694",
      "#AD2793",
      "#AE2892",
      "#B02991",
      "#B12A90",
      "#B22B8F",
      "#B32C8E",
      "#B42E8D",
      "#B52F8C",
      "#B6308B",
      "#B7318A",
      "#B83289",
      "#BA3388",
      "#BB3488",
      "#BC3587",
      "#BD3786",
      "#BE3885",
      "#BF3984",
      "#C03A83",
      "#C13B82",
      "#C23C81",
      "#C33D80",
      "#C43E7F",
      "#C5407E",
      "#C6417D",
      "#C7427C",
      "#C8437B",
      "#C9447A",
      "#CA457A",
      "#CB4679",
      "#CC4778",
      "#CC4977",
      "#CD4A76",
      "#CE4B75",
      "#CF4C74",
      "#D04D73",
      "#D14E72",
      "#D24F71",
      "#D35171",
      "#D45270",
      "#D5536F",
      "#D5546E",
      "#D6556D",
      "#D7566C",
      "#D8576B",
      "#D9586A",
      "#DA5A6A",
      "#DA5B69",
      "#DB5C68",
      "#DC5D67",
      "#DD5E66",
      "#DE5F65",
      "#DE6164",
      "#DF6263",
      "#E06363",
      "#E16462",
      "#E26561",
      "#E26660",
      "#E3685F",
      "#E4695E",
      "#E56A5D",
      "#E56B5D",
      "#E66C5C",
      "#E76E5B",
      "#E76F5A",
      "#E87059",
      "#E97158",
      "#E97257",
      "#EA7457",
      "#EB7556",
      "#EB7655",
      "#EC7754",
      "#ED7953",
      "#ED7A52",
      "#EE7B51",
      "#EF7C51",
      "#EF7E50",
      "#F07F4F",
      "#F0804E",
      "#F1814D",
      "#F1834C",
      "#F2844B",
      "#F3854B",
      "#F3874A",
      "#F48849",
      "#F48948",
      "#F58B47",
      "#F58C46",
      "#F68D45",
      "#F68F44",
      "#F79044",
      "#F79143",
      "#F79342",
      "#F89441",
      "#F89540",
      "#F9973F",
      "#F9983E",
      "#F99A3E",
      "#FA9B3D",
      "#FA9C3C",
      "#FA9E3B",
      "#FB9F3A",
      "#FBA139",
      "#FBA238",
      "#FCA338",
      "#FCA537",
      "#FCA636",
      "#FCA835",
      "#FCA934",
      "#FDAB33",
      "#FDAC33",
      "#FDAE32",
      "#FDAF31",
      "#FDB130",
      "#FDB22F",
      "#FDB42F",
      "#FDB52E",
      "#FEB72D",
      "#FEB82C",
      "#FEBA2C",
      "#FEBB2B",
      "#FEBD2A",
      "#FEBE2A",
      "#FEC029",
      "#FDC229",
      "#FDC328",
      "#FDC527",
      "#FDC627",
      "#FDC827",
      "#FDCA26",
      "#FDCB26",
      "#FCCD25",
      "#FCCE25",
      "#FCD025",
      "#FCD225",
      "#FBD324",
      "#FBD524",
      "#FBD724",
      "#FAD824",
      "#FADA24",
      "#F9DC24",
      "#F9DD25",
      "#F8DF25",
      "#F8E125",
      "#F7E225",
      "#F7E425",
      "#F6E626",
      "#F6E826",
      "#F5E926",
      "#F5EB27",
      "#F4ED27",
      "#F3EE27",
      "#F3F027",
      "#F2F227",
      "#F1F426",
      "#F1F525",
      "#F0F724",
      "#F0F921"
    ],
    viridis: [
      "#440154",
      "#440256",
      "#450457",
      "#450559",
      "#46075A",
      "#46085C",
      "#460A5D",
      "#460B5E",
      "#470D60",
      "#470E61",
      "#471063",
      "#471164",
      "#471365",
      "#481467",
      "#481668",
      "#481769",
      "#48186A",
      "#481A6C",
      "#481B6D",
      "#481C6E",
      "#481D6F",
      "#481F70",
      "#482071",
      "#482173",
      "#482374",
      "#482475",
      "#482576",
      "#482677",
      "#482878",
      "#482979",
      "#472A7A",
      "#472C7A",
      "#472D7B",
      "#472E7C",
      "#472F7D",
      "#46307E",
      "#46327E",
      "#46337F",
      "#463480",
      "#453581",
      "#453781",
      "#453882",
      "#443983",
      "#443A83",
      "#443B84",
      "#433D84",
      "#433E85",
      "#423F85",
      "#424086",
      "#424186",
      "#414287",
      "#414487",
      "#404588",
      "#404688",
      "#3F4788",
      "#3F4889",
      "#3E4989",
      "#3E4A89",
      "#3E4C8A",
      "#3D4D8A",
      "#3D4E8A",
      "#3C4F8A",
      "#3C508B",
      "#3B518B",
      "#3B528B",
      "#3A538B",
      "#3A548C",
      "#39558C",
      "#39568C",
      "#38588C",
      "#38598C",
      "#375A8C",
      "#375B8D",
      "#365C8D",
      "#365D8D",
      "#355E8D",
      "#355F8D",
      "#34608D",
      "#34618D",
      "#33628D",
      "#33638D",
      "#32648E",
      "#32658E",
      "#31668E",
      "#31678E",
      "#31688E",
      "#30698E",
      "#306A8E",
      "#2F6B8E",
      "#2F6C8E",
      "#2E6D8E",
      "#2E6E8E",
      "#2E6F8E",
      "#2D708E",
      "#2D718E",
      "#2C718E",
      "#2C728E",
      "#2C738E",
      "#2B748E",
      "#2B758E",
      "#2A768E",
      "#2A778E",
      "#2A788E",
      "#29798E",
      "#297A8E",
      "#297B8E",
      "#287C8E",
      "#287D8E",
      "#277E8E",
      "#277F8E",
      "#27808E",
      "#26818E",
      "#26828E",
      "#26828E",
      "#25838E",
      "#25848E",
      "#25858E",
      "#24868E",
      "#24878E",
      "#23888E",
      "#23898E",
      "#238A8D",
      "#228B8D",
      "#228C8D",
      "#228D8D",
      "#218E8D",
      "#218F8D",
      "#21908D",
      "#21918C",
      "#20928C",
      "#20928C",
      "#20938C",
      "#1F948C",
      "#1F958B",
      "#1F968B",
      "#1F978B",
      "#1F988B",
      "#1F998A",
      "#1F9A8A",
      "#1E9B8A",
      "#1E9C89",
      "#1E9D89",
      "#1F9E89",
      "#1F9F88",
      "#1FA088",
      "#1FA188",
      "#1FA187",
      "#1FA287",
      "#20A386",
      "#20A486",
      "#21A585",
      "#21A685",
      "#22A785",
      "#22A884",
      "#23A983",
      "#24AA83",
      "#25AB82",
      "#25AC82",
      "#26AD81",
      "#27AD81",
      "#28AE80",
      "#29AF7F",
      "#2AB07F",
      "#2CB17E",
      "#2DB27D",
      "#2EB37C",
      "#2FB47C",
      "#31B57B",
      "#32B67A",
      "#34B679",
      "#35B779",
      "#37B878",
      "#38B977",
      "#3ABA76",
      "#3BBB75",
      "#3DBC74",
      "#3FBC73",
      "#40BD72",
      "#42BE71",
      "#44BF70",
      "#46C06F",
      "#48C16E",
      "#4AC16D",
      "#4CC26C",
      "#4EC36B",
      "#50C46A",
      "#52C569",
      "#54C568",
      "#56C667",
      "#58C765",
      "#5AC864",
      "#5CC863",
      "#5EC962",
      "#60CA60",
      "#63CB5F",
      "#65CB5E",
      "#67CC5C",
      "#69CD5B",
      "#6CCD5A",
      "#6ECE58",
      "#70CF57",
      "#73D056",
      "#75D054",
      "#77D153",
      "#7AD151",
      "#7CD250",
      "#7FD34E",
      "#81D34D",
      "#84D44B",
      "#86D549",
      "#89D548",
      "#8BD646",
      "#8ED645",
      "#90D743",
      "#93D741",
      "#95D840",
      "#98D83E",
      "#9BD93C",
      "#9DD93B",
      "#A0DA39",
      "#A2DA37",
      "#A5DB36",
      "#A8DB34",
      "#AADC32",
      "#ADDC30",
      "#B0DD2F",
      "#B2DD2D",
      "#B5DE2B",
      "#B8DE29",
      "#BADE28",
      "#BDDF26",
      "#C0DF25",
      "#C2DF23",
      "#C5E021",
      "#C8E020",
      "#CAE11F",
      "#CDE11D",
      "#D0E11C",
      "#D2E21B",
      "#D5E21A",
      "#D8E219",
      "#DAE319",
      "#DDE318",
      "#DFE318",
      "#E2E418",
      "#E5E419",
      "#E7E419",
      "#EAE51A",
      "#ECE51B",
      "#EFE51C",
      "#F1E51D",
      "#F4E61E",
      "#F6E620",
      "#F8E621",
      "#FBE723",
      "#FDE725"
    ],
    cividis: [
      "#00204D",
      "#00214E",
      "#002250",
      "#002252",
      "#002353",
      "#002455",
      "#002557",
      "#002558",
      "#00265A",
      "#00275C",
      "#00275E",
      "#002860",
      "#002961",
      "#002A63",
      "#002A65",
      "#002B67",
      "#002C69",
      "#002C6A",
      "#002D6C",
      "#002E6E",
      "#002E6F",
      "#002F6F",
      "#002F6F",
      "#00306F",
      "#00306F",
      "#00316F",
      "#00326F",
      "#00336F",
      "#00336F",
      "#00346F",
      "#00356E",
      "#01366E",
      "#06366E",
      "#0B376E",
      "#0F386E",
      "#12386D",
      "#15396D",
      "#183A6D",
      "#1A3B6D",
      "#1D3B6D",
      "#1F3C6D",
      "#213D6D",
      "#233E6C",
      "#243E6C",
      "#263F6C",
      "#28406C",
      "#2A406C",
      "#2B416C",
      "#2D426C",
      "#2E436C",
      "#30436C",
      "#31446B",
      "#32456B",
      "#34456B",
      "#35466B",
      "#36476B",
      "#38486B",
      "#39486B",
      "#3A496B",
      "#3B4A6B",
      "#3D4A6B",
      "#3E4B6B",
      "#3F4C6B",
      "#404D6B",
      "#414D6B",
      "#424E6B",
      "#434F6B",
      "#444F6B",
      "#46506B",
      "#47516B",
      "#48526B",
      "#49526B",
      "#4A536B",
      "#4B546C",
      "#4C546C",
      "#4D556C",
      "#4E566C",
      "#4F576C",
      "#50576C",
      "#51586C",
      "#52596C",
      "#53596C",
      "#545A6C",
      "#555B6D",
      "#565C6D",
      "#575C6D",
      "#585D6D",
      "#595E6D",
      "#595F6D",
      "#5A5F6D",
      "#5B606E",
      "#5C616E",
      "#5D616E",
      "#5E626E",
      "#5F636E",
      "#60646F",
      "#61646F",
      "#62656F",
      "#63666F",
      "#64666F",
      "#646770",
      "#656870",
      "#666970",
      "#676970",
      "#686A71",
      "#696B71",
      "#6A6C71",
      "#6B6C71",
      "#6C6D72",
      "#6C6E72",
      "#6D6E72",
      "#6E6F73",
      "#6F7073",
      "#707173",
      "#717174",
      "#727274",
      "#727374",
      "#737475",
      "#747475",
      "#757575",
      "#767676",
      "#777776",
      "#787777",
      "#787877",
      "#797977",
      "#7A7A78",
      "#7B7A78",
      "#7C7B78",
      "#7D7C78",
      "#7E7D78",
      "#7F7D78",
      "#807E79",
      "#817F79",
      "#828079",
      "#838079",
      "#848179",
      "#848279",
      "#858379",
      "#868379",
      "#878479",
      "#888579",
      "#898679",
      "#8A8779",
      "#8B8779",
      "#8C8879",
      "#8D8979",
      "#8E8A79",
      "#8F8A79",
      "#908B79",
      "#918C78",
      "#928D78",
      "#938E78",
      "#948E78",
      "#958F78",
      "#969078",
      "#979178",
      "#989278",
      "#999278",
      "#9A9377",
      "#9B9477",
      "#9C9577",
      "#9D9677",
      "#9E9677",
      "#9F9777",
      "#A09877",
      "#A19976",
      "#A29A76",
      "#A39A76",
      "#A49B76",
      "#A59C76",
      "#A69D75",
      "#A89E75",
      "#A99F75",
      "#AA9F75",
      "#ABA074",
      "#ACA174",
      "#ADA274",
      "#AEA374",
      "#AFA473",
      "#B0A473",
      "#B1A573",
      "#B2A672",
      "#B3A772",
      "#B4A872",
      "#B5A971",
      "#B6A971",
      "#B7AA71",
      "#B8AB70",
      "#B9AC70",
      "#BAAD70",
      "#BBAE6F",
      "#BCAF6F",
      "#BEAF6F",
      "#BFB06E",
      "#C0B16E",
      "#C1B26D",
      "#C2B36D",
      "#C3B46D",
      "#C4B56C",
      "#C5B56C",
      "#C6B66B",
      "#C7B76B",
      "#C8B86A",
      "#C9B96A",
      "#CBBA69",
      "#CCBB69",
      "#CDBC68",
      "#CEBC68",
      "#CFBD67",
      "#D0BE67",
      "#D1BF66",
      "#D2C066",
      "#D3C165",
      "#D4C264",
      "#D6C364",
      "#D7C463",
      "#D8C563",
      "#D9C562",
      "#DAC661",
      "#DBC761",
      "#DCC860",
      "#DDC95F",
      "#DECA5F",
      "#E0CB5E",
      "#E1CC5D",
      "#E2CD5C",
      "#E3CE5C",
      "#E4CF5B",
      "#E5D05A",
      "#E6D159",
      "#E8D259",
      "#E9D358",
      "#EAD357",
      "#EBD456",
      "#ECD555",
      "#EDD654",
      "#EFD753",
      "#F0D852",
      "#F1D951",
      "#F2DA50",
      "#F3DB4F",
      "#F4DC4E",
      "#F6DD4D",
      "#F7DE4C",
      "#F8DF4B",
      "#F9E04A",
      "#FAE149",
      "#FBE248",
      "#FDE346",
      "#FEE445",
      "#FFE544",
      "#FFE642",
      "#FFE742",
      "#FFE843",
      "#FFE944",
      "#FFEA46"
    ],
    rocket: [
      "#03051A",
      "#04051A",
      "#05061B",
      "#06071C",
      "#07071D",
      "#08081E",
      "#0A091F",
      "#0B0920",
      "#0D0A21",
      "#0E0B22",
      "#100B23",
      "#110C24",
      "#130D25",
      "#140E26",
      "#160E27",
      "#170F28",
      "#180F29",
      "#1A102A",
      "#1B112B",
      "#1D112C",
      "#1E122D",
      "#20122E",
      "#211330",
      "#221331",
      "#241432",
      "#251433",
      "#271534",
      "#281535",
      "#2A1636",
      "#2B1637",
      "#2D1738",
      "#2E1739",
      "#30173A",
      "#31183B",
      "#33183C",
      "#34193D",
      "#35193E",
      "#37193F",
      "#381A40",
      "#3A1A41",
      "#3C1A42",
      "#3D1A42",
      "#3F1B43",
      "#401B44",
      "#421B45",
      "#431C46",
      "#451C47",
      "#461C48",
      "#481C48",
      "#491D49",
      "#4B1D4A",
      "#4C1D4B",
      "#4E1D4B",
      "#501D4C",
      "#511E4D",
      "#531E4D",
      "#541E4E",
      "#561E4F",
      "#581E4F",
      "#591E50",
      "#5B1E51",
      "#5C1E51",
      "#5E1F52",
      "#601F52",
      "#611F53",
      "#631F53",
      "#641F54",
      "#661F54",
      "#681F55",
      "#691F55",
      "#6B1F56",
      "#6D1F56",
      "#6E1F57",
      "#701F57",
      "#711F57",
      "#731F58",
      "#751F58",
      "#761F58",
      "#781F59",
      "#7A1F59",
      "#7B1F59",
      "#7D1F5A",
      "#7F1E5A",
      "#811E5A",
      "#821E5A",
      "#841E5A",
      "#861E5B",
      "#871E5B",
      "#891E5B",
      "#8B1D5B",
      "#8C1D5B",
      "#8E1D5B",
      "#901D5B",
      "#921C5B",
      "#931C5B",
      "#951C5B",
      "#971C5B",
      "#981B5B",
      "#9A1B5B",
      "#9C1B5B",
      "#9E1A5B",
      "#9F1A5B",
      "#A11A5B",
      "#A3195B",
      "#A4195B",
      "#A6195A",
      "#A8185A",
      "#AA185A",
      "#AB185A",
      "#AD1759",
      "#AF1759",
      "#B01759",
      "#B21758",
      "#B41658",
      "#B51657",
      "#B71657",
      "#B91657",
      "#BA1656",
      "#BC1656",
      "#BD1655",
      "#BF1654",
      "#C11754",
      "#C21753",
      "#C41753",
      "#C51852",
      "#C71951",
      "#C81951",
      "#CA1A50",
      "#CB1B4F",
      "#CD1C4E",
      "#CE1D4E",
      "#CF1E4D",
      "#D11F4C",
      "#D2204C",
      "#D3214B",
      "#D5224A",
      "#D62449",
      "#D72549",
      "#D82748",
      "#D92847",
      "#DB2946",
      "#DC2B46",
      "#DD2C45",
      "#DE2E44",
      "#DF2F44",
      "#E03143",
      "#E13342",
      "#E23442",
      "#E33641",
      "#E43841",
      "#E53940",
      "#E63B40",
      "#E73D3F",
      "#E83F3F",
      "#E8403E",
      "#E9423E",
      "#EA443E",
      "#EB463E",
      "#EB483E",
      "#EC4A3E",
      "#EC4C3E",
      "#ED4E3E",
      "#ED503E",
      "#EE523F",
      "#EE543F",
      "#EF5640",
      "#EF5840",
      "#EF5A41",
      "#F05C42",
      "#F05E42",
      "#F06043",
      "#F16244",
      "#F16445",
      "#F16646",
      "#F26747",
      "#F26948",
      "#F26B49",
      "#F26D4B",
      "#F26F4C",
      "#F3714D",
      "#F3734E",
      "#F37450",
      "#F37651",
      "#F37852",
      "#F47A54",
      "#F47C55",
      "#F47D57",
      "#F47F58",
      "#F4815A",
      "#F4835B",
      "#F4845D",
      "#F4865E",
      "#F58860",
      "#F58A61",
      "#F58B63",
      "#F58D64",
      "#F58F66",
      "#F59067",
      "#F59269",
      "#F5946B",
      "#F5966C",
      "#F5976E",
      "#F59970",
      "#F69B71",
      "#F69C73",
      "#F69E75",
      "#F6A077",
      "#F6A178",
      "#F6A37A",
      "#F6A47C",
      "#F6A67E",
      "#F6A880",
      "#F6A981",
      "#F6AB83",
      "#F6AD85",
      "#F6AE87",
      "#F6B089",
      "#F6B18B",
      "#F6B38D",
      "#F6B48F",
      "#F6B691",
      "#F6B893",
      "#F6B995",
      "#F6BB97",
      "#F6BC99",
      "#F6BE9B",
      "#F6BF9D",
      "#F6C19F",
      "#F7C2A2",
      "#F7C4A4",
      "#F7C6A6",
      "#F7C7A8",
      "#F7C9AA",
      "#F7CAAC",
      "#F7CCAF",
      "#F7CDB1",
      "#F7CFB3",
      "#F7D0B5",
      "#F8D1B8",
      "#F8D3BA",
      "#F8D4BC",
      "#F8D6BE",
      "#F8D7C0",
      "#F8D9C3",
      "#F8DAC5",
      "#F8DCC7",
      "#F9DDC9",
      "#F9DFCB",
      "#F9E0CD",
      "#F9E2D0",
      "#F9E3D2",
      "#F9E5D4",
      "#FAE6D6",
      "#FAE8D8",
      "#FAE9DA",
      "#FAEBDD"
    ],
    mako: [
      "#0B0405",
      "#0D0406",
      "#0E0508",
      "#0F0609",
      "#10060A",
      "#11070C",
      "#12080D",
      "#13090F",
      "#140910",
      "#150A12",
      "#160B13",
      "#170C15",
      "#180D16",
      "#190E18",
      "#1A0E19",
      "#1B0F1A",
      "#1C101C",
      "#1D111D",
      "#1E111F",
      "#1F1220",
      "#201322",
      "#211423",
      "#221425",
      "#231526",
      "#241628",
      "#251729",
      "#26172B",
      "#27182D",
      "#28192E",
      "#291930",
      "#291A31",
      "#2A1B33",
      "#2B1C35",
      "#2C1C36",
      "#2D1D38",
      "#2E1E39",
      "#2E1E3B",
      "#2F1F3D",
      "#30203E",
      "#312140",
      "#312142",
      "#322243",
      "#332345",
      "#342447",
      "#342548",
      "#35254A",
      "#35264C",
      "#36274D",
      "#37284F",
      "#372851",
      "#382953",
      "#382A54",
      "#392B56",
      "#3A2C58",
      "#3A2C59",
      "#3B2D5B",
      "#3B2E5D",
      "#3B2F5F",
      "#3C3060",
      "#3C3162",
      "#3D3164",
      "#3D3266",
      "#3E3367",
      "#3E3469",
      "#3E356B",
      "#3F366D",
      "#3F366F",
      "#3F3770",
      "#403872",
      "#403974",
      "#403A76",
      "#403B78",
      "#403C79",
      "#413D7B",
      "#413E7D",
      "#413E7F",
      "#413F80",
      "#414082",
      "#414184",
      "#414285",
      "#414387",
      "#414488",
      "#40468A",
      "#40478B",
      "#40488D",
      "#40498E",
      "#3F4A8F",
      "#3F4B90",
      "#3F4C92",
      "#3E4D93",
      "#3E4F94",
      "#3E5095",
      "#3D5195",
      "#3D5296",
      "#3C5397",
      "#3C5598",
      "#3B5698",
      "#3B5799",
      "#3B589A",
      "#3A599A",
      "#3A5B9B",
      "#3A5C9B",
      "#395D9C",
      "#395E9C",
      "#385F9C",
      "#38619D",
      "#38629D",
      "#38639D",
      "#37649E",
      "#37659E",
      "#37669E",
      "#37689F",
      "#36699F",
      "#366A9F",
      "#366B9F",
      "#366CA0",
      "#366DA0",
      "#366FA0",
      "#3670A0",
      "#3671A0",
      "#3572A1",
      "#3573A1",
      "#3574A1",
      "#3575A1",
      "#3576A2",
      "#3578A2",
      "#3579A2",
      "#357AA2",
      "#357BA3",
      "#357CA3",
      "#357DA3",
      "#357EA4",
      "#347FA4",
      "#3480A4",
      "#3482A4",
      "#3483A5",
      "#3484A5",
      "#3485A5",
      "#3486A5",
      "#3487A6",
      "#3488A6",
      "#3489A6",
      "#348BA6",
      "#348CA7",
      "#348DA7",
      "#348EA7",
      "#348FA7",
      "#3490A8",
      "#3491A8",
      "#3492A8",
      "#3493A8",
      "#3495A9",
      "#3496A9",
      "#3497A9",
      "#3498A9",
      "#3499AA",
      "#349AAA",
      "#359BAA",
      "#359CAA",
      "#359EAA",
      "#359FAB",
      "#35A0AB",
      "#35A1AB",
      "#36A2AB",
      "#36A3AB",
      "#36A4AB",
      "#37A5AC",
      "#37A6AC",
      "#37A8AC",
      "#38A9AC",
      "#38AAAC",
      "#39ABAC",
      "#39ACAC",
      "#3AADAC",
      "#3AAEAD",
      "#3BAFAD",
      "#3CB1AD",
      "#3CB2AD",
      "#3DB3AD",
      "#3EB4AD",
      "#3FB5AD",
      "#3FB6AD",
      "#40B7AD",
      "#41B8AD",
      "#42B9AD",
      "#43BAAD",
      "#44BCAD",
      "#45BDAD",
      "#46BEAD",
      "#47BFAD",
      "#48C0AD",
      "#49C1AD",
      "#4BC2AD",
      "#4CC3AD",
      "#4DC4AD",
      "#4FC5AD",
      "#50C6AD",
      "#52C7AD",
      "#53C9AD",
      "#55CAAD",
      "#57CBAD",
      "#59CCAD",
      "#5BCDAD",
      "#5ECDAD",
      "#60CEAC",
      "#62CFAC",
      "#65D0AD",
      "#68D1AD",
      "#6AD2AD",
      "#6DD3AD",
      "#70D4AD",
      "#73D4AD",
      "#76D5AE",
      "#79D6AE",
      "#7CD6AF",
      "#7FD7AF",
      "#82D8B0",
      "#85D9B1",
      "#88D9B1",
      "#8BDAB2",
      "#8EDBB3",
      "#91DBB4",
      "#94DCB5",
      "#96DDB5",
      "#99DDB6",
      "#9CDEB7",
      "#9EDFB8",
      "#A1DFB9",
      "#A4E0BB",
      "#A6E1BC",
      "#A9E1BD",
      "#ABE2BE",
      "#AEE3C0",
      "#B0E4C1",
      "#B2E4C2",
      "#B5E5C4",
      "#B7E6C5",
      "#B9E6C7",
      "#BBE7C8",
      "#BEE8CA",
      "#C0E9CC",
      "#C2E9CD",
      "#C4EACF",
      "#C6EBD1",
      "#C8ECD2",
      "#CAEDD4",
      "#CCEDD6",
      "#CEEED7",
      "#D0EFD9",
      "#D2F0DB",
      "#D4F1DC",
      "#D6F1DE",
      "#D8F2E0",
      "#DAF3E1",
      "#DCF4E3",
      "#DEF5E5"
    ],
    turbo: [
      "#30123B",
      "#321543",
      "#33184A",
      "#341B51",
      "#351E58",
      "#36215F",
      "#372466",
      "#38276D",
      "#392A73",
      "#3A2D79",
      "#3B2F80",
      "#3C3286",
      "#3D358B",
      "#3E3891",
      "#3F3B97",
      "#3F3E9C",
      "#4040A2",
      "#4143A7",
      "#4146AC",
      "#4249B1",
      "#424BB5",
      "#434EBA",
      "#4451BF",
      "#4454C3",
      "#4456C7",
      "#4559CB",
      "#455CCF",
      "#455ED3",
      "#4661D6",
      "#4664DA",
      "#4666DD",
      "#4669E0",
      "#466BE3",
      "#476EE6",
      "#4771E9",
      "#4773EB",
      "#4776EE",
      "#4778F0",
      "#477BF2",
      "#467DF4",
      "#4680F6",
      "#4682F8",
      "#4685FA",
      "#4687FB",
      "#458AFC",
      "#458CFD",
      "#448FFE",
      "#4391FE",
      "#4294FF",
      "#4196FF",
      "#4099FF",
      "#3E9BFE",
      "#3D9EFE",
      "#3BA0FD",
      "#3AA3FC",
      "#38A5FB",
      "#37A8FA",
      "#35ABF8",
      "#33ADF7",
      "#31AFF5",
      "#2FB2F4",
      "#2EB4F2",
      "#2CB7F0",
      "#2AB9EE",
      "#28BCEB",
      "#27BEE9",
      "#25C0E7",
      "#23C3E4",
      "#22C5E2",
      "#20C7DF",
      "#1FC9DD",
      "#1ECBDA",
      "#1CCDD8",
      "#1BD0D5",
      "#1AD2D2",
      "#1AD4D0",
      "#19D5CD",
      "#18D7CA",
      "#18D9C8",
      "#18DBC5",
      "#18DDC2",
      "#18DEC0",
      "#18E0BD",
      "#19E2BB",
      "#19E3B9",
      "#1AE4B6",
      "#1CE6B4",
      "#1DE7B2",
      "#1FE9AF",
      "#20EAAC",
      "#22EBAA",
      "#25ECA7",
      "#27EEA4",
      "#2AEFA1",
      "#2CF09E",
      "#2FF19B",
      "#32F298",
      "#35F394",
      "#38F491",
      "#3CF58E",
      "#3FF68A",
      "#43F787",
      "#46F884",
      "#4AF880",
      "#4EF97D",
      "#52FA7A",
      "#55FA76",
      "#59FB73",
      "#5DFC6F",
      "#61FC6C",
      "#65FD69",
      "#69FD66",
      "#6DFE62",
      "#71FE5F",
      "#75FE5C",
      "#79FE59",
      "#7DFF56",
      "#80FF53",
      "#84FF51",
      "#88FF4E",
      "#8BFF4B",
      "#8FFF49",
      "#92FF47",
      "#96FE44",
      "#99FE42",
      "#9CFE40",
      "#9FFD3F",
      "#A1FD3D",
      "#A4FC3C",
      "#A7FC3A",
      "#A9FB39",
      "#ACFB38",
      "#AFFA37",
      "#B1F936",
      "#B4F836",
      "#B7F735",
      "#B9F635",
      "#BCF534",
      "#BEF434",
      "#C1F334",
      "#C3F134",
      "#C6F034",
      "#C8EF34",
      "#CBED34",
      "#CDEC34",
      "#D0EA34",
      "#D2E935",
      "#D4E735",
      "#D7E535",
      "#D9E436",
      "#DBE236",
      "#DDE037",
      "#DFDF37",
      "#E1DD37",
      "#E3DB38",
      "#E5D938",
      "#E7D739",
      "#E9D539",
      "#EBD339",
      "#ECD13A",
      "#EECF3A",
      "#EFCD3A",
      "#F1CB3A",
      "#F2C93A",
      "#F4C73A",
      "#F5C53A",
      "#F6C33A",
      "#F7C13A",
      "#F8BE39",
      "#F9BC39",
      "#FABA39",
      "#FBB838",
      "#FBB637",
      "#FCB336",
      "#FCB136",
      "#FDAE35",
      "#FDAC34",
      "#FEA933",
      "#FEA732",
      "#FEA431",
      "#FEA130",
      "#FE9E2F",
      "#FE9B2D",
      "#FE992C",
      "#FE962B",
      "#FE932A",
      "#FE9029",
      "#FD8D27",
      "#FD8A26",
      "#FC8725",
      "#FC8423",
      "#FB8122",
      "#FB7E21",
      "#FA7B1F",
      "#F9781E",
      "#F9751D",
      "#F8721C",
      "#F76F1A",
      "#F66C19",
      "#F56918",
      "#F46617",
      "#F36315",
      "#F26014",
      "#F15D13",
      "#F05B12",
      "#EF5811",
      "#ED5510",
      "#EC530F",
      "#EB500E",
      "#EA4E0D",
      "#E84B0C",
      "#E7490C",
      "#E5470B",
      "#E4450A",
      "#E2430A",
      "#E14109",
      "#DF3F08",
      "#DD3D08",
      "#DC3B07",
      "#DA3907",
      "#D83706",
      "#D63506",
      "#D43305",
      "#D23105",
      "#D02F05",
      "#CE2D04",
      "#CC2B04",
      "#CA2A04",
      "#C82803",
      "#C52603",
      "#C32503",
      "#C12302",
      "#BE2102",
      "#BC2002",
      "#B91E02",
      "#B71D02",
      "#B41B01",
      "#B21A01",
      "#AF1801",
      "#AC1701",
      "#A91601",
      "#A71401",
      "#A41301",
      "#A11201",
      "#9E1001",
      "#9B0F01",
      "#980E01",
      "#950D01",
      "#920B01",
      "#8E0A01",
      "#8B0902",
      "#880802",
      "#850702",
      "#810602",
      "#7E0502",
      "#7A0403"
    ]
  };
  function schemeColors(name, keywords = []) {
    if (Object.hasOwn(COLORMAPS, name)) return COLORMAPS[name];
    const names = [...Object.keys(COLORMAPS), ...keywords].join(", ");
    throw new Error(`\`colormap\` must be one of ${names}, or two or more colors, not '${name}'.`);
  }
  function colormapColors(colormap) {
    const given = typeof colormap === "string" ? [colormap] : colormap ?? [];
    if (given.length === 0) return null;
    return given.length === 1 ? schemeColors(given[0]) : given;
  }

  // src/shared/legend.ts
  function legendOrientation(position, orientation, isFree = false) {
    if (orientation === "vertical" || orientation === "horizontal") return orientation;
    return isFree || isBeside(position) ? "vertical" : "horizontal";
  }
  function isBeside(position) {
    return position === "left" || position === "right";
  }

  // src/charts/heatmap/renderers.ts
  var DENDROGRAM = "rtemis.dendrogram.v1";
  var HEATMAP_TRACKS = "rtemis.heatmap_tracks.v1";
  var TRACK_SIZE = 10;
  var TRACK_STEP = 12;
  var heatmapRenderers = {
    // Data: [left position, right position, left height, right height, merge
    // height]. Each merge draws one three-segment U shape, in its branch color
    // when the payload has one per merge.
    [DENDROGRAM]: (params, api) => {
      const p = params.itemPayload;
      const [lp, rp, lh, rh, mh] = [0, 1, 2, 3, 4].map((d) => api.value(d));
      const points = p.orientation === "row" ? [
        [lh, lp],
        [mh, lp],
        [mh, rp],
        [rh, rp]
      ] : [
        [lp, lh],
        [lp, mh],
        [rp, mh],
        [rp, rh]
      ];
      return {
        type: "polyline",
        shape: { points: points.map((point) => api.coord(point)) },
        style: { stroke: p.colors ? p.colors[params.dataIndex] : p.color, lineWidth: 1, fill: null }
      };
    },
    // Data: [index]. Each row (or column) draws one rectangle per track, left
    // of the cells (below them, or above when the column labels are on top).
    [HEATMAP_TRACKS]: (params, api) => {
      const p = params.itemPayload;
      const index = api.value(0);
      const row = p.orientation === "row";
      const rect = params.coordSys;
      const center = api.coord(row ? [0, index] : [index, 0]);
      const raw = api.size([1, 1]);
      const size = Array.isArray(raw) ? raw : [raw, raw];
      const w = Math.abs(size[0]);
      const h = Math.abs(size[1]);
      return {
        type: "group",
        children: (p.colors[index] ?? []).map((color, track) => ({
          type: "rect",
          shape: row ? {
            x: rect.x - 4 - (track + 1) * TRACK_STEP,
            y: center[1] - h / 2,
            width: TRACK_SIZE,
            height: h
          } : {
            x: center[0] - w / 2,
            y: p.top ? rect.y - 4 - (track + 1) * TRACK_STEP : rect.y + rect.height + 4 + track * TRACK_STEP,
            width: w,
            height: TRACK_SIZE
          },
          style: { fill: color }
        }))
      };
    }
  };

  // src/charts/heatmap/config.ts
  var HEATMAP_CHART_CONFIG_MEMBERS = /* @__PURE__ */ membersOf(HEATMAP_DEFAULTS);
  function axisOrder(n, tree, axis) {
    const order2 = Array.from({ length: n }, (_, i) => i);
    if (!tree) return { order: order2, tree: null, positions: [] };
    const leaves = tree.leaves ?? Array.from({ length: n }, (_, i) => i);
    const m = tree.order.length;
    if (tree.merge.length !== m - 1 || tree.height.length !== m - 1 || leaves.length !== m) {
      throw new Error(
        `The ${axis} tree needs one merge and height per joined pair, and one leaf per ${axis}.`
      );
    }
    const positions = [...leaves].sort((a, b) => a - b);
    tree.order.forEach((leaf, k) => {
      order2[positions[k]] = leaves[leaf - 1];
    });
    return { order: order2, tree, positions };
  }
  function dendrogramData(a, uniform) {
    const tree = a.tree;
    const n = tree.order.length;
    const leafPos = new Array(n).fill(0);
    tree.order.forEach((leaf, p) => {
      leafPos[leaf - 1] = a.positions[p];
    });
    const heights = uniform ? tree.merge.map((_, k) => k + 1) : [...tree.height];
    const nodePos = [];
    const pos = (j) => j < 0 ? leafPos[-j - 1] : nodePos[j - 1];
    const hgt = (j) => j < 0 ? 0 : heights[j - 1];
    const data = tree.merge.map(([l, r], k) => {
      nodePos[k] = (pos(l) + pos(r)) / 2;
      return [pos(l), pos(r), hgt(l), hgt(r), heights[k]];
    });
    return {
      data,
      min: Math.min(...heights),
      max: Math.max(...heights, Number.EPSILON)
    };
  }
  function dendroAxisMin(min, max, stub = 0.1) {
    return min >= max ? min * (1 - stub) : (min - stub * max) / (1 - stub);
  }
  function branchColors(tree, k, color) {
    if (k === null || k === void 0) return null;
    const n = tree.order.length;
    if (!Number.isInteger(k) || k < 1 || k > n) {
      throw new Error(`A tree cut needs a whole number of clusters between 1 and ${n}; it is ${k}.`);
    }
    const cluster = Array.from({ length: n }, (_, i) => i);
    const find = (i) => {
      if (cluster[i] === i) return i;
      const root = find(cluster[i]);
      cluster[i] = root;
      return root;
    };
    const rep = [];
    tree.merge.forEach(([l, r], step) => {
      const a = l < 0 ? -l - 1 : rep[l - 1];
      const b = r < 0 ? -r - 1 : rep[r - 1];
      rep[step] = a;
      if (step < n - k) cluster[find(b)] = find(a);
    });
    const label = /* @__PURE__ */ new Map();
    for (const leaf of tree.order) {
      const root = find(leaf - 1);
      if (!label.has(root)) label.set(root, label.size + 1);
    }
    const palette = dark3(k);
    const group = [];
    return tree.merge.map(([l, r], step) => {
      const g = (j) => j < 0 ? label.get(find(-j - 1)) : group[j - 1];
      const [gl, gr] = [g(l), g(r)];
      group[step] = gl !== 0 && gl === gr ? gl : 0;
      return group[step] ? palette[group[step] - 1] : color;
    });
  }
  var MISSING_CELLS_NAME = "rtemis-missing-cells";
  function missingColor(background, neutral) {
    return colorRamp([background, neutral], 6)[3];
  }
  var BRANCH_GRAY = "#99999988";
  var NAME_ROOM = 24;
  var RIGHT_MARGIN = 20;
  var SCALE_ROOM = 70;
  function hasVerticalScale(config) {
    const position = config.legend_position ?? HEATMAP_DEFAULTS.legend_position;
    return legendOrientation(position, config.legend_orientation) === "vertical";
  }
  function layout(data, config) {
    const values = data.values;
    const nRows = values.length;
    const nCols = values[0]?.length ?? 0;
    if (nRows === 0 || nCols === 0)
      throw new Error("A heatmap needs at least one row and one column.");
    for (const row of values) {
      if (row.length !== nCols) throw new Error("Every heatmap row needs one value per column.");
    }
    const labels = (given, member, n, axis) => {
      const names = given ?? (asArray(member).length > 0 ? asArray(member) : Array.from({ length: n }, (_, i) => String(i + 1)));
      if (names.length !== n) {
        throw new Error(
          `Supply one ${axis} label per matrix ${axis}; there are ${n}, and ${names.length} labels.`
        );
      }
      return [...names];
    };
    const rowNames = labels(data.row_names, config.row_names, nRows, "row");
    const colNames = labels(data.col_names, config.col_names, nCols, "column");
    const longest = (names) => Math.max(0, ...names.map((s) => s.length));
    const angle = config.category_label_angle ?? HEATMAP_DEFAULTS.category_label_angle;
    const rotate = longest(colNames) > 4 ? angle : 0;
    const vertical = hasVerticalScale(config);
    const showBar = config.show_colorbar ?? HEATMAP_DEFAULTS.show_colorbar;
    const set = (side, auto) => {
      const v = config[`margin_${side}`];
      return typeof v === "number" ? v : auto;
    };
    const rowTracks = data.row_colors?.[0]?.length ?? 0;
    const colTracks = data.col_colors?.[0]?.length ?? 0;
    const rowTrackPx = rowTracks > 0 ? TRACK_STEP * rowTracks + 4 : 0;
    const colTrackPx = colTracks > 0 ? TRACK_STEP * colTracks + 4 : 0;
    const labelPx = {
      left: Math.min(20 + longest(rowNames) * 8, 200),
      bottom: rotate > 0 ? Math.min(20 + longest(colNames) * (rotate === 90 ? 7 : 5), 140) : 36
    };
    const left = set("left", labelPx.left + (config.ylab ? NAME_ROOM : 0)) + rowTrackPx;
    const right = set("right", RIGHT_MARGIN + (showBar && vertical ? SCALE_ROOM : 0));
    const top = set("top", config.title ? 40 : 10);
    const bottom = set("bottom", labelPx.bottom + (config.xlab ? NAME_ROOM : 0)) + colTrackPx;
    const rows = axisOrder(nRows, data.row_tree, "row");
    const cols = axisOrder(nCols, data.col_tree, "column");
    const rowDendro = rows.tree !== null && (config.show_row_dendro ?? HEATMAP_DEFAULTS.show_row_dendro);
    const colDendro = cols.tree !== null && (config.show_col_dendro ?? HEATMAP_DEFAULTS.show_col_dendro);
    const rowSide = config.dendro_row_side ?? HEATMAP_DEFAULTS.dendro_row_side;
    const colSide = config.dendro_col_side ?? HEATMAP_DEFAULTS.dendro_col_side;
    const rowWidth = config.dendro_row_width ?? HEATMAP_DEFAULTS.dendro_row_width;
    const colHeight = config.dendro_col_height ?? HEATMAP_DEFAULTS.dendro_col_height;
    const labelsTop = colDendro && colSide === "bottom";
    const hm = {
      left: left + (rowDendro && rowSide === "left" ? rowWidth : 0),
      right: right + (rowDendro && rowSide === "right" ? rowWidth : 0),
      top: top + (colDendro && colSide === "top" ? colHeight : 0) + (labelsTop ? bottom : 0),
      bottom: labelsTop ? colHeight : bottom + (colDendro && colSide === "bottom" ? colHeight : 0)
    };
    return {
      nRows,
      nCols,
      rowNames,
      colNames,
      rotate,
      margins: { left, right, top, bottom },
      labelPx,
      rowTrackPx,
      colTrackPx,
      rows,
      cols,
      rowDendro,
      colDendro,
      rowSide,
      colSide,
      rowWidth,
      colHeight,
      labelsTop,
      hm,
      square: config.square_cells ?? nRows === nCols
    };
  }
  function heatmapHints(data, config) {
    const l = layout(data, config);
    const vertical = hasVerticalScale(config);
    return {
      legendReserveRight: (config.show_colorbar ?? HEATMAP_DEFAULTS.show_colorbar) && vertical && typeof config.margin_right !== "number" ? SCALE_ROOM : 0,
      squareCells: l.square,
      nRows: l.nRows,
      nCols: l.nCols,
      leftPx: l.hm.left,
      rightPx: l.hm.right,
      topPx: l.hm.top,
      botPx: l.hm.bottom,
      labelPx: {
        left: typeof config.margin_left === "number" ? null : l.labelPx.left,
        bottom: typeof config.margin_bottom === "number" ? null : l.labelPx.bottom
      }
    };
  }
  function heatmapMargins(data, config) {
    const l = layout(data, config);
    return {
      left: l.margins.left - l.rowTrackPx,
      right: l.margins.right,
      top: l.margins.top,
      bottom: l.margins.bottom - l.colTrackPx
    };
  }
  function fitHeatmap(chart, option, hints) {
    if (!hints.squareCells) return;
    const { nRows, nCols, leftPx, rightPx, topPx, botPx } = hints;
    const width = chart.getWidth() - leftPx - rightPx;
    const height = chart.getHeight() - topPx - botPx;
    const cell = Math.min(width / nCols, height / nRows);
    if (!(cell > 0)) return;
    const dx = (width - nCols * cell) / 2;
    const dy = (height - nRows * cell) / 2;
    const list5 = (v) => [v ?? []].flat();
    const update = {
      grid: list5(option.grid).map((grid) => {
        const fitted = {
          ...grid,
          containLabel: false,
          outerBoundsMode: "none"
        };
        for (const side of ["left", "right", "top", "bottom"]) {
          const v = grid[side];
          if (typeof v === "number")
            fitted[side] = v + (side === "left" || side === "right" ? dx : dy);
        }
        return fitted;
      })
    };
    const maps = list5(option.visualMap);
    if (maps.length > 0) {
      update.visualMap = maps.map((map) => {
        const side = map.orient === "horizontal" ? "bottom" : "right";
        const anchor = map[side] === side ? 0 : map[side];
        return typeof anchor === "number" ? { [side]: anchor + (side === "right" ? dx : dy) } : {};
      });
    }
    chart.setOption(update);
  }
  function buildHeatmapOption(data, config, appearance = {}) {
    const l = layout(data, config);
    const showValues = config.show_values ?? HEATMAP_DEFAULTS.show_values;
    const showNotes = config.show_notes ?? HEATMAP_DEFAULTS.show_notes;
    const notes = data.cell_notes ?? null;
    if (showNotes && (!notes || showValues)) {
      throw new Error(
        "`show_notes` writes the cell notes the data supplies, in place of the values: supply cell notes, and unset `show_values`."
      );
    }
    const rowOrder = l.rows.order;
    const colOrder = l.cols.order;
    const cell = (i, j) => data.values[rowOrder[i]]?.[colOrder[j]] ?? null;
    let lo = Number.POSITIVE_INFINITY;
    let hi = Number.NEGATIVE_INFINITY;
    let whole = true;
    for (let i = 0; i < l.nRows; i++) {
      for (let j = 0; j < l.nCols; j++) {
        const v = cell(i, j);
        if (typeof v === "number" && Number.isFinite(v)) {
          if (v < lo) lo = v;
          if (v > hi) hi = v;
          whole && (whole = Number.isInteger(v));
        }
      }
    }
    if (lo > hi) throw new Error("A heatmap needs at least one finite value.");
    const limits = memberLimits(config.value_limits, "value_limits") ?? [lo, hi];
    const digits = config.value_digits ?? (whole && limits.every(Number.isInteger) ? 0 : 2);
    const memberColors = colormapColors(config.colormap);
    const isReversed = config.reverse_colormap ?? HEATMAP_DEFAULTS.reverse_colormap;
    const bg = appearance.background ?? (appearance.dark ? darkThemeTokens() : lightThemeTokens()).bg_color;
    let colormap;
    if (memberColors) {
      colormap = isReversed ? [...memberColors].reverse() : [...memberColors];
    } else {
      const sign = appearance.signColors ?? SIGN_COLORS;
      const [negative, positive] = isReversed ? [sign.positive, sign.negative] : [sign.negative, sign.positive];
      colormap = limits[0] < 0 && limits[1] > 0 ? divergingRamp(negative, bg, positive, limits) : limits[0] === 0 && limits[1] === 0 ? [bg, bg] : limits[1] <= 0 ? colorRamp([negative, bg], 101) : colorRamp([bg, positive], 101);
    }
    const labelled = showValues || notes !== null;
    const cells = [];
    const missing = [];
    const { row_positions: rowAt, col_positions: colAt } = data;
    const isHidden = (i, j) => {
      if (!config.triangle) return false;
      if (!rowAt || !colAt) return true;
      const above = colAt[colOrder[j]] - rowAt[rowOrder[i]];
      return config.triangle === "upper" ? above <= 0 : above >= 0;
    };
    for (let i = 0; i < l.nRows; i++) {
      for (let j = 0; j < l.nCols; j++) {
        const v = cell(i, j);
        const value = [j, i, v];
        const note = notes ? notes[rowOrder[i]]?.[colOrder[j]] ?? "" : "";
        if (v === null && !isHidden(i, j)) missing.push({ value: [j, i, 0], note });
        if (!labelled) {
          cells.push(value);
          continue;
        }
        cells.push({
          value,
          name: note,
          note,
          label: { formatter: showNotes ? "{b}" : v === null ? "" : ddSci(v, digits) }
        });
      }
    }
    const branch = config.dendro_color ?? BRANCH_GRAY;
    const colAxis = {
      type: "category",
      data: colOrder.map((j) => l.colNames[j]),
      splitArea: { show: false },
      axisLine: { show: false },
      axisLabel: { rotate: l.rotate, margin: 8 + l.colTrackPx },
      ...categoryLabels(config),
      ...config.xlab ? { name: config.xlab } : {},
      boundaryGap: true,
      ...l.labelsTop ? { position: "top" } : {}
    };
    const rowAxis = {
      type: "category",
      data: rowOrder.map((i) => l.rowNames[i]),
      inverse: true,
      splitArea: { show: false },
      axisLine: { show: false },
      axisLabel: { margin: 8 + l.rowTrackPx },
      ...config.ylab ? { name: config.ylab } : {},
      boundaryGap: true
    };
    const grids = [];
    const xAxes = [];
    const yAxes = [];
    const series = [];
    const m = l.margins;
    if (l.rowDendro) {
      const d = dendrogramData(l.rows, config.dendro_uniform ?? HEATMAP_DEFAULTS.dendro_uniform);
      const index = grids.length;
      grids.push(
        l.rowSide === "right" ? { right: m.right, width: l.rowWidth, top: l.hm.top, bottom: l.hm.bottom } : { left: 0, width: l.rowWidth, top: l.hm.top, bottom: l.hm.bottom }
      );
      xAxes.push({
        type: "value",
        inverse: l.rowSide === "left",
        show: false,
        min: dendroAxisMin(d.min, d.max),
        max: d.max,
        gridIndex: index
      });
      yAxes.push({
        type: "value",
        min: -0.5,
        max: l.nRows - 0.5,
        inverse: true,
        show: false,
        gridIndex: index
      });
      const colors = branchColors(l.rows.tree, config.row_cut, branch);
      series.push(dendrogramSeries(index, d.data, "row", branch, colors));
    } else if (config.row_cut !== null && config.row_cut !== void 0) {
      throw new Error(
        "`row_cut` colors the branches of the row tree: cluster the rows, or supply a row tree."
      );
    }
    if (l.colDendro) {
      const d = dendrogramData(l.cols, config.dendro_uniform ?? HEATMAP_DEFAULTS.dendro_uniform);
      const index = grids.length;
      grids.push(
        l.colSide === "top" ? { left: l.hm.left, right: l.hm.right, top: m.top, height: l.colHeight } : { left: l.hm.left, right: l.hm.right, bottom: 0, height: l.colHeight }
      );
      xAxes.push({ type: "value", min: -0.5, max: l.nCols - 0.5, show: false, gridIndex: index });
      yAxes.push({
        type: "value",
        show: false,
        inverse: l.colSide === "bottom",
        min: dendroAxisMin(d.min, d.max),
        max: d.max,
        gridIndex: index
      });
      const colors = branchColors(l.cols.tree, config.col_cut, branch);
      series.push(dendrogramSeries(index, d.data, "column", branch, colors));
    } else if (config.col_cut !== null && config.col_cut !== void 0) {
      throw new Error(
        "`col_cut` colors the branches of the column tree: cluster the columns, or supply a column tree."
      );
    }
    const hmIndex = grids.length;
    const dendro = l.rowDendro || l.colDendro;
    grids.push(
      dendro ? {
        left: l.hm.left,
        right: l.hm.right,
        top: l.hm.top,
        bottom: l.hm.bottom,
        containLabel: false
      } : { left: m.left, right: m.right, top: m.top, bottom: m.bottom, containLabel: false }
    );
    withAutoTop(grids[0], typeof config.margin_top !== "number");
    xAxes.push(dendro ? { ...colAxis, gridIndex: hmIndex } : colAxis);
    yAxes.push(dendro ? { ...rowAxis, gridIndex: hmIndex } : rowAxis);
    const heatmapIndex = series.length;
    series.push({
      type: "heatmap",
      // Without animation and hover emphasis, a large matrix neither tweens
      // every cell on redraw nor recomputes a highlight on each pointer move.
      animation: false,
      emphasis: { disabled: true },
      data: cells,
      ...showValues || showNotes ? { label: { show: true } } : {},
      ...dendro ? { xAxisIndex: hmIndex, yAxisIndex: hmIndex } : {},
      ...showNotes ? { rtemisCellNotes: true } : {}
    });
    const missingIndex = series.length;
    if (missing.length > 0) {
      series.push({
        name: MISSING_CELLS_NAME,
        type: "heatmap",
        animation: false,
        emphasis: { disabled: true },
        data: missing,
        ...dendro ? { xAxisIndex: hmIndex, yAxisIndex: hmIndex } : {}
      });
    }
    for (const [orientation, tracks, order2] of [
      ["row", data.row_colors, rowOrder],
      ["column", data.col_colors, colOrder]
    ]) {
      if (!tracks) continue;
      series.push({
        type: "custom",
        renderItem: HEATMAP_TRACKS,
        ...dendro ? { xAxisIndex: hmIndex, yAxisIndex: hmIndex } : {},
        data: order2.map((_, k) => [k]),
        silent: true,
        clip: false,
        animation: false,
        itemPayload: {
          orientation,
          top: l.labelsTop,
          colors: order2.map((index) => [...tracks[index] ?? []])
        }
      });
    }
    const rowLabels = rowAxis.data;
    const colLabels = colAxis.data;
    const vertical = hasVerticalScale(config);
    const single = grids.length === 1;
    const scale = {
      type: "continuous",
      min: limits[0],
      max: limits[1],
      precision: digits,
      calculable: true,
      show: config.show_colorbar ?? HEATMAP_DEFAULTS.show_colorbar,
      orient: vertical ? "vertical" : "horizontal",
      inRange: { color: colormap },
      // A vertical scale's labels sit right of its bar (`align` names the bar's
      // side), away from the cells.
      ...vertical ? { right: "right", top: "middle", align: "left" } : { left: "center", bottom: "bottom" },
      seriesIndex: heatmapIndex
    };
    const gray = missingColor(bg, appearance.neutral ?? SIGN_COLORS.neutral);
    return {
      ...titleAndCaption(config.title ? { text: config.title } : null, config),
      tooltip: {
        trigger: "item",
        formatter: (p) => {
          if (!Array.isArray(p.value)) return "";
          const v = p.value[2];
          const isMissing4 = typeof v !== "number" || p.seriesName === MISSING_CELLS_NAME;
          let text = isMissing4 ? "NA" : ddSci(v, digits);
          if (showValues && p.data?.label?.formatter) text = p.data.label.formatter;
          const note = p.data?.note ? `<br>${escapeHtml(p.data.note)}` : "";
          return `${escapeHtml(rowLabels[p.value[1]])} \xD7 ${escapeHtml(colLabels[p.value[0]])}: ${escapeHtml(text)}${note}`;
        }
      },
      grid: single ? grids[0] : grids,
      xAxis: single ? xAxes[0] : xAxes,
      yAxis: single ? yAxes[0] : yAxes,
      // Every heatmap series takes its color from a `visualMap`: a development
      // build of ECharts refuses one without it. The missing cells have a hidden
      // scale of one color, after the scale of the values.
      visualMap: missing.length > 0 ? [
        scale,
        {
          type: "continuous",
          min: 0,
          max: 1,
          show: false,
          inRange: { color: [gray, gray] },
          seriesIndex: missingIndex
        }
      ] : scale,
      series,
      ...progressive(series)
    };
  }
  function dendrogramSeries(index, data, orientation, color, colors) {
    return {
      type: "custom",
      xAxisIndex: index,
      yAxisIndex: index,
      data,
      silent: true,
      clip: true,
      animation: false,
      renderItem: DENDROGRAM,
      itemPayload: { orientation, color, ...colors ? { colors } : {} }
    };
  }

  // src/charts/histogram/renderers.ts
  var HISTOGRAM = "rtemis.histogram.v1";
  var histogramRenderers = {
    // Data: [lower edge, upper edge, height, count]. A bar spans its edges on
    // a numeric x axis, so unequal widths draw true and a density curve
    // aligns. Dodging and stacking follow the series the legend shows, so a
    // hidden group's bars give their room and their stack height back.
    [HISTOGRAM]: (params, api) => {
      const settings = params.itemPayload;
      const height = api.value(2);
      if (height === 0) return void 0;
      let lo = api.value(0);
      let hi = api.value(1);
      let base = 0;
      if (settings.mode !== "overlay") {
        const active = api.currentSeriesIndices();
        const shown = settings.seriesIndices.filter((i) => active.includes(i));
        const position = shown.indexOf(params.seriesIndex);
        if (position < 0) return void 0;
        if (settings.mode === "group") {
          const span = (hi - lo) / shown.length;
          lo += position * span;
          hi = lo + span;
        } else {
          for (const index of shown.slice(0, position)) {
            const row = settings.heights[settings.seriesIndices.indexOf(index)];
            const value = row?.[params.dataIndex] ?? 0;
            if (height >= 0 && value >= 0 || height < 0 && value < 0) base += value;
          }
        }
      }
      const left = api.coord([lo, base + height]);
      const right = api.coord([hi, base]);
      const [x1, y1] = left;
      const [x2, y2] = right;
      const color = api.visual("color");
      return {
        type: "rect",
        shape: {
          x: Math.min(x1, x2),
          y: Math.min(y1, y2),
          width: Math.abs(x2 - x1),
          height: Math.abs(y2 - y1)
        },
        style: {
          fill: color,
          fillOpacity: settings.fillAlpha,
          stroke: color,
          strokeOpacity: settings.borderAlpha,
          lineWidth: settings.borderAlpha > 0 ? 1 : 0
        }
      };
    }
  };

  // src/charts/histogram/config.ts
  var HISTOGRAM_CHART_CONFIG_MEMBERS = /* @__PURE__ */ membersOf(HISTOGRAM_DEFAULTS);
  function heightName(config) {
    const stat = config.bin_stat ?? HISTOGRAM_DEFAULTS.bin_stat;
    if (stat !== "count") return stat;
    switch (config.normalization ?? HISTOGRAM_DEFAULTS.normalization) {
      case "count":
        return "Height";
      case "probability":
        return "Probability";
      case "percent":
        return "Percent";
      case "density":
        return "Density";
      case "count_density":
        return "Count density";
    }
  }
  function histogramValueLabel(config) {
    const only = onlyColumn(config.x);
    switch (config.bin_stat ?? HISTOGRAM_DEFAULTS.bin_stat) {
      case "sum":
        return only === null ? "Sum" : `Sum of ${only}`;
      case "mean":
        return only === null ? "Mean" : `Mean ${only}`;
      case "min":
        return only === null ? "Minimum" : `Minimum ${only}`;
      case "max":
        return only === null ? "Maximum" : `Maximum ${only}`;
      default: {
        const height = heightName(config);
        return height === "Height" ? "Count" : height;
      }
    }
  }
  function histogramAxisNames(config) {
    return {
      x: axisName(config.xlab, onlyColumn(config.x)),
      y: axisName(config.ylab, histogramValueLabel(config))
    };
  }
  function isTimeColumn(data, config) {
    const xs = asArray(config.x);
    const times = xs.filter((name) => isTime(data, name));
    if (times.length === 0) return false;
    if (times.length < xs.length) {
      throw new Error(
        "The columns of `x` must all be times or all be numbers, not both. Draw them in two charts."
      );
    }
    if (config.density ?? HISTOGRAM_DEFAULTS.density) {
      throw new Error("`density` must be false for a time column, not true. Leave it out.");
    }
    const { normalization = "count", bin_stat: stat = "count" } = config;
    if (normalization === "density" || normalization === "count_density") {
      throw new Error(
        `\`normalization\` must be "count", "probability", or "percent" for a time column, not "${normalization}".`
      );
    }
    if (stat !== "count") {
      throw new Error(`\`bin_stat\` must be "count" for a time column, not "${stat}".`);
    }
    return true;
  }
  function timeTooltip(names, shown) {
    return (params) => {
      const p = params;
      const lines = shown.map((d) => {
        const value = p.value[d];
        return `${names[d]}: ${escapeHtml(d < 2 ? timeLabel(value) : formatNumber(value))}`;
      });
      return [`${p.marker ?? ""}${escapeHtml(p.seriesName ?? "")}`, ...lines].join("<br/>");
    };
  }
  function normalize(counts, widths, n, normalization) {
    if (n === 0) return counts.map(() => 0);
    const scale = {
      count: (c) => c,
      probability: (c) => c / n,
      percent: (c) => 100 * c / n,
      density: (c, w) => c / (n * w),
      count_density: (c, w) => c / w
    };
    return counts.map((c, i) => scale[normalization](c, widths[i]));
  }
  function buildHistogramOption(data, config, appearance = {}) {
    const edges = data.edges;
    if (edges.length < 2 || edges.some((e, i) => i > 0 && !(e > edges[i - 1]))) {
      throw new Error("Histogram `edges` must be at least two strictly increasing values.");
    }
    const samples2 = data.samples;
    if (samples2.length === 0) {
      throw new Error("A histogram needs `x` set to one or more columns to draw.");
    }
    const nBins = edges.length - 1;
    for (const s of samples2) {
      if (s.counts.length !== nBins || s.values && s.values.length !== nBins) {
        throw new Error(
          `Each sample needs one count per bin (${nBins}); '${s.name ?? "x"}' has ${s.counts.length}.`
        );
      }
    }
    const time = isTimeColumn(data, config);
    const normalization = config.normalization ?? HISTOGRAM_DEFAULTS.normalization;
    const binStat = config.bin_stat ?? HISTOGRAM_DEFAULTS.bin_stat;
    const barMode = config.bar_mode ?? HISTOGRAM_DEFAULTS.bar_mode;
    const ridge = (config.mode ?? HISTOGRAM_DEFAULTS.mode) === "ridge";
    const density = config.density ?? HISTOGRAM_DEFAULTS.density;
    if (binStat !== "count" && (normalization !== "count" || density)) {
      throw new Error(
        'A `bin_stat` other than count takes `normalization = "count"` and no `density`.'
      );
    }
    if (barMode !== "overlay" && (ridge || density)) {
      throw new Error('A `bar_mode` other than overlay takes `mode = "overlap"` and no `density`.');
    }
    const widths = edges.slice(1).map((e, i) => e - edges[i]);
    const first = widths[0];
    const equalWidth = widths.every((w) => Math.abs(w / first - 1) < 1e-7);
    if (binStat === "count" && !time && !equalWidth && normalization !== "density" && normalization !== "count_density") {
      throw new Error('Use `normalization = "density"` or `"count_density"` for unequal-width bins.');
    }
    const names = samples2.map((s, i) => s.name ?? `Series ${i + 1}`);
    const nonempty = samples2.filter((s) => s.n > 0).length;
    const fillAlpha = config.fill_alpha ?? (barMode === "overlay" && !ridge && nonempty > 1 ? 0.5 : 0.75);
    const borderAlpha = config.border_alpha ?? HISTOGRAM_DEFAULTS.border_alpha;
    const height = heightName(config);
    const dimensions2 = ["Lower", "Upper", height, "Count"];
    const shown = normalization === "count" && binStat === "count" ? [0, 1, 3] : [0, 1, 2, 3];
    const heights = samples2.map(
      (s) => binStat === "count" ? normalize(s.counts, widths, s.n, normalization) : [...s.values ?? []]
    );
    const series = [];
    const barIndices = [];
    samples2.forEach((s, i) => {
      const name = names[i];
      barIndices.push(series.length);
      series.push({
        type: "custom",
        name,
        renderItem: HISTOGRAM,
        clip: true,
        z: 2,
        dimensions: dimensions2,
        encode: {
          x: [0, 1],
          y: 2,
          tooltip: shown
        },
        data: s.counts.map((c, b) => [edges[b], edges[b + 1], heights[i]?.[b] ?? 0, c])
      });
      if (density) {
        const multiplier = normalization === "count" ? s.n * first : normalization === "probability" ? first : normalization === "percent" ? 100 * first : normalization === "density" ? 1 : s.n;
        const curve = s.density ?? { x: [], y: [] };
        series.push({
          type: "line",
          name,
          // Transparent point targets give the curve an item tooltip, which an
          // unmarked line does not; the SVG export draws them invisibly.
          showSymbol: true,
          symbol: "circle",
          symbolSize: 8,
          itemStyle: { opacity: 0 },
          lineStyle: { opacity: 1 },
          emphasis: { itemStyle: { opacity: 1 } },
          z: 3,
          data: curve.x.map((x, j) => [x, curve.y[j] * multiplier])
        });
      }
    });
    const payload = {
      fillAlpha,
      borderAlpha,
      mode: barMode,
      seriesIndices: barIndices,
      heights
    };
    for (const i of barIndices) series[i].itemPayload = payload;
    const curveHeights = series.filter((s) => s.type === "line").flatMap((s) => s.data.map((d) => d[1]));
    const totals = barMode === "stack" ? edges.slice(1).flatMap((_, b) => [
      heights.reduce((sum, h) => sum + Math.max(h[b] ?? 0, 0), 0),
      heights.reduce((sum, h) => sum + Math.min(h[b] ?? 0, 0), 0)
    ]) : heights.flat();
    const [low, high] = extent([...totals, ...curveHeights], 0, 0);
    const palette = asArray(config.palette);
    const colors = palette.length > 0 ? palette : appearance.palette;
    const { x: xlab, y: ylab } = histogramAxisNames(config);
    const common = {
      ...titleAndCaption(config.title ? { text: config.title } : null, config),
      tooltip: {
        trigger: "item",
        ...time ? { formatter: timeTooltip(dimensions2, shown) } : { valueFormatter: tooltipValue }
      },
      ...time ? { useUTC: true } : {},
      // A custom bar hovered during an update transition leaves the y axis at
      // an intermediate scale (ECharts 6.1.0), so updates apply at once.
      animationDurationUpdate: 0,
      ...colors && colors.length > 0 ? { color: [...colors] } : {},
      ...appearance.animation === void 0 ? {} : { animation: appearance.animation }
    };
    const timeAxis = {
      type: "time",
      axisTick: { customValues: [...edges] },
      axisLabel: {
        customValues: [...edges],
        showMinLabel: true,
        hideOverlap: true,
        formatter: { day: "{MMM} {d}" }
      }
    };
    if (ridge && samples2.length > 1) {
      const curveX = series.filter((s) => s.type === "line").flatMap((s) => s.data.map((d) => d[0]));
      const xRange = extent(curveX, edges[0], edges[edges.length - 1]);
      return ridgeOption({
        common,
        series,
        names,
        x: fillLimits(statedLimits(config.xlim, "xlim"), () => xRange, "xlim") ?? xRange,
        y: [low, high],
        ylim: statedLimits(config.ylim, "ylim"),
        xlab,
        ...time ? { xAxis: timeAxis } : {},
        zoom: config.zoom ?? HISTOGRAM_DEFAULTS.zoom,
        gridlines: config
      });
    }
    const xAxis = {
      ...time ? timeAxis : { type: "value", scale: true },
      ...xlab ? { name: xlab } : {},
      ...limitRange(config.xlim, "xlim", () => extent(edges))
    };
    const yAxis = {
      type: "value",
      min: low < 0 ? low * 1.05 : 0,
      ...barMode === "stack" && high > 0 ? { max: high * 1.05 } : {},
      ...ylab ? { name: ylab } : {},
      ...limitRange(config.ylim, "ylim", () => calcLimitsFromZero([low, high], 0))
    };
    const grid = cartesianGrid(config, Boolean(xlab || ylab));
    const dataZoom = config.zoom ?? HISTOGRAM_DEFAULTS.zoom ? axisZoom("x", grid, { filterMode: "none" }) : void 0;
    return {
      ...common,
      ...samples2.length > 1 ? { legend: { data: names, itemStyle: { opacity: 1 } } } : {},
      xAxis: withGridlines(xAxis, config.show_x_grid),
      yAxis: withGridlines(yAxis, config.show_y_grid),
      grid,
      ...dataZoom ? { dataZoom } : {},
      series
    };
  }

  // src/charts/histogram/edges.ts
  var MAX_CLASSES = 1e6;
  function classCount(summary2, breaks) {
    const { n } = summary2;
    const range2 = summary2.max - summary2.min;
    switch (breaks) {
      case "Sturges":
        return Math.ceil(Math.log2(n) + 1);
      case "Scott": {
        const h = 3.5 * (summary2.sd ?? 0) * n ** (-1 / 3);
        return h > 0 ? Math.max(1, Math.ceil(range2 / h)) : 1;
      }
      case "FD":
      case "Freedman-Diaconis": {
        const iqr = (summary2.q3 ?? 0) - (summary2.q1 ?? 0);
        const h = 2 * iqr * n ** (-1 / 3);
        return h > 0 ? Math.max(1, Math.ceil(range2 / h)) : 1;
      }
    }
  }
  function pretty(lo, hi, n = 5, minN = Math.floor(n / 3)) {
    const { first, last, at } = prettySteps(lo, hi, n, minN);
    const values = Array.from({ length: last - first + 1 }, (_, i) => at(first + i));
    values[0] = Math.min(lo, values[0]);
    values[last - first] = Math.max(hi, values[last - first]);
    return values;
  }
  function prettySteps(lo, hi, n, minN) {
    const h = 1.5;
    const h5 = 0.5 + 1.5 * h;
    const shrink = 0.75;
    const roundingEps = 1e-10;
    const dx = hi - lo;
    let cell;
    let small;
    if (dx === 0 && hi === 0) {
      cell = 1;
      small = true;
    } else {
      cell = Math.max(Math.abs(lo), Math.abs(hi));
      const u = (1 + (h5 >= 1.5 * h + 0.5 ? 1 / (1 + h) : 1.5 / (1 + h5))) * Math.max(1, n);
      small = dx < cell * u * Number.EPSILON * 3;
    }
    if (small) {
      if (cell > 10) cell = 9 + cell / 10;
      cell *= shrink;
      if (minN > 1) cell /= minN;
    } else {
      cell = dx;
      if (n > 1) cell /= n;
    }
    const tiny = 2 ** -20 * Number.MIN_VALUE;
    if (cell < (tiny === 0 ? Number.MIN_VALUE : tiny)) cell = Number.MIN_VALUE;
    else if (cell > Number.MAX_VALUE / 1.25) cell = 0.1 * Number.MAX_VALUE;
    const exponent = Math.floor(Math.log10(cell));
    const base = 10 ** exponent;
    let digit = 1;
    let unit = base;
    if (2 * base - cell < h * (cell - unit)) {
      digit = 2;
      unit = 2 * base;
      if (5 * base - cell < h5 * (cell - unit)) {
        digit = 5;
        unit = 5 * base;
        if (10 * base - cell < h * (cell - unit)) {
          digit = 10;
          unit = 10 * base;
        }
      }
    }
    let ns = Math.floor(lo / unit + roundingEps);
    let nu = Math.ceil(hi / unit - roundingEps);
    while (ns * unit > lo + roundingEps * unit) ns--;
    while (nu * unit < hi - roundingEps * unit) nu++;
    const k = Math.trunc(0.5 + nu - ns);
    if (k < minN) {
      const d = minN - k;
      if (ns >= 0) {
        nu += Math.trunc(d / 2);
        ns -= Math.trunc(d / 2) + d % 2;
      } else {
        ns -= Math.trunc(d / 2);
        nu += Math.trunc(d / 2) + d % 2;
      }
    }
    return { first: ns, last: nu, at: (at) => decimalEdge(BigInt(at), digit, exponent) };
  }
  var FEWEST_BINS = 5;
  var MOST_BINS = 20;
  var LEAST_EXPONENT = -324;
  function decimalEdge(k, digit, exponent) {
    return Number(`${k * BigInt(digit)}e${exponent}`);
  }
  function edgesOfWidth(lo, hi, most, digit, exponent) {
    const width = decimalEdge(1n, digit, exponent);
    if (width === 0 || (hi / 2 - lo / 2) / width > most) return null;
    let first = BigInt(Math.floor(lo / width));
    while (decimalEdge(first, digit, exponent) > lo) first -= 1n;
    while (decimalEdge(first + 1n, digit, exponent) <= lo) first += 1n;
    const edges = [decimalEdge(first, digit, exponent)];
    for (let k = first + 1n; edges.at(-1) <= hi; k += 1n) {
      const edge = decimalEdge(k, digit, exponent);
      if (edges.length > most || edge === edges.at(-1)) return null;
      edges.push(edge);
    }
    return edges;
  }
  function decimalEdges({ n, min, max }, { bins, isWhole: isWhole2 = false } = {}) {
    const most = bins ?? Math.min(MOST_BINS, Math.max(FEWEST_BINS, Math.floor(Math.sqrt(4 * n))));
    const least = isWhole2 ? 0 : LEAST_EXPONENT;
    if (min === max && !isWhole2) {
      const exponent = Math.max(Number(min.toExponential().split("e")[1]), LEAST_EXPONENT + 1);
      const edges = edgesOfWidth(min, max, most, 1, exponent);
      if (edges) return edges;
    }
    const start = Math.floor(Math.log10(max / most - min / most)) - 1;
    for (let exponent = Math.max(start, least); ; exponent += 1) {
      for (const digit of [1, 2, 5]) {
        const edges = edgesOfWidth(min, max, most, digit, exponent);
        if (edges) return edges;
      }
    }
  }
  function histogramEdges(summary2, options = {}) {
    if (!(summary2.n > 0) || !Number.isFinite(summary2.min) || !Number.isFinite(summary2.max)) {
      throw new Error("A histogram needs at least one finite value to bin.");
    }
    const { breaks, bins } = options;
    const isGiven = bins !== null && bins !== void 0;
    if (isGiven && !(Number.isInteger(bins) && bins >= 2 && bins <= MAX_CLASSES)) {
      throw new Error(`\`bins\` must be a whole number from 2 to ${MAX_CLASSES}, not ${bins}.`);
    }
    if (isGiven || !breaks) return decimalEdges(summary2, { bins: bins ?? null });
    const count2 = Math.min(classCount(summary2, breaks), MAX_CLASSES);
    const { min, max } = summary2;
    const { first, last, at } = prettySteps(min, max, count2, 1);
    const from = at(first + 1) <= min ? first + 1 : first;
    const to = at(last) <= max ? last + 1 : last;
    const edges = Array.from({ length: to - from + 1 }, (_, i) => at(from + i));
    edges[0] = Math.min(min, edges[0]);
    return edges;
  }

  // src/shared/fit.ts
  var FIT_MEMBERS = Object.freeze([
    "fit",
    "fit_params",
    "fit_per_group",
    "se",
    "se_times",
    "rsq",
    "n_fit",
    "fit_alpha",
    "fit_name"
  ]);
  var POOLED_FIT_COLOR = "#808080";
  function fitLabel(base, config, rsq) {
    let name = base;
    if (config.fit_name) name = [base, config.fit_name].filter(Boolean).join(" - ");
    if ((config.rsq ?? SCATTER_DEFAULTS.rsq) && rsq !== void 0) {
      const value = ddSci(rsq, 3);
      name = `${name ?? "Fit"} (R\xB2 = ${value})`;
    }
    return name;
  }
  function fitRenames(config) {
    return Boolean(config.fit) && Boolean(config.fit_name || (config.rsq ?? SCATTER_DEFAULTS.rsq));
  }
  function checkCurve(curve, at) {
    const n = curve.x.length;
    const where = `fits[${at}]`;
    if (curve.fitted.length !== n) {
      throw new Error(`${where}: \`x\` and \`fitted\` must have the same length.`);
    }
    const lower = curve.lower ?? null;
    const upper = curve.upper ?? null;
    if (lower === null !== (upper === null)) {
      throw new Error(`${where}: give both interval bounds, \`lower\` and \`upper\`, or neither.`);
    }
    if (lower && upper && (lower.length !== n || upper.length !== n)) {
      throw new Error(`${where}: \`lower\` and \`upper\` must have the length of \`x\`.`);
    }
  }
  function valuesWithFits(values, curves, config) {
    const points = finiteRange(values);
    if (!config.fit || !curves?.length || !points) return values;
    const fitted = curves.flatMap((c) => finiteRange(c.fitted) ?? []);
    const bounds = config.se ?? SCATTER_DEFAULTS.se ? curves.flatMap((c) => finiteRange([...c.lower ?? [], ...c.upper ?? []]) ?? []) : [];
    const widest = 2 * (points[1] - points[0]);
    for (const added of [[...fitted, ...bounds], fitted]) {
      const range2 = finiteRange([...points, ...added]);
      if (range2 && range2[1] - range2[0] <= widest) return range2;
    }
    return points;
  }
  function bandsOf({ x, lower, upper }) {
    const bands = [[]];
    x.forEach((at, i) => {
      const row = [at, lower?.[i], upper?.[i]];
      if (row.every(Number.isFinite)) bands.at(-1)?.push(row);
      else bands.push([]);
    });
    return bands.filter((band) => band.length > 1);
  }
  function fitSeries(curves, targets, config, lineType = "solid") {
    const pooled = !(config.fit_per_group ?? SCATTER_DEFAULTS.fit_per_group);
    const names = /* @__PURE__ */ new Map();
    const series = [];
    const multiY = new Set(targets.map((t) => t.y)).size > 1;
    curves.forEach((curve, at) => {
      checkCurve(curve, at);
      if (curve.x.length === 0) return;
      const group = curve.group ?? null;
      const target = targets.find(
        (t) => (!multiY || t.y === curve.y) && (pooled || t.group === null || group !== null && categoryText(group) === t.group)
      );
      if (!target) {
        throw new Error(
          `fits[${at}] (y = ${String(curve.y ?? null)}, group = ${String(group)}) matches no series of the chart.`
        );
      }
      const owned = !pooled || targets.every((t) => t.group === null);
      const name = owned ? fitLabel(target.name, config, curve.rsq) : pooledLabel(multiY ? target.y : null, config, curve.rsq);
      if (owned && fitRenames(config)) names.set(target, name);
      const color = owned ? target.color : POOLED_FIT_COLOR;
      const named = name === null ? {} : { name };
      const bands = config.se ?? SCATTER_DEFAULTS.se ? bandsOf(curve) : [];
      for (const band of bands) {
        const upper = band.map(([x, , high]) => [x, high]);
        const lower = band.map(([x, low]) => [x, low]).reverse();
        series.push({
          type: "line",
          symbol: "circle",
          ...named,
          data: [...upper, ...lower],
          showSymbol: false,
          lineStyle: { opacity: 0 },
          areaStyle: {
            color,
            opacity: config.fit_alpha ?? SCATTER_DEFAULTS.fit_alpha,
            // ECharts closes an area along its origin, and a line that begins less
            // than a pixel from the next point leaves a streak on the way there.
            // At the lower bound where the polygon ends, that way has no length.
            origin: band[0]?.[1]
          },
          // The legend key of a series sharing the fit's name takes this color.
          itemStyle: { color },
          silent: true,
          z: 0,
          legendHoverLink: false
        });
      }
      series.push({
        type: "line",
        symbol: "circle",
        ...named,
        data: curve.x.map((x, i) => [x, curve.fitted[i] ?? null]),
        showSymbol: false,
        lineStyle: { color, ...lineType === "dashed" ? { type: "dashed" } : {} },
        itemStyle: { color },
        silent: true
      });
    });
    return { series, names };
  }
  function pooledLabel(y, config, rsq) {
    const label = fitLabel(y, config, rsq);
    if (label !== y && label !== null) return label;
    return y === null ? "Fit" : `Fit (${y})`;
  }

  // src/charts/line/config.ts
  var LINE_CHART_CONFIG_MEMBERS = /* @__PURE__ */ membersOf(LINE_DEFAULTS);
  function lineAxisNames(config) {
    return { x: axisName(config.xlab, config.x), y: axisName(config.ylab, valueLabel(config)) };
  }
  function buildLineOption(data, config, appearance = {}) {
    const yColumns = asArray(config.y);
    if (!config.x || yColumns.length === 0) {
      throw new Error("A line chart needs both `x` and `y` set to draw.");
    }
    const xType = xAxisType(data, config.x);
    const stack = config.stack ?? LINE_DEFAULTS.stack;
    const area = config.area ?? LINE_DEFAULTS.area;
    const showPoints = config.points ?? LINE_DEFAULTS.points;
    const equalAxes = config.equal_axes ?? LINE_DEFAULTS.equal_axes;
    if (config.group && config.blocks) {
      throw new Error(
        "`blocks` shades runs along `x`, and with `group` each x repeats once per group: bind one of the two."
      );
    }
    if (equalAxes && xType !== "value") {
      throw new Error(
        `\`equal_axes\` compares the two axes' scales, which needs a numeric x. This chart's x is ${xType === "time" ? "a date or time" : "categorical"}.`
      );
    }
    if (config.xlim && xType === "category") {
      throw new Error("`xlim` only applies when `x` is numeric or a date.");
    }
    if (stack && equalAxes) {
      throw new Error(
        "A stacked y axis shows sums, so `equal_axes` cannot apply: unset one of the two."
      );
    }
    if (config.fit && (config.aggregate ?? LINE_DEFAULTS.aggregate) !== "none") {
      throw new Error(
        "A fit models observations, and with `aggregate` each point is a summary of several: set `aggregate` to none, or unset `fit`."
      );
    }
    if (config.fit && xType !== "value") {
      throw new Error(
        "A fit needs a numeric x; this chart's x is " + (xType === "time" ? "a date or time." : "categorical.")
      );
    }
    if (config.fit && area) {
      throw new Error("A fit is drawn over lines, and `area` fills them: unset one of the two.");
    }
    if (stack && !area) {
      throw new Error(
        "`stack` draws each line on the sum of those below it, which only filled bands show: set `area` too."
      );
    }
    const rawX = column(data.columns, config.x, "x");
    const xNum = xType === "category" ? null : rawX.map(xType === "time" ? timeMs : numberOrNull);
    const xText = xType === "category" ? textColumn(data, config.x, "x") : null;
    const categories = xText ? distinct(xText, levelsOf(data, config.x)) : null;
    const xKey = (row) => (xNum ? xNum[row] : xText?.[row]) ?? null;
    const series = lineSeries(data, config, yColumns, xKey);
    for (const s of series) requireOneRowPerX(s, xKey, xType);
    if (stack) {
      if (xNum) alignRows(series, xNum);
      stackOnKnownSums(series, xKey);
    }
    const pad = config.pad ?? LINE_DEFAULTS.pad;
    const yValues = valuesWithFits(
      series.flatMap((s) => s.y),
      data.fits,
      config
    );
    const limits = equalAxisLimits(
      xNum,
      yValues,
      statedLimits(config.xlim, "xlim"),
      statedLimits(config.ylim, "ylim"),
      pad,
      config.square ?? LINE_DEFAULTS.square,
      equalAxes
    );
    const xLim = xNum ? fillLimits(limits.xlim, () => calcLimits(xNum, pad), "xlim") : null;
    const yDerive = area ? calcLimitsFromZero : calcLimits;
    const yLim = fillLimits(
      limits.ylim,
      () => yDerive(stack ? stackedValues(series, xKey) : yValues, pad),
      "ylim"
    );
    const memberPalette = asArray(config.palette);
    const palette = memberPalette.length > 0 || !config.fit ? memberPalette : appearance.palette ?? RTEMIS_PALETTE;
    const targets = series.map((s, i) => ({
      y: s.column,
      group: s.group,
      name: series.length === 1 ? null : s.name,
      color: palette.length > 0 ? palette[i % palette.length] : ""
    }));
    const fits = config.fit ? fitSeries(data.fits ?? [], targets, config, "dashed") : null;
    const dashes = asArray(config.line_style);
    const at = categories ? new Map(categories.map((c, i) => [c, i])) : null;
    const inOrder = xText !== null && categories !== null && !config.group && xText.length === categories.length && xText.every((x, i) => x === categories[i]);
    const builtSeries = series.map((s, i) => {
      const points = s.rows.map((row, j) => {
        const y = s.y[j] ?? null;
        if (inOrder) return y;
        if (at && xText) return [at.get(xText[row]) ?? null, y];
        return [xNum?.[row] ?? null, y];
      });
      const isolated = new Set(showPoints || s.joined ? [] : isolatedPoints(s.y));
      const marked = isolated.size > 0;
      const values = marked ? points.map((value, j) => isolated.has(j) ? value : { value, symbol: "none" }) : points;
      const color = palette.length > 0 ? palette[i % palette.length] : void 0;
      const dash = dashes.length > 0 ? dashes[i % dashes.length] : void 0;
      const name = fits?.names.get(targets[i]) ?? (series.length === 1 ? null : s.name);
      return {
        type: "line",
        symbol: "circle",
        ...name === null ? {} : { name },
        data: values,
        ...config.smooth ?? LINE_DEFAULTS.smooth ? { smooth: true } : {},
        ...showPoints || marked ? {} : { showSymbol: false },
        ...stack ? { stack: "total" } : {},
        ...s.joined ? { connectNulls: true } : {},
        ...area ? { areaStyle: {} } : {},
        ...color === void 0 ? {} : { itemStyle: { color } },
        ...dash === void 0 ? {} : { lineStyle: { type: dash } }
      };
    });
    if (config.blocks) {
      const markArea = blockMarkArea(data, config, config.blocks, xNum, xText);
      if (markArea && builtSeries[0]) builtSeries[0].markArea = markArea;
    }
    const names = lineAxisNames(config);
    const xAxis = {
      type: xType,
      ...names.x ? { name: names.x } : {},
      ...categories ? { data: categories } : {},
      ...xType === "value" ? { scale: true } : {},
      ...xLim ? { min: xLim[0], max: xLim[1] } : {},
      ...xType === "category" ? categoryLabels(config) : { splitLine: NO_CORNER_LINES },
      ...xType === "time" ? { axisLabel: { ...TIME_AXIS_LABEL } } : {},
      ...yLim ? { axisLine: zeroAxisLine(yLim) } : {}
    };
    const yAxis = {
      type: "value",
      ...names.y ? { name: names.y } : {},
      scale: true,
      ...yLim ? { min: yLim[0], max: yLim[1] } : {},
      splitLine: NO_CORNER_LINES,
      ...xLim ? { axisLine: zeroAxisLine(xLim) } : {}
    };
    const grid = cartesianGrid(config, Boolean(names.x || names.y));
    const dataZoom = config.zoom ?? LINE_DEFAULTS.zoom ? axisZoom("x", grid) : void 0;
    const legendNames = [
      ...new Set(
        [...builtSeries, ...fits?.series ?? []].map((s) => s.name).filter((n) => typeof n === "string")
      )
    ];
    return {
      ...titleAndCaption(config.title ? { text: config.title } : null, config),
      tooltip: { trigger: "axis", valueFormatter: tooltipValue },
      ...legendNames.length > 0 ? { legend: { data: legendNames } } : {},
      xAxis: withGridlines(xAxis, config.show_x_grid),
      yAxis: withGridlines(yAxis, config.show_y_grid),
      grid,
      ...dataZoom ? { dataZoom } : {},
      ...xType === "time" ? { useUTC: true } : {},
      series: [...builtSeries, ...fits?.series ?? []],
      ...appearance.animation === void 0 ? {} : { animation: appearance.animation }
    };
  }
  var NO_CORNER_LINES = Object.freeze({ showMinLine: false, showMaxLine: false });
  function zeroAxisLine(otherLimits) {
    return { show: otherLimits[0] <= 0 && otherLimits[1] >= 0, onZero: true };
  }
  function xAxisType(data, name) {
    if (isTime(data, name)) return "time";
    const values = column(data.columns, name, "x");
    if (!Array.isArray(data.columns[name])) return "value";
    const present3 = values.filter((v) => v !== null && v !== void 0);
    return present3.length > 0 && present3.every((v) => typeof v === "number") ? "value" : "category";
  }
  function lineSeries(data, config, yColumns, xKey) {
    const ys = new Map(yColumns.map((y) => [y, column(data.columns, y, "y").map(numberOrNull)]));
    const allRows = (ys.get(yColumns[0]) ?? []).map((_, i) => i).filter((row) => xKey(row) !== null);
    const select = (y, rows) => {
      const values = ys.get(y) ?? [];
      return rows.map((row) => values[row] ?? null);
    };
    if (!config.group) {
      return yColumns.map((y) => ({
        name: y,
        column: y,
        group: null,
        rows: allRows,
        y: select(y, allRows)
      }));
    }
    const labels = textColumn(data, config.group, "group");
    const groups = distinct(labels, levelsOf(data, config.group));
    const rowsOf = rowsByValue(labels, allRows);
    const multiY = yColumns.length > 1;
    return groups.flatMap((g) => {
      const rows = rowsOf.get(g) ?? [];
      return yColumns.map((y) => ({
        name: groups.length > 1 ? multiY ? `${y} / ${g}` : g : y,
        column: y,
        group: g,
        rows,
        y: select(y, rows)
      }));
    });
  }
  function requireOneRowPerX(line, xKey, type) {
    const seen = /* @__PURE__ */ new Set();
    for (const row of line.rows) {
      const key = xKey(row);
      if (seen.has(key)) {
        const shown = type === "category" ? `'${String(key)}'` : type === "time" && typeof key === "number" ? new Date(key).toISOString().slice(0, 19).replace("T", " ") : String(key);
        throw new Error(
          `Several rows hold x = ${shown} in line '${line.name}'. Combine them before building, as the \`aggregate\` member says (sum, mean, or median).`
        );
      }
      seen.add(key);
    }
  }
  function alignRows(series, x) {
    const [first] = series;
    const sameX = (s) => s.rows.length === first?.rows.length && s.rows.every((row, j) => x[row] === x[first.rows[j]]);
    if (series.every(sameX)) return;
    const rowOf = /* @__PURE__ */ new Map();
    for (const s of series) {
      for (const row of s.rows) {
        const at = x[row];
        if (!rowOf.has(at)) rowOf.set(at, row);
      }
    }
    const all = [...rowOf.keys()].sort((a, b) => a - b);
    series.forEach((s, i) => {
      const own = new Map(s.rows.map((row, j) => [x[row], { row, y: s.y[j] ?? null }]));
      series[i] = {
        ...s,
        rows: all.map((at) => own.get(at)?.row ?? rowOf.get(at)),
        y: all.map((at) => own.get(at)?.y ?? null),
        joined: own.size > 1 && own.size < all.length && s.y.every((v) => v !== null)
      };
    });
  }
  function stackOnKnownSums(series, xKey) {
    const known = [];
    series.forEach((s, i) => {
      const below = known.slice(0, i);
      const y = s.y.map(
        (value, j) => value !== null && below.every((keys) => keys.has(xKey(s.rows[j]))) ? value : null
      );
      const kept = y.every((v, j) => v !== null || s.y[j] === null);
      series[i] = { ...s, y, joined: kept && s.joined === true };
      known.push(new Set(s.rows.filter((_, j) => y[j] !== null).map((row) => xKey(row))));
    });
  }
  function stackedValues(series, xKey) {
    const tops = { positive: /* @__PURE__ */ new Map(), negative: /* @__PURE__ */ new Map() };
    const out = [];
    for (const s of series) {
      s.rows.forEach((row, j) => {
        const y = s.y[j];
        if (y === null || y === void 0) return;
        const key = xKey(row);
        const side = y >= 0 ? "positive" : "negative";
        const value = (tops[side].get(key) ?? 0) + y;
        tops[side].set(key, value);
        out.push(value);
      });
    }
    return out;
  }
  function isolatedPoints(y) {
    const present3 = (j) => y[j] !== null && y[j] !== void 0;
    return y.flatMap((_, j) => present3(j) && !present3(j - 1) && !present3(j + 1) ? [j] : []);
  }
  function blockMarkArea(data, config, blocks, xNum, xText) {
    const colors = asArray(config.block_color);
    if (colors.length === 0) {
      throw new Error("`block_color` must be set when `blocks` is.");
    }
    const raw = column(data.columns, blocks, "blocks");
    const missing = (v) => v === null || v === void 0 || Number.isNaN(v);
    const keys = raw.map((v) => missing(v) ? null : String(v));
    const present3 = new Set(keys.filter((k) => k !== null));
    const declared = levelsOf(data, blocks);
    const levels = declared ? declared.filter((level) => present3.has(level)) : sortedLevels(raw.filter((v) => !missing(v)));
    if (colors.length !== levels.length) {
      throw new Error(
        `\`block_color\` must have length ${levels.length} (one per level of \`blocks\`); it has ${colors.length}.`
      );
    }
    const colorOf = new Map(levels.map((level, i) => [level, colors[i] ?? null]));
    const drawn = (key) => {
      if (key === null) return false;
      const color = colorOf.get(key);
      return typeof color === "string" && color !== "transparent";
    };
    const position = (row) => (xNum ? xNum[row] : xText?.[row]) ?? null;
    const runs = [];
    keys.forEach((key, row) => {
      const last = runs[runs.length - 1];
      if (last && last.key === key) last.end = row;
      else runs.push({ key, start: row, end: row });
    });
    const pairs = runs.flatMap((run, i) => {
      if (!drawn(run.key)) return [];
      const next = runs[i + 1];
      const end = xNum && next && drawn(next.key) ? next.start : run.end;
      return [
        [
          {
            xAxis: position(run.start),
            name: run.key,
            itemStyle: {
              color: colorOf.get(run.key),
              opacity: config.block_opacity ?? LINE_DEFAULTS.block_opacity
            }
          },
          { xAxis: position(end) }
        ]
      ];
    });
    return pairs.length > 0 ? { data: pairs, silent: true } : null;
  }
  function sortedLevels(values) {
    const unique = [...new Set(values)];
    if (unique.every((v) => typeof v === "number")) {
      return unique.sort((a, b) => a - b).map(String);
    }
    return unique.map(String).sort((a, b) => a.localeCompare(b));
  }
  function lineAspect(option, config) {
    const square = config.square ?? LINE_DEFAULTS.square;
    const equal = config.equal_axes ?? LINE_DEFAULTS.equal_axes;
    if (!square && !equal) return null;
    const span = (axis, which) => {
      const a = axis ?? {};
      if (typeof a.min !== "number" || typeof a.max !== "number") {
        throw new Error(
          `\`equal_axes\` needs a numeric ${which} axis with known limits, and this chart's is ${a.type === "category" ? "categorical" : "unbounded"}. Plot numeric values, or set \`${which}lim\`.`
        );
      }
      return [a.min, a.max];
    };
    const ratio2 = () => {
      const x = span(option.xAxis, "x");
      const y = span(option.yAxis, "y");
      return (y[1] - y[0]) / (x[1] - x[0]);
    };
    const grid = option.grid ?? {};
    const px = (side) => {
      const value = grid[side];
      if (typeof value !== "number" || !Number.isFinite(value)) {
        throw new Error(
          `\`square\` and \`equal_axes\` need all four margins as pixel numbers, and \`${side}\` is ${value === void 0 ? "unset" : `'${String(value)}'`}. Set the four \`margin_*\` members.`
        );
      }
      return value;
    };
    return {
      ratio: equal ? ratio2() : 1,
      leftPx: px("left"),
      rightPx: px("right"),
      topPx: px("top"),
      botPx: px("bottom")
    };
  }

  // src/layout/measure.ts
  var round = (v) => Math.round(v * 10) / 10;
  var rounded = (r) => ({
    x: round(r.x),
    y: round(r.y),
    width: round(r.width),
    height: round(r.height)
  });
  function blank(color) {
    if (color === null || color === void 0 || color === "none" || color === "transparent") {
      return true;
    }
    return typeof color === "string" && /^rgba\(.*,\s*0(\.0*)?\s*\)$/.test(color);
  }
  function paints(el) {
    const style = el.style ?? {};
    if (typeof style.text === "string") return style.text.length > 0;
    if (!blank(style.fill)) return true;
    const width = typeof style.lineWidth === "number" ? style.lineWidth : 1;
    return !blank(style.stroke) && width > 0;
  }
  function extent2(root, keep = () => true) {
    let x0 = Number.POSITIVE_INFINITY;
    let y0 = Number.POSITIVE_INFINITY;
    let x1 = Number.NEGATIVE_INFINITY;
    let y1 = Number.NEGATIVE_INFINITY;
    const add = (el) => {
      if (el.isGroup || el.invisible || el.ignore || !paints(el) || !keep(el)) return;
      const transform = el.getComputedTransform();
      const r = el.getBoundingRect().clone();
      r.applyTransform(transform);
      if (!(r.width > 0 || r.height > 0)) return;
      x0 = Math.min(x0, r.x);
      y0 = Math.min(y0, r.y);
      x1 = Math.max(x1, r.x + r.width);
      y1 = Math.max(y1, r.y + r.height);
    };
    if (root.isGroup) root.traverse(add);
    else add(root);
    return Number.isFinite(x0) ? rounded({ x: x0, y: y0, width: x1 - x0, height: y1 - y0 }) : null;
  }
  function paintedExtent(group, of = "all") {
    return extent2(group, (el) => of === "all" || typeof el.style?.text === "string");
  }
  function paintedExtents(group, of = "all") {
    const boxes = [];
    group.traverse((el) => {
      if (of === "text" && typeof el.style?.text !== "string") return;
      const box = el.isGroup ? null : extent2(el);
      if (box) boxes.push(box);
    });
    return boxes;
  }
  function componentExtent(chart, type, keep) {
    const model = chart.getModel().getComponent(type);
    if (!model || model.get("show") === false) return null;
    const view = chart.getViewOfComponentModel(model);
    return view ? extent2(view.group, keep) : null;
  }
  var isGradient = (el) => {
    const fill2 = el.style?.fill;
    return Boolean(fill2 && typeof fill2 === "object" && fill2.colorStops);
  };
  function measureLayout(chart) {
    const model = chart.getModel();
    const plots = [];
    for (let i = 0; ; i++) {
      const grid = model.getComponent("grid", i);
      if (!grid) break;
      const rect = grid.coordinateSystem?.getRect?.();
      if (rect && rect.width > 0) plots.push(rounded(rect));
    }
    const fromGrid = plots.length > 0;
    if (!fromGrid && chart.getViewOfSeriesModel) {
      for (const series of model.getSeries?.() ?? []) {
        const view = chart.getViewOfSeriesModel(series);
        const rect = view ? extent2(view.group) : null;
        if (rect) plots.push(rect);
      }
    }
    const scale = model.getComponent("visualMap");
    const scaleView = scale && scale.get("show") !== false ? chart.getViewOfComponentModel(scale) : void 0;
    return {
      pane: { width: chart.getWidth(), height: chart.getHeight() },
      plots,
      plotsFrom: fromGrid ? "grid" : plots.length > 0 ? "series" : "none",
      legend: componentExtent(chart, "legend"),
      colorScale: scaleView ? extent2(scaleView.group) : null,
      colorScaleBar: scaleView ? extent2(scaleView.group, isGradient) : null,
      title: componentExtent(chart, "title")
    };
  }

  // src/layout/place.ts
  function placeOf([x, y], element, surface) {
    return {
      x: x * Math.max(0, surface.width - element.width),
      y: (1 - y) * Math.max(0, surface.height - element.height)
    };
  }
  function anchorOf(place, text, surface) {
    const { x, y } = placeOf(place, text, surface);
    if (place[0] < 0.25) return { x, y, anchor: "start" };
    if (place[0] <= 0.75) return { x: x + text.width / 2, y, anchor: "middle" };
    return { x: x + text.width, y, anchor: "end" };
  }
  function drawAt(chart, place, draw, measure) {
    draw(0, 0);
    const box = measure();
    if (!box) return;
    const at = placeOf(place, box, { width: chart.getWidth(), height: chart.getHeight() });
    draw(at.x - box.x, at.y - box.y);
  }
  function unionOf(boxes) {
    const drawn = boxes.filter((box) => box !== null);
    if (drawn.length === 0) return null;
    const x = Math.min(...drawn.map((box) => box.x));
    const y = Math.min(...drawn.map((box) => box.y));
    return {
      x,
      y,
      width: Math.max(...drawn.map((box) => box.x + box.width)) - x,
      height: Math.max(...drawn.map((box) => box.y + box.height)) - y
    };
  }
  function componentBox(chart, model) {
    const view = model && chart.getViewOfComponentModel(model);
    return view ? paintedExtent(view.group) : null;
  }
  function graphicBox(chart, id) {
    const graphic = chart.getModel().getComponent("graphic");
    const element = graphic && chart.getViewOfComponentModel(graphic)?._elMap?.get(id);
    return element ? paintedExtent(element) : null;
  }
  function legendPlace(chart) {
    return chart.getModel?.().getTheme?.().get(["legend", "rtemisPlace"]) ?? null;
  }
  function titlePlace(chart) {
    return chart.getModel?.().getTheme?.().get(["title", "rtemisPlace"]) ?? null;
  }

  // src/layout/keys.ts
  var SIZE_KEY_ID = "rtemis-size-key";
  var KEY_GAP = 16;
  var GAP = KEY_GAP;
  var LABEL_GAP = 6;
  var KEY_TITLE_GAP = 8;
  var DEFAULT_KEY_TEXT = Object.freeze({
    fontFamily: "sans-serif",
    titleSize: 12,
    labelSize: 12,
    color: "#888888",
    titleGap: KEY_TITLE_GAP
  });
  var CIRCLE_COLOR = "#808080";
  var COLOR_SCALE_LENGTH = 140;
  var KEY_COLUMN_WIDTH = 100;
  function reserveKeyColumn(grid) {
    const authored = typeof grid.right === "number" ? grid.right : DEFAULT_MARGIN;
    grid.right = Math.max(authored, KEY_COLUMN_WIDTH);
    grid.staticKeys = { right: grid.right, authored };
  }
  function staticColumn(option) {
    const grid = [option.grid ?? {}].flat()[0] ?? {};
    const keys = grid.staticKeys;
    return keys && grid.right === keys.right ? keys : null;
  }
  function withoutKeyColumn(option) {
    const column2 = staticColumn(option);
    if (!column2) return option;
    const [first, ...rest] = [option.grid].flat();
    return { ...option, grid: [{ ...first, right: column2.authored }, ...rest] };
  }
  function sizeKeyValues(min, max) {
    if (!(max > 0)) return [];
    const lo = Math.max(0, min);
    const span = max - lo;
    if (span <= 0) return [max];
    const raw = span / 3;
    const magnitude = 10 ** Math.floor(Math.log10(raw));
    const step = [1, 2, 5, 10].map((m) => m * magnitude).reduce((best, s) => Math.abs(Math.log(s / raw)) < Math.abs(Math.log(best / raw)) ? s : best);
    const values = [];
    for (let v = Math.ceil(lo / step) * step; v <= max + step * 1e-9; v += step) {
      if (v > 0) values.push(Number(v.toPrecision(12)));
    }
    const chosen = values.length >= 2 ? values.slice(-3) : [lo > 0 ? lo : max / 2, max];
    return [...new Set(chosen)].sort((a, b) => b - a);
  }
  function textWidth(text, size) {
    return text.length * size * 0.6;
  }
  function titleHeight(text) {
    return Math.ceil(text.titleSize * 1.2) + text.titleGap;
  }
  function sizeKeyElement(spec, orient, at, text = DEFAULT_KEY_TEXT, labelWidths2, columns) {
    const largest = Math.max(...spec.items.map((i) => i.diameter), 1);
    const lead = titleHeight(text);
    const children = [
      {
        id: `${SIZE_KEY_ID}-title`,
        type: "text",
        x: 0,
        y: 0,
        style: {
          text: spec.title,
          fontSize: text.titleSize,
          fontFamily: text.fontFamily,
          fontWeight: "bold",
          fill: text.color,
          verticalAlign: "top"
        }
      }
    ];
    let x = 0;
    let y = lead;
    for (const [i, item] of spec.items.entries()) {
      const label = String(formatNumber(item.value));
      const vertical = orient === "vertical";
      const cx = vertical && columns ? columns.center : largest / 2;
      const cy = vertical ? y + largest / 2 : lead + largest / 2;
      const left = vertical ? 0 : x;
      const labelX = vertical && columns ? columns.label : left + largest + LABEL_GAP;
      children.push(
        {
          id: `${SIZE_KEY_ID}-circle-${i}`,
          type: "circle",
          shape: { cx: left + cx, cy, r: item.diameter / 2 },
          style: { fill: CIRCLE_COLOR, opacity: 0.6 }
        },
        {
          id: `${SIZE_KEY_ID}-label-${i}`,
          type: "text",
          x: labelX,
          y: cy,
          style: {
            text: label,
            fontSize: text.labelSize,
            fontFamily: text.fontFamily,
            fill: text.color,
            verticalAlign: "middle"
          }
        }
      );
      if (orient === "vertical") y += largest + LABEL_GAP;
      else x += largest + LABEL_GAP + (labelWidths2?.[i] ?? textWidth(label, text.labelSize)) + GAP;
    }
    return {
      id: SIZE_KEY_ID,
      type: "group",
      silent: true,
      z: 100,
      info: { sizeKey: spec },
      children,
      ...at
    };
  }
  var COLOR_KEY_TITLE_ID = "rtemis-color-key-title";
  function sizeKeyOf(option) {
    const graphics = [option.graphic ?? []].flat().flatMap((g) => g.elements ?? [g]);
    const info = graphics.find((g) => g.id === SIZE_KEY_ID)?.info;
    return info?.sizeKey;
  }
  function hasKeys(option) {
    return [option.visualMap ?? []].flat().length > 0 || sizeKeyOf(option) !== void 0;
  }
  var reserved = /* @__PURE__ */ new WeakMap();
  function keyPlacement(legendPosition, legendPlacement, hasLegend, free) {
    if (free) {
      if (hasLegend) return { side: "right", inside: false };
      const isStacked = legendOrientation(null, free.orientation, true) === "vertical";
      return { side: isStacked ? "right" : "top", inside: true, place: free.place };
    }
    const position = legendPosition ?? "right";
    const side = position.endsWith("right") ? "right" : position.endsWith("left") ? "left" : position === "bottom" ? "bottom" : "top";
    if (!hasLegend) return { side, inside: legendPlacement === "inside" };
    return { side: position === "right" ? "left" : "right", inside: false };
  }
  function keyText(chart, titleGap) {
    const global = chart.getModel().getModel?.("textStyle");
    const scale = chart.getModel().getComponent("visualMap")?.getModel?.("textStyle");
    const pick = (key) => scale?.get(key) ?? global?.get(key);
    const number = (v, fallback) => typeof v === "number" && v > 0 ? v : fallback;
    const titleSize = number(global?.get("fontSize"), DEFAULT_KEY_TEXT.titleSize);
    return {
      fontFamily: String(pick("fontFamily") ?? DEFAULT_KEY_TEXT.fontFamily),
      titleSize,
      labelSize: number(pick("fontSize"), titleSize),
      color: String(pick("color") ?? DEFAULT_KEY_TEXT.color),
      titleGap
    };
  }
  function transparent(fill2) {
    if (fill2 === void 0 || fill2 === null || fill2 === "none" || fill2 === "transparent") return true;
    return typeof fill2 === "string" && /^rgba\(.*,\s*0(\.0*)?\s*\)$/.test(fill2);
  }
  function measurer(echarts, text) {
    const regular = (size) => `${size}px ${text.fontFamily}`;
    return (t, size, bold = false) => {
      const width = echarts.format.getTextRect(
        t,
        bold ? `bold ${regular(size)}` : regular(size)
      ).width;
      return bold && width === echarts.format.getTextRect(t, regular(size)).width ? width * 1.1 : width;
    };
  }
  function sizeKeyBox(echarts, spec, orient, text) {
    const measure = measurer(echarts, text);
    const title = measure(spec.title, text.titleSize, true);
    const largest = Math.max(...spec.items.map((i) => i.diameter), 1);
    const labels = spec.items.map((i) => measure(String(formatNumber(i.value)), text.labelSize));
    const lead = titleHeight(text);
    if (orient === "vertical") {
      const w = Math.max(title, largest + LABEL_GAP + Math.max(0, ...labels));
      return { w, h: lead + spec.items.length * (largest + LABEL_GAP) - LABEL_GAP, labels };
    }
    const row = labels.reduce((sum, l) => sum + largest + LABEL_GAP + l + GAP, 0) - GAP;
    return { w: Math.max(title, row), h: lead + largest, labels };
  }
  function fitKeys(echarts, chart, context) {
    const option = withoutKeyColumn(context.option);
    const placement = context.placement ?? { side: "right", inside: false };
    const vertical = placement.side === "left" || placement.side === "right";
    const orient = vertical ? "vertical" : "horizontal";
    const built = sizeKeyOf(option);
    const share = context.symbolShare ?? 1;
    const sizeSpec = built && {
      ...built,
      items: built.items.map((i) => ({ ...i, diameter: i.diameter * share }))
    };
    const scaleOption = [option.visualMap ?? []].flat()[0];
    const scaleModel = chart.getModel().getComponent("visualMap");
    const hasScale = Boolean(scaleOption && scaleModel && scaleModel.get("show") !== false);
    if (!sizeSpec && !hasScale) return null;
    const scaleTitle = String([scaleOption?.text ?? []].flat()[0] ?? "");
    const text = keyText(chart, context.titleGap ?? KEY_TITLE_GAP);
    const width = chart.getWidth();
    const height = chart.getHeight();
    const floor = height - (context.foot ?? 0) - GAP;
    let scaleBox = null;
    let bar = null;
    let labelsLeft = null;
    let symbolTop = null;
    if (hasScale) {
      chart.setOption({
        visualMap: {
          orient,
          // ECharts' `align` names the bar's side: left of the labels when
          // stacked, above them in a row.
          align: vertical ? "left" : "top",
          itemHeight: COLOR_SCALE_LENGTH,
          text: ["", ""],
          left: 0,
          top: 0,
          right: null,
          bottom: null
        }
      });
      const model = chart.getModel().getComponent("visualMap");
      const view = model && chart.getViewOfComponentModel(model);
      if (view) {
        scaleBox = view.group.getBoundingRect().clone();
        scaleBox.applyTransform(view.group.getComputedTransform());
        const absolute = (el) => {
          const r = el.getBoundingRect().clone();
          r.applyTransform(el.getComputedTransform());
          return r;
        };
        view.group.traverse((el) => {
          if (el.isGroup) return;
          const fill2 = el.style?.fill;
          if (fill2 && typeof fill2 === "object" && fill2.colorStops) {
            const r = absolute(el);
            if (!bar || r.width * r.height > bar.width * bar.height) bar = r;
            symbolTop = symbolTop === null ? r.y : Math.min(symbolTop, r.y);
          } else if (el.type === "text" && el.style?.text) {
            const r = absolute(el);
            labelsLeft = labelsLeft === null ? r.x : Math.min(labelsLeft, r.x);
          } else if (!el.invisible && !transparent(el.style?.fill)) {
            const r = absolute(el);
            if (r.width > 0 && r.height > 0) {
              symbolTop = symbolTop === null ? r.y : Math.min(symbolTop, r.y);
            }
          }
        });
      }
    }
    const symbolOffset = scaleBox && symbolTop !== null ? symbolTop - scaleBox.y : 0;
    const scaleLead = scaleTitle ? titleHeight(text) - symbolOffset : 0;
    const scaleTitleWidth = scaleTitle ? measurer(echarts, text)(scaleTitle, text.titleSize, true) : 0;
    const parts = [];
    if (scaleBox) {
      parts.push({
        kind: "scale",
        w: Math.max(scaleBox.width, scaleTitleWidth),
        h: scaleBox.height + scaleLead,
        dx: scaleBox.x,
        dy: scaleBox.y
      });
    }
    const sized = sizeSpec ? sizeKeyBox(echarts, sizeSpec, orient, text) : null;
    if (sized) parts.push({ kind: "size", w: sized.w, h: sized.h, dx: 0, dy: 0 });
    let columns = null;
    let barLead = 0;
    if (vertical && scaleBox) {
      const box2 = scaleBox;
      const b = bar ?? box2;
      const largest = sizeSpec ? Math.max(...sizeSpec.items.map((i) => i.diameter), 1) : 0;
      const symbol = Math.max(b.width, largest);
      const barOffset = b.x - box2.x;
      const scaleLeft = Math.max(0, symbol / 2 - b.width / 2 - barOffset);
      const center = scaleLeft + barOffset + b.width / 2;
      const scaleLabel = labelsLeft === null ? center + b.width / 2 + LABEL_GAP : scaleLeft + (labelsLeft - box2.x);
      const label = Math.max(scaleLabel, center + largest / 2 + LABEL_GAP);
      columns = { center, label, scaleLeft };
      barLead = center - b.width / 2;
      for (const part of parts) {
        if (part.kind === "scale") part.w = Math.max(scaleLeft + box2.width, scaleTitleWidth);
        else if (sized && sizeSpec) {
          const titleWidth = measurer(echarts, text)(sizeSpec.title, text.titleSize, true);
          part.w = Math.max(titleWidth, center + largest / 2, label + Math.max(0, ...sized.labels));
        }
      }
    }
    if (parts.length === 0) return null;
    const along = (key) => parts.reduce((sum, p) => sum + p[key], 0) + GAP * (parts.length - 1);
    const stacked = vertical || along("w") > width - GAP;
    const blockW = stacked ? Math.max(...parts.map((p) => p.w)) : along("w");
    const blockH = stacked ? along("h") : Math.max(...parts.map((p) => p.h));
    const authored = [option.grid ?? {}].flat()[0] ?? {};
    const px = (v, extent3, fallback) => typeof v === "number" ? v : typeof v === "string" && v.endsWith("%") ? Number.parseFloat(v) * extent3 / 100 : fallback;
    const side = placement.side;
    const extra = placement.inside ? 0 : (vertical ? blockW : blockH) + GAP;
    const margin = (s) => px(authored[s], s === "left" || s === "right" ? width : height, DEFAULT_MARGIN);
    const before = reserved.get(chart);
    const refit = context.afterReserve;
    const grid = refit ? { ...authored } : {};
    if (staticColumn(chart.getOption())) grid.right = margin("right");
    if (before && before !== side) grid[before] = margin(before);
    if (!placement.inside) {
      Object.assign(grid, { [side]: margin(side) + extra, width: null, height: null });
    }
    if (Object.keys(grid).length > 0 && !hasGrids(chart, [grid])) chart.setOption({ grid });
    if (placement.inside) reserved.delete(chart);
    else reserved.set(chart, side);
    refit?.();
    const box = (type) => {
      const model = chart.getModel().getComponent(type);
      const view = model && chart.getViewOfComponentModel(model);
      if (!view) return null;
      const r = view.group.getBoundingRect().clone();
      r.applyTransform(view.group.getComputedTransform());
      return r.width > 0 && r.height > 0 ? r : null;
    };
    let reservedExtra = extra;
    if (!placement.inside && (side === "left" || side === "bottom")) {
      const axis = box(side === "left" ? "yAxis" : "xAxis");
      const deficit = !axis ? 0 : side === "left" ? GAP + blockW + GAP / 2 - axis.x : axis.y + axis.height + GAP / 2 + blockH - floor;
      if (deficit > 0) {
        reservedExtra += deficit;
        chart.setOption({ grid: { ...refit ? grid : {}, [side]: margin(side) + reservedExtra } });
        refit?.();
      }
    }
    const gridModel = chart.getModel().getComponent("grid");
    const area = gridModel?.coordinateSystem?.getRect() ?? {
      x: GAP,
      y: GAP,
      width: width - 2 * GAP,
      height: height - 2 * GAP
    };
    let x;
    let y;
    if (vertical) {
      x = placement.inside ? side === "right" ? area.x + area.width - blockW - GAP : area.x + GAP : side === "right" ? area.x + area.width + GAP - barLead : GAP;
      y = placement.inside ? area.y + GAP : area.y + Math.max(0, (area.height - blockH) / 2);
    } else {
      x = placement.inside ? area.x + area.width - blockW - GAP : area.x + (area.width - blockW) / 2;
      y = placement.inside ? side === "bottom" ? area.y + area.height - blockH - GAP : area.y + GAP : side === "bottom" ? floor - blockH : Math.max(GAP, area.y - GAP - blockH);
    }
    if (!placement.inside) {
      if (side === "bottom") {
        const axis = box("xAxis");
        if (axis) y = Math.max(y, axis.y + axis.height + GAP / 2);
      } else if (side === "left") {
        const axis = box("yAxis");
        if (axis) x = Math.min(x, axis.x - GAP / 2 - blockW);
      } else if (side === "top") {
        const model = chart.getModel().getComponent("title");
        const view = model && chart.getViewOfComponentModel(model);
        const title = view && !titlePlace(chart) ? paintedExtent(view.group) : null;
        if (title && title.y < height / 2) y = Math.max(y, title.y + title.height + HEADER_GAP);
      }
    }
    x = Math.max(0, Math.min(x, width - blockW - GAP / 2));
    y = Math.max(0, y);
    const drawBlock = (blockX, blockY) => {
      let offset = 0;
      const elements = [];
      for (const part of parts) {
        const left = stacked ? blockX : blockX + offset;
        const top = stacked ? blockY + offset : blockY;
        if (part.kind === "scale") {
          chart.setOption({
            visualMap: {
              left: left + (columns?.scaleLeft ?? 0) - part.dx,
              top: top + scaleLead - part.dy
            }
          });
          elements.push({
            id: COLOR_KEY_TITLE_ID,
            type: "text",
            left,
            top,
            silent: true,
            z: 100,
            invisible: !scaleTitle,
            style: {
              text: scaleTitle,
              fontSize: text.titleSize,
              fontFamily: text.fontFamily,
              fontWeight: "bold",
              fill: text.color
            }
          });
        } else if (sizeSpec && sized) {
          elements.push(
            sizeKeyElement(sizeSpec, orient, { left, top }, text, sized.labels, columns ?? void 0)
          );
        }
        offset += (stacked ? part.h : part.w) + GAP;
      }
      if (elements.length > 0) chart.setOption({ graphic: { elements } });
    };
    if (placement.place) {
      drawAt(
        chart,
        placement.place,
        drawBlock,
        () => unionOf([
          hasScale ? componentBox(chart, chart.getModel().getComponent("visualMap")) : null,
          hasScale ? graphicBox(chart, COLOR_KEY_TITLE_ID) : null,
          sizeSpec ? graphicBox(chart, SIZE_KEY_ID) : null
        ])
      );
    } else drawBlock(x, y);
    return { side, extra: reservedExtra };
  }
  function keyState(chart) {
    const option = chart.getOption();
    const first = (v) => [v ?? []].flat()[0] ?? {};
    const pick = (o, keys2) => keys2.map((k) => o[k] ?? null);
    const scale = first(option.visualMap);
    const grid = first(option.grid);
    const graphics = [option.graphic ?? []].flat().flatMap((g) => g.elements ?? []);
    const keys = graphics.filter((g) => g?.id === SIZE_KEY_ID || g?.id === COLOR_KEY_TITLE_ID).map((g) => [g.id, ...pick(g, ["left", "top", "right", "invisible"])]);
    const state = [
      chart.getWidth(),
      chart.getHeight(),
      pick(scale, ["left", "top", "orient", "align", "text"]),
      pick(grid, ["left", "right", "top", "bottom"]),
      pick(first(option.legend), ["left", "right", "top", "bottom"]),
      keys
    ];
    return JSON.stringify(
      state,
      (_, value) => typeof value === "number" ? Math.round(value * 1e3) / 1e3 : value
    );
  }
  function fitLegend(chart, context) {
    const authored = [context.option.legend ?? []].flat()[0] ?? null;
    const model = chart.getModel().getComponent("legend");
    if (!authored || !model || model.get("show") === false) return;
    const gridModel = chart.getModel().getComponent("grid");
    const area = gridModel?.coordinateSystem?.getRect();
    const view = chart.getViewOfComponentModel(model);
    if (!area || !view) return;
    const drawn = paintedExtent(view.group);
    const isBeside2 = drawn !== null && drawn.y < area.y + area.height && drawn.y + drawn.height > area.y;
    if (authored.orient === "vertical" && isBeside2) return;
    const width = chart.getWidth();
    const { width: entries } = view.group.getBoundingRect();
    const legendWidth = model.get("type") === "scroll" ? Math.min(entries, area.width) : entries;
    const anchor = authored.right !== void 0 && authored.right !== null && authored.left === void 0 ? "right" : authored.left === "center" || authored.left === void 0 ? "center" : "left";
    const padding = model.get("padding");
    const [end, start] = Array.isArray(padding) ? [padding[1] ?? padding[0], padding[3] ?? padding[1] ?? padding[0]] : [padding ?? 0, padding ?? 0];
    const position = anchor === "right" ? { right: Math.max(-end, width - (area.x + area.width) - end), left: null } : anchor === "left" ? { left: area.x - start, right: null } : { left: Math.max(0, area.x + (area.width - legendWidth) / 2), right: null };
    chart.setOption({ legend: position });
  }
  function placeColorScale(chart, context = {}) {
    const model = chart.getModel();
    const scale = model.getComponent("visualMap");
    if (!scale || scale.get("show") === false || scale.get("orient") !== "vertical") return false;
    let right = Number.NEGATIVE_INFINITY;
    let top = Number.POSITIVE_INFINITY;
    let bottom = Number.NEGATIVE_INFINITY;
    for (let i = 0; ; i++) {
      const grid = model.getComponent("grid", i);
      if (!grid) break;
      const rect = grid.coordinateSystem?.getRect();
      if (!rect || !(rect.width > 0)) continue;
      right = Math.max(right, rect.x + rect.width);
      top = Math.min(top, rect.y);
      bottom = Math.max(bottom, rect.y + rect.height);
    }
    if (!Number.isFinite(right)) return false;
    const authored = [context.option?.visualMap ?? []].flat()[0];
    const title = String([authored?.text ?? []].flat()[0] ?? "");
    const text = keyText(chart, context.titleGap ?? KEY_TITLE_GAP);
    const lead = title ? titleHeight(text) : 0;
    chart.setOption({
      visualMap: {
        left: 0,
        top: 0,
        right: null,
        bottom: null,
        ...title ? { text: ["", ""] } : {}
      }
    });
    const placed = model.getComponent("visualMap") ?? scale;
    const view = chart.getViewOfComponentModel(placed);
    if (!view) return false;
    const box = view.group.getBoundingRect().clone();
    box.applyTransform(view.group.getComputedTransform());
    let barX = null;
    view.group.traverse((el) => {
      if (el.isGroup) return;
      const fill2 = el.style?.fill;
      if (fill2 && typeof fill2 === "object" && fill2.colorStops) {
        const r = el.getBoundingRect().clone();
        r.applyTransform(el.getComputedTransform());
        barX = barX === null ? r.x : Math.min(barX, r.x);
      }
    });
    const offset = barX ?? box.x;
    const left = right + KEY_GAP - offset;
    const blockTop = (top + bottom) / 2 - (box.height + lead) / 2;
    chart.setOption({
      visualMap: { left, top: blockTop + lead - box.y },
      ...title ? {
        graphic: {
          elements: [
            {
              id: COLOR_KEY_TITLE_ID,
              type: "text",
              left: right + KEY_GAP,
              top: blockTop,
              silent: true,
              z: 100,
              style: {
                text: title,
                fontSize: text.titleSize,
                fontFamily: text.fontFamily,
                fontWeight: "bold",
                fill: text.color
              }
            }
          ]
        }
      } : {}
    });
    return true;
  }

  // src/layout/symbols.ts
  var MAX_SYMBOL_SIZE = 30;
  var LEAST_LARGEST_SYMBOL = 10;
  var LARGEST_SYMBOL_SHARE = 1 / 12;
  function largestSymbolAt(width) {
    const share = Math.round(width * LARGEST_SYMBOL_SHARE);
    return Math.max(LEAST_LARGEST_SYMBOL, Math.min(MAX_SYMBOL_SIZE, share));
  }
  function symbolSizer(scale, largest) {
    const diameter = (value) => {
      const v = Number(value[scale.dimension]);
      return largest * Math.sqrt(v / scale.maximum);
    };
    return Object.assign(diameter, { largest });
  }
  function fitSymbolsAndKeys(echarts, chart, context) {
    const reserve = fitKeys(echarts, chart, context);
    const scale = sizeKeyOf(context.option)?.symbols;
    const plot = chart.getModel().getComponent("grid")?.coordinateSystem?.getRect();
    if (!scale || !plot) return reserve;
    const largest = largestSymbolAt(plot.width);
    const series = [];
    let changed = false;
    chart.getModel().eachRawSeries((model) => {
      const drawn = model.get("symbolSize")?.largest;
      const isStale = model.subType === "scatter" && drawn !== largest;
      series[model.componentIndex] = isStale ? { symbolSize: symbolSizer(scale, largest) } : {};
      changed || (changed = isStale);
    });
    if (changed) chart.setOption({ series });
    return largest === MAX_SYMBOL_SIZE ? reserve : fitKeys(echarts, chart, { ...context, symbolShare: largest / MAX_SYMBOL_SIZE });
  }

  // src/charts/scatter/renderers.ts
  var RUG = "rtemis.rug.v1";
  var RUG_LENGTH = 6;
  var scatterRenderers = {
    // A mark inside the plotting box at the bottom edge for x and at the left
    // edge for y, so the marks stay on the axes through zoom and resize.
    [RUG]: (params, api) => {
      const point = api.coord([api.value(0), api.value(1)]);
      const box = params.coordSys;
      const style = { stroke: api.visual("color"), opacity: 0.5, lineWidth: 1 };
      const px = point[0];
      const py = point[1];
      const bottom = box.y + box.height;
      return {
        type: "group",
        children: [
          { type: "line", shape: { x1: px, x2: px, y1: bottom, y2: bottom - RUG_LENGTH }, style },
          { type: "line", shape: { x1: box.x, x2: box.x + RUG_LENGTH, y1: py, y2: py }, style }
        ]
      };
    }
  };

  // src/charts/scatter/config.ts
  var SCATTER_CHART_CONFIG_MEMBERS = /* @__PURE__ */ membersOf(SCATTER_DEFAULTS);
  function scatterAxisNames(config) {
    return { x: axisName(config.xlab, config.x), y: axisName(config.ylab, onlyColumn(config.y)) };
  }
  var DEFAULT_POINT_SIZE = SCATTER_DEFAULTS.point_size;
  function autoAlpha(n) {
    return Math.min(0.9, Math.max(0.15, 0.9 - 0.15 * Math.log10(Math.max(n, 1))));
  }
  function buildScatterOption(data, config, appearance = {}) {
    const yColumns = asArray(config.y);
    if (!config.x || yColumns.length === 0) {
      throw new Error("A scatter chart needs both `x` and `y` set to draw.");
    }
    if (config.color && config.group) {
      throw new Error("`color` and `group` both set the color of a point: bind one of the two.");
    }
    if (config.color && yColumns.length > 1) {
      throw new Error(
        "With `color`, a point's color shows its `color` value, so points of several `y` columns cannot be told apart: bind one `y` column."
      );
    }
    const time = isTime(data, config.x);
    const xValues2 = time ? column(data.columns, config.x, "x").map(timeMs) : numberColumn(data, config.x, "x");
    if ((config.equal_axes ?? SCATTER_DEFAULTS.equal_axes) && time) {
      throw new Error("`equal_axes` compares the two axes' scales, which needs a numeric x.");
    }
    const ys = new Map(yColumns.map((y) => [y, numberColumn(data, y, "y")]));
    const size = config.size ? numberColumn(data, config.size, "size") : null;
    if (size?.some((v) => v !== null && v < 0)) {
      throw new Error(
        `Column '${config.size}' (config member 'size') has negative values; a symbol's area shows a nonnegative quantity.`
      );
    }
    const colorValues = config.color ? numberColumn(data, config.color, "color") : null;
    const hover = config.hover ? column(data.columns, config.hover, "hover") : null;
    const memberPalette = asArray(config.palette);
    const palette = memberPalette.length > 0 ? memberPalette : appearance.palette ?? RTEMIS_PALETTE;
    const series = pointSeries(data, config, yColumns, xValues2, ys, [size, colorValues], palette).map(
      (s) => colorValues ? { ...s, color: SIGN_COLORS.neutral } : s
    );
    if (series.every((s) => s.rows.length === 0)) {
      throw new Error("A scatter chart needs at least one row with every bound column set.");
    }
    const pad = config.pad ?? SCATTER_DEFAULTS.pad;
    const drawnX = series.flatMap((s) => s.rows.map((row) => xValues2[row]));
    const drawnY = valuesWithFits(
      series.flatMap((s) => s.rows.map((row) => ys.get(s.y)?.[row] ?? null)),
      data.fits,
      config
    );
    const limits = equalAxisLimits(
      drawnX,
      drawnY,
      statedLimits(config.xlim, "xlim"),
      statedLimits(config.ylim, "ylim"),
      pad,
      config.square ?? SCATTER_DEFAULTS.square,
      config.equal_axes ?? SCATTER_DEFAULTS.equal_axes
    );
    const xLim = fillLimits(limits.xlim, () => calcLimits(drawnX, pad), "xlim");
    const yLim = fillLimits(limits.ylim, () => calcLimits(drawnY, pad), "ylim");
    const fits = config.fit ? fitSeries(data.fits ?? [], series, config) : null;
    const nameOf = (s) => fits?.names.get(s) ?? s.name;
    const alpha = config.point_alpha ?? autoAlpha(drawnX.length);
    const [minSize, largestSize] = extent(
      size ? series.flatMap((s) => s.rows.map((r) => size[r] ?? 0)) : []
    );
    const maxSize = Math.max(0, largestSize);
    const largestSymbol = MAX_SYMBOL_SIZE * (config.point_size ?? SCATTER_DEFAULTS.point_size) / DEFAULT_POINT_SIZE;
    const symbolSize = (row) => {
      const v = size?.[row] ?? 0;
      return maxSize > 0 ? largestSymbol * Math.sqrt(v / maxSize) : 0;
    };
    const symbols = size && maxSize > 0 && typeof config.point_size !== "number" ? { dimension: colorValues ? 3 : 2, maximum: maxSize } : null;
    const points = series.map((s) => {
      const y = ys.get(s.y) ?? [];
      const values = s.rows.map((row) => {
        const value = [
          xValues2[row],
          y[row],
          ...colorValues ? [colorValues[row]] : [],
          ...size ? [size[row]] : []
        ];
        if ((!size || symbols) && !hover) return value;
        return {
          value,
          ...size && !symbols ? { symbolSize: symbolSize(row) } : {},
          ...hover ? { name: String(hover[row]) } : {}
        };
      });
      const name = nameOf(s);
      return {
        type: "scatter",
        ...name === null ? {} : { name },
        data: values,
        ...symbols ? { symbolSize: symbolSizer(symbols, MAX_SYMBOL_SIZE) } : size ? {} : { symbolSize: config.point_size ?? SCATTER_DEFAULTS.point_size },
        itemStyle: { ...colorValues ? {} : { color: s.color }, opacity: alpha }
      };
    });
    const rugs = config.rug ?? SCATTER_DEFAULTS.rug ? series.map((s) => {
      const y = ys.get(s.y) ?? [];
      const name = nameOf(s);
      return {
        type: "custom",
        ...name === null ? {} : { name },
        renderItem: RUG,
        silent: true,
        clip: true,
        itemStyle: { color: s.color },
        data: s.rows.map((row) => [xValues2[row], y[row]]),
        encode: { x: 0, y: 1 }
      };
    }) : [];
    const diagonal = (config.diagonal ?? SCATTER_DEFAULTS.diagonal) && xLim && yLim ? diagonalSeries(xLim, yLim, config) : [];
    const legendNames = [
      ...new Set(
        [...points, ...fits?.series ?? []].map((s) => s.name).filter((n) => typeof n === "string")
      )
    ];
    const names = scatterAxisNames(config);
    const xAxis = {
      type: time ? "time" : "value",
      ...names.x ? { name: names.x } : {},
      ...time ? {} : { scale: true },
      ...xLim ? { min: xLim[0], max: xLim[1] } : {},
      splitLine: NO_CORNER_LINES2,
      ...time ? { axisLabel: { ...TIME_AXIS_LABEL } } : {},
      ...yLim ? { axisLine: zeroAxisLine2(yLim) } : {}
    };
    const yAxis = {
      type: "value",
      ...names.y ? { name: names.y } : {},
      scale: true,
      ...yLim ? { min: yLim[0], max: yLim[1] } : {},
      splitLine: NO_CORNER_LINES2,
      ...xLim && !time ? { axisLine: zeroAxisLine2(xLim) } : {}
    };
    const grid = cartesianGrid(config, Boolean(names.x || names.y));
    const sizeKey = size && maxSize > 0 ? {
      title: config.size_title ?? config.size,
      items: sizeKeyValues(minSize, maxSize).map((value) => ({
        value,
        diameter: largestSymbol * Math.sqrt(value / maxSize)
      })),
      ...symbols ? { symbols } : {}
    } : null;
    if ((colorValues || sizeKey) && typeof config.margin_right !== "number") {
      reserveKeyColumn(grid);
    }
    const keysTop = typeof grid.top === "number" ? grid.top : 36;
    const zoom = config.zoom ?? SCATTER_DEFAULTS.zoom ? xyZoom(
      !((config.square ?? SCATTER_DEFAULTS.square) || (config.equal_axes ?? SCATTER_DEFAULTS.equal_axes))
    ) : null;
    return {
      ...titleAndCaption(config.title ? { text: config.title } : null, config),
      tooltip: {
        trigger: "item",
        formatter: pointTooltip(
          config,
          series.length > 1,
          names.x ?? config.x,
          names.y ?? onlyColumn(yColumns) ?? "y",
          time
        )
      },
      ...legendNames.length > 0 ? { legend: { data: legendNames, itemStyle: { opacity: 1 } } } : {},
      xAxis: withGridlines(xAxis, config.show_x_grid),
      yAxis: withGridlines(yAxis, config.show_y_grid),
      grid,
      ...zoom ? zoom : {},
      ...colorValues ? { visualMap: colorScale(config, colorValues, points.length, keysTop) } : {},
      ...sizeKey ? {
        graphic: {
          elements: [
            sizeKeyElement(sizeKey, "vertical", {
              right: 10,
              top: keysTop + (colorValues ? COLOR_SCALE_LENGTH + 60 : 0)
            })
          ]
        }
      } : {},
      ...time ? { useUTC: true } : {},
      series: [...points, ...fits?.series ?? [], ...rugs, ...diagonal],
      ...progressive([...points, ...rugs]),
      ...appearance.animation === void 0 ? {} : { animation: appearance.animation }
    };
  }
  var NO_CORNER_LINES2 = Object.freeze({ showMinLine: false, showMaxLine: false });
  function zeroAxisLine2(otherLimits) {
    return { show: otherLimits[0] <= 0 && otherLimits[1] >= 0, onZero: true };
  }
  function numberColumn(data, name, member) {
    const values = column(data.columns, name, member);
    const out = values.map(numberOrNull);
    const text = values.findIndex((v) => v !== null && v !== void 0 && typeof v !== "number");
    if (text >= 0) {
      throw new Error(
        `Column '${name}' (config member '${member}') must be numeric; row ${text + 1} holds '${String(values[text])}'.`
      );
    }
    return out;
  }
  function pointSeries(data, config, yColumns, x, ys, extra, palette) {
    const complete = (row) => x[row] !== null && extra.every((values) => values === null || values[row] !== null);
    const rowsOf = (y, candidates) => candidates.filter((row) => complete(row) && (ys.get(y)?.[row] ?? null) !== null);
    const all = x.map((_, row) => row);
    const color = (i) => palette[i % palette.length];
    if (!config.group) {
      return yColumns.map((y, i) => ({
        y,
        group: null,
        name: yColumns.length > 1 ? y : null,
        color: color(i),
        rows: rowsOf(y, all)
      }));
    }
    const labels = textColumn(data, config.group, "group");
    const groups = distinct(labels, levelsOf(data, config.group));
    const byGroup = rowsByValue(labels);
    const multiY = yColumns.length > 1;
    return groups.flatMap((g, gi) => {
      const rows = byGroup.get(g) ?? [];
      return yColumns.map((y, yi) => ({
        y,
        group: g,
        name: multiY ? `${y} / ${g}` : g,
        color: color(gi * yColumns.length + yi),
        rows: rowsOf(y, rows)
      }));
    });
  }
  function diagonalSeries(xLim, yLim, config) {
    const lo = Math.max(xLim[0], yLim[0]);
    const hi = Math.min(xLim[1], yLim[1]);
    if (!(lo < hi)) return [];
    return [
      {
        type: "line",
        symbol: "circle",
        data: [
          [lo, lo],
          [hi, hi]
        ],
        showSymbol: false,
        silent: true,
        legendHoverLink: false,
        lineStyle: { color: config.diagonal_color ?? SIGN_COLORS.neutral, type: "dashed" },
        z: 1
      }
    ];
  }
  function colorScale(config, values, pointSeriesCount, top) {
    const finite2 = values.filter((v) => v !== null);
    const diverging = (config.color_scale_type ?? SCATTER_DEFAULTS.color_scale_type) === "diverging";
    let [min, max] = extent(finite2);
    if (diverging) {
      const m = Math.max(Math.abs(min), Math.abs(max)) || 1;
      min = -m;
      max = m;
    } else if (min === max) {
      max = min + 1;
    }
    const colors = colormapColors(config.colormap) ?? (diverging ? [SIGN_COLORS.negative, SIGN_COLORS.neutral, SIGN_COLORS.positive] : [SIGN_COLORS.neutral, SIGN_COLORS.positive]);
    const isReversed = config.reverse_colormap ?? SCATTER_DEFAULTS.reverse_colormap;
    return {
      type: "continuous",
      dimension: 2,
      seriesIndex: Array.from({ length: pointSeriesCount }, (_, i) => i),
      min,
      max,
      // ECharts labels the ends with `precision` decimals (default 0, which
      // reads 0.4 to 0.65 as 0 to 1): two significant digits of the span.
      precision: Math.max(0, 1 - Math.floor(Math.log10(max - min))),
      calculable: true,
      orient: "vertical",
      itemHeight: COLOR_SCALE_LENGTH,
      right: 10,
      top,
      inRange: { color: isReversed ? [...colors].reverse() : colors },
      text: [config.color_title ?? config.color, ""]
    };
  }
  function pointTooltip(config, named, xName, yName, time) {
    return (params) => {
      const p = params;
      const value = Array.isArray(p.value) ? p.value : [];
      const x = time && typeof value[0] === "number" ? new Date(value[0]).toISOString().slice(0, 19).replace("T", " ") : formatNumber(value[0]);
      const lines = [
        ...config.hover && p.name ? [`<b>${escapeHtml(p.name)}</b>`] : [],
        ...named && p.seriesName ? [`${p.marker ?? ""}${escapeHtml(p.seriesName)}`] : [],
        `${escapeHtml(xName)}: ${escapeHtml(x)}`,
        `${escapeHtml(yName)}: ${escapeHtml(formatNumber(value[1]))}`,
        ...config.color ? [`${escapeHtml(config.color)}: ${escapeHtml(formatNumber(value[2]))}`] : [],
        ...config.size ? [`${escapeHtml(config.size)}: ${escapeHtml(formatNumber(value[config.color ? 3 : 2]))}`] : []
      ];
      return lines.join("<br/>");
    };
  }

  // src/charts/pairs/config.ts
  var PAIRS_CHART_CONFIG_MEMBERS = /* @__PURE__ */ membersOf(PAIRS_DEFAULTS);
  var ASSOCIATION_SYMBOLS = Object.freeze({
    pearson: "r",
    spearman: "\u03C1",
    kendall: "\u03C4",
    eta: "\u03B7",
    cramer: "V"
  });
  var DEFAULT_PAIRS_POINT_SIZE = PAIRS_DEFAULTS.point_size;
  var PAIRS_CELL_GAP = 10;
  var PAIRS_NAME_ID = "rtemis-pairs-name-";
  var PAIRS_ASSOCIATION_ID = "rtemis-pairs-association-";
  var PAIRS_NAME_ROOM = 1.35;
  var PAIRS_COUNTS_ID = "rtemis-pairs-counts-";
  var COUNT_ALPHA = [0, 0.6];
  var PAIRS_CATEGORY_WIDTH = 72;
  var PAIRS_LARGE_POINTS = 2e4;
  var ALL_ROWS = "All rows";
  function associationText(association) {
    return `${ASSOCIATION_SYMBOLS[association.statistic]} = ${associationValue(association.value)}`;
  }
  function associationValue(value) {
    if (value === null || !Number.isFinite(value)) return "NA";
    const text = value.toFixed(2);
    return Number(text) === 0 ? "0.00" : text;
  }
  function buildPairsOption(data, config, appearance = {}) {
    const variables = asArray(config.variables);
    const k = variables.length;
    if (k < 2) {
      throw new Error("A pairs chart needs `variables` set to two or more columns.");
    }
    const mirror = (config.upper_panel ?? PAIRS_DEFAULTS.upper_panel) === "mirror";
    const columns = variables.map((name) => column(data.columns, name, "variables"));
    const levels = variables.map((name) => levelsOf(data, name) ?? null);
    const values = columns.map((cells, i) => {
      const categories = levels[i];
      if (!categories) return cells.map((v) => numberOrNull(v));
      const index = new Map(categories.map((level, j) => [level, j]));
      return cells.map(
        (v) => v === null || v === void 0 ? null : index.get(categoryText(v)) ?? null
      );
    });
    const rowGroups = config.group ? column(data.columns, config.group, "group").map(
      (v) => v === null || v === void 0 ? null : categoryText(v)
    ) : null;
    const groups = rowGroups ? distinct(
      rowGroups.filter((v) => v !== null),
      levelsOf(data, config.group)
    ) : null;
    const names = groups ?? [ALL_ROWS];
    const rowsOf = names.map(
      (name) => values[0].flatMap(
        (_, row) => rowGroups === null || rowGroups[row] === name ? [row] : []
      )
    );
    const drawn = rowsOf.reduce((sum, rows) => sum + rows.length, 0);
    const alpha = config.point_alpha ?? autoAlpha(drawn);
    const size = config.point_size ?? PAIRS_DEFAULTS.point_size;
    const pad = config.pad ?? PAIRS_DEFAULTS.pad;
    const everyRow = levels.some((l) => l !== null);
    const limits = values.map(
      (v, i) => levels[i] ? null : calcLimits(everyRow ? v : rowsOf.flatMap((rows) => rows.map((row) => v[row])), pad)
    );
    const densities = new Map(data.densities.map((d) => [d.variable, d.samples]));
    const associations = new Map(
      (data.associations ?? []).map((a) => [JSON.stringify(a.variables), a])
    );
    const margin = (side) => config[`margin_${side}`] ?? DEFAULT_MARGIN;
    const margins = {
      top: margin("top"),
      right: margin("right"),
      bottom: margin("bottom"),
      left: margin("left"),
      outerBoundsMode: "none"
    };
    const grid = [withAutoTop(margins, config.margin_top == null)];
    const xAxis = [];
    const yAxis = [];
    const points = [];
    const curves = [];
    const texts = [];
    const summaries = [];
    const visualMap = [];
    const mark = groups ? { color: appearance.neutral ?? SIGN_COLORS.neutral } : {};
    const axisOf = (i, index, outer, position) => {
      const categories = levels[i];
      return withGridlines(
        categories ? categoryAxis(index, categories, outer, position) : valueAxis(index, limits[i] ?? null, outer, position),
        position === "bottom" ? config.show_x_grid : config.show_y_grid
      );
    };
    const numeric = levels.filter((l) => l === null).length;
    const scatterplots = numeric * (numeric - 1) / 2 * (mirror ? 2 : 1);
    const large = scatterplots * rowsOf.reduce((sum, rows) => sum + rows.length, 0) > PAIRS_LARGE_POINTS;
    for (let r = 0; r < k; r++) {
      for (let c = 0; c < k; c++) {
        const index = r * k + c;
        const axes = { xAxisIndex: index, yAxisIndex: index };
        const x = variables[c];
        const y = variables[r];
        grid.push({
          left: `${100 * c / k}%`,
          top: `${100 * r / k}%`,
          width: `${90 / k}%`,
          height: `${90 / k}%`,
          show: true,
          outerBoundsMode: "none"
        });
        if (c > r && !mirror) {
          xAxis.push(hiddenAxis(index, 0, 1));
          yAxis.push(hiddenAxis(index, 0, 1));
          const association = associations.get(JSON.stringify([y, x]));
          if (!association) {
            throw new Error(`The data holds no association of '${y}' and '${x}'.`);
          }
          texts.push(textSeries(`${PAIRS_ASSOCIATION_ID}${index}`, axes, [0.5, 0.5], association));
          continue;
        }
        xAxis.push(axisOf(c, index, r === k - 1, "bottom"));
        const own = levels[c];
        if (r === c && own) {
          const counts = countOf(values[c], own.length);
          const total = counts.reduce((sum, n) => sum + n, 0);
          const peak = Math.max(0, ...counts);
          yAxis.push(hiddenAxis(index, 0, peak > 0 ? peak * PAIRS_NAME_ROOM : 1));
          summaries.push({
            type: "bar",
            name: ALL_ROWS,
            ...axes,
            barWidth: "70%",
            itemStyle: { ...mark, opacity: 0.6 },
            data: counts,
            tooltip: { formatter: countTooltip([x], [own], total) }
          });
          texts.push({
            ...textSeries(
              `${PAIRS_NAME_ID}${index}`,
              axes,
              [0, peak > 0 ? peak * PAIRS_NAME_ROOM : 1],
              null
            ),
            label: { show: true, position: [6, 6], formatter: escapeFormatter(x) }
          });
          continue;
        }
        if (r === c) {
          const samples2 = densities.get(x) ?? [];
          const peak = Math.max(0, ...samples2.flatMap((s) => s.y));
          yAxis.push(hiddenAxis(index, 0, peak > 0 ? peak * PAIRS_NAME_ROOM : 1));
          for (const s of samples2) {
            curves.push({
              type: "line",
              name: groups ? s.name : ALL_ROWS,
              ...axes,
              symbol: "circle",
              showSymbol: false,
              silent: true,
              lineStyle: { width: 1.5 },
              areaStyle: { opacity: 0.25 },
              data: s.x.map((v, i) => [v, s.y[i]])
            });
          }
          const lim = limits[c];
          texts.push({
            ...textSeries(
              `${PAIRS_NAME_ID}${index}`,
              axes,
              [lim ? lim[0] : 0, peak > 0 ? peak * PAIRS_NAME_ROOM : 1],
              null
            ),
            label: { show: true, position: [6, 6], formatter: escapeFormatter(x) }
          });
          continue;
        }
        const outer = r > 0 ? c === 0 : c === k - 1;
        yAxis.push(axisOf(r, index, outer, r > 0 ? "left" : "right"));
        const across = levels[r];
        if (own && across) {
          const counts = countTable(values[c], values[r], own, across);
          const id = `${PAIRS_COUNTS_ID}${index}`;
          summaries.push({
            type: "heatmap",
            // ECharts draws every cell again at each render, and fades each new label in.
            animation: false,
            id,
            name: ALL_ROWS,
            ...axes,
            itemStyle: { ...mark },
            label: { show: true, formatter: countLabel },
            data: counts,
            tooltip: { formatter: countTooltip([x, y], [own, across], null) }
          });
          visualMap.push({
            type: "continuous",
            show: false,
            seriesId: id,
            dimension: 2,
            min: 0,
            max: Math.max(1, ...counts.map((cell) => cell[2])),
            // `colorAlpha` shades the cell alone; `opacity` would fade its count too.
            inRange: { colorAlpha: [...COUNT_ALPHA] }
          });
          continue;
        }
        if (own || across) {
          const vertical = own !== null;
          summaries.push(
            ...boxSeries(
              values[vertical ? c : r],
              values[vertical ? r : c],
              own ?? across,
              { vertical, axes, mark, size, names: vertical ? [x, y] : [y, x] }
            )
          );
          continue;
        }
        names.forEach((name, g) => {
          points.push({
            type: "scatter",
            name,
            ...axes,
            datasetIndex: g,
            encode: { x: `v${c}`, y: `v${r}`, tooltip: [`v${c}`, `v${r}`] },
            symbolSize: size,
            itemStyle: { opacity: alpha },
            ...large ? { large: true, largeThreshold: 0 } : {},
            tooltip: { formatter: pointTooltip2(c, r, x, y, groups !== null) }
          });
        });
      }
    }
    const palette = asArray(config.palette);
    const colors = palette.length > 0 ? palette : appearance.palette;
    const dataset = rowsOf.map((rows) => ({
      dimensions: variables.map((_, i) => ({ name: `v${i}`, type: "number" })),
      source: rows.map((row) => values.map((v, i) => levels[i] ? null : v[row]))
    }));
    return {
      ...config.title ? { title: { text: config.title } } : {},
      ...colors && colors.length > 0 ? { color: [...colors] } : {},
      tooltip: { trigger: "item" },
      ...groups ? { legend: { data: groups, itemStyle: { opacity: 1 } } } : {},
      dataset,
      grid,
      xAxis,
      yAxis,
      ...visualMap.length > 0 ? { visualMap } : {},
      series: [...points, ...curves, ...summaries, ...texts],
      ...progressive([...points, ...dataset]),
      ...appearance.animation === void 0 ? {} : { animation: appearance.animation }
    };
  }
  function countOf(values, categories) {
    const counts = new Array(categories).fill(0);
    for (const v of values) if (v !== null) counts[v] = counts[v] + 1;
    return counts;
  }
  function countTable(x, y, own, across) {
    const cells = across.flatMap((_, j) => own.map((__, i) => [i, j, 0]));
    x.forEach((i, row) => {
      const j = y[row] ?? null;
      if (i === null || j === null) return;
      cells[j * own.length + i][2] += 1;
    });
    return cells;
  }
  function countLabel(params) {
    return formatCount(params.value[2]);
  }
  var formatCount = (n) => n.toLocaleString("en-US");
  function boxSeries(category, value, categories, options) {
    const samples2 = categories.map(() => []);
    category.forEach((j, row) => {
      const v = value[row] ?? null;
      if (j !== null && v !== null) samples2[j]?.push(v);
    });
    const boxes = samples2.map((sample) => boxplotStats(sample));
    const [group, name] = options.names;
    const color = options.mark.color;
    const outliers = samples2.flatMap(
      (sample, j) => sample.filter((_, i) => boxes[j]?.outlier[i]).map((v) => options.vertical ? [j, v] : [v, j])
    );
    return [
      {
        type: "boxplot",
        name: ALL_ROWS,
        ...options.axes,
        boxWidth: ["20%", "60%"],
        itemStyle: { color: "transparent", ...color ? { borderColor: color } : {} },
        data: boxes.map((box) => box ? [...box.stats] : []),
        tooltip: {
          formatter: (params) => {
            const j = params.dataIndex;
            const [low, q1, median, q3, high] = boxes[j]?.stats ?? [];
            return [
              `${escapeHtml(group)}: ${escapeHtml(categories[j])}`,
              `<b>${escapeHtml(name)}</b>`,
              `Upper whisker: ${formatNumber(high)}`,
              `Q3: ${formatNumber(q3)}`,
              `Median: ${formatNumber(median)}`,
              `Q1: ${formatNumber(q1)}`,
              `Lower whisker: ${formatNumber(low)}`,
              `n = ${formatCount(samples2[j]?.length ?? 0)}`
            ].join("<br/>");
          }
        }
      },
      ...outliers.length > 0 ? [
        {
          type: "scatter",
          name: ALL_ROWS,
          ...options.axes,
          symbolSize: options.size,
          itemStyle: { ...options.mark },
          data: outliers,
          tooltip: {
            formatter: (params) => {
              const at = params.value;
              const [j, v] = options.vertical ? at : [at[1], at[0]];
              return `${escapeHtml(group)}: ${escapeHtml(categories[j])}<br/>${escapeHtml(name)}: ${formatNumber(v)}`;
            }
          }
        }
      ] : []
    ];
  }
  function countTooltip(names, categories, total) {
    return (params) => {
      const p = params;
      const at = Array.isArray(p.value) ? p.value : [p.dataIndex, p.value];
      const n = at[at.length - 1];
      const share = total ? ` (${(100 * n / total).toFixed(1)}%)` : "";
      return [
        ...names.map(
          (name, i) => `${escapeHtml(name)}: ${escapeHtml(categories[i]?.[at[i]])}`
        ),
        `n = ${formatCount(n)}${share}`
      ].join("<br/>");
    };
  }
  function hiddenAxis(index, min, max) {
    return { type: "value", gridIndex: index + 1, min, max, show: false };
  }
  function valueAxis(index, limits, outer, position) {
    return {
      type: "value",
      gridIndex: index + 1,
      position,
      scale: true,
      splitNumber: 3,
      ...limits && limits[0] < limits[1] ? { min: limits[0], max: limits[1] } : {},
      axisLine: { show: false, onZero: false },
      ...outer ? {} : { axisTick: { show: false } },
      axisLabel: { show: outer, hideOverlap: true, formatter: tickText },
      splitLine: { showMinLine: false, showMaxLine: false }
    };
  }
  function categoryAxis(index, categories, outer, position) {
    return {
      type: "category",
      gridIndex: index + 1,
      position,
      data: [...categories],
      ...position === "bottom" ? {} : { inverse: true },
      axisLine: { show: false, onZero: false },
      axisTick: { show: false },
      axisLabel: { show: outer, width: PAIRS_CATEGORY_WIDTH, overflow: "truncate" },
      splitLine: { show: false }
    };
  }
  function tickText(value) {
    const magnitude = Math.abs(value);
    return magnitude >= 1e5 || magnitude > 0 && magnitude < 1e-3 ? value.toExponential().replace("e+", "e") : value.toLocaleString("en-US", { maximumFractionDigits: 6 });
  }
  function textSeries(id, axes, at, association) {
    return {
      type: "scatter",
      // ECharts fades a new label in, which leaves the cell empty at first.
      animation: false,
      id,
      ...axes,
      symbolSize: 1,
      itemStyle: { color: "transparent", opacity: 1 },
      emphasis: { disabled: true },
      z: 3,
      data: [{ value: at, ...association ? { association } : {} }],
      ...association ? {
        label: {
          show: true,
          position: "inside",
          formatter: escapeFormatter(associationText(association))
        },
        tooltip: { formatter: associationTooltip(association) }
      } : { silent: true }
    };
  }
  function escapeFormatter(text) {
    return () => text;
  }
  function pointTooltip2(c, r, x, y, grouped) {
    return (params) => {
      const p = params;
      const row = Array.isArray(p.value) ? p.value : [];
      return [
        ...grouped ? [`${p.marker ?? ""}${escapeHtml(p.seriesName)}`] : [],
        `${escapeHtml(x)}: ${escapeHtml(formatNumber(row[c]))}`,
        `${escapeHtml(y)}: ${escapeHtml(formatNumber(row[r]))}`
      ].join("<br/>");
    };
  }
  var STATISTIC_NAMES = Object.freeze({
    pearson: "Pearson correlation",
    spearman: "Spearman correlation",
    kendall: "Kendall correlation",
    eta: "Correlation ratio",
    cramer: "Cram\xE9r's V"
  });
  function associationTooltip(association) {
    const symbol = ASSOCIATION_SYMBOLS[association.statistic];
    const line = (name, value, n) => `${escapeHtml(name)}: ${symbol} = ${associationValue(value)}, n = ${n}`;
    return () => [
      `<b>${association.variables.map(escapeHtml).join(", ")}</b>`,
      STATISTIC_NAMES[association.statistic],
      line(ALL_ROWS, association.value, association.n),
      ...(association.groups ?? []).map((g) => line(g.name, g.value, g.n))
    ].join("<br/>");
  }

  // src/charts/histogram/fit.ts
  var LABEL_SPACE = 8;
  var UNITS = [
    { start: "-01-01T00:00:00.000Z", sample: "0000" },
    { start: "-01T00:00:00.000Z", sample: "MMM" },
    { start: "T00:00:00.000Z", sample: "MMM 00" },
    { start: ":00.000Z", sample: "00:00" },
    { start: ".000Z", sample: "00:00:00" },
    { start: "Z", sample: "00:00:00 000" }
  ];
  function labeledEdges(edges, position, width) {
    const units = edges.map((edge) => {
      const iso = new Date(edge).toISOString();
      return UNITS.findIndex(({ start }) => iso.endsWith(start));
    });
    const placed = [];
    UNITS.forEach(({ sample }, unit) => {
      if (!units.includes(unit)) return;
      const half = width(sample) / 2;
      edges.forEach((edge, i) => {
        if (units[i] !== unit) return;
        const at = position(edge);
        if (placed.every((p) => Math.abs(p.at - at) >= p.half + half + LABEL_SPACE)) {
          placed.push({ edge, at, half });
        }
      });
    });
    return placed.map((p) => p.edge).sort((a, b) => a - b);
  }
  function roundInterval(span, splitNumber) {
    const raw = span / splitNumber;
    const power = 10 ** Math.floor(Math.log10(raw));
    const f = raw / power;
    return (f < 1.5 ? 1 : f < 2.5 ? 2 : f < 4 ? 3 : f < 7 ? 5 : 10) * power;
  }
  var MOST_INTERVALS = 1.5;
  function edgeInterval(edges, span, splitNumber) {
    const first = edges[0];
    const width = Number(((edges.at(-1) - first) / (edges.length - 1)).toPrecision(12));
    const isMultiple = (value) => Math.abs(value / width - Math.round(value / width)) < 1e-6 * Math.max(1, Math.abs(value / width));
    const isRegular = edges.every((edge, i) => Math.abs(edge - first - i * width) < 1e-6 * width);
    if (!isRegular || !isMultiple(first) || !(span >= width)) return null;
    const natural = roundInterval(span, splitNumber);
    if (natural > width / 2 && isMultiple(natural)) return Number(natural.toPrecision(12));
    for (let power = 1; ; power *= 10) {
      for (const step of [1, 2, 5]) {
        const interval = Number((width * step * power).toPrecision(12));
        if (span / interval <= splitNumber * MOST_INTERVALS) return interval;
      }
    }
  }
  function xValues(series) {
    const data = series.data ?? [];
    return series.renderItem === HISTOGRAM ? [...data.map((d) => d[0]), data.at(-1)?.[1]] : data.map((d) => d[0]);
  }
  function fitBinTicks(chart, context) {
    const source = context?.option;
    if (typeof chart?.getModel !== "function" || !source) return;
    const series = [].concat(source.series ?? []);
    if (!series.some((s) => s?.renderItem === HISTOGRAM)) return;
    const defined = [].concat(source.xAxis ?? []);
    const axes = [];
    let changed = false;
    chart.getModel().eachComponent("xAxis", (model) => {
      const index = model.componentIndex;
      const own = series.filter((s) => (s.xAxisIndex ?? 0) === index);
      const bars = own.find((s) => s.renderItem === HISTOGRAM);
      const { axis } = model;
      const set = defined[index] ?? {};
      axes[index] = {};
      if (!bars || !axis) return;
      const edges = xValues(bars);
      const [low, high] = axis.scale.getExtent();
      if (axis.type === "time") {
        if (!set.axisTick?.customValues) return;
        const visible = edges.filter((edge) => edge >= low && edge <= high);
        const label = model.getModel("axisLabel");
        const labeled = labeledEdges(
          visible,
          (edge) => axis.dataToCoord(edge),
          (text) => label.getTextRect(text).width
        );
        const values = labeled.length ? labeled : null;
        if (String(label.get("customValues") ?? null) === String(values)) return;
        changed = true;
        axes[index] = {
          axisLabel: { customValues: values, showMinLabel: values !== null },
          axisTick: { customValues: values && edges }
        };
      } else if (axis.type === "value") {
        const ticks = [set.interval, set.minInterval, set.maxInterval, set.axisLabel?.customValues];
        if (ticks.some((v) => v !== void 0 && v !== null)) return;
        const [least, most] = extent(own.flatMap(xValues));
        const span = Math.min(high, most) - Math.max(low, least);
        const interval = edgeInterval(edges, span, model.get("splitNumber") ?? 5);
        if ((model.get("minInterval") ?? null) === interval) return;
        changed = true;
        axes[index] = { minInterval: interval, maxInterval: interval };
      }
    });
    if (changed) chart.setOption({ xAxis: axes });
  }

  // src/layout/axes.ts
  function fitEndpointLabels(chart, context) {
    const source = context?.option;
    if (typeof chart?.getModel !== "function" || !source) return false;
    fitBinTicks(chart, context);
    const update = {};
    for (const type of ["xAxis", "yAxis"]) {
      const defined = [].concat(source[type] ?? []);
      const axes = [];
      let changed = false;
      chart.getModel().eachComponent(type, (model) => {
        const label = defined[model.componentIndex]?.axisLabel || {};
        const scale = model.axis?.scale;
        const next = {};
        const interval = scale?.getConfig?.()?.interval ?? scale?.getInterval?.();
        if (model.axis?.type === "value" && Number.isFinite(interval)) {
          const extent3 = scale.getExtent();
          const onTick = (v) => interval > 0 && Math.abs(v / interval - Math.round(v / interval)) < 1e-6;
          if (label.showMinLabel === void 0) next.showMinLabel = onTick(extent3[0]);
          if (label.showMaxLabel === void 0) next.showMaxLabel = onTick(extent3[1]);
          const current = model.get("axisLabel");
          if (Object.keys(next).some((k) => current?.[k] !== next[k])) changed = true;
        }
        axes[model.componentIndex] = Object.keys(next).length ? { axisLabel: next } : {};
      });
      if (changed) update[type] = axes;
    }
    const isChanged = Object.keys(update).length > 0;
    if (isChanged) chart.setOption(update);
    return isChanged;
  }
  var TIME_INTERVAL_WIDTH = 60;
  var TIME_SPLIT_NUMBER = 6;
  function fitTimeTicks(chart, context) {
    const source = context?.option;
    if (typeof chart?.getModel !== "function" || !source) return;
    const series = [].concat(source.series ?? []);
    if (series.some((s) => s?.renderItem === GANTT_BAR)) return;
    const defined = [].concat(source.xAxis ?? []);
    const axes = [];
    let changed = false;
    chart.getModel().eachComponent("xAxis", (model) => {
      const { axis } = model;
      const next = {};
      if (axis?.type === "time" && defined[model.componentIndex]?.splitNumber === void 0) {
        const [start, end] = axis.getExtent();
        const fitting = Math.floor(Math.abs(end - start) / TIME_INTERVAL_WIDTH);
        next.splitNumber = Math.max(1, Math.min(TIME_SPLIT_NUMBER, fitting));
        if (model.get("splitNumber") !== next.splitNumber) changed = true;
      }
      axes[model.componentIndex] = next;
    });
    if (changed) chart.setOption({ xAxis: axes });
  }
  var LABEL_SPACE2 = { xAxis: 4, yAxis: 2 };
  var VALUE_SPLIT_NUMBER = 5;
  function isCrowded(chart, model, kind) {
    const spans = [];
    chart.getViewOfComponentModel(model)?.group.traverse((el) => {
      if (el.type !== "text" || !String(el.anid).startsWith("label_")) return;
      const box = el.getBoundingRect().clone();
      box.applyTransform(el.getComputedTransform());
      const [start, length] = kind === "xAxis" ? [box.x, box.width] : [box.y, box.height];
      spans.push({ start, end: start + length, isShown: !el.ignore });
    });
    spans.sort((a, b) => a.start - b.start);
    if (kind === "yAxis" && spans.slice(1, -1).some((span) => !span.isShown)) return true;
    const shown = spans.filter((span) => span.isShown);
    return shown.some(
      ({ start }, i) => i > 0 && start - (shown[i - 1]?.end ?? start) < LABEL_SPACE2[kind]
    );
  }
  function fitValueTicks(chart, context) {
    const source = context?.option;
    if (typeof chart?.getModel !== "function" || !source) return;
    for (const kind of ["xAxis", "yAxis"]) {
      const axis = source[kind];
      if (!axis || Array.isArray(axis) || axis.type !== "value" || axis.show === false) continue;
      const label = axis.axisLabel ?? {};
      const isSet = [axis.splitNumber, axis.interval, label.customValues, label.rotate];
      if (isSet.some((v) => v !== void 0 && v !== null)) continue;
      const model = () => chart.getModel().getComponent(kind);
      for (let n = VALUE_SPLIT_NUMBER; n >= 1; n--) {
        if (model().get("splitNumber") !== n) {
          chart.setOption({ [kind]: { splitNumber: n } });
          fitEndpointLabels(chart, context);
        }
        if (!isCrowded(chart, model(), kind)) break;
      }
    }
  }
  var LEVEL_SPACE = 4;
  var LINE_SPACE = 2;
  var LABEL_SAMPLE = 200;
  var LABEL_MEMBERS = ["interval", "rotate", "customValues", "width", "overflow"];
  function turnedLine(height, angle) {
    return (height + LINE_SPACE) / Math.sin(angle * Math.PI / 180);
  }
  function measureLabels(echarts, model, { band, angle } = {
    band: Number.POSITIVE_INFINITY,
    angle: 90
  }) {
    const { scale } = model.axis;
    const font = model.getModel("axisLabel").getFont();
    const formatter = model.get(["axisLabel", "formatter"]);
    const height = echarts.format.getTextRect("Mg", font).height;
    const ticks = scale.getTicks();
    const step = band < turnedLine(height, angle) ? Math.ceil(ticks.length / LABEL_SAMPLE) : 1;
    const widths = ticks.filter((_, i) => i % step === 0).map((tick) => {
      const name = scale.getLabel(tick);
      const text = typeof formatter === "function" ? formatter(name, tick.value) : formatter?.replace("{value}", name) ?? name;
      return echarts.format.getTextRect(text, font).width;
    });
    const widest = widths.reduce((a, b) => Math.max(a, b), 0);
    return { widths, widest, height, isSample: step > 1 };
  }
  function placeLabels({ widths, widest, height, isSample }, band, angle) {
    const line = turnedLine(height, angle);
    const fits = (width, i) => i === 0 || (width + widths[i - 1]) / 2 + LEVEL_SPACE <= band;
    if (!isSample && widths.every(fits)) return { interval: 0, rotate: 0 };
    if (band >= line) return { interval: 0, rotate: angle };
    return { interval: "auto", rotate: widest > 2 * line ? angle : 0 };
  }
  function fitCategoryLabels(echarts, chart, context) {
    const source = context?.option;
    const defined = source?.xAxis;
    if (typeof chart?.getModel !== "function" || !defined || Array.isArray(defined)) return;
    if (defined.type !== "category" || defined.show === false) return;
    const label = defined.axisLabel ?? {};
    if (label.show === false || LABEL_MEMBERS.some((member) => label[member] != null)) return;
    const series = [].concat(source?.series ?? []);
    if (series.some((s) => s?.type === "heatmap")) return;
    const model = () => chart.getModel().getComponent("xAxis");
    const place = (interval2, rotate2) => {
      const { interval: atInterval, rotate: atRotate } = model().get("axisLabel");
      if ((atInterval ?? "auto") === interval2 && (atRotate ?? 0) === rotate2) return;
      chart.setOption({ xAxis: { axisLabel: { interval: interval2, rotate: rotate2 } } });
    };
    place("auto", 0);
    const { axis } = model();
    const band = axis.getBandWidth();
    const angle = defined.rtemisLabelAngle ?? CATEGORY_LABEL_ANGLE;
    const sizes = measureLabels(echarts, model(), { band, angle });
    const { interval, rotate } = placeLabels(sizes, band, angle);
    place(interval, rotate);
  }

  // src/charts/pairs/fit.ts
  var TEXT_SIZE = [8, 14];
  var LINE = 1.35;
  var TEXT_INSET = 6;
  var COUNT_SIZE = [8, 12];
  var LABEL_GAP2 = 4;
  var NAME_HEIGHT = 26;
  function fitPairs(echarts, chart, context) {
    const source = context.option;
    const k = Math.round(Math.sqrt(source.grid.length - 1));
    const area = chart.getModel().getComponent("grid", 0).coordinateSystem.getRect();
    let cell = placeCells(echarts, chart, k, area, source);
    cell = placeCells(echarts, chart, k, area, source);
    fitCategoryLabels2(echarts, chart);
    separateColumnLabels(echarts, chart);
    fitTexts(echarts, chart, source, cell);
  }
  function placeCells(echarts, chart, k, area, option) {
    fitEndpointLabels(chart, { option });
    fitCategoryLabels2(echarts, chart);
    const room = labelRoom(echarts, chart);
    const width = Math.max(1, (area.width - room.left - room.right - (k - 1) * PAIRS_CELL_GAP) / k);
    const height = Math.max(1, (area.height - room.bottom - (k - 1) * PAIRS_CELL_GAP) / k);
    const grid = [{}];
    for (let r = 0; r < k; r++) {
      for (let c = 0; c < k; c++) {
        grid.push({
          left: area.x + room.left + c * (width + PAIRS_CELL_GAP),
          top: area.y + r * (height + PAIRS_CELL_GAP),
          width,
          height
        });
      }
    }
    chart.setOption({ grid });
    return { width, height };
  }
  function fitCategoryLabels2(echarts, chart) {
    const update = { xAxis: [], yAxis: [] };
    for (const type of ["xAxis", "yAxis"]) {
      chart.getModel().eachComponent(type, (model) => {
        const axis = {};
        if (model.get("type") === "category" && model.get(["axisLabel", "show"])) {
          const font = model.getModel("axisLabel").getFont();
          const boxes = model.getCategories().map(
            (c) => echarts.format.getTextRect(c, font)
          );
          const [start, end] = model.axis.getExtent();
          const band = Math.max(1, Math.abs(end - start) / boxes.length);
          const level = type === "xAxis" && boxes.every((box) => box.width <= band - 4);
          const line = Math.max(...boxes.map((box) => box.height));
          axis.axisLabel = {
            ...type === "xAxis" ? { rotate: level ? 0 : 90 } : {},
            interval: level ? 0 : Math.ceil(line / band) - 1
          };
        }
        update[type]?.push(axis);
      });
    }
    chart.setOption(update);
  }
  function separateColumnLabels(echarts, chart) {
    const columns = [];
    const xAxis = [];
    chart.getModel().eachComponent("xAxis", (model) => {
      const numeric = model.get("type") === "value" && model.get(["axisLabel", "show"]);
      const index = xAxis.length;
      xAxis.push(numeric ? { axisLabel: { formatter: tickText } } : {});
      if (!numeric) return;
      const labels = model.axis.getViewLabels();
      if (model.get(["axisLabel", "showMaxLabel"]) === false) labels.pop();
      if (model.get(["axisLabel", "showMinLabel"]) === false) labels.shift();
      const first = labels[0];
      const last = labels[labels.length - 1];
      if (!first || !last) return;
      const font = model.getModel("axisLabel").getFont();
      const at = (value) => model.axis.toGlobalCoord(model.axis.dataToCoord(value));
      const half = (value) => echarts.format.getTextRect(tickText(value), font).width / 2;
      columns.push({
        index,
        last: last.tick.value,
        left: at(first.tick.value) - half(first.tick.value),
        right: at(last.tick.value) + half(last.tick.value)
      });
    });
    columns.forEach((column2, i) => {
      const next = columns[i + 1];
      if (!next || next.index !== column2.index + 1 || column2.right + LABEL_GAP2 <= next.left) return;
      const formatter = (value) => value === column2.last ? "" : tickText(value);
      xAxis[column2.index] = { axisLabel: { formatter } };
    });
    chart.setOption({ xAxis });
  }
  function labelRoom(echarts, chart) {
    const room = { left: 0, right: 0, bottom: 0 };
    for (const type of ["xAxis", "yAxis"]) {
      chart.getModel().eachComponent(type, (model) => {
        if (!model.get("show") || !model.get(["axisLabel", "show"])) return;
        const font = model.getModel("axisLabel").getFont();
        const gap = model.get(["axisLabel", "margin"]) ?? 8;
        const categories = model.get("type") === "category" ? model.getCategories() : null;
        const labels = categories ? categories.map((formattedLabel) => ({ formattedLabel })) : model.axis.getViewLabels();
        if (model.get(["axisLabel", "showMaxLabel"]) === false) labels.pop();
        if (model.get(["axisLabel", "showMinLabel"]) === false) labels.shift();
        for (const { formattedLabel } of labels) {
          const box = echarts.format.getTextRect(formattedLabel, font);
          const side = model.get("position");
          const level = type === "xAxis" && model.get(["axisLabel", "rotate"]) !== 90;
          const length = categories ? Math.min(box.width, PAIRS_CATEGORY_WIDTH) : box.width;
          const extent3 = (level ? box.height : length) + gap;
          room[side] = Math.max(room[side], Math.ceil(extent3));
        }
      });
    }
    return room;
  }
  function fitTexts(echarts, chart, source, cell) {
    const text = chart.getModel().getModel("textStyle");
    const color = text.getShallow("color") || "#333";
    const family = text.getShallow("fontFamily") || "sans-serif";
    const room = { width: cell.width - 2 * TEXT_INSET, height: cell.height - 2 * TEXT_INSET };
    const width = (t, size) => echarts.format.getTextRect(t, `${size}px ${family}`).width;
    const colors = /* @__PURE__ */ new Map();
    chart.getModel().eachSeries((model) => {
      if (!colors.has(model.name)) {
        colors.set(model.name, model.getData().getVisual("style")?.fill);
      }
    });
    const all = source.series;
    const cells = all.filter((s) => String(s.id ?? "").startsWith(PAIRS_ASSOCIATION_ID));
    const layout2 = associationLayout(
      cells.map((s) => s.data[0].association),
      room,
      width
    );
    const series = cells.map((s) => ({
      id: s.id,
      label: associationLabel(s.data[0].association, layout2, color, colors)
    }));
    const yAxis = source.yAxis.map(() => ({}));
    for (const s of all) {
      if (!String(s.id ?? "").startsWith(PAIRS_COUNTS_ID)) continue;
      const own = source.xAxis[s.xAxisIndex].data.length;
      const across = source.yAxis[s.yAxisIndex].data.length;
      const counts = s.data.map((d) => s.label.formatter({ value: d }));
      const size = countSize(
        counts,
        { width: cell.width / own, height: cell.height / across },
        width
      );
      series.push({ id: s.id, label: size === null ? { show: false } : { color, fontSize: size } });
    }
    const nameRoom = Math.min(NAME_HEIGHT, cell.height / 2);
    for (const s of all) {
      if (!String(s.id ?? "").startsWith(PAIRS_NAME_ID)) continue;
      const categories = source.xAxis[s.xAxisIndex].data;
      const peak = source.yAxis[s.yAxisIndex].max / PAIRS_NAME_ROOM;
      const max = peak * cell.height / (cell.height - nameRoom);
      yAxis[s.yAxisIndex] = { max };
      series.push({
        id: s.id,
        data: [{ value: [s.data[0].value[0], max] }],
        label: {
          color,
          width: Math.max(1, room.width),
          overflow: "truncate",
          // The first category's point is at the middle of its band.
          ...categories ? { position: [6 - cell.width / (2 * categories.length), 6] } : {}
        }
      });
    }
    chart.setOption({ yAxis, series });
  }
  function countSize(counts, cell, measure) {
    const [smallest, largest] = COUNT_SIZE;
    for (let size = largest; size >= smallest; size--) {
      if (size * 1.2 <= cell.height && counts.every((t) => measure(t, size) <= cell.width - 4)) {
        return size;
      }
    }
    return null;
  }
  function overallText(association, symbol) {
    return symbol ? associationText(association) : associationValue(association.value);
  }
  function associationLines(association, groups) {
    if (groups === "none") return [];
    return (association.groups ?? []).map(
      (g) => groups === "named" ? `${g.name} ${associationValue(g.value)}` : associationValue(g.value)
    );
  }
  function associationLayout(associations, room, measure) {
    const [smallest, largest] = TEXT_SIZE;
    const layouts = [
      { groups: "named", symbol: true },
      { groups: "values", symbol: true },
      { groups: "none", symbol: true },
      { groups: "none", symbol: false }
    ];
    for (const layout2 of layouts) {
      const cells = associations.map((a) => [
        overallText(a, layout2.symbol),
        ...associationLines(a, layout2.groups)
      ]);
      const height = LINE * Math.max(0, ...cells.map((lines) => lines.length));
      for (let size = largest; size >= smallest; size--) {
        if (height * size <= room.height && cells.every((lines) => lines.every((line) => measure(line, size) <= room.width))) {
          return { ...layout2, size };
        }
      }
    }
    return { groups: "none", symbol: false, size: smallest };
  }
  function associationLabel(association, layout2, color, colors) {
    const style = (fill2) => ({
      color: fill2,
      fontSize: layout2.size,
      lineHeight: layout2.size * LINE
    });
    const rich = { overall: style(color) };
    const segment = (name, t) => `{${name}|${t.replaceAll("}", "")}}`;
    const lines = associationLines(association, layout2.groups).map((line, i) => {
      rich[`g${i}`] = style(colors.get(association.groups?.[i]?.name ?? "") ?? color);
      return segment(`g${i}`, line);
    });
    const text = [segment("overall", overallText(association, layout2.symbol)), ...lines].join("\n");
    return { rich, formatter: () => text };
  }

  // src/charts/pie/fit.ts
  function fitPieLabels(echarts, chart, context) {
    const definitions = context.option.series;
    const source = Array.isArray(definitions) ? definitions : [definitions];
    const updates = source.map((definition, index) => {
      if (definition?.type !== "pie" || definition.label?.alignTo !== "edge") return {};
      const model = chart.getModel().getSeriesByIndex(index);
      const data = model.getData();
      const rect = data.getLayout("viewRect");
      const px = (value, extent3) => typeof value === "string" && value.endsWith("%") ? Number.parseFloat(value) * extent3 / 100 : +value || 0;
      const base = Math.min(rect.width, rect.height) / 2;
      const radii = Array.isArray(definition.radius) ? definition.radius : [0, definition.radius ?? "75%"];
      const outer = px(radii[1], base);
      const inner = px(radii[0], base);
      let band = 0;
      for (let i = 0; i < data.count(); i++) {
        const label = data.getItemModel(i).getModel("label");
        if (label.get("show") === false || !["outer", "outside"].includes(label.get("position"))) {
          continue;
        }
        const line = data.getItemModel(i).getModel("labelLine");
        const width = echarts.format.getTextRect(data.getName(i), label.getFont()).width;
        band = Math.max(
          band,
          width + px(label.get("edgeDistance"), rect.width) + px(line.get("length"), rect.width) + px(line.get("length2"), rect.width) + (label.get("distanceToLabelLine") || 0) + 4
        );
      }
      const radius = Math.min(outer, Math.max(10, rect.width / 2 - band));
      return { radius: [outer ? inner * radius / outer : 0, radius] };
    });
    if (updates.some((update) => "radius" in update)) chart.setOption({ series: updates });
  }

  // src/charts/radar/config.ts
  var RADAR_CHART_CONFIG_MEMBERS = /* @__PURE__ */ membersOf(RADAR_DEFAULTS);
  var RADAR_ALL_ROWS = "All rows";
  var summary = (values, how) => {
    if (how === "sum") return values.reduce((a, b) => a + b, 0);
    if (how === "mean") return values.reduce((a, b) => a + b, 0) / values.length;
    const sorted = [...values].sort((a, b) => a - b);
    const mid = Math.floor(sorted.length / 2);
    return sorted.length % 2 === 1 ? sorted[mid] : (sorted[mid - 1] + sorted[mid]) / 2;
  };
  function radarSeries(data, config) {
    const indicators = asArray(config.indicators);
    if (indicators.length < 2) {
      throw new Error("A radar chart needs at least two columns in the config member 'indicators'.");
    }
    const columns = indicators.map((name) => column(data.columns, name, "indicators"));
    const n = columns[0]?.length ?? 0;
    const groupName = config.group;
    const groups = groupName ? textColumn(data, groupName, "group") : null;
    const names = groups ? distinct(groups, levelsOf(data, groupName)) : n > 0 ? [RADAR_ALL_ROWS] : [];
    const rowsOf = new Map(names.map((name) => [name, []]));
    for (let i = 0; i < n; i++) {
      const name = groups ? groups[i] : RADAR_ALL_ROWS;
      if (typeof name === "string") rowsOf.get(name)?.push(i);
    }
    const aggregate = config.aggregate ?? RADAR_DEFAULTS.aggregate;
    return names.map((name) => {
      const rows = rowsOf.get(name);
      if (aggregate === "none" && rows.length > 1) {
        throw new Error(
          `Rows ${rows[0] + 1} and ${rows[1] + 1} both belong to series '${name}', which is one polygon. Set the config member 'aggregate' to sum, mean, or median to combine them${groupName ? "" : ", or set 'group'"}.`
        );
      }
      const values = indicators.map((indicator, j) => {
        const finite2 = [];
        for (const i of rows) {
          const v = columns[j][i];
          if (typeof v === "number" && Number.isFinite(v)) finite2.push(v);
          else if (aggregate === "none") {
            throw new Error(
              `Column '${indicator}' (config member 'indicators') must hold a finite number; row ${i + 1} holds '${String(v)}'.`
            );
          }
        }
        if (finite2.length === 0) {
          throw new Error(
            `Series '${name}' has no finite value in column '${indicator}' (config member 'indicators').`
          );
        }
        return aggregate === "none" ? finite2[0] : summary(finite2, aggregate);
      });
      return { name, values };
    });
  }
  function buildRadarOption(data, config, appearance = {}) {
    const series = radarSeries(data, config);
    const indicators = asArray(config.indicators);
    const own = asArray(config.palette);
    const palette = own.length > 0 ? own : appearance.palette ?? [];
    const color = (i) => palette.length > 0 ? palette[i % palette.length] : void 0;
    const indicator = indicators.map((name, j) => {
      const values = series.map((s) => s.values[j]);
      const max = Math.max(...values);
      const min = Math.min(...values);
      return { name, max: max > 0 ? max : 1, ...min < 0 ? { min } : { min: 0 } };
    });
    return {
      ...config.title ? { title: { text: config.title } } : {},
      tooltip: { trigger: "item", valueFormatter: tooltipValue },
      ...series.length > 1 ? { legend: { data: series.map((s) => s.name) } } : {},
      // A legend or title above the chart lowers and narrows the radar so the
      // top indicator's name stays clear of them.
      radar: series.length > 1 || config.title ? {
        center: ["50%", "56%"],
        radius: "62%",
        indicator,
        splitArea: { areaStyle: { opacity: 0.25 } }
      } : { radius: "68%", indicator, splitArea: { areaStyle: { opacity: 0.25 } } },
      series: [
        {
          type: "radar",
          data: series.map((s, i) => {
            const c = color(i);
            return {
              name: s.name,
              value: [...s.values],
              areaStyle: { opacity: config.area_opacity ?? RADAR_DEFAULTS.area_opacity },
              lineStyle: {
                ...c ? { color: c } : {},
                width: config.line_width ?? RADAR_DEFAULTS.line_width
              },
              ...c ? { itemStyle: { color: c } } : {}
            };
          })
        }
      ]
    };
  }

  // src/charts/sankey/config.ts
  var SANKEY_CHART_CONFIG_MEMBERS = /* @__PURE__ */ membersOf(SANKEY_DEFAULTS);
  function sankeyLinks(data, config) {
    const sourceName = config.source ?? SANKEY_DEFAULTS.source;
    const valueName = config.value ?? SANKEY_DEFAULTS.value;
    const sources = completeText(data, sourceName, "source", "a node");
    const targets = completeText(data, config.target ?? SANKEY_DEFAULTS.target, "target", "a node");
    const values = column(data.columns, valueName, "value");
    const sums = /* @__PURE__ */ new Map();
    sources.forEach((source, i) => {
      const target = targets[i];
      const v = values[i];
      if (typeof v !== "number" || !Number.isFinite(v) || v < 0) {
        throw new Error(
          `Column '${valueName}' (config member 'value') must hold a finite, nonnegative number in every row; row ${i + 1} holds '${String(v)}'.`
        );
      }
      const key = JSON.stringify([source, target]);
      const link = sums.get(key);
      sums.set(key, { source, target, value: (link?.value ?? 0) + v });
    });
    const links = [...sums.values()];
    const cycle = findCycle(links);
    if (cycle) {
      throw new Error(`A Sankey diagram's links must not form a cycle; ${cycle.join(" \u2192 ")} is one.`);
    }
    return links;
  }
  function findCycle(links) {
    const next = /* @__PURE__ */ new Map();
    for (const { source, target } of links) next.set(source, [...next.get(source) ?? [], target]);
    const state = /* @__PURE__ */ new Map();
    const path = [];
    const visit = (node) => {
      state.set(node, "open");
      path.push(node);
      for (const to of next.get(node) ?? []) {
        if (state.get(to) === "open") return [...path.slice(path.indexOf(to)), to];
        if (!state.has(to)) {
          const found = visit(to);
          if (found) return found;
        }
      }
      path.pop();
      state.set(node, "done");
      return null;
    };
    for (const node of next.keys()) {
      if (!state.has(node)) {
        const found = visit(node);
        if (found) return found;
      }
    }
    return null;
  }
  function buildSankeyOption(data, config, appearance = {}) {
    const links = sankeyLinks(data, config);
    if (links.length === 0) throw new Error("A Sankey diagram needs at least one link.");
    const names = [.../* @__PURE__ */ new Set([...links.map((l) => l.source), ...links.map((l) => l.target)])];
    const memberPalette = asArray(config.palette);
    const palette = memberPalette.length > 0 ? memberPalette : appearance.palette ?? RTEMIS_PALETTE;
    const fontSize = config.label_font_size ?? SANKEY_DEFAULTS.label_font_size;
    const vertical = (config.orientation ?? SANKEY_DEFAULTS.orientation) === "vertical";
    const nodes = names.map((name, i) => ({
      name,
      itemStyle: { color: palette[i % palette.length] }
    }));
    const sources = new Set(links.map((l) => l.source));
    const longest = Math.max(0, ...names.filter((n) => !sources.has(n)).map((n) => n.length));
    const auto = vertical ? { left: 12, right: 12, top: 48, bottom: 24 } : {
      left: 12,
      right: Math.max(24, Math.min(Math.ceil(longest * 0.52 * fontSize) + 24, 540)),
      top: 48,
      bottom: 24
    };
    const box = Object.fromEntries(
      ["top", "right", "bottom", "left"].map((side) => {
        const set = config[`margin_${side}`];
        return [side, typeof set === "number" ? set : auto[side]];
      })
    );
    return {
      ...config.title ? { title: { text: config.title } } : {},
      tooltip: { trigger: "item", valueFormatter: tooltipValue },
      series: [
        {
          type: "sankey",
          data: nodes,
          links,
          orient: vertical ? "vertical" : "horizontal",
          ...config.node_align ? { nodeAlign: config.node_align } : {},
          ...typeof config.node_width === "number" ? { nodeWidth: config.node_width } : {},
          ...typeof config.node_gap === "number" ? { nodeGap: config.node_gap } : {},
          emphasis: { focus: "adjacency" },
          lineStyle: {
            color: config.link_color ?? SANKEY_DEFAULTS.link_color,
            opacity: config.link_opacity ?? SANKEY_DEFAULTS.link_opacity,
            curveness: 0.5
          },
          label: { fontSize },
          ...box
        }
      ]
    };
  }

  // src/charts/sankey/fit.ts
  var LABEL_GAP3 = 16;
  var EDGE_GAP = 4;
  var NODE_GAP = 8;
  var MOST_GAPS = 0.5;
  var SPARE = 1;
  var MOST_PASSES = 8;
  function labelWidths(labels, width) {
    const extra = labels.map((label) => Math.max(0, label.wanted - label.least) / 2);
    const between = (i) => {
      const [a, b] = [labels[i], labels[i + 1]];
      return Math.max(0, b.center - a.center - (a.least + b.least) / 2 - LABEL_GAP3);
    };
    const share = (room, other) => Math.max(room / 2, room - other);
    return labels.map((label, i) => {
      const edge = Math.min(label.center, width - label.center) - label.least / 2 - EDGE_GAP;
      const left = i > 0 ? share(between(i - 1), extra[i - 1]) : edge;
      const right = i < labels.length - 1 ? share(between(i), extra[i + 1]) : edge;
      return label.least + 2 * Math.max(0, Math.min(extra[i], edge, left, right));
    });
  }
  function shortage(row) {
    return row.slice(1).reduce((most, b, i) => {
      const a = row[i];
      if (a.wanted <= a.least && b.wanted <= b.least) return most;
      return Math.max(most, (a.wanted + b.wanted) / 2 + LABEL_GAP3 - (b.center - a.center));
    }, Number.NEGATIVE_INFINITY);
  }
  var hasOwnLabel = (node) => node.label?.position != null || node.label?.width != null;
  function fitSankey(echarts, chart, context) {
    const option = context.option;
    const sources = Array.isArray(option.series) ? option.series : [option.series];
    sources.forEach((source, index) => {
      if (source?.type !== "sankey" || source.orient !== "vertical" || source.label?.position != null || source.label?.width != null) {
        return;
      }
      const update = (series) => chart.setOption({ series: sources.map((_, i) => i === index ? series : {}) });
      const pixels = (value, whole) => typeof value === "string" && value.endsWith("%") ? Number.parseFloat(value) * whole / 100 : Number(value) || 0;
      const model = () => chart.getModel().getSeriesByIndex(index);
      const styles = [model().getModel("label"), chart.getModel().getModel("textStyle")];
      const fontSize = styles[0].getShallow("fontSize") || styles[1].getShallow("fontSize") || 12;
      const font = styles[0].getFont();
      const measure = (text) => echarts.format.getTextRect(text, font).width;
      const all = source.data;
      const origins = new Set(source.links.map((edge) => edge.source));
      const targets = new Set(source.links.map((edge) => edge.target));
      const texts = all.map((node) => {
        const name = String(node.name);
        return {
          whole: Math.ceil(measure(name)),
          word: Math.ceil(Math.max(...name.split(/\s+/).map(measure)))
        };
      });
      const rowsOf = () => {
        const series = model();
        const data = series.getData();
        const rows2 = /* @__PURE__ */ new Map();
        all.forEach((node, i) => {
          const { x, y, dx } = data.getItemLayout(i);
          const { whole, word } = texts[i];
          const least = Math.max(1, Math.min(dx - EDGE_GAP, whole));
          const label = {
            center: series.layoutInfo.x + x + dx / 2,
            least,
            wanted: hasOwnLabel(node) ? least : Math.max(least, word)
          };
          const row = rows2.get(Math.round(y));
          if (row) row.push({ i, label });
          else rows2.set(Math.round(y), [{ i, label }]);
        });
        for (const row of rows2.values()) row.sort((a, b) => a.label.center - b.label.center);
        return [...rows2.values()];
      };
      const width = chart.getWidth();
      const box = {
        nodeGap: Number(source.nodeGap ?? NODE_GAP),
        left: pixels(source.left, width),
        right: pixels(source.right, width)
      };
      update(box);
      let rows = rowsOf();
      for (let pass = 1; pass < MOST_PASSES; pass++) {
        const labels = rows.map((row) => row.map(({ label }) => label));
        const most = Math.max(...labels.map((row) => row.length)) - 1;
        const widest = MOST_GAPS * (width - box.left - box.right) / Math.max(1, most);
        const grown = (side, lacks) => {
          const lack = Math.max(...lacks);
          return lack > 0 ? side + lack + SPARE : side;
        };
        const wider = {
          nodeGap: source.nodeGap == null ? Math.max(box.nodeGap, Math.min(widest, grown(box.nodeGap, labels.map(shortage)))) : box.nodeGap,
          left: grown(
            box.left,
            labels.map(([a]) => a ? a.wanted / 2 + EDGE_GAP - a.center : 0)
          ),
          right: grown(
            box.right,
            labels.map((row) => {
              const b = row[row.length - 1];
              return b ? b.center + b.wanted / 2 + EDGE_GAP - width : 0;
            })
          )
        };
        const sides = Object.keys(box);
        if (sides.every((side) => wider[side] - box[side] < 0.5)) break;
        Object.assign(box, wider);
        update(box);
        rows = rowsOf();
      }
      const widths = [];
      for (const row of rows) {
        const fitted = labelWidths(
          row.map(({ label }) => label),
          width
        );
        row.forEach(({ i }, k) => {
          widths[i] = fitted[k];
        });
      }
      let top = 0;
      let bottom = 0;
      const nodes = all.map((node, i) => {
        if (hasOwnLabel(node)) return node;
        const width2 = widths[i];
        const lineHeight = fontSize + 2;
        const lines = breakLines(String(node.name), measure, width2 + 0.5);
        const text = lines.join("\n");
        const wrapped = (node.label?.formatter ?? source.label?.formatter) == null ? { formatter: () => text, lineHeight } : { width: width2, overflow: "break", lineHeight };
        const position = origins.has(node.name) ? "top" : "bottom";
        const height = lines.length * lineHeight + 12;
        if (!targets.has(node.name)) top = Math.max(top, height);
        if (!origins.has(node.name)) bottom = Math.max(bottom, height);
        return { ...node, label: { ...node.label, position, ...wrapped } };
      });
      update({
        data: nodes,
        top: Math.max(pixels(source.top, chart.getHeight()), top),
        bottom: Math.max(pixels(source.bottom, chart.getHeight()), bottom)
      });
    });
  }

  // src/charts/scatter3d/config.ts
  var SCATTER3D_CHART_CONFIG_MEMBERS = /* @__PURE__ */ membersOf(SCATTER3D_DEFAULTS);
  var OBSERVATIONS = "Observations";
  var AXIS_KEYS = ["xAxis3D", "yAxis3D", "zAxis3D"];
  var isMissing2 = (v) => v === null || v === void 0 || typeof v === "number" && Number.isNaN(v);
  function coordinates(data, name, member) {
    return column(data.columns, name, member).map((v, i) => {
      if (isMissing2(v)) return null;
      if (typeof v !== "number" || !Number.isFinite(v)) {
        throw new Error(
          `Column '${name}' (config member '${member}') must hold finite numbers or missing values; row ${i + 1} holds '${String(v)}'.`
        );
      }
      return v;
    });
  }
  function surfaceSeries(surface, opacity = 0.35) {
    const ix = surface.x.map((_, i) => i).sort((a, b) => surface.x[a] - surface.x[b]);
    const iy = surface.y.map((_, j) => j).sort((a, b) => surface.y[a] - surface.y[b]);
    const data = iy.flatMap(
      (j) => ix.map((i) => {
        const z = surface.z[i]?.[j];
        return [surface.x[i], surface.y[j], typeof z === "number" && Number.isFinite(z) ? z : null];
      })
    );
    return {
      type: "surface",
      name: surface.name,
      shading: "color",
      wireframe: { show: false },
      dataShape: [iy.length, ix.length],
      itemStyle: {
        ...surface.color ? { color: surface.color } : {},
        opacity: surface.opacity ?? opacity
      },
      data
    };
  }
  function axisRange(values) {
    let lo = Number.POSITIVE_INFINITY;
    let hi = Number.NEGATIVE_INFINITY;
    for (const v of values) {
      if (v < lo) lo = v;
      if (v > hi) hi = v;
    }
    if (lo === hi) {
      const r = Math.max(1, Math.abs(lo) * 0.05);
      lo -= r;
      hi += r;
    }
    if (!Number.isFinite(lo) || !Number.isFinite(hi) || !Number.isFinite(hi - lo) || hi - lo <= 0) {
      throw new Error("Rescale 3D coordinates to a finite nonzero range.");
    }
    return [lo, hi];
  }
  function axisTicks(nice, skipMin) {
    const label = tickLabel(nice.decimals);
    const isAt = (value, tick) => Math.abs(value - tick) <= nice.interval * 1e-6;
    return (value) => {
      const v = Number(value);
      if (skipMin && isAt(v, nice.min)) return "";
      return isAt(v, Math.round(v / nice.interval) * nice.interval) ? label(value) : "";
    };
  }
  function valueAxis2(min, max) {
    const nice = niceAxis(min, max);
    return { min: nice.min, max: nice.max, interval: nice.interval };
  }
  function surfaceWithin(surface, isWithin) {
    const { x, y, z } = surface;
    const at = (v, i, j) => isWithin(x[i], 0) && isWithin(y[j], 1) && isWithin(v, 2) ? v : null;
    return { ...surface, z: z.map((row, i) => row.map((v, j) => at(v, i, j))) };
  }
  function buildScatter3DOption(data, config, appearance = {}) {
    if (!config.x || !config.y || !config.z) {
      throw new Error("A 3D scatter chart needs the config members 'x', 'y', and 'z' set.");
    }
    const xs = coordinates(data, config.x, "x");
    const ys = coordinates(data, config.y, "y");
    const zs = coordinates(data, config.z, "z");
    const rawGroup = config.group ? column(data.columns, config.group, "group") : null;
    const group = xs.map((_, i) => {
      if (!rawGroup) return OBSERVATIONS;
      const g = rawGroup[i];
      return isMissing2(g) ? null : categoryText(g);
    });
    const isComplete = xs.map(
      (x, i) => x !== null && ys[i] !== null && zs[i] !== null && group[i] !== null
    );
    const complete = isComplete.filter(Boolean).length;
    if (complete === 0)
      throw new Error("A 3D scatter chart needs at least one complete observation.");
    const limits = [
      statedLimits(config.xlim, "xlim"),
      statedLimits(config.ylim, "ylim"),
      statedLimits(config.zlim, "zlim")
    ];
    const isWithin = (value, d) => {
      const own = limits[d];
      if (!own) return true;
      const [min, max] = own;
      return typeof value === "number" && (min === null || value >= min) && (max === null || value <= max);
    };
    const isLimited = limits.some((own) => own !== null);
    const keep = isLimited ? isComplete.map((c, i) => c && [xs, ys, zs].every((col, d) => isWithin(col[i], d))) : isComplete;
    if (!keep.includes(true)) {
      throw new Error("`xlim`, `ylim`, and `zlim` must leave at least one complete observation.");
    }
    const groups = distinct(
      group.filter((g, i) => isComplete[i] === true && g !== null),
      config.group ? levelsOf(data, config.group) : void 0
    );
    const mode = config.mode ?? SCATTER3D_DEFAULTS.mode;
    const opacity = config.opacity ?? (mode === "lines" ? 1 : autoAlpha(complete));
    const series = [];
    for (const g of groups) {
      const runs = [];
      let run = [];
      group.forEach((value, i) => {
        if (value !== g) return;
        if (keep[i]) run.push(i);
        else if (run.length > 0) {
          runs.push(run);
          run = [];
        }
      });
      if (run.length > 0) runs.push(run);
      const points = runs.map((r) => {
        const rows = (config.order ?? SCATTER3D_DEFAULTS.order) === "x" ? [...r].sort((a, b) => xs[a] - xs[b]) : r;
        return rows.map((i) => [xs[i], ys[i], zs[i]]);
      });
      if (mode === "points" || mode === "both") {
        series.push({
          type: "scatter3D",
          name: g,
          symbolSize: config.point_size ?? SCATTER3D_DEFAULTS.point_size,
          itemStyle: { opacity },
          data: points.flat()
        });
      }
      if (mode === "lines" || mode === "both") {
        for (const path of points) {
          if (path.length < 2) continue;
          series.push({
            type: "line3D",
            name: g,
            lineStyle: { width: config.line_width ?? SCATTER3D_DEFAULTS.line_width, opacity },
            data: path
          });
        }
      }
    }
    if (series.length === 0) {
      throw new Error("A 3D path needs at least two consecutive complete observations in a group.");
    }
    const pooled = config.group && !(config.fit_per_group ?? SCATTER3D_DEFAULTS.fit_per_group);
    const surfaces = (data.surfaces ?? []).map((s) => {
      const color = s.color ?? (pooled ? POOLED_FIT_COLOR : null);
      const surface = { ...s, name: categoryText(s.name), color };
      return isLimited ? surfaceWithin(surface, isWithin) : surface;
    });
    const legendNames = [.../* @__PURE__ */ new Set([...groups, ...surfaces.map((surface) => surface.name)])];
    for (const surface of surfaces)
      series.push(surfaceSeries(surface, config.fit_alpha ?? SCATTER3D_DEFAULTS.fit_alpha));
    const finite2 = (v) => typeof v === "number" && Number.isFinite(v);
    const values = [xs, ys, zs].map((col, d) => [
      ...col.filter((v, i) => keep[i] === true && v !== null),
      ...surfaces.flatMap(
        (s) => d === 0 ? s.x.filter(finite2) : d === 1 ? s.y.filter(finite2) : s.z.flat().filter(finite2)
      )
    ]);
    const labels = [config.xlab ?? config.x, config.ylab ?? config.y, config.zlab ?? config.z];
    const gridlines = [config.show_x_grid, config.show_y_grid, config.show_z_grid];
    const axes = values.map((v, d) => {
      const own = limits[d];
      const derived = axisRange(v);
      const member = ["xlim", "ylim", "zlim"][d];
      const [min, max] = fillLimits(own ?? null, () => derived, member) ?? derived;
      return withGridlines(
        {
          type: "value",
          ...valueAxis2(min, max),
          ...typeof own?.[0] === "number" ? { min } : {},
          ...typeof own?.[1] === "number" ? { max } : {},
          name: labels[d],
          nameGap: 25,
          axisLabel: { formatter: axisTicks(niceAxis(min, max), d === 2) }
        },
        gridlines[d]
      );
    });
    const memberPalette = asArray(config.palette);
    const palette = memberPalette.length > 0 ? memberPalette : appearance.palette;
    const viewSize = config.view_size ?? SCATTER3D_DEFAULTS.view_size;
    const distance = config.distance ?? SCATTER3D_DEFAULTS.distance;
    return {
      ...config.title ? { title: { text: config.title } } : {},
      ...palette && palette.length > 0 ? { color: [...palette] } : {},
      tooltip: {
        trigger: "item",
        formatter: (p) => {
          const v = Array.isArray(p.value) ? p.value : [];
          const lines = labels.map((name, d) => `${escapeHtml(name)}: ${formatNumber(v[d])}`);
          return [`${p.marker ?? ""}${escapeHtml(p.seriesName ?? "")}`, ...lines].join("<br/>");
        }
      },
      legend: legendNames.length > 1 ? { data: legendNames } : { show: false },
      ...Object.fromEntries(AXIS_KEYS.map((key, d) => [key, axes[d]])),
      grid3D: {
        boxWidth: 100,
        boxDepth: 100,
        boxHeight: 100,
        top: 60,
        bottom: 20,
        left: 12,
        right: 12,
        viewControl: {
          projection: config.projection ?? SCATTER3D_DEFAULTS.projection,
          distance,
          minDistance: 100,
          maxDistance: 1e3,
          alpha: config.alpha ?? SCATTER3D_DEFAULTS.alpha,
          beta: config.beta ?? SCATTER3D_DEFAULTS.beta,
          orthographicSize: viewSize - 1,
          minOrthographicSize: 20,
          maxOrthographicSize: 1e3,
          animation: false,
          autoRotate: false,
          panMouseButton: "right"
        },
        // rtemis.draw's widget scales the camera from these at each width.
        rtemisViewSize: viewSize,
        rtemisDistance: distance
      },
      series
    };
  }
  function fitSurfaceAxes(option, surfaces, expand = true) {
    if (surfaces.length === 0) return option;
    const out = { ...option };
    AXIS_KEYS.forEach((key, d) => {
      const axis = option[key];
      const min = axis?.min;
      const max = axis?.max;
      if (!axis || typeof min !== "number" || typeof max !== "number") {
        throw new Error("A surface layer needs a 3D chart with numeric axis limits.");
      }
      const coords = surfaces.flatMap(
        (s) => (s.data ?? []).map((p) => p[d]).filter((v) => typeof v === "number" && Number.isFinite(v))
      );
      const [lo, hi] = axisRange([min, max, ...coords]);
      if (!expand && (lo < min || hi > max)) {
        throw new Error(
          `A surface layer drawn without expanding the axes must lie within them; its ${"xyz"[d]} coordinates span beyond [${min}, ${max}].`
        );
      }
      if (lo < min || hi > max) {
        const nice = niceAxis(lo, hi);
        out[key] = {
          ...axis,
          ...valueAxis2(lo, hi),
          axisLabel: { ...axis.axisLabel, formatter: axisTicks(nice, d === 2) }
        };
      }
    });
    return out;
  }

  // src/charts/significance/config.ts
  var SIGNIFICANCE_CHART_CONFIG_MEMBERS = /* @__PURE__ */ membersOf(SIGNIFICANCE_DEFAULTS);
  var METHOD_LABELS = {
    holm: "Holm",
    hochberg: "Hochberg",
    hommel: "Hommel",
    bonferroni: "Bonferroni",
    BH: "BH",
    BY: "BY",
    fdr: "FDR",
    none: ""
  };
  function significanceAxisNames(config) {
    const method = METHOD_LABELS[config.p_adjust_method ?? SIGNIFICANCE_DEFAULTS.p_adjust_method];
    const p = method ? `${method}-adjusted p` : "p";
    const transform = config.p_transform ?? SIGNIFICANCE_DEFAULTS.p_transform;
    const y = transform === "neg_log10" ? `-log10(${p})` : transform === "one_minus" ? `1 - ${p}` : p;
    return {
      x: (config.view ?? SIGNIFICANCE_DEFAULTS.view) === "volcano" ? "Coefficient" : "Outcome",
      y
    };
  }
  function significanceGroupNames(x_thresh = 0) {
    return x_thresh === 0 ? ["Significant negative", "Not significant", "Significant positive"] : ["Significant low", "Not significant", "Significant high"];
  }
  function referenceLabelMargin(label) {
    return Math.max(36, Math.ceil(label.length * 12 * 0.6) + 5 + 8);
  }
  var finite = (v) => typeof v === "number" && Number.isFinite(v);
  function buildSignificanceOption(data, config, appearance = {}) {
    const n = data.p_value.length;
    for (const [name, values2] of [
      ["label", data.label],
      ["estimate", data.estimate],
      ["p_adjusted", data.p_adjusted]
    ]) {
      if (values2.length !== n) {
        throw new Error(`Significance data needs one ${name} per p-value.`);
      }
    }
    const grouped = Boolean(config.group) && Array.isArray(data.group);
    if (grouped && data.group.length !== n) {
      throw new Error("Significance data needs one group per p-value.");
    }
    const volcano = (config.view ?? SIGNIFICANCE_DEFAULTS.view) === "volcano";
    const transform = config.p_transform ?? SIGNIFICANCE_DEFAULTS.p_transform;
    const pThresh = config.p_thresh ?? SIGNIFICANCE_DEFAULTS.p_thresh;
    const xThresh = config.x_thresh ?? SIGNIFICANCE_DEFAULTS.x_thresh;
    const annotateN = config.annotate_n ?? SIGNIFICANCE_DEFAULTS.annotate_n;
    const reference = config.reference ?? SIGNIFICANCE_DEFAULTS.reference;
    const legend = config.legend ?? SIGNIFICANCE_DEFAULTS.legend;
    const alpha = config.alpha ?? SIGNIFICANCE_DEFAULTS.alpha;
    const pointSize = config.point_size ?? SIGNIFICANCE_DEFAULTS.point_size;
    const apply = (p) => transform === "neg_log10" ? -Math.log10(p) : transform === "one_minus" ? 1 - p : p;
    const threshold = apply(pThresh);
    const keep = data.p_value.map(
      (p, i) => finite(p) && finite(data.estimate[i]) && (!grouped || data.group?.[i] != null)
    );
    if (!keep.some(Boolean)) {
      throw new Error(
        "A significance chart needs at least one complete estimate and p-value, with a display group when grouping."
      );
    }
    const adjusted = data.p_adjusted;
    const values = adjusted.map((p) => finite(p) ? apply(p) : Number.NaN);
    const capped = adjusted.map((p) => p === 0 && transform === "neg_log10");
    let cap = null;
    if (capped.some((c, i) => c && keep[i])) {
      let highest = Math.max(0, threshold);
      values.forEach((v, i) => {
        if (keep[i] && Number.isFinite(v) && v > highest) highest = v;
      });
      cap = config.zero_cap ?? Math.ceil(highest) + 1;
      if (cap <= highest) {
        throw new Error(
          "Set zero_cap above all finite displayed heights and the significance threshold."
        );
      }
      capped.forEach((c, i) => {
        if (c) values[i] = cap;
      });
    }
    const sig = data.p_value.map((_, i) => {
      const p = adjusted[i];
      if (!keep[i] || !finite(p) || p >= pThresh) return 1;
      return data.estimate[i] < xThresh ? 0 : 2;
    });
    const annotate = new Array(n).fill(false);
    if (volcano) {
      for (const side of [0, 2]) {
        const at = sig.flatMap((g, i) => keep[i] && g === side ? [i] : []);
        at.sort((a, b) => data.p_value[a] - data.p_value[b] || a - b);
        for (const i of at.slice(0, annotateN)) annotate[i] = true;
      }
    }
    const sign = appearance.signColors ?? SIGN_COLORS;
    let names = significanceGroupNames(xThresh);
    let colors = [
      config.negative_color ?? sign.negative,
      config.neutral_color ?? sign.neutral,
      config.positive_color ?? sign.positive
    ];
    let groupOf = sig;
    if (grouped) {
      const labels = data.group;
      const present3 = distinct(
        labels.map((g, i) => keep[i] ? g ?? null : null),
        data.groups ?? void 0
      );
      names = present3;
      const at = new Map(present3.map((g, k) => [g, k]));
      groupOf = labels.map((g) => g == null ? -1 : at.get(g) ?? -1);
      const palette2 = asArray(config.palette);
      colors = present3.map((_, k) => palette2.length > 0 ? palette2[k % palette2.length] : void 0);
    }
    const shown = [...new Set(groupOf.filter((g, i) => keep[i] && g >= 0))].sort((a, b) => a - b);
    const dimensions2 = [
      volcano ? "Estimate" : "Position",
      "Display value",
      { name: "Estimate label", displayName: "Estimate", type: "ordinal" },
      { name: "Raw p label", displayName: "Raw p-value", type: "ordinal" },
      { name: "Adjusted p label", displayName: "Adjusted p-value", type: "ordinal" }
    ];
    const text = (v) => finite(v) ? String(formatNumber(v)) : "NA";
    const rowsOf = rowsByValue(groupOf);
    const series = shown.map((g) => {
      const color = colors[g];
      const marks = (rowsOf.get(g) ?? []).flatMap((i) => {
        if (!keep[i]) return [];
        const item = {
          name: data.label[i],
          value: [
            volcano ? data.estimate[i] : i,
            values[i],
            text(data.estimate[i]),
            text(data.p_value[i]),
            text(adjusted[i])
          ]
        };
        if (volcano) {
          item.symbol = capped[i] ? "triangle" : "circle";
          if (annotate[i]) {
            item.label = { show: true, position: "top", formatter: "{b}", fontSize: 11 };
          }
        }
        return [item];
      });
      const itemStyle = { ...color ? { color } : {}, opacity: alpha };
      const common = {
        name: names[g],
        data: marks,
        itemStyle,
        dimensions: dimensions2,
        encode: { x: 0, y: 1, tooltip: [2, 3, 4] }
      };
      return volcano ? {
        type: "scatter",
        ...common,
        symbolSize: pointSize,
        rtemisRepelLabels: true,
        labelLine: { show: true, ...color ? { lineStyle: { color } } : {} }
      } : (
        // Disjoint groups share one category position: each outcome has one bar.
        { type: "bar", ...common, barGap: "-100%" }
      );
    });
    const thresholdLabel = `p < ${pThresh}`;
    if (reference) {
      const refs = [
        // Past the grid's right edge, where no mark sits under it.
        { yAxis: threshold, label: { formatter: thresholdLabel, position: "end" } }
      ];
      if (volcano) refs.push({ xAxis: xThresh, label: { show: false } });
      series.push({
        type: "scatter",
        data: [],
        silent: true,
        markLine: {
          silent: true,
          animation: false,
          symbol: "none",
          lineStyle: { color: sign.neutral, type: "dashed", width: 1 },
          data: refs
        }
      });
    }
    const cappedShown = capped.flatMap((c, i) => c && keep[i] ? [i] : []);
    if (!volcano && cappedShown.length > 0) {
      const cappedOf = [...rowsByValue(groupOf, cappedShown)].sort(([a], [b]) => a - b);
      for (const [g, rows] of cappedOf) {
        const color = colors[g];
        series.push({
          type: "scatter",
          name: names[g],
          data: rows.map((i) => ({ value: [i, values[i]] })),
          itemStyle: { ...color ? { color } : {}, opacity: alpha },
          symbol: "triangle",
          symbolSize: pointSize,
          silent: true,
          z: 5
        });
      }
    }
    const note = cap !== null && cappedShown.length > 0 ? `p = 0 shown at ${cap} (triangles)` : null;
    const kept = (v) => v.filter((_, i) => keep[i]);
    const xRange = volcano ? fillLimits(
      statedLimits(config.xlim, "xlim"),
      () => calcLimits([...kept(data.estimate), ...reference ? [xThresh] : []], 0.12),
      "xlim"
    ) : null;
    const yDerive = volcano ? calcLimits : calcLimitsFromZero;
    const yRange = fillLimits(
      statedLimits(config.ylim, "ylim"),
      () => yDerive([0, ...kept(values), ...reference ? [threshold] : []], 0.12),
      "ylim"
    );
    if (cap !== null && cappedShown.length > 0 && yRange && (cap < yRange[0] || cap > yRange[1])) {
      throw new Error("Expand ylim to include zero_cap, or change the display transform.");
    }
    const grid = {
      left: config.margin_left ?? 60,
      right: config.margin_right ?? (reference ? referenceLabelMargin(thresholdLabel) : 36),
      top: config.margin_top ?? (note ? 70 : 42),
      bottom: config.margin_bottom ?? (legend ? 68 : 40)
    };
    withAutoTop(grid, config.margin_top == null);
    const zoom = config.zoom ?? SIGNIFICANCE_DEFAULTS.zoom;
    const xyZoomed = zoom && volcano ? xyZoom(true) : null;
    const dataZoom = zoom ? volcano ? xyZoomed?.dataZoom : axisZoom("x", grid) : void 0;
    const axisNames = significanceAxisNames(config);
    const xlab = config.xlab === void 0 ? axisNames.x : config.xlab;
    const ylab = config.ylab === void 0 ? axisNames.y : config.ylab;
    const splitLine = { showMinLine: false, showMaxLine: false };
    const palette = asArray(config.palette);
    const dense = !volcano && n > 40;
    return {
      ...palette.length > 0 ? { color: [...palette] } : {},
      ...titleAndCaption(
        config.title || note ? {
          ...config.title ? { text: config.title } : {},
          ...note ? { subtext: note } : {}
        } : null,
        config
      ),
      ...legend ? { legend: { data: shown.map((g) => names[g]), bottom: 0 } } : {},
      tooltip: { trigger: "item" },
      xAxis: withGridlines(
        volcano ? {
          type: "value",
          ...xlab ? { name: xlab } : {},
          scale: true,
          splitLine,
          ...xRange ? { min: xRange[0], max: xRange[1] } : {}
        } : {
          type: "category",
          ...xlab ? { name: xlab } : {},
          data: [...data.label],
          ...dense ? { axisLabel: { show: false }, axisTick: { show: false } } : {}
        },
        config.show_x_grid
      ),
      yAxis: withGridlines(
        {
          type: "value",
          ...ylab ? { name: ylab } : {},
          splitLine,
          ...yRange ? { min: yRange[0], max: yRange[1] } : {}
        },
        config.show_y_grid
      ),
      grid,
      ...dataZoom ? { dataZoom } : {},
      ...xyZoomed ? { toolbox: xyZoomed.toolbox } : {},
      series,
      ...progressive(series)
    };
  }

  // src/charts/spectrogram/config.ts
  var SPECTROGRAM_CHART_CONFIG_MEMBERS = /* @__PURE__ */ membersOf(SPECTROGRAM_DEFAULTS);
  var KEY_MARGINS = Object.freeze({ right: 90, authored: DEFAULT_MARGIN });
  function spectrogramColors(colormap, n, reverse, limits, appearance = {}) {
    let colors;
    const name = typeof colormap === "string" ? colormap : colormap.length === 1 ? colormap[0] : null;
    if (name !== null && name !== void 0) {
      if (name === "theme") {
        const sym = limits[0] < 0 && limits[1] > 0 ? [
          -Math.max(Math.abs(limits[0]), Math.abs(limits[1])),
          Math.max(Math.abs(limits[0]), Math.abs(limits[1]))
        ] : limits[0] === limits[1] ? [-1, 1] : [limits[0], limits[1]];
        const sign = appearance.signColors ?? SIGN_COLORS;
        const bg = appearance.background ?? (appearance.dark ? darkThemeTokens() : lightThemeTokens()).bg_color;
        colors = divergingRamp(sign.negative, bg, sign.positive, sym, n);
      } else {
        const table = schemeColors(name, ["theme"]);
        colors = n === table.length ? [...table] : colorRamp(table, n);
      }
    } else {
      colors = colorRamp(colormap, n);
    }
    return reverse ? colors.reverse() : colors;
  }
  function approx(x, y, xout) {
    const pts = x.flatMap((xi, i) => {
      const yi = y[i];
      return typeof yi === "number" && Number.isFinite(yi) ? [[xi, yi]] : [];
    });
    if (pts.length === 0) return xout.map(() => null);
    return xout.map((v) => {
      const first = pts[0];
      const last = pts[pts.length - 1];
      if (v <= first[0]) return first[1];
      if (v >= last[0]) return last[1];
      let k = 0;
      while (k < pts.length - 2 && v > pts[k + 1][0]) k++;
      const [x0, y0] = pts[k];
      const [x1, y1] = pts[k + 1];
      return y0 + (y1 - y0) * (v - x0) / (x1 - x0);
    });
  }
  function niceBinTicks(values, log) {
    const ticks = /* @__PURE__ */ new Map();
    const n = values.length;
    if (n === 0) return ticks;
    const at = (i) => values[Math.min(Math.max(i, 0), n - 1)];
    const scale = (v) => log ? Math.log10(v) : v;
    const halfBin = (i) => {
      const lo = Math.max(i - 1, 0);
      const hi = Math.min(i + 1, n - 1);
      return hi > lo ? Math.abs(scale(at(hi)) - scale(at(lo))) / (hi - lo) / 2 : Infinity;
    };
    const first = at(0);
    const last = at(n - 1);
    const candidates = [];
    if (log) {
      if (first > 0) {
        for (let e = Math.floor(Math.log10(first)); e <= Math.ceil(Math.log10(last)); e++) {
          for (const m of [1, 2, 5]) {
            const v = Number((m * 10 ** e).toPrecision(12));
            candidates.push([v, String(v)]);
          }
        }
      }
    } else {
      const nice = niceAxis(first, last);
      const label = tickLabel(nice.decimals);
      for (let k = Math.ceil(first / nice.interval - 1e-9); k * nice.interval <= last * (1 + 1e-12) + 1e-12; k++) {
        const v = Number((k * nice.interval).toPrecision(12));
        candidates.push([v, label(v)]);
      }
    }
    for (const [v, text] of candidates) {
      let best = 0;
      for (let i = 1; i < n; i++) {
        if (Math.abs(scale(at(i)) - scale(v)) < Math.abs(scale(at(best)) - scale(v))) best = i;
      }
      if (Math.abs(scale(at(best)) - scale(v)) <= halfBin(best) && !ticks.has(best)) {
        ticks.set(best, text);
      }
    }
    return ticks;
  }
  function ascending(values) {
    return values.map((_, i) => i).sort((a, b) => values[a] - values[b]);
  }
  function buildSpectrogramOption(data, config, appearance = {}) {
    let freq = [...data.frequency];
    let time = [...data.time];
    let rows = data.values.map((row) => row.map((v) => typeof v === "number" ? v : null));
    if (rows.length !== freq.length || rows.some((row) => row.length !== time.length)) {
      throw new Error(
        "A spectrogram needs one row of values per frequency and one value per time in each row."
      );
    }
    const byRow = ascending(freq);
    freq = byRow.map((i) => freq[i]);
    rows = byRow.map((i) => rows[i]);
    const byColumn = ascending(time);
    time = byColumn.map((j) => time[j]);
    rows = rows.map((row) => byColumn.map((j) => row[j] ?? null));
    const log = (config.freq_scale ?? SPECTROGRAM_DEFAULTS.freq_scale) === "log";
    const keepRows = (keep) => {
      freq = freq.filter((_, i) => keep[i]);
      rows = rows.filter((_, i) => keep[i]);
    };
    if (log) {
      const keep = freq.map((f) => f > 0);
      if (!keep.some(Boolean)) throw new Error("A log frequency scale needs a frequency above 0 Hz.");
      keepRows(keep);
    }
    const fr = memberLimits(config.freq_range, "freq_range");
    if (fr) {
      const keep = freq.map((f) => f >= fr[0] && f <= fr[1]);
      if (!keep.some(Boolean)) {
        throw new Error(`No frequency bins fall within freq_range [${fr[0]}, ${fr[1]}] Hz.`);
      }
      keepRows(keep);
    }
    const tr = memberLimits(config.time_range, "time_range");
    if (tr) {
      const keep = time.map((t) => t >= tr[0] && t <= tr[1]);
      if (!keep.some(Boolean)) {
        throw new Error(`No time frames fall within time_range [${tr[0]}, ${tr[1]}] s.`);
      }
      time = time.filter((_, j) => keep[j]);
      rows = rows.map((row) => row.filter((_, j) => keep[j]));
    }
    if (log) {
      const n = freq.length;
      const lo = Math.log(freq[0]);
      const hi = Math.log(freq[n - 1]);
      const logFreq = Array.from(
        { length: n },
        (_, i) => Math.exp(n === 1 ? lo : lo + (hi - lo) * i / (n - 1))
      );
      const cols = time.map(
        (_, j) => approx(
          freq,
          rows.map((row) => row[j] ?? null),
          logFreq
        )
      );
      rows = logFreq.map((_, i) => cols.map((col) => col[i] ?? null));
      freq = logFreq;
    }
    const timeUnit = config.time_unit ?? SPECTROGRAM_DEFAULTS.time_unit;
    const freqUnit = config.freq_unit ?? SPECTROGRAM_DEFAULTS.freq_unit;
    const timeShown = time.map((t) => timeUnit === "ms" ? t * 1e3 : t);
    const freqShown = freq.map((f) => freqUnit === "kHz" ? f / 1e3 : f);
    let limits = memberLimits(config.value_limits, "value_limits");
    if (!limits) {
      let lo = Number.POSITIVE_INFINITY;
      let hi = Number.NEGATIVE_INFINITY;
      for (const row of rows) {
        for (const v of row) {
          if (v !== null && Number.isFinite(v)) {
            if (v < lo) lo = v;
            if (v > hi) hi = v;
          }
        }
      }
      if (!Number.isFinite(lo)) {
        throw new Error(
          "A spectrogram needs a finite value, or `value_limits`, for its color scale."
        );
      }
      limits = [lo, hi];
    }
    const db = config.db ?? SPECTROGRAM_DEFAULTS.db;
    const power = config.power ?? SPECTROGRAM_DEFAULTS.power;
    const colors = spectrogramColors(
      config.colormap ?? SPECTROGRAM_DEFAULTS.colormap,
      config.n_colors ?? SPECTROGRAM_DEFAULTS.n_colors,
      config.reverse_colormap ?? SPECTROGRAM_DEFAULTS.reverse_colormap,
      limits,
      appearance
    );
    const timeDigits = timeUnit === "ms" ? 1 : 3;
    const freqDigits = freqUnit === "kHz" ? 3 : 1;
    const valueDigits = db ? 1 : niceAxis(limits[0], limits[1]).decimals + 1;
    const xlab = config.xlab ?? `Time (${timeUnit})`;
    const ylab = config.ylab ?? `Frequency (${freqUnit})`;
    const valueName = config.colorbar_title ?? (db ? "dB" : power ? "Power" : "Amplitude");
    const timeLabels = timeShown.map((t) => t.toFixed(timeDigits));
    const freqLabels = freqShown.map((f) => f.toFixed(freqDigits));
    const cells = time.flatMap(
      (_, j) => freq.map((_2, i) => {
        const v = rows[i]?.[j];
        return [j, i, v !== null && v !== void 0 && Number.isFinite(v) ? v : null];
      })
    );
    const showBar = config.show_colorbar ?? SPECTROGRAM_DEFAULTS.show_colorbar;
    const hasKeyColumn = showBar && config.margin_right == null;
    const margins = {
      top: config.margin_top ?? (config.title ? 50 : 36),
      right: config.margin_right ?? (showBar ? KEY_MARGINS.right : DEFAULT_MARGIN),
      bottom: config.margin_bottom ?? 36,
      left: config.margin_left ?? 36,
      ...hasKeyColumn ? { staticKeys: KEY_MARGINS } : {}
    };
    const grid = withAutoTop(margins, config.margin_top == null);
    const axis = (name, labels, ticks) => ({
      type: "category",
      data: labels,
      name,
      boundaryGap: true,
      splitArea: { show: false },
      axisLine: { show: false },
      // Labels and ticks sit at the bins nearest the round values of the axis.
      axisLabel: {
        interval: (index) => ticks.has(index),
        formatter: (_value, index) => ticks.get(index) ?? ""
      },
      axisTick: { interval: (index) => ticks.has(index), alignWithLabel: true }
    });
    return {
      ...titleAndCaption(config.title ? { text: config.title } : null, config),
      tooltip: {
        trigger: "item",
        formatter: (p) => {
          const [t, f, v] = p.value ?? [];
          if (typeof v !== "number") return "N/A";
          return `${escapeHtml(xlab)}: ${timeLabels[t]}<br/>${escapeHtml(ylab)}: ${freqLabels[f]}<br/>${escapeHtml(valueName)}: ${ddSci(v, valueDigits)}`;
        }
      },
      grid,
      xAxis: axis(xlab, timeLabels, niceBinTicks(timeShown, false)),
      yAxis: axis(ylab, freqLabels, niceBinTicks(freqShown, log)),
      visualMap: {
        type: "continuous",
        min: limits[0],
        max: limits[1],
        precision: valueDigits,
        calculable: true,
        show: showBar,
        orient: "vertical",
        // The labels sit right of the bar (`align` names the bar's side), away
        // from the cells.
        align: "left",
        right: "right",
        top: "middle",
        inRange: { color: colors }
      },
      series: [{ type: "heatmap", data: cells }],
      ...progressive([{ data: cells }])
    };
  }

  // src/shared/hierarchy.ts
  var isMissing3 = (v) => v === null || v === void 0 || v === "" || typeof v === "number" && Number.isNaN(v);
  function hierarchyFromTable(data, members, chart) {
    const levels = typeof members.levels === "string" ? [members.levels] : [...members.levels ?? []];
    if (levels.length === 0) throw new Error(`${chart} needs the config member 'levels' set.`);
    const raw = levels.map((name) => column(data.columns, name, "levels"));
    const text = levels.map((name) => textColumn(data, name, "levels"));
    const valueName = members.value;
    const values = valueName ? column(data.columns, valueName, "value") : null;
    const n = raw[0]?.length ?? 0;
    const root = { name: "", value: 0, rows: [], children: /* @__PURE__ */ new Map() };
    let total = 0;
    for (let i = 0; i < n; i++) {
      if (isMissing3(raw[0]?.[i])) {
        throw new Error(
          `Column '${levels[0]}' (config member 'levels') must name a node in every row; row ${i + 1} is missing.`
        );
      }
      const v = values ? values[i] : 1;
      if (typeof v !== "number" || !Number.isFinite(v) || v < 0) {
        throw new Error(
          `Column '${valueName}' (config member 'value') must hold a finite, nonnegative number in every row; row ${i + 1} holds '${String(v)}'.`
        );
      }
      let node = root;
      for (let d = 0; d < levels.length && !isMissing3(raw[d]?.[i]); d++) {
        const name = text[d]?.[i];
        let child = node.children.get(name);
        if (!child) {
          child = { name, value: 0, rows: [], children: /* @__PURE__ */ new Map() };
          node.children.set(name, child);
        }
        node = child;
      }
      node.value += v;
      node.rows.push(i + 1);
      total += v;
    }
    if (!(total > 0)) {
      throw new Error(
        valueName ? `${chart} needs a positive total; column '${valueName}' sums to 0.` : `${chart} needs at least one row.`
      );
    }
    const finish = (node, depth, path) => {
      const level = levels[depth];
      const names = distinct([...node.children.keys()], levelsOf(data, level));
      return names.map((name) => {
        const child = node.children.get(name);
        const at = [...path, name];
        if (child.children.size === 0) return { name, value: child.value };
        if (child.rows.length > 0) {
          throw new Error(
            `Node '${at.join(" / ")}' has children, which give its value; row ${child.rows[0]} ends at it. Give the row its deeper levels, or leave it out.`
          );
        }
        return { name, children: finish(child, depth + 1, at) };
      });
    };
    return finish(root, 0, []);
  }
  function hierarchyOf(data, members, chart) {
    return "tree" in data ? data.tree : hierarchyFromTable(data, members, chart);
  }
  function hierarchyDepth(nodes) {
    let depth = 0;
    for (const node of nodes) {
      depth = Math.max(depth, 1 + (node.children ? hierarchyDepth(node.children) : 0));
    }
    return depth;
  }

  // src/charts/treemap/config.ts
  var TREEMAP_CHART_CONFIG_MEMBERS = /* @__PURE__ */ membersOf(TREEMAP_DEFAULTS);
  function hierarchyBorder(appearance) {
    return appearance.background ?? (appearance.dark ? darkThemeTokens().bg_color : lightThemeTokens().bg_color);
  }
  function hierarchyPalette(config, appearance) {
    const own = asArray(config.palette);
    return own.length > 0 ? own : appearance.palette ?? [];
  }
  function buildTreemapOption(data, config, appearance = {}) {
    const tree = hierarchyOf(data, config, "A treemap");
    const palette = hierarchyPalette(config, appearance);
    return {
      ...config.title ? { title: { text: config.title } } : {},
      ...palette.length > 0 ? { color: [...palette] } : {},
      tooltip: { trigger: "item", valueFormatter: tooltipValue },
      series: [
        {
          type: "treemap",
          // ECharts reserves room below the tiles for a breadcrumb, which the
          // treemap does not draw.
          top: config.title ? 40 : 8,
          bottom: 8,
          left: 8,
          right: 8,
          roam: false,
          nodeClick: false,
          breadcrumb: { show: false },
          label: { show: config.show_labels ?? TREEMAP_DEFAULTS.show_labels, formatter: "{b}" },
          upperLabel: { show: false },
          // The border alone separates siblings; a gap would add a second band
          // in the parent's color.
          itemStyle: {
            borderColor: hierarchyBorder(appearance),
            borderWidth: config.border_width ?? TREEMAP_DEFAULTS.border_width,
            gapWidth: 0
          },
          data: tree
        }
      ]
    };
  }

  // src/charts/sunburst/config.ts
  var SUNBURST_CHART_CONFIG_MEMBERS = /* @__PURE__ */ membersOf(SUNBURST_DEFAULTS);
  function buildSunburstOption(data, config, appearance = {}) {
    const tree = hierarchyOf(data, config, "A sunburst");
    const palette = hierarchyPalette(config, appearance);
    const labelDepth = config.label_depth ?? SUNBURST_DEFAULTS.label_depth;
    const minAngle = config.min_angle ?? SUNBURST_DEFAULTS.min_angle;
    const labelRotate = config.label_rotate ?? SUNBURST_DEFAULTS.label_rotate;
    const rotate = labelRotate === "horizontal" ? 0 : labelRotate;
    const levels = Array.from({ length: hierarchyDepth(tree) + 1 }, (_, i) => ({
      label: { show: i > 0 && i <= labelDepth, rotate, minAngle }
    }));
    return {
      ...config.title ? { title: { text: config.title } } : {},
      ...palette.length > 0 ? { color: [...palette] } : {},
      tooltip: { trigger: "item", valueFormatter: tooltipValue },
      series: [
        {
          type: "sunburst",
          radius: [
            config.inner_radius ?? SUNBURST_DEFAULTS.inner_radius,
            config.radius ?? SUNBURST_DEFAULTS.radius
          ],
          ...config.title ? { center: ["50%", "54%"] } : {},
          nodeClick: false,
          data: tree,
          label: { rotate, minAngle },
          itemStyle: {
            borderColor: hierarchyBorder(appearance),
            borderWidth: config.border_width ?? SUNBURST_DEFAULTS.border_width
          },
          levels
        }
      ]
    };
  }

  // src/theme/backends.ts
  function overlayBackground(dark) {
    return dark ? "rgba(40,40,40,0.85)" : "rgba(255,255,255,0.85)";
  }
  function networkTheme(tokens) {
    const dark = tokens.scheme === "dark";
    return {
      palette: [...tokens.palette],
      positive_color: tokens.positive_color,
      negative_color: tokens.negative_color,
      label_color: tokens.fg_color,
      font_family: fontStack(tokens.font_family),
      scheme: tokens.scheme,
      background: tokens.bg_color,
      tooltip_background: overlayBackground(dark)
    };
  }
  function choroplethTheme(tokens) {
    const dark = tokens.scheme === "dark";
    return {
      scheme: tokens.scheme,
      background: tokens.bg_color,
      foreground: tokens.fg_color,
      font_family: fontStack(tokens.font_family),
      overlay: {
        background: overlayBackground(dark),
        foreground: tokens.fg_color,
        muted: dark ? "rgba(230,230,230,0.7)" : "rgba(26,26,26,0.65)"
      }
    };
  }
  var DIAGRAM_GRAYS = Object.freeze({
    light: Object.freeze({
      muted: "#6e6e6e",
      line: "#5c5c5c",
      surface: "#f3f3f3",
      "surface-alt": "#e6e6e6",
      border: "#8a8a8a"
    }),
    dark: Object.freeze({
      muted: "#999999",
      line: "#a3a3a3",
      surface: "#232323",
      "surface-alt": "#2e2e2e",
      border: "#6a6a6a"
    })
  });
  var DIAGRAM_SERIES = 8;
  function hex6(color) {
    let h = color.trim().replace("#", "");
    if (h.length === 3) h = [...h].map((c) => c + c).join("");
    return /^[0-9a-f]{6}$/i.test(h) ? h.toLowerCase() : null;
  }
  function flattenColor(color, background) {
    const m = /^rgba?\(\s*([\d.]+)\s*,\s*([\d.]+)\s*,\s*([\d.]+)\s*(?:,\s*([\d.]+)\s*)?\)$/i.exec(
      color.trim()
    );
    if (!m) return color;
    const a = m[4] === void 0 ? 1 : Number(m[4]);
    const base = hex6(background) ?? "ffffff";
    const channels2 = [m[1], m[2], m[3]].map((c, i) => {
      const under = Number.parseInt(base.slice(2 * i, 2 * i + 2), 16);
      const v = Math.round(a * Number(c) + (1 - a) * under);
      return Math.max(0, Math.min(255, v)).toString(16).padStart(2, "0");
    });
    return `#${channels2.join("")}`;
  }
  function diagramTheme(tokens) {
    const out = {
      bg: tokens.bg_color,
      fg: flattenColor(tokens.fg_color, tokens.bg_color),
      ...DIAGRAM_GRAYS[tokens.scheme],
      font: fontStack(tokens.font_family)
    };
    const palette = tokens.palette;
    if (palette.length > 0) {
      for (let i = 0; i < DIAGRAM_SERIES; i++) {
        out[`series-${i + 1}`] = palette[i % palette.length];
      }
      out.accent = palette[0];
    }
    return out;
  }

  // src/charts/survival/renderers.ts
  var NAME_MARGIN = 4;
  var SURVIVAL_RISK = "rtemis.survival_risk.v1";
  var survivalRenderers = {
    // Data: [time, row]; row -1 is the heading, and a row's last datum, past its
    // counts, is its name. A row's series is its curve's, and its text takes the
    // curve's color. The counts sit under the time axis's own coordinate of each time, so they stay aligned with its ticks
    // through resizing; the rows start `offset` pixels below the plot's bottom
    // edge, the coordinate of survival 0. The data of the heading and of the
    // names are at the time axis's minimum, so their coordinate is the plot's
    // left edge.
    [SURVIVAL_RISK]: (params, api) => {
      const p = params.itemPayload;
      const [x, edge] = api.coord([api.value(0), 0]);
      const top = edge + p.offset;
      const row = api.value(1);
      const font = api.font({ fontSize: p.fontSize });
      if (row < 0 && p.name !== null) {
        return {
          type: "text",
          style: {
            x: x - p.nameGap,
            y: top - p.lineHeight / 2,
            text: p.heading,
            align: "right",
            verticalAlign: "middle",
            font,
            fill: p.textColor
          }
        };
      }
      if (row < 0) {
        return {
          type: "text",
          x: x - p.headingOffset,
          y: top + p.rows * p.lineHeight / 2,
          rotation: Math.PI / 2,
          style: {
            text: p.heading,
            align: "center",
            verticalAlign: "middle",
            font,
            fill: p.textColor
          }
        };
      }
      if (params.dataIndex === p.labels.length) {
        return {
          type: "text",
          style: {
            x: x - p.nameGap,
            y: top + (row + 0.5) * p.lineHeight,
            text: p.name ?? "",
            align: "right",
            verticalAlign: "middle",
            width: Math.max(0, x - p.nameGap - NAME_MARGIN),
            overflow: "truncate",
            ellipsis: "\u2026",
            font,
            fill: api.visual("color")
          }
        };
      }
      return {
        type: "text",
        style: {
          x,
          y: top + (row + 0.5) * p.lineHeight,
          text: p.labels[params.dataIndex] ?? "",
          align: "center",
          verticalAlign: "middle",
          font,
          fill: api.visual("color")
        }
      };
    }
  };

  // src/charts/survival/fit.ts
  var GRID_LEFT = 70;
  var NAME_SHARE = 0.3;
  var GAP2 = 3;
  var LANDMARK_RADIUS = 3;
  var STEP = 8;
  var LANDMARK_STEPS = 4;
  var LANDMARK_OFFSET = [LANDMARK_RADIUS + GAP2, 0];
  var MEDIAN_OFFSET = [GAP2 + 1, -GAP2];
  var UNREADABLE = 10;
  var overlap = (a, b) => Math.max(0, Math.min(a.x + a.width, b.x + b.width) - Math.max(a.x, b.x)) * Math.max(0, Math.min(a.y + a.height, b.y + b.height) - Math.max(a.y, b.y));
  function clearest(boxes, obstacles, bounds) {
    let best = 0;
    let least = Number.POSITIVE_INFINITY;
    boxes.forEach((box, i) => {
      const outside = box.width * box.height - overlap(box, bounds);
      const covered = obstacles.reduce(
        (sum, o) => sum + (o.weight ?? 1) * overlap(box, o),
        UNREADABLE * outside
      );
      if (covered < least - 1e-6) {
        best = i;
        least = covered;
      }
    });
    return best;
  }
  function blankOf(height, font) {
    const size = Number(/([\d.]+)px/.exec(font)?.[1] ?? height);
    return 1 + Math.max(0, height - size) / 2;
  }
  function lineBox(a, b, width) {
    const [ax, ay, bx, by] = [...a, ...b];
    return {
      x: Math.min(ax, bx) - width / 2,
      y: Math.min(ay, by) - width / 2,
      width: Math.abs(ax - bx) + width,
      height: Math.abs(ay - by) + width
    };
  }
  function stepBoxes(points, width) {
    return points.slice(1).flatMap((next, i) => {
      const point = points[i];
      const corner = [next[0], point[1]];
      return [lineBox(point, corner, width), lineBox(corner, next, width)];
    });
  }
  function fitRiskNames(echarts, chart, option, isLeast = false) {
    const grid = option.grid;
    if (!(grid?.left === GRID_LEFT || isLeast && typeof grid?.left === "number")) return option;
    const room = namesRoom(echarts, chart, option);
    if (room === 0) return option;
    const widest = Math.min(NAME_MARGIN + Math.ceil(room) + 1, NAME_SHARE * chart.getWidth());
    const left = Math.max(grid.left, Math.round(widest));
    if (chart.getModel().getComponent("grid").get("left") !== left)
      chart.setOption({ grid: { left } });
    return { ...option, grid: { ...grid, left } };
  }
  var riskRows = (option) => [].concat(option.series ?? []).filter((s) => s?.renderItem === SURVIVAL_RISK).map((s) => s.itemPayload);
  function namesRoom(echarts, chart, option) {
    const theme = chart.getModel().getModel("textStyle");
    const [weight, family] = ["fontWeight", "fontFamily"].map((key) => theme.get(key));
    const rows = riskRows(option).filter(({ name }) => name);
    return Math.max(
      0,
      ...rows.flatMap(({ name, heading, nameGap, fontSize }) => {
        const font = `${weight ?? "normal"} ${fontSize}px ${family ?? "sans-serif"}`;
        return [name, heading].map(
          (text) => nameGap + echarts.format.getTextRect(text, font).width
        );
      })
    );
  }
  function riskNamesEdge(echarts, chart, option) {
    const room = namesRoom(echarts, chart, option);
    if (room === 0) return null;
    const plot = chart.getModel().getComponent("grid").coordinateSystem.getRect();
    return Math.max(NAME_MARGIN, plot.x - room);
  }
  function fitSurvivalLabels(echarts, chart, context) {
    const series = [].concat(context.option.series ?? []);
    if (!series.some((s) => s?.rtemisSurvivalLabel) || typeof chart?.getModel !== "function") return;
    const model = chart.getModel();
    const plot = model.getComponent("grid").coordinateSystem.getRect();
    const beside = { ...plot, width: chart.getWidth() - plot.x };
    const obstacles = [];
    const labels = [];
    series.forEach((s, index) => {
      const drawn = model.getSeriesByIndex(index);
      if (!drawn || model.isSeriesFiltered(drawn)) return;
      const pixel = (value) => drawn.coordinateSystem.dataToPoint(value);
      if (s.rtemisSurvivalLabel) {
        s.data.forEach(({ value, name }, item) => {
          const at = pixel(value);
          labels.push({ kind: s.rtemisSurvivalLabel, index, item, at, text: name });
          if (s.rtemisSurvivalLabel === "landmark") {
            obstacles.push(lineBox(at, at, 2 * LANDMARK_RADIUS));
          }
        });
      } else if (s.type === "line" && s.step && !s.stack) {
        const points = s.data.map((d) => pixel(d.slice(0, 2)));
        obstacles.push(...stepBoxes(points, s.lineStyle?.width ?? 2));
      }
      for (const mark of s.markLine?.data ?? []) {
        if (mark.xAxis === void 0) continue;
        const [x] = pixel([mark.xAxis, 0]);
        obstacles.push(lineBox([x, plot.y], [x, plot.y + plot.height], 1));
      }
    });
    labels.sort(
      (a, b) => Number(a.kind === "landmark") - Number(b.kind === "landmark") || a.at[0] - b.at[0]
    );
    const update = series.map(() => ({}));
    let isChanged = false;
    for (const { kind, index, item, at, text } of labels) {
      const datum = model.getSeriesByIndex(index).getData().getItemModel(item);
      const font = datum.getModel("label").getFont();
      const { width, height } = echarts.format.getTextRect(text, font);
      const blank2 = blankOf(height, font);
      const [x, y] = at;
      const offsets = [];
      let box;
      if (kind === "median") {
        box = ([above, beside2]) => ({
          x: x + beside2 - height + blank2,
          y: y - above - width,
          width: height - 2 * blank2,
          height: width
        });
        const [foot, side] = MEDIAN_OFFSET;
        const left = side + blank2 - 1;
        const top = plot.height / 2 - width;
        for (let up = 0; up === 0 || up <= top; up += STEP) {
          offsets.push([foot + up, left], [foot + up, height - left]);
        }
      } else {
        box = ([dx, dy]) => ({
          x: x + dx,
          y: y - LANDMARK_RADIUS + dy - height + blank2,
          width,
          height: height - 2 * blank2
        });
        const [right, above] = LANDMARK_OFFSET;
        const left = -right - width;
        const below = 2 * LANDMARK_RADIUS - above + height;
        for (let k = 0; k <= LANDMARK_STEPS; k++) {
          const out = k * STEP;
          offsets.push(
            [right + out, above - out],
            [left - out, below + out],
            [left - out, above - out],
            [right + out, below + out]
          );
        }
      }
      const boxes = offsets.map(box);
      const chosen = clearest(boxes, obstacles, kind === "median" ? plot : beside);
      const offset = offsets[chosen];
      obstacles.push({ ...boxes[chosen], weight: UNREADABLE });
      const row = update[index];
      row.data ?? (row.data = series[index].data.map((d) => ({ ...d })));
      row.data[item].label = { offset };
      if (String(datum.get(["label", "offset"])) !== String(offset)) isChanged = true;
    }
    if (isChanged) chart.setOption({ series: update });
  }

  // src/charts/survival/config.ts
  var SURVIVAL_CHART_CONFIG_MEMBERS = /* @__PURE__ */ membersOf(SURVIVAL_DEFAULTS);
  var OUTLINE_WIDTH = 3;
  function outlineColor({ background, dark }) {
    if (background === void 0 && dark === void 0) return void 0;
    const theme = (dark ? darkThemeTokens() : lightThemeTokens()).bg_color;
    if (background === void 0 || background === "transparent") return theme;
    const channels2 = channelsOf(background);
    return channels2 ? flattenColor(`rgba(${channels2.join(",")})`, theme) : background;
  }
  function survivalMedian(curve) {
    const tol = Math.sqrt(Number.EPSILON);
    const s = curve.survival;
    const t = curve.time;
    const i = s.findIndex((v) => v <= 0.5 + tol);
    if (i < 0) return null;
    if (Math.abs(s[i] - 0.5) > tol) return t[i];
    let end = t[t.length - 1];
    for (let k = i + 1; k < s.length; k++) {
      if (s[k] < 0.5 - tol) {
        end = t[k];
        break;
      }
    }
    return (t[i] + end) / 2;
  }
  var RISK_GAP = 12;
  var NAME_GAP = 1.5;
  var Y_NAME_GAP = 45;
  var RISK_PAD = 10;
  function buildSurvivalOption(data, config, appearance = {}) {
    const curves = data.curves.filter((c) => c.time.length > 0);
    if (curves.length === 0) throw new Error("A survival chart needs at least one recorded curve.");
    for (const c of curves) {
      if (c.survival.length !== c.time.length) {
        throw new Error("A survival curve needs one survival value per time.");
      }
    }
    const digits = config.digits ?? SURVIVAL_DEFAULTS.digits;
    const fmt = (v) => ddSci(v, digits);
    const count2 = (v) => typeof v === "number" && Number.isFinite(v) ? String(v) : "NA";
    const palette = asArray(config.palette);
    const colors = palette.length > 0 ? palette : appearance.palette ?? [];
    const colorOf = (i) => colors.length > 0 ? colors[i % colors.length] : void 0;
    const styled = (color) => color ? { color } : {};
    const outline = outlineColor(appearance);
    const legible = {
      opacity: 1,
      ...outline ? { textBorderColor: outline, textBorderWidth: OUTLINE_WIDTH } : {}
    };
    const names = curves.map((c, i) => c.name ?? (curves.length > 1 ? `Curve ${i + 1}` : "Survival"));
    let lo = Number.POSITIVE_INFINITY;
    let hi = Number.NEGATIVE_INFINITY;
    for (const c of curves) {
      lo = Math.min(lo, c.time[0]);
      hi = Math.max(hi, c.time[c.time.length - 1]);
    }
    const domain = hi > lo ? [lo, hi] : [lo - 0.5, hi + 0.5];
    const dimensions2 = [
      "time",
      "survival",
      ...["Survival", "Lower", "Upper", "At risk", "Censored"].map((name) => ({
        name,
        type: "ordinal"
      }))
    ];
    const encode = { x: 0, y: 1, tooltip: [0, 2, 3, 4, 5, 6] };
    const series = [];
    const showMedian = config.show_median ?? SURVIVAL_DEFAULTS.show_median;
    const landmarks = [...new Set(asArray(config.landmarks))].sort((a, b) => a - b);
    curves.forEach((c, i) => {
      const name = names[i];
      const color = colorOf(i);
      const values = c.time.map((t, j) => [
        t,
        c.survival[j],
        fmt(c.survival[j]),
        fmt(c.lower?.[j]),
        fmt(c.upper?.[j]),
        count2(c.n_risk?.[j]),
        count2(c.n_censor?.[j])
      ]);
      series.push({
        type: "line",
        name,
        data: values,
        step: "end",
        smooth: false,
        showSymbol: true,
        symbol: "circle",
        symbolSize: 6,
        clip: false,
        lineStyle: { ...styled(color), width: config.line_width ?? SURVIVAL_DEFAULTS.line_width },
        // Transparent symbols are the hover targets of each step.
        itemStyle: { ...styled(color), opacity: c.time.length === 1 ? 1 : 0 },
        emphasis: { itemStyle: { opacity: 1 } },
        dimensions: dimensions2,
        encode,
        z: 3
      });
      if ((config.show_ci ?? SURVIVAL_DEFAULTS.show_ci) && c.lower && c.upper) {
        const lower = c.lower;
        const upper = c.upper;
        const known = c.time.map((_, j) => lower[j] != null && upper[j] != null);
        for (const band of ["lower", "width"]) {
          const at = (j) => band === "lower" ? lower[j] : upper[j] - lower[j];
          const points = [];
          c.time.forEach((t, j) => {
            if (j > 0 && known[j - 1] && !known[j]) points.push([t, at(j - 1)]);
            points.push([t, known[j] ? at(j) : null]);
          });
          series.push({
            type: "line",
            symbol: "circle",
            name,
            step: "end",
            stack: `ci-${i}`,
            stackStrategy: "all",
            data: points,
            showSymbol: false,
            connectNulls: false,
            silent: true,
            legendHoverLink: false,
            itemStyle: styled(color),
            lineStyle: { opacity: 0 },
            areaStyle: {
              ...styled(color),
              opacity: band === "lower" ? 0 : config.ci_opacity ?? SURVIVAL_DEFAULTS.ci_opacity
            },
            z: 1
          });
        }
      }
      if ((config.show_censors ?? SURVIVAL_DEFAULTS.show_censors) && c.n_censor) {
        const censored = values.filter((_, j) => (c.n_censor?.[j] ?? 0) > 0);
        if (censored.length > 0) {
          series.push({
            type: "scatter",
            name,
            data: censored,
            symbol: "rect",
            symbolSize: [1.5, config.censor_size ?? SURVIVAL_DEFAULTS.censor_size],
            clip: false,
            itemStyle: styled(color),
            dimensions: dimensions2,
            encode,
            z: 4
          });
        }
      }
      const median = showMedian ? survivalMedian(c) : null;
      if (median !== null) {
        series.push({
          type: "line",
          symbol: "circle",
          name,
          data: [
            [domain[0], 0.5],
            [median, 0]
          ],
          step: "end",
          showSymbol: false,
          silent: true,
          legendHoverLink: false,
          itemStyle: styled(color),
          lineStyle: { ...styled(color), type: "dashed", opacity: 0.7 },
          z: 2
        });
        series.push({
          type: "scatter",
          name,
          data: [{ value: [median, 0], name: `Median ${formatNumber(median)}` }],
          symbolSize: 0,
          silent: true,
          legendHoverLink: false,
          clip: false,
          itemStyle: styled(color),
          rtemisSurvivalLabel: "median",
          // Upright beside the vertical dropline, rising from the time axis;
          // `fitSurvivalLabels()` keeps the labels of close medians apart.
          label: {
            show: true,
            position: "top",
            distance: 0,
            offset: MEDIAN_OFFSET,
            rotate: 90,
            align: "left",
            verticalAlign: "bottom",
            formatter: "{b}",
            color: "inherit",
            fontSize: 11,
            ...legible
          },
          z: 5
        });
      }
      const shown = landmarks.filter(
        (t) => t >= c.time[0] && t <= c.time[c.time.length - 1]
      );
      if (shown.length > 0) {
        series.push({
          type: "scatter",
          name,
          data: shown.map((t) => {
            let s = c.survival[0];
            c.time.forEach((u, j) => {
              if (u <= t) s = c.survival[j];
            });
            return { value: [t, s], name: `${Math.round(s * 100)}%` };
          }),
          symbolSize: 2 * LANDMARK_RADIUS,
          clip: false,
          itemStyle: styled(color),
          rtemisSurvivalLabel: "landmark",
          // Above the point and to its right: the curve comes from the left at
          // or above the point, and leaves at or below it. `fitSurvivalLabels()`
          // moves a label that another curve or label covers there.
          label: {
            show: true,
            position: "top",
            distance: 0,
            offset: LANDMARK_OFFSET,
            align: "left",
            verticalAlign: "bottom",
            formatter: "{b}",
            color: "inherit",
            ...legible
          },
          z: 5
        });
      }
    });
    const references = landmarks.filter((t) => t >= domain[0] && t <= domain[1]);
    if (references.length > 0) {
      series.push({
        type: "line",
        data: [],
        silent: true,
        markLine: {
          silent: true,
          animation: false,
          symbol: "none",
          lineStyle: {
            color: appearance.neutral ?? SIGN_COLORS.neutral,
            type: "dashed",
            width: 1,
            opacity: 0.7
          },
          label: { show: false },
          data: references.map((t) => ({ xAxis: t }))
        }
      });
    }
    const riskTable = config.risk_table ?? SURVIVAL_DEFAULTS.risk_table;
    const risk = riskTable ? data.risk : null;
    if (riskTable && !risk) {
      throw new Error("Supply risk records to draw the number-at-risk table.");
    }
    const grid = withAutoTop(
      {
        left: config.margin_left ?? GRID_LEFT,
        right: config.margin_right ?? 30,
        top: config.margin_top ?? (config.title ? 50 : 25),
        bottom: config.margin_bottom ?? 60,
        containLabel: false
      },
      config.margin_top == null
    );
    if (risk) {
      if (risk.counts.length !== curves.length || risk.counts.some((r) => r.length !== risk.time.length)) {
        throw new Error("Supply one risk count per curve and risk time.");
      }
      const base = {
        offset: 0,
        lineHeight: 0,
        rows: curves.length,
        fontSize: 0,
        heading: "At risk",
        // `layoutSurvivalRisk()` sets both, from the first counts and from the y
        // axis name below.
        nameGap: 0,
        headingOffset: 0,
        textColor: appearance.textColor ?? (appearance.dark ? darkThemeTokens() : lightThemeTokens()).fg_color
      };
      const isNamed = (config.show_risk_names ?? SURVIVAL_DEFAULTS.show_risk_names) && (curves.length > 1 || curves[0]?.name != null);
      curves.forEach((_, i) => {
        const payload = {
          ...base,
          name: isNamed ? names[i] : null,
          labels: risk.time.map((_2, k) => count2(risk.counts[i]?.[k]))
        };
        series.push({
          type: "custom",
          name: names[i],
          renderItem: SURVIVAL_RISK,
          clip: false,
          silent: true,
          legendHoverLink: false,
          tooltip: { show: false },
          itemStyle: styled(colorOf(i)),
          itemPayload: payload,
          data: [...risk.time, ...isNamed ? [domain[0]] : []].map((t) => [t, i]),
          z: 5
        });
      });
      series.push({
        type: "custom",
        renderItem: SURVIVAL_RISK,
        clip: false,
        silent: true,
        tooltip: { show: false },
        itemPayload: { ...base, name: isNamed ? "" : null, labels: [] },
        data: [[domain[0], -1]],
        z: 5
      });
    }
    const legendShown = (config.legend ?? SURVIVAL_DEFAULTS.legend) && !(curves.length === 1 && curves[0]?.name == null);
    const riskTimes = risk ? [...risk.time] : null;
    return layoutSurvivalRisk({
      ...titleAndCaption(config.title ? { text: config.title } : null, config),
      grid,
      xAxis: withGridlines(
        {
          type: "value",
          min: domain[0],
          max: domain[1],
          name: config.xlab ?? SURVIVAL_DEFAULTS.xlab,
          nameGap: 30,
          // With the strip, the axis labels exactly the risk times.
          ...riskTimes ? { axisLabel: { customValues: riskTimes }, axisTick: { customValues: riskTimes } } : {}
        },
        config.show_x_grid
      ),
      yAxis: withGridlines(
        {
          type: "value",
          min: 0,
          max: 1,
          name: config.ylab ?? SURVIVAL_DEFAULTS.ylab,
          nameGap: Y_NAME_GAP,
          axisLabel: { formatter: probabilityLabel }
        },
        config.show_y_grid
      ),
      legend: {
        show: legendShown,
        data: names,
        padding: 0,
        itemStyle: { opacity: 1 }
      },
      tooltip: { trigger: "item", confine: true },
      series,
      ...progressive(series)
    });
  }
  function probabilityLabel(value) {
    const decimals = String(value).split(".")[1]?.length ?? 0;
    return value.toFixed(Math.max(2, decimals));
  }
  function firstMargin(margin, fallback) {
    if (Array.isArray(margin)) return Number(margin[0]) || 0;
    return typeof margin === "number" ? margin : fallback;
  }
  function layoutSurvivalRisk(option, tokens) {
    const series = Array.isArray(option.series) ? option.series : [];
    const strips = series.filter((s) => s?.renderItem === SURVIVAL_RISK);
    if (strips.length === 0) return option;
    const x = Array.isArray(option.xAxis) ? option.xAxis[0] : option.xAxis;
    const sizes = tokens ? themeFontSizes(tokens) : null;
    const size = (style, fallback = 12) => {
      const v = style?.fontSize;
      return typeof v === "number" ? v : fallback;
    };
    const labelSize = sizes?.axisLabel ?? 12;
    const nameSize = sizes?.base ?? 12;
    const themeMargin = tokens?.axis_name_gap === void 0 || tokens.axis_name_gap === null ? 0 : tokens.axis_name_gap * nameSize;
    const nameGap = typeof x?.nameGap === "number" ? x.nameGap : 30;
    const fontSize = size(x?.axisLabel, labelSize);
    const margin = x?.nameTextStyle?.textMargin;
    const [above, below] = Array.isArray(margin) ? [Number(margin[0]) || 0, Number(margin[2] ?? margin[0]) || 0] : typeof margin === "number" ? [margin, margin] : [themeMargin, themeMargin];
    const offset = nameGap + above + Math.ceil(size(x?.nameTextStyle, nameSize) * 1.3) + below + RISK_GAP;
    const lineHeight = Math.round(fontSize * 1.6);
    const y = Array.isArray(option.yAxis) ? option.yAxis[0] : option.yAxis;
    const location = y?.nameLocation ?? tokens?.axis_name_location ?? "middle";
    const centered = location === "middle" || location === "center";
    const yGap = centered && typeof y?.nameGap === "number" ? y.nameGap : Y_NAME_GAP;
    const yMargin = firstMargin(
      y?.nameTextStyle?.textMargin,
      themeMargin
    );
    const yLabel = y?.axisLabel;
    const labelsExtent = (typeof yLabel?.margin === "number" ? yLabel.margin : 8) + 4 * 0.6 * size(y?.axisLabel, labelSize);
    const nameEdge = Math.max(yGap, Y_NAME_GAP, centered && yMargin > 0 ? labelsExtent + yMargin : 0);
    const headingOffset = nameEdge + size(y?.nameTextStyle, nameSize) / 2;
    const payloads = strips.map((s) => s.itemPayload);
    const first = payloads[0];
    const header = first.name === null ? 0 : lineHeight;
    const start = strips[0]?.data?.[0]?.[0];
    const digits = start === x?.min ? Math.max(...payloads.map((p) => p.labels[0]?.length ?? 0)) : 0;
    const riskNameGap = Math.ceil((NAME_GAP + digits * 0.6 / 2) * fontSize);
    strips.forEach((s, i) => {
      s.itemPayload = {
        ...payloads[i],
        offset: offset + header,
        lineHeight,
        fontSize,
        nameGap: riskNameGap,
        headingOffset
      };
    });
    if (x) x.axisLabel = { ...x.axisLabel, showMinLabel: true, showMaxLabel: true };
    const grid = Array.isArray(option.grid) ? option.grid[0] : option.grid;
    if (grid) grid.bottom = offset + header + first.rows * lineHeight + RISK_PAD;
    return option;
  }

  // src/charts/timeseries/renderers.ts
  var AXIS_LABELS = "rtemis.axis_labels.v1";
  var timeSeriesRenderers = {
    // Data: [time, text]. Each label sits 10 pixels below the plot under its
    // time's coordinate, so irregular spacing stays true through zoom and
    // resizing; a time outside the plot draws nothing.
    [AXIS_LABELS]: (params, api) => {
      const [x] = api.coord([api.value(0), 0]);
      const box = params.coordSys;
      if (x < box.x - 1 || x > box.x + box.width + 1) return void 0;
      return {
        type: "text",
        style: {
          x,
          y: box.y + box.height + 10,
          text: String(api.value(1)),
          align: "center",
          verticalAlign: "top",
          fill: api.visual("color"),
          font: api.font({})
        }
      };
    }
  };

  // src/charts/timeseries/config.ts
  var TIMESERIES_CHART_CONFIG_MEMBERS = /* @__PURE__ */ membersOf(TIMESERIES_DEFAULTS);
  function timeSeriesAxisNames(config) {
    return {
      x: axisName(config.xlab, config.x),
      y: axisName(config.ylab, onlyColumn(config.y)),
      y2: axisName(config.y2lab, onlyColumn(config.y2))
    };
  }
  var SUMMARIES = {
    mean: (v) => v.reduce((a, b) => a + b, 0) / v.length,
    min: (v) => extent(v)[0],
    max: (v) => extent(v)[1],
    sum: (v) => v.reduce((a, b) => a + b, 0)
  };
  function positionOf(sorted, v) {
    let low = 0;
    let high = sorted.length;
    while (low < high) {
      const mid = low + high >> 1;
      if (sorted[mid] < v) low = mid + 1;
      else high = mid;
    }
    return low;
  }
  function rollingMedian(values, width, offset, required) {
    const sorted = [];
    const enter = (k) => {
      const v = values[k];
      if (typeof v === "number") sorted.splice(positionOf(sorted, v), 0, v);
    };
    for (let k = 0; k < width - 1 - offset; k++) enter(k);
    return values.map((_, i) => {
      enter(i - offset + width - 1);
      const gone = values[i - offset - 1];
      if (typeof gone === "number") sorted.splice(positionOf(sorted, gone), 1);
      const n = sorted.length;
      if (n < required) return null;
      const m = n >> 1;
      return n % 2 ? sorted[m] : (sorted[m - 1] + sorted[m]) / 2;
    });
  }
  function rollingValues(values, config) {
    const fn = config.roll_fn ?? TIMESERIES_DEFAULTS.roll_fn;
    if (fn === "none") return values.map(() => null);
    const width = config.window ?? TIMESERIES_DEFAULTS.window;
    const required = config.min_obs ?? (fn === "sum" ? width : Math.floor(width / 2) + 1);
    const align = config.align ?? TIMESERIES_DEFAULTS.align;
    const offset = align === "right" ? width - 1 : align === "left" ? 0 : Math.floor((width - 1) / 2);
    if (fn === "median") return rollingMedian(values, width, offset, required);
    return values.map((_, i) => {
      const start = Math.max(i - offset, 0);
      const end = Math.min(i - offset + width - 1, values.length - 1);
      const present3 = [];
      for (let k = start; k <= end; k++) {
        const v = values[k];
        if (typeof v === "number") present3.push(v);
      }
      return present3.length < required ? null : SUMMARIES[fn](present3);
    });
  }
  function samples(data, config) {
    const x = config.x;
    const yColumns = asArray(config.y);
    if (!x || yColumns.length === 0) {
      throw new Error("A time series chart needs both `x` and `y` set to draw.");
    }
    const times = (name, member) => {
      const time = isTime(data, name);
      const values = column(data.columns, name, member).map((v, i) => {
        const t = time ? timeMs(v) : typeof v === "number" && !Number.isNaN(v) ? v : null;
        if (t !== null && !Number.isFinite(t)) {
          throw new Error(
            `Column '${name}' (config member '${member}') must hold finite times; row ${i + 1} holds '${String(v)}'.`
          );
        }
        return t;
      });
      return { time, values };
    };
    const numbers = (name, member) => column(data.columns, name, member).map((v, i) => {
      if (v === null || v === void 0 || typeof v === "number" && Number.isNaN(v)) return null;
      if (typeof v !== "number" || !Number.isFinite(v)) {
        throw new Error(
          `Column '${name}' (config member '${member}') must hold finite numbers or missing values; row ${i + 1} holds '${String(v)}'.`
        );
      }
      return v;
    });
    const sample = (name, axis, xs, ys, keep) => {
      const rows = xs.flatMap((t, i) => t !== null && keep(i) ? [i] : []);
      rows.sort((a, b) => xs[a] - xs[b]);
      return { name, axis, x: rows.map((i) => xs[i]), y: rows.map((i) => ys[i] ?? null) };
    };
    const primaryX = times(x, "x");
    const y2Columns = asArray(config.y2);
    if (config.x2 && y2Columns.length === 0) {
      throw new Error("Supply `y2` with `x2`, or unset both.");
    }
    const secondaryX = config.x2 ? times(config.x2, "x2") : primaryX;
    if (secondaryX.time !== primaryX.time) {
      throw new Error("Use numeric time throughout, or dates and date-times throughout.");
    }
    const bound = [
      ...yColumns.map((name) => ({ name, label: name, axis: 0, member: "y" })),
      ...y2Columns.map((name) => ({
        name,
        label: yColumns.includes(name) ? `${name} (right)` : name,
        axis: 1,
        member: "y2"
      }))
    ];
    const split = (axis) => {
      const xs = axis === 0 ? primaryX.values : secondaryX.values;
      const parts = bound.filter((b) => b.axis === axis);
      if (!config.group) {
        return parts.map((b) => sample(b.label, axis, xs, numbers(b.name, b.member), () => true));
      }
      const groups = textColumn(data, config.group, "group");
      const levels = distinct(groups, levelsOf(data, config.group));
      return parts.flatMap((b) => {
        const ys = numbers(b.name, b.member);
        return levels.map(
          (level) => sample(
            bound.length === 1 ? level : `${b.label} / ${level}`,
            axis,
            xs,
            ys,
            (i) => groups[i] === level
          )
        );
      });
    };
    const primary = split(0);
    const secondary = split(1);
    if (![...primary, ...secondary].some((s) => s.y.some((v) => v !== null))) {
      throw new Error("A time series chart needs at least one time with a value.");
    }
    return { primary, secondary, time: primaryX.time };
  }
  function sortedRows(xs) {
    const rows = xs.flatMap((t, i) => t === null ? [] : [i]);
    return rows.sort((a, b) => xs[a] - xs[b]);
  }
  function buildTimeSeriesOption(data, config, appearance = {}) {
    const neutral = appearance.neutral ?? SIGN_COLORS.neutral;
    const { primary, secondary, time } = samples(data, config);
    const points = config.points ?? TIMESERIES_DEFAULTS.points;
    const rawOpacity = config.raw_opacity ?? TIMESERIES_DEFAULTS.raw_opacity;
    const pair = (xs2, ys) => xs2.map((t, i) => [t, ys[i] ?? null]);
    const series = [];
    const rolling = config.roll_fn ?? TIMESERIES_DEFAULTS.roll_fn;
    const rolledIndices = /* @__PURE__ */ new Set();
    for (const s of [...primary, ...secondary]) {
      const raw = {
        type: "line",
        name: s.name,
        data: pair(s.x, s.y),
        showSymbol: points,
        // Filled, where ECharts' default `emptyCircle` fills with the canvas
        // background.
        symbol: "circle",
        symbolSize: 5,
        lineStyle: { width: points ? 0 : 1, opacity: rawOpacity },
        itemStyle: { opacity: rawOpacity },
        yAxisIndex: s.axis
      };
      series.push(raw);
      if (rolling !== "none") {
        const rolled = rollingValues(s.y, config);
        if (rolled.some((v) => v !== null && !Number.isFinite(v))) {
          throw new Error("Rescale values to keep rolling summaries finite.");
        }
        rolledIndices.add(series.length);
        series.push({
          ...raw,
          data: pair(s.x, rolled),
          showSymbol: false,
          lineStyle: {
            width: config.roll_width ?? TIMESERIES_DEFAULTS.roll_width,
            ...config.roll_color ? { color: config.roll_color } : {}
          },
          itemStyle: { opacity: 1 }
        });
      }
    }
    const names = timeSeriesAxisNames(config);
    const xs = time ? column(data.columns, config.x, "x").map(timeMs) : column(data.columns, config.x, "x").map(
      (v) => typeof v === "number" && Number.isFinite(v) ? v : null
    );
    const xAxis = {
      type: time ? "time" : "value",
      scale: true,
      ...time ? { axisLabel: { ...TIME_AXIS_LABEL } } : {},
      ...names.x ? { name: names.x } : {},
      ...limitRange(config.xlim, "xlim", () => calcLimits(xs))
    };
    if (config.zt || config.shade_bin) {
      if (config.x2) {
        throw new Error("Zeitgeber labels and shading follow `x`: unset `x2`.");
      }
    }
    const order2 = sortedRows(xs);
    if (config.zt) {
      const every = config.show_zt_every ?? TIMESERIES_DEFAULTS.show_zt_every;
      const labels = column(data.columns, config.zt, "zt");
      labels.forEach((v, i) => {
        if (typeof v !== "number" || !Number.isFinite(v)) {
          throw new Error(
            `Column '${config.zt}' (config member 'zt') must hold a finite number in every row; row ${i + 1} holds '${String(v)}'.`
          );
        }
      });
      const [from, to] = statedLimits(config.xlim, "xlim") ?? [null, null];
      const isShown = (t) => (from === null || t >= from) && (to === null || t <= to);
      const keep = order2.filter(
        (row, k) => (k % every === 0 || labels[row] === 0) && isShown(xs[row])
      );
      xAxis.axisLabel = { show: false };
      series.push({
        type: "custom",
        name: "",
        renderItem: AXIS_LABELS,
        // The renderer draws the labels in the series color.
        itemStyle: { color: neutral },
        silent: true,
        clip: false,
        dimensions: [
          { name: "time", type: "float" },
          { name: "text", type: "ordinal" }
        ],
        encode: { x: 0, y: -1, tooltip: -1 },
        data: keep.map((row) => [xs[row], String(labels[row])])
      });
    }
    if (config.shade_bin) {
      const flags = column(data.columns, config.shade_bin, "shade_bin");
      flags.forEach((v, i) => {
        if (v !== 0 && v !== 1) {
          throw new Error(
            `Column '${config.shade_bin}' (config member 'shade_bin') must hold 0 or 1 in every row; row ${i + 1} holds '${String(v)}'.`
          );
        }
      });
      const runs = [];
      order2.forEach((row, k) => {
        const on = flags[row] === 1;
        if (runs[runs.length - 1]?.on !== on) runs.push({ on, start: k });
      });
      const area = runs.flatMap((run, r) => {
        if (!run.on) return [];
        const next = runs[r + 1];
        const end = next ? next.start - 1 : order2.length - 1;
        return [
          [
            { xAxis: xs[order2[run.start]], itemStyle: { color: neutral, opacity: 0.15 } },
            { xAxis: xs[order2[end]] }
          ]
        ];
      });
      if (area.length > 0 && series[0]) {
        series[0].markArea = { silent: true, label: { show: false }, data: area };
      }
    }
    const leftRange = () => calcLimits(
      series.filter((s) => s.type === "line" && s.yAxisIndex === 0).flatMap((s) => s.data.map(([, y]) => y))
    );
    const yAxis = [
      withGridlines(
        {
          type: "value",
          scale: true,
          ...names.y ? { name: names.y } : {},
          ...limitRange(config.ylim, "ylim", leftRange)
        },
        config.show_y_grid
      )
    ];
    if (secondary.length > 0) {
      yAxis.push({
        type: "value",
        scale: true,
        position: "right",
        ...names.y2 ? { name: names.y2 } : {},
        splitLine: { show: false }
      });
    }
    const grid = cartesianGrid(config, Boolean(names.x || names.y || names.y2));
    const dataZoom = config.zoom ?? TIMESERIES_DEFAULTS.zoom ? axisZoom("x", grid) : void 0;
    const palette = asArray(config.palette);
    return {
      ...config.title ? { title: { text: config.title } } : {},
      ...time ? { useUTC: true } : {},
      ...palette.length > 0 ? { color: [...palette] } : {},
      tooltip: {
        trigger: "axis",
        formatter: (params) => axisTooltip(params, rolledIndices, rolling)
      },
      legend: {
        data: [...primary, ...secondary].map((s) => s.name),
        itemStyle: { opacity: 1 }
      },
      grid,
      ...dataZoom ? { dataZoom } : {},
      xAxis: withGridlines(xAxis, config.show_x_grid),
      // One left axis is an object, as in the other builders; with `y2`, the
      // two axes are an array.
      yAxis: yAxis.length === 1 ? yAxis[0] : yAxis,
      series
    };
  }
  function axisTooltip(params, rolledIndices, rolling) {
    const list5 = [params].flat();
    if (list5.length === 0) return "";
    const rows = /* @__PURE__ */ new Map();
    for (const p of list5) {
      const y = Array.isArray(p.value) ? p.value[1] : p.value;
      if (typeof y !== "number" || !Number.isFinite(y)) continue;
      const name = p.seriesName ?? "";
      const row = rows.get(name) ?? { marker: p.marker ?? "" };
      if (rolledIndices.has(p.seriesIndex ?? -1)) row.roll = y;
      else row.raw = y;
      rows.set(name, row);
    }
    const value = (v) => v === void 0 ? "\u2013" : String(tooltipValue(v));
    const lines = [...rows].map(([name, row]) => {
      const summary2 = row.roll === void 0 ? "" : ` <span style="opacity:0.7">${rolling} ${value(row.roll)}</span>`;
      return `${row.marker}${escapeHtml(name)}&nbsp;&nbsp;<b>${value(row.raw)}</b>${summary2}`;
    });
    return [escapeHtml(list5[0]?.axisValueLabel ?? ""), ...lines].join("<br/>");
  }

  // src/charts/choropleth/locations.ts
  var STATE_ABBR_TO_FIPS = {
    AL: "01",
    AK: "02",
    AZ: "04",
    AR: "05",
    CA: "06",
    CO: "08",
    CT: "09",
    DE: "10",
    DC: "11",
    FL: "12",
    GA: "13",
    HI: "15",
    ID: "16",
    IL: "17",
    IN: "18",
    IA: "19",
    KS: "20",
    KY: "21",
    LA: "22",
    ME: "23",
    MD: "24",
    MA: "25",
    MI: "26",
    MN: "27",
    MS: "28",
    MO: "29",
    MT: "30",
    NE: "31",
    NV: "32",
    NH: "33",
    NJ: "34",
    NM: "35",
    NY: "36",
    NC: "37",
    ND: "38",
    OH: "39",
    OK: "40",
    OR: "41",
    PA: "42",
    RI: "44",
    SC: "45",
    SD: "46",
    TN: "47",
    TX: "48",
    UT: "49",
    VT: "50",
    VA: "51",
    WA: "53",
    WV: "54",
    WI: "55",
    WY: "56",
    PR: "72",
    VI: "78",
    GU: "66",
    AS: "60",
    MP: "69"
  };
  var STATE_NAME_TO_FIPS = {
    alabama: "01",
    alaska: "02",
    "american samoa": "60",
    arizona: "04",
    arkansas: "05",
    california: "06",
    colorado: "08",
    "commonwealth of the northern mariana islands": "69",
    connecticut: "09",
    delaware: "10",
    "district of columbia": "11",
    florida: "12",
    georgia: "13",
    guam: "66",
    hawaii: "15",
    idaho: "16",
    illinois: "17",
    indiana: "18",
    iowa: "19",
    kansas: "20",
    kentucky: "21",
    louisiana: "22",
    maine: "23",
    maryland: "24",
    massachusetts: "25",
    michigan: "26",
    minnesota: "27",
    mississippi: "28",
    missouri: "29",
    montana: "30",
    nebraska: "31",
    nevada: "32",
    "new hampshire": "33",
    "new jersey": "34",
    "new mexico": "35",
    "new york": "36",
    "north carolina": "37",
    "north dakota": "38",
    ohio: "39",
    oklahoma: "40",
    oregon: "41",
    pennsylvania: "42",
    "puerto rico": "72",
    "rhode island": "44",
    "south carolina": "45",
    "south dakota": "46",
    tennessee: "47",
    texas: "48",
    "united states virgin islands": "78",
    utah: "49",
    vermont: "50",
    virginia: "51",
    washington: "53",
    "west virginia": "54",
    wisconsin: "55",
    wyoming: "56"
  };
  var ISO2_TO_ISO3 = {
    AE: "ARE",
    AF: "AFG",
    AL: "ALB",
    AM: "ARM",
    AO: "AGO",
    AQ: "ATA",
    AR: "ARG",
    AT: "AUT",
    AU: "AUS",
    AZ: "AZE",
    BA: "BIH",
    BD: "BGD",
    BE: "BEL",
    BF: "BFA",
    BG: "BGR",
    BI: "BDI",
    BJ: "BEN",
    BN: "BRN",
    BO: "BOL",
    BR: "BRA",
    BS: "BHS",
    BT: "BTN",
    BW: "BWA",
    BY: "BLR",
    BZ: "BLZ",
    CA: "CAN",
    CD: "COD",
    CF: "CAF",
    CG: "COG",
    CH: "CHE",
    CI: "CIV",
    CL: "CHL",
    CM: "CMR",
    CN: "CHN",
    CO: "COL",
    CR: "CRI",
    CU: "CUB",
    CY: "CYP",
    CZ: "CZE",
    DE: "DEU",
    DJ: "DJI",
    DK: "DNK",
    DO: "DOM",
    DZ: "DZA",
    EC: "ECU",
    EE: "EST",
    EG: "EGY",
    EH: "ESH",
    ER: "ERI",
    ES: "ESP",
    ET: "ETH",
    FI: "FIN",
    FJ: "FJI",
    FK: "FLK",
    FR: "FRA",
    GA: "GAB",
    GB: "GBR",
    GE: "GEO",
    GH: "GHA",
    GL: "GRL",
    GM: "GMB",
    GN: "GIN",
    GQ: "GNQ",
    GR: "GRC",
    GT: "GTM",
    GW: "GNB",
    GY: "GUY",
    HN: "HND",
    HR: "HRV",
    HT: "HTI",
    HU: "HUN",
    ID: "IDN",
    IE: "IRL",
    IL: "ISR",
    IN: "IND",
    IQ: "IRQ",
    IR: "IRN",
    IS: "ISL",
    IT: "ITA",
    JM: "JAM",
    JO: "JOR",
    JP: "JPN",
    KE: "KEN",
    KG: "KGZ",
    KH: "KHM",
    KP: "PRK",
    KR: "KOR",
    KW: "KWT",
    KZ: "KAZ",
    LA: "LAO",
    LB: "LBN",
    LK: "LKA",
    LR: "LBR",
    LS: "LSO",
    LT: "LTU",
    LU: "LUX",
    LV: "LVA",
    LY: "LBY",
    MA: "MAR",
    MD: "MDA",
    ME: "MNE",
    MG: "MDG",
    MK: "MKD",
    ML: "MLI",
    MM: "MMR",
    MN: "MNG",
    MR: "MRT",
    MW: "MWI",
    MX: "MEX",
    MY: "MYS",
    MZ: "MOZ",
    NA: "NAM",
    NC: "NCL",
    NE: "NER",
    NG: "NGA",
    NI: "NIC",
    NL: "NLD",
    NO: "NOR",
    NP: "NPL",
    NZ: "NZL",
    OM: "OMN",
    PA: "PAN",
    PE: "PER",
    PG: "PNG",
    PH: "PHL",
    PK: "PAK",
    PL: "POL",
    PR: "PRI",
    PS: "PSE",
    PT: "PRT",
    PY: "PRY",
    QA: "QAT",
    RO: "ROU",
    RS: "SRB",
    RU: "RUS",
    RW: "RWA",
    SA: "SAU",
    SB: "SLB",
    SD: "SDN",
    SE: "SWE",
    SI: "SVN",
    SK: "SVK",
    SL: "SLE",
    SN: "SEN",
    SO: "SOM",
    SR: "SUR",
    SS: "SSD",
    SV: "SLV",
    SY: "SYR",
    SZ: "SWZ",
    TD: "TCD",
    TF: "ATF",
    TG: "TGO",
    TH: "THA",
    TJ: "TJK",
    TL: "TLS",
    TM: "TKM",
    TN: "TUN",
    TR: "TUR",
    TT: "TTO",
    TW: "TWN",
    TZ: "TZA",
    UA: "UKR",
    UG: "UGA",
    US: "USA",
    UY: "URY",
    UZ: "UZB",
    VE: "VEN",
    VN: "VNM",
    VU: "VUT",
    YE: "YEM",
    ZA: "ZAF",
    ZM: "ZMB",
    ZW: "ZWE"
  };
  var digitsOf = (s) => s.replace(/[^0-9]/g, "");
  function normalizeLocation(raw, resolution) {
    if (raw === null || raw === void 0) return null;
    const s = String(raw).trim();
    if (!s) return null;
    if (resolution === "county") {
      const d = digitsOf(s);
      return d && d.length <= 5 ? d.padStart(5, "0") : null;
    }
    if (resolution === "state") {
      const d = digitsOf(s);
      if (d) return d.length <= 2 ? d.padStart(2, "0") : null;
      return STATE_ABBR_TO_FIPS[s.toUpperCase()] ?? STATE_NAME_TO_FIPS[s.toLowerCase()] ?? null;
    }
    const up = s.toUpperCase();
    if (up.length === 3) return up;
    if (up.length === 2) return ISO2_TO_ISO3[up] ?? null;
    return null;
  }

  // src/charts/choropleth/config.ts
  var CHOROPLETH_COLORMAPS = Object.freeze([
    "blues",
    "viridis",
    "ylorrd",
    "greens",
    "magma",
    "rdbu",
    "rdylgn",
    "spectral",
    "brbg"
  ]);
  var CHOROPLETH_CHART_CONFIG_MEMBERS = /* @__PURE__ */ membersOf(CHOROPLETH_DEFAULTS);
  var UNITED_STATES = {
    center: [-96, 38],
    zoom: 2.6,
    bounds: [-124.8, 24.5, -66.9, 49.4]
  };
  var CHOROPLETH_GEOMETRY = Object.freeze({
    country: {
      object: "countries",
      center: [0, 20],
      zoom: 0.4,
      // Without Antarctica, which a map of values can leave behind its legend.
      bounds: [-180, -56, 180, 84]
    },
    state: { object: "states", ...UNITED_STATES },
    county: { object: "counties", ...UNITED_STATES }
  });
  var WORLD_SIZE = 512;
  var VIEW_PADDING = 8;
  var mercator = (latitude) => Math.asinh(Math.tan(latitude * Math.PI / 180)) / (2 * Math.PI);
  var latitudeOf = (share) => Math.atan(Math.sinh(2 * Math.PI * share)) * 180 / Math.PI;
  function choroplethView(resolution, width, height, config = {}) {
    const { center, zoom, bounds } = CHOROPLETH_GEOMETRY[resolution];
    let [x, y] = center;
    let world = width;
    if (resolution !== "country") {
      let [west, south, east, north] = bounds;
      if (insetsOf(resolution, config).length > 0) {
        south = INSETS_SOUTH;
        y = latitudeOf((mercator(north) + mercator(south)) / 2);
      }
      const across = Math.max(x - west, east - x) / 360;
      const up = Math.max(mercator(north) - mercator(y), mercator(y) - mercator(south));
      world = Math.min((width / 2 - VIEW_PADDING) / across, (height / 2 - VIEW_PADDING) / up);
    }
    const fitted = world > 0 ? Math.log2(world / WORLD_SIZE) : zoom;
    return { center: [x, y], zoom: resolution === "country" ? Math.min(zoom, fitted) : fitted };
  }
  function coversRegion({ features }, resolution, width, height, box, config = {}) {
    const { center, zoom } = choroplethView(resolution, width, height, config);
    const south = resolution === "country" ? CHOROPLETH_GEOMETRY.country.bounds[1] : -90;
    const world = Math.max(WORLD_SIZE * 2 ** zoom, height);
    const inBox = ([lon, lat]) => [
      width / 2 + (lon - center[0]) / 360 * world - box.x,
      height / 2 + (mercator(center[1]) - mercator(lat)) * world - box.y
    ];
    const covers = (coordinates2) => {
      if (typeof coordinates2[0] !== "number") return coordinates2.some(covers);
      const place = coordinates2;
      if (place[1] < south) return false;
      const [x, y] = inBox(place);
      return x > 0 && x < box.width && y > 0 && y < box.height;
    };
    const coversFrame = ({ frame }) => {
      const corners = frame.map(inBox);
      const [xs, ys] = [corners.map(([x]) => x), corners.map(([, y]) => y)];
      return Math.max(...xs) > 0 && Math.min(...xs) < box.width && Math.max(...ys) > 0 && Math.min(...ys) < box.height;
    };
    if (insetsOf(resolution, config).some(coversFrame)) return true;
    return features.some((f) => covers(f.geometry.coordinates));
  }
  var INSETS_SOUTH = 19.6;
  var US_INSETS = [
    {
      id: "02",
      name: "Alaska",
      share: 1 / 2,
      from: [-152, 62],
      to: [-111.15, 24.9],
      frame: [
        [-124.8, INSETS_SOUTH],
        [-124.8, 30.8],
        [-107.6, 30.8],
        [-102.6, 26.05],
        [-102.6, INSETS_SOUTH]
      ],
      corner: "top-left"
    },
    {
      id: "15",
      name: "Hawaii",
      share: 1,
      from: [-157.5, 20.5],
      to: [-96.7, 22.1],
      frame: [
        [-101.9, INSETS_SOUTH],
        [-101.9, 24.85],
        [-92.6, 24.85],
        [-92.6, INSETS_SOUTH]
      ],
      corner: "bottom-left"
    }
  ];
  var insetsOf = (resolution, { show_insets = false }) => show_insets && resolution !== "country" ? US_INSETS : [];
  var RADIANS = Math.PI / 180;
  function moveToInset(coordinates2, inset) {
    if (typeof coordinates2[0] !== "number") {
      return coordinates2.map((part) => moveToInset(part, inset));
    }
    const { share, from, to } = inset;
    const [longitude, latitude] = coordinates2;
    const east = (longitude - from[0]) * RADIANS;
    const [north, middle] = [latitude * RADIANS, from[1] * RADIANS];
    const ahead = Math.cos(north) * Math.cos(east);
    const k = Math.sqrt(2 / (1 + Math.sin(middle) * Math.sin(north) + Math.cos(middle) * ahead));
    const radian = share / (2 * Math.PI * Math.cos(UNITED_STATES.center[1] * RADIANS));
    const x = k * Math.cos(north) * Math.sin(east);
    const y = k * (Math.cos(middle) * Math.sin(north) - Math.sin(middle) * ahead);
    return [to[0] + 360 * radian * x, latitudeOf(mercator(to[1]) + radian * y)];
  }
  function mapInsets(resolution, config = {}) {
    const features = insetsOf(resolution, config).flatMap(
      ({ name, share, frame, corner }) => {
        const [south, north] = frame;
        return [
          {
            type: "Feature",
            properties: {},
            geometry: { type: "LineString", coordinates: [...frame, south] }
          },
          {
            type: "Feature",
            properties: {
              label: share === 1 ? name : `${name}
1/${Math.round(1 / share)} scale`,
              anchor: corner
            },
            geometry: { type: "Point", coordinates: corner === "top-left" ? north : south }
          }
        ];
      }
    );
    return { type: "FeatureCollection", features };
  }
  var MAP_INSET_STYLE = Object.freeze({
    lineWidth: 1,
    lineOpacity: 0.65,
    fontSize: 11,
    lineHeight: 1.2,
    /** Pixels between the name and the lines of its corner. */
    offset: 5,
    /** Width of the background's color around the letters. */
    halo: 1.5
  });
  function mapInsetLayers(source, theme) {
    const { lineWidth, lineOpacity, fontSize, lineHeight, offset, halo } = MAP_INSET_STYLE;
    const aside = offset / fontSize;
    return [
      {
        id: `${source}-frame`,
        type: "line",
        source,
        paint: {
          "line-color": theme.foreground,
          "line-width": lineWidth,
          "line-opacity": lineOpacity
        }
      },
      {
        id: `${source}-label`,
        type: "symbol",
        source,
        filter: ["has", "label"],
        layout: {
          "text-field": ["get", "label"],
          "text-font": theme.font_family.split(",").map((name) => name.trim()),
          "text-size": fontSize,
          "text-line-height": lineHeight,
          "text-justify": "left",
          "text-anchor": ["get", "anchor"],
          "text-offset": [
            "match",
            ["get", "anchor"],
            "top-left",
            ["literal", [aside, aside]],
            ["literal", [aside, -aside]]
          ],
          "text-allow-overlap": true,
          "text-ignore-placement": true
        },
        paint: {
          "text-color": theme.foreground,
          "text-halo-color": theme.background,
          "text-halo-width": halo
        }
      }
    ];
  }
  function mapFeatures(topology, resolution, feature, config = {}) {
    const insets = insetsOf(resolution, config);
    const name = CHOROPLETH_GEOMETRY[resolution].object;
    const object = topology.objects[name];
    if (!object) throw new Error(`The map geometry has no object '${name}'.`);
    const collection = feature(topology, object);
    const ids = /* @__PURE__ */ new Set();
    for (const f of collection.features) {
      const id = f.id === void 0 || f.id === null ? "" : String(f.id);
      f.properties = { ...f.properties ?? {}, joinId: id };
      if (id) ids.add(id);
      const inset = insets.find((state) => id.startsWith(state.id));
      if (inset) {
        const geometry = f.geometry;
        geometry.coordinates = moveToInset(geometry.coordinates, inset);
      }
    }
    return { features: collection, ids };
  }
  var US_TERRITORIES = /* @__PURE__ */ new Set(["60", "66", "69", "72", "78"]);
  function drawnRegions({ features }, resolution, values) {
    if (resolution === "country") return features;
    const isDrawn = ({ properties: { joinId } }) => values.has(joinId) || !US_TERRITORIES.has(joinId.slice(0, 2));
    return { ...features, features: features.features.filter(isDrawn) };
  }
  var fieldText = (v) => typeof v === "number" ? String(formatNumber(v)) : v;
  function combine(values, aggregate) {
    if (aggregate === "sum") return values.reduce((a, b) => a + b, 0);
    if (aggregate === "mean") return values.reduce((a, b) => a + b, 0) / values.length;
    const sorted = [...values].sort((a, b) => a - b);
    const mid = Math.floor(sorted.length / 2);
    return sorted.length % 2 === 1 ? sorted[mid] : (sorted[mid - 1] + sorted[mid]) / 2;
  }
  function joinChoropleth(model, ids, aggregate = "none") {
    const resolution = model.resolution ?? "country";
    const fields = model.tooltipFields ?? [];
    const members = /* @__PURE__ */ new Map();
    const unmatchedKeys = [];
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
        const first = rows[0];
        throw new Error(
          `A region takes one value; rows ${first + 1} and ${i + 1} both name region '${id}' ('${model.rows[first]?.location}', '${row.location}'). Set \`aggregate\` to sum, mean, or median to combine them.`
        );
      }
      rows.push(i);
    });
    const values = /* @__PURE__ */ new Map();
    const extras = /* @__PURE__ */ new Map();
    const counts = /* @__PURE__ */ new Map();
    let matched = 0;
    for (const [id, indices] of members) {
      const rows = indices.map((i) => model.rows[i]);
      matched += rows.length;
      counts.set(id, rows.length);
      const finite2 = rows.map((r) => r.value).filter((v) => typeof v === "number" && Number.isFinite(v));
      if (finite2.length > 0) {
        values.set(id, aggregate === "none" ? finite2[0] : combine(finite2, aggregate));
      }
      const lines = [];
      for (const f of fields) {
        const shown = new Set(rows.map((r) => r.extras?.[f] ?? null));
        const [v] = shown;
        if (shown.size === 1 && v !== null && v !== void 0) {
          lines.push({ label: f, value: fieldText(v) });
        }
      }
      if (rows.length > 1) lines.push({ label: "Rows", value: String(rows.length) });
      if (lines.length > 0) extras.set(id, lines);
    }
    return { values, extras, rows: counts, matched, unmatched, unmatchedKeys };
  }
  var INTERPOLATOR = {
    blues: "interpolateBlues",
    viridis: "interpolateViridis",
    ylorrd: "interpolateYlOrRd",
    greens: "interpolateGreens",
    magma: "interpolateMagma",
    rdbu: "interpolateRdBu",
    rdylgn: "interpolateRdYlGn",
    spectral: "interpolateSpectral",
    brbg: "interpolateBrBG"
  };
  var DIVERGING = /* @__PURE__ */ new Set(["rdbu", "rdylgn", "spectral", "brbg"]);
  var CHOROPLETH_COLORS = Object.freeze({
    missing: Object.freeze({ light: "#e4e4e7", dark: "#3f3f46" }),
    outline: Object.freeze({ light: "#cbd5e1", dark: "#3f3f46" })
  });
  function rampColors(interp, n, dark, diverging) {
    const t0 = diverging ? 0 : dark ? 0.3 : 0.12;
    const t1 = diverging ? 1 : dark ? 1 : 0.95;
    return Array.from({ length: n }, (_, i) => interp(t0 + (t1 - t0) * i / Math.max(1, n - 1)));
  }
  function quantileBreaks(sorted, classes) {
    const breaks = [];
    for (let i = 1; i < classes; i++) {
      const q = (sorted.length - 1) * (i / classes);
      const lo = sorted[Math.floor(q)];
      const hi = sorted[Math.ceil(q)];
      breaks.push(lo + (hi - lo) * (q - Math.floor(q)));
    }
    return breaks;
  }
  function equalBreaks(min, max, classes) {
    const step = (max - min) / classes;
    return Array.from({ length: classes - 1 }, (_, i) => min + step * (i + 1));
  }
  var JENKS_CAP = 1500;
  function jenksBreaks(values, classes) {
    let data = values;
    if (data.length > JENKS_CAP) {
      const step = data.length / JENKS_CAP;
      data = Array.from({ length: JENKS_CAP }, (_, i) => values[Math.floor(i * step)]);
    }
    const n = data.length;
    if (n <= classes) return quantileBreaks(values, classes);
    const lower = Array.from({ length: n + 1 }, () => new Array(classes + 1).fill(0));
    const cost = Array.from({ length: n + 1 }, () => new Array(classes + 1).fill(0));
    for (let j = 1; j <= classes; j++) {
      lower[1][j] = 1;
      for (let i = 2; i <= n; i++) cost[i][j] = Number.POSITIVE_INFINITY;
    }
    for (let l = 2; l <= n; l++) {
      const lowerL = lower[l];
      const costL = cost[l];
      let s1 = 0;
      let s2 = 0;
      for (let m = 1; m <= l; m++) {
        const i3 = l - m + 1;
        const val = data[i3 - 1];
        s1 += val;
        s2 += val * val;
        const variance = s2 - s1 * s1 / m;
        const i4 = i3 - 1;
        if (i4 === 0) continue;
        const costI4 = cost[i4];
        for (let j = 2; j <= classes; j++) {
          const candidate = variance + costI4[j - 1];
          if (costL[j] >= candidate) {
            lowerL[j] = i3;
            costL[j] = candidate;
          }
        }
      }
      lowerL[1] = 1;
      costL[1] = s2 - s1 * s1 / l;
    }
    const breaks = [];
    let k = n;
    for (let j = classes; j >= 2 && k >= 1; j--) {
      const start = lower[k][j] - 1;
      breaks.push(data[start]);
      k = start;
    }
    return breaks.reverse();
  }
  var boundText = (v) => String(formatNumber(v)).replace(/^-?\d+$/, (n) => Number(n).toLocaleString("en-US"));
  function buildChoroplethScale(values, config, appearance, interpolators) {
    const dark = appearance.scheme === "dark";
    const missingColor2 = CHOROPLETH_COLORS.missing[dark ? "dark" : "light"];
    const colormap = config.colormap ?? CHOROPLETH_DEFAULTS.colormap;
    const interp = interpolators[INTERPOLATOR[colormap] ?? "interpolateBlues"];
    const classes = Math.max(
      2,
      Math.min(12, Math.round(config.num_classes ?? CHOROPLETH_DEFAULTS.num_classes))
    );
    const colorsOf = (n) => rampColors(interp, n, dark, DIVERGING.has(colormap));
    const sorted = [...values].filter((v) => typeof v === "number" && Number.isFinite(v)).sort((a, b) => a - b);
    if (sorted.length === 0) {
      return { thresholds: [], colors: colorsOf(1), missingColor: missingColor2, min: 0, max: 0, legend: [] };
    }
    const min = sorted[0];
    const max = sorted[sorted.length - 1];
    const method = config.classification ?? CHOROPLETH_DEFAULTS.classification;
    const raw = min === max ? [] : method === "equal" ? equalBreaks(min, max, classes) : method === "jenks" ? jenksBreaks(sorted, classes) : quantileBreaks(sorted, classes);
    const thresholds = [];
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
      missingColor: missingColor2,
      min,
      max,
      legend: used.map((color, i) => {
        const [low, high] = [boundText(bounds[i]), boundText(bounds[i + 1])];
        return { color, label: bounds[i] === bounds[i + 1] ? low : `${low} \u2013 ${high}` };
      })
    };
  }
  function choroplethColor(scale, value) {
    if (typeof value !== "number" || !Number.isFinite(value)) return scale.missingColor;
    let i = 0;
    while (i < scale.thresholds.length && value >= scale.thresholds[i]) i++;
    return scale.colors[Math.min(i, scale.colors.length - 1)] ?? scale.missingColor;
  }
  function choroplethFillExpression(scale) {
    const matched = scale.thresholds.length === 0 ? scale.colors[0] ?? scale.missingColor : [
      "step",
      ["to-number", ["feature-state", "v"]],
      scale.colors[0],
      ...scale.thresholds.flatMap((t, i) => [t, scale.colors[i + 1]])
    ];
    return ["case", ["!=", ["feature-state", "v"], null], matched, scale.missingColor];
  }

  // src/charts/choropleth/legend.ts
  var MAP_LEGEND_FONT_SIZE = 12;
  var INSET = 12;
  var GAP3 = 4;
  var LINE2 = 16.8;
  var BASELINE = 12;
  var SWATCH = 12;
  var LABEL_AT = 20;
  var ITEM_GAP = 16;
  var PADDING = { x: 10, y: 6 };
  var GROUND = { light: "#ffffff", dark: "#282828" };
  function layoutMapLegend(input) {
    const { scale, name, place, width, height, titleHeight: titleHeight2 = 0, isDark, measure } = input;
    if (scale.legend.length === 0) return null;
    const rows = [
      ...name ? [{ text: name, color: null, width: measure(name, 500) }] : [],
      ...[...scale.legend, { label: "No data", color: scale.missingColor }].map((row) => ({
        text: row.label,
        color: row.color,
        width: LABEL_AT + measure(row.label, 400)
      }))
    ];
    const itemAt = ({ text, color }, x, y) => ({
      text,
      x: color === null ? x : x + LABEL_AT,
      y: y + BASELINE,
      weight: color === null ? 500 : 400,
      opacity: color === null ? 1 : 0.7,
      swatch: color === null ? null : { x, y: y + 2, size: SWATCH, radius: 2, color }
    });
    const position = input.position ?? "bottom-right";
    const isTop = position.startsWith("top");
    const inset = isTop && titleHeight2 > 0 ? titleHeight2 + GAP3 : INSET;
    const most = width - 2 * INSET;
    const box = {
      width: Math.min(most, Math.max(...rows.map((row) => row.width)) + 2 * PADDING.x),
      // The name and the last row, of the regions without a value, stand apart.
      height: 2 * PADDING.y + rows.length * LINE2 + (name ? 2 : 1) * GAP3
    };
    const corner = {
      x: position.endsWith("left") ? INSET : width - box.width - INSET,
      y: isTop ? inset : height - box.height - inset
    };
    const at = { ...box, ...place ? placeOf(place, box, { width, height }) : corner };
    if (place || !input.covers({ ...at, y: at.y - titleHeight2 })) {
      let y = at.y + PADDING.y;
      const items2 = rows.map((row, i) => {
        if (i === rows.length - 1) y += GAP3;
        const item = itemAt(row, at.x + PADDING.x, y);
        y += LINE2 + (row.color === null ? GAP3 : 0);
        return item;
      });
      const ground = { ...at, radius: 6, color: GROUND[isDark ? "dark" : "light"], opacity: 0.85 };
      return { ground, items: items2, top: titleHeight2, bottom: 0 };
    }
    const lines = [];
    for (const row of rows) {
      const line = lines.at(-1);
      const extended = (line?.width ?? 0) + ITEM_GAP + row.width;
      if (line && extended <= most) {
        line.rows.push(row);
        line.width = extended;
      } else lines.push({ width: row.width, rows: [row] });
    }
    const taken = inset + lines.length * LINE2;
    const items = lines.flatMap((line, i) => {
      let x = (width - line.width) / 2;
      return line.rows.map((row) => {
        const item = itemAt(row, x, (isTop ? inset : height - taken) + i * LINE2);
        x += row.width + ITEM_GAP;
        return item;
      });
    });
    return {
      ground: null,
      items,
      top: isTop ? taken + GAP3 : titleHeight2,
      bottom: isTop ? 0 : taken + GAP3
    };
  }

  // src/charts/network/labels.ts
  var ROW = 16;
  var APART = { x: 4, y: 2 };
  var meet = (a, b) => a.x < b.x + b.width + APART.x && b.x < a.x + a.width + APART.x && a.y < b.y + b.height + APART.y && b.y < a.y + a.height + APART.y;
  function networkLabels(graph, boxOf, isFirst = () => false) {
    const kept = /* @__PURE__ */ new Set();
    const rows = /* @__PURE__ */ new Map();
    const nodes = graph.nodes().map((node) => ({ node, first: isFirst(node), degree: graph.degree(node) })).sort((a, b) => Number(b.first) - Number(a.first) || b.degree - a.degree);
    for (const { node, first } of nodes) {
      const box = boxOf(node);
      if (!box) continue;
      const near = [];
      const end = box.y + box.height + APART.y;
      for (let i = Math.floor(box.y / ROW); i * ROW < end; i++) {
        let row = rows.get(i);
        if (!row) {
          row = [];
          rows.set(i, row);
        }
        near.push(row);
      }
      if (!first && near.some((row) => row.some((other) => meet(box, other)))) continue;
      for (const row of near) row.push(box);
      kept.add(node);
    }
    return kept;
  }
  var DRAWN = /* @__PURE__ */ new WeakMap();
  var isLabelDrawn = (graph, node) => DRAWN.get(graph)?.kept.has(node) ?? null;
  var labelFont = (graph, family) => family + ", sans-serif".repeat(DRAWN.get(graph)?.lateFonts ?? 0);
  var LABEL = { size: 14, gap: 5, family: "sans-serif" };
  function attachNetworkLabels(renderer) {
    const graph = renderer.getGraph();
    const page = renderer.getContainer().ownerDocument;
    const view = page.defaultView;
    const pen = page.createElement("canvas").getContext("2d");
    pen.fontKerning = "none";
    const drawn = { kept: /* @__PURE__ */ new Set(), lateFonts: 0 };
    const widths = /* @__PURE__ */ new Map();
    let chosenFor = "";
    let isStale = true;
    let isDragged = false;
    let frame = null;
    const measure = (font, text) => {
      pen.font = font;
      return pen.measureText(text).width;
    };
    const widthOf = (font, text) => {
      let known = widths.get(font);
      if (!known) {
        known = /* @__PURE__ */ new Map();
        widths.set(font, known);
      }
      let width = known.get(text);
      if (width === void 0) {
        width = measure(font, text);
        known.set(text, width);
      }
      return width;
    };
    const place = (node) => renderer.getNodeDisplayData(node);
    const boxOf = (node) => {
      const { label } = graph.getNodeAttributes(node);
      const at = place(node);
      if (!label || !at || at.visibility === "hidden") return null;
      const height = at.labelSize ?? LABEL.size;
      const width = widthOf(`${height}px ${at.labelFont ?? LABEL.family}`, label);
      const { x, y } = renderer.framedGraphToViewport(at);
      const gap = renderer.scaleSize(at.size) + LABEL.gap;
      return {
        x: at.labelPosition === "left" ? x - gap - width : x + gap,
        y: y - height / 2,
        width,
        height
      };
    };
    const isFirst = (node) => {
      const at = place(node);
      return at?.highlighted === true || at?.backdropVisibility === "visible";
    };
    const viewed = () => {
      const { ratio: ratio2, angle } = renderer.getCamera().getState();
      const { width, height } = renderer.getDimensions();
      return [ratio2, angle, width, height].join();
    };
    const choose = () => {
      if (!renderer.getSetting("renderLabels")) return;
      chosenFor = viewed();
      isStale = false;
      const isNew = !DRAWN.has(graph);
      const before = drawn.kept;
      drawn.kept = networkLabels(graph, boxOf, isFirst);
      DRAWN.set(graph, drawn);
      const nodes = graph.nodes().filter((node) => isNew || before.has(node) !== drawn.kept.has(node));
      if (nodes.length > 0) {
        renderer.refresh({ partialGraph: { nodes }, skipIndexation: true });
      }
    };
    const chooseNext = () => {
      if (frame !== null) return;
      const seen = viewed();
      frame = view.requestAnimationFrame(() => {
        frame = null;
        if (isDragged) return;
        if (renderer.getCamera().isAnimated() || viewed() !== seen) chooseNext();
        else choose();
      });
    };
    const onProcess = () => {
      isStale = true;
    };
    const onRender = () => {
      if (renderer.getSetting("renderLabels") && (isStale || viewed() !== chosenFor)) chooseNext();
    };
    const onDragStart = () => {
      isDragged = true;
    };
    const onDragEnd = () => {
      isDragged = false;
      onRender();
    };
    const onFonts = () => {
      const isLate = [...widths].some(
        ([font, known]) => [...known].some(([text, width]) => measure(font, text) !== width)
      );
      if (!isLate) return;
      widths.clear();
      drawn.lateFonts++;
      renderer.refresh();
    };
    const listeners = [
      ["afterProcess", onProcess],
      ["afterRender", onRender],
      ["nodeDragStart", onDragStart],
      ["nodeDragEnd", onDragEnd],
      ["kill", detach]
    ];
    function detach() {
      if (frame !== null) view.cancelAnimationFrame(frame);
      frame = null;
      for (const [event, listener] of listeners) renderer.off(event, listener);
      page.fonts?.removeEventListener("loadingdone", onFonts);
      if (DRAWN.get(graph) === drawn) DRAWN.delete(graph);
    }
    for (const [event, listener] of listeners) renderer.on(event, listener);
    page.fonts?.addEventListener("loadingdone", onFonts);
    choose();
    return detach;
  }

  // src/charts/network/config.ts
  var NETWORK_CHART_CONFIG_MEMBERS = /* @__PURE__ */ membersOf(NETWORK_DEFAULTS);
  function seededRandom(start) {
    let seed = Math.trunc(start) >>> 0;
    return () => {
      seed = Math.imul(1664525, seed) + 1013904223 >>> 0;
      return seed / 4294967296;
    };
  }
  var weightOf = (e) => e.weight === void 0 || Number.isNaN(e.weight) ? null : e.weight;
  var absWeight = (e) => Math.abs(weightOf(e) ?? 1);
  function sameWeight(a, b, largest) {
    if (a === null || b === null || a === b) return a === b;
    return !(isWhole(a) && isWhole(b)) && Math.abs(a - b) <= 1e-9 * largest;
  }
  var namedNodes = (edges) => [.../* @__PURE__ */ new Set([...edges.map((e) => e.source), ...edges.map((e) => e.target)])].map((id) => ({
    id
  }));
  function signedEdges(edges) {
    if (edges.some((e) => e.sign) || !edges.some((e) => (weightOf(e) ?? 0) < 0)) return edges;
    return edges.map((e) => {
      const weight = weightOf(e);
      return weight === null ? e : { ...e, sign: weight < 0 ? -1 : 1 };
    });
  }
  function weightedDegree(edges) {
    const degree = /* @__PURE__ */ new Map();
    const add = (id, weight) => degree.set(id, (degree.get(id) ?? 0) + weight);
    for (const e of edges) {
      add(e.source, absWeight(e));
      if (e.target !== e.source) add(e.target, absWeight(e));
    }
    return degree;
  }
  function buildNetworkGraph(model, config, libraries) {
    const { Graph, louvain, forceAtlas2, circlepack, random } = libraries;
    const rng = seededRandom(config.seed ?? NETWORK_DEFAULTS.seed);
    const graph = new Graph({ type: model.directed ? "directed" : "undirected" });
    const edges = signedEdges(model.edges);
    const nodes = model.nodes ?? namedNodes(edges);
    const ids = new Set(nodes.map((n) => n.id));
    const kept = [];
    const pairs = /* @__PURE__ */ new Map();
    let largest = 0;
    for (const e of edges) {
      const weight = Math.abs(weightOf(e) ?? 0);
      if (weight === Infinity) {
        throw new Error(
          `The weight of an edge must be finite or missing. The edge from '${e.source}' to '${e.target}' held ${e.weight}.`
        );
      }
      largest = Math.max(largest, weight);
    }
    for (const e of edges) {
      if (!ids.has(e.source) || !ids.has(e.target)) continue;
      const pair = JSON.stringify(
        model.directed || e.source <= e.target ? [e.source, e.target] : [e.target, e.source]
      );
      const drawn = pairs.get(pair);
      if (drawn) {
        const weight = weightOf(e);
        const unsigned = weight !== null && Math.abs(weight) <= 1e-9 * largest;
        if (sameWeight(weightOf(drawn), weight, largest) && (unsigned || (drawn.sign ?? null) === (e.sign ?? null))) {
          continue;
        }
        throw new Error(
          `Each pair of nodes must have one edge. Two edges join '${e.source}' and '${e.target}' with different weights or signs. Combine them before building.`
        );
      }
      pairs.set(pair, e);
      kept.push(e);
    }
    const degree = nodes.some((n) => typeof n.value === "number") ? null : weightedDegree(kept);
    const sizeWeight = (n) => (degree ? degree.get(n.id) : n.value) ?? 0;
    const maxValue = nodes.reduce((m, n) => Math.max(m, sizeWeight(n)), 1);
    nodes.forEach((node, i) => {
      const angle = 2 * Math.PI * i / nodes.length;
      graph.addNode(node.id, {
        label: node.label ?? node.id,
        x: Math.cos(angle),
        y: Math.sin(angle),
        value: sizeWeight(node),
        valueNorm: sizeWeight(node) / maxValue,
        group: node.group ?? null,
        community: 0
      });
    });
    const maxWeight = kept.reduce((m, e) => Math.max(m, absWeight(e)), 1e-9);
    for (const e of kept) {
      const sign = e.sign ?? 0;
      const weightNorm = absWeight(e) / maxWeight;
      graph.addEdgeWithKey(String(graph.size), e.source, e.target, {
        weightNorm,
        sign,
        louvainWeight: sign < 0 ? 0 : weightNorm
      });
    }
    if (graph.size > 0) {
      louvain.assign(graph, {
        nodeCommunityAttribute: "community",
        getEdgeWeight: "louvainWeight",
        resolution: config.cluster_resolution ?? NETWORK_DEFAULTS.cluster_resolution,
        rng
      });
    }
    const layout2 = config.layout ?? NETWORK_DEFAULTS.layout;
    if (layout2 === "circular") {
      const community = (id) => nodeAttributes(graph, id).community;
      const ids2 = graph.nodes().sort((a, b) => community(a) - community(b));
      ids2.forEach((id, i) => {
        const angle = 2 * Math.PI * i / ids2.length;
        graph.setNodeAttribute(id, "x", Math.cos(angle));
        graph.setNodeAttribute(id, "y", Math.sin(angle));
      });
    } else if (layout2 === "circlepack") {
      circlepack.assign(graph, { hierarchyAttributes: ["community"], rng });
    } else if (layout2 === "random") {
      random.assign(graph, { rng });
    } else if (graph.order > 0) {
      for (const id of graph.nodes()) {
        graph.setNodeAttribute(id, "x", 2 * rng() - 1);
        graph.setNodeAttribute(id, "y", 2 * rng() - 1);
      }
      forceAtlas2.assign(graph, {
        iterations: 200,
        settings: { ...forceAtlas2.inferSettings(graph), scalingRatio: 10 }
      });
    }
    return graph;
  }
  var nodeAttributes = (graph, id) => graph.getNodeAttributes(id);
  var edgeAttributes = (graph, id) => graph.getEdgeAttributes(id);
  var FADED_ALPHA = 77;
  var NEUTRAL_EDGE_COLOR = "#9aa0a6";
  var hexOf = (channels2) => `#${channels2.map((v) => Math.round(v).toString(16).padStart(2, "0")).join("")}`;
  function withAlpha2(color, alpha) {
    const c = channelsOf(color);
    if (c?.[3] !== 1) return color;
    return hexOf([...c.slice(0, 3), Math.max(0, Math.min(255, alpha))]);
  }
  function blendColors(a, b) {
    const pa = channelsOf(a);
    const pb = channelsOf(b);
    if (!pa || !pb) return a;
    return hexOf([0, 1, 2].map((i) => Math.floor((pa[i] + pb[i]) / 2)));
  }
  var EDGE_SIZE_PER_PIXEL = 2;
  var MIN_EDGE_WIDTH = 0.5;
  function networkSettings(config) {
    return {
      itemSizesReference: "screen",
      minEdgeThickness: MIN_EDGE_WIDTH * EDGE_SIZE_PER_PIXEL,
      renderLabels: config.show_labels ?? NETWORK_DEFAULTS.show_labels,
      renderEdgeLabels: false
    };
  }
  function networkReducers(graph, config, appearance = {}, hovered = () => null) {
    const memberPalette = asArray(config.palette);
    const palette = memberPalette.length > 0 ? memberPalette : appearance.palette && appearance.palette.length > 0 ? appearance.palette : RTEMIS_PALETTE;
    const nodeColor = config.node_color ?? palette[0];
    const byGroup = config.color_by_group ?? NETWORK_DEFAULTS.color_by_group;
    const colorOf = (community) => byGroup ? palette[(community % palette.length + palette.length) % palette.length] : nodeColor;
    const positive = config.positive_color ?? appearance.positive_color ?? SIGN_COLORS.positive;
    const negative = config.negative_color ?? appearance.negative_color ?? SIGN_COLORS.negative;
    const dark = appearance.scheme === "dark";
    const labelColor = appearance.label_color ?? (dark ? "#e6e6e6" : "#1a1a1a");
    const nodeSize = config.node_size ?? NETWORK_DEFAULTS.node_size;
    const byDegree = config.scale_by_degree ?? NETWORK_DEFAULTS.scale_by_degree;
    const nodeOpacity = config.node_opacity ?? NETWORK_DEFAULTS.node_opacity;
    const edgeScale = config.edge_scale ?? NETWORK_DEFAULTS.edge_scale;
    const edgeOpacity = config.edge_opacity ?? NETWORK_DEFAULTS.edge_opacity;
    let minX = Number.POSITIVE_INFINITY;
    let maxX = Number.NEGATIVE_INFINITY;
    for (const id of graph.nodes()) {
      const x = nodeAttributes(graph, id).x;
      minX = Math.min(minX, x);
      maxX = Math.max(maxX, x);
    }
    const centerX = graph.order > 0 ? (minX + maxX) / 2 : 0;
    return {
      nodeReducer(node, data) {
        const attrs = nodeAttributes(graph, node);
        const over = hovered();
        const isDrawn = isLabelDrawn(graph, node);
        const out = {
          ...data,
          size: byDegree ? Math.max(1, nodeSize * (0.5 + (attrs.valueNorm || 0))) : nodeSize,
          color: colorOf(attrs.community || 0),
          opacity: nodeOpacity,
          labelPosition: attrs.x > centerX ? "left" : "right",
          labelColor,
          ...appearance.font_family ? { labelFont: labelFont(graph, appearance.font_family) } : {},
          backdropVisibility: "hidden"
        };
        const isShown = over === node || data.highlighted === true;
        if (isDrawn !== null) out.labelVisibility = isShown || isDrawn ? "visible" : "hidden";
        if (over === node) {
          out.backdropVisibility = "visible";
          out.backdropColor = dark ? "#505050" : "#cbcbcb";
          out.backdropShadowColor = "transparent";
          out.backdropShadowBlur = 0;
        } else if (over && !graph.areNeighbors(over, node)) {
          out.color = withAlpha2(out.color, FADED_ALPHA);
          out.opacity = FADED_ALPHA / 255;
          out.label = "";
        }
        return out;
      },
      edgeReducer(edge, data) {
        const attrs = edgeAttributes(graph, edge);
        const [source, target] = graph.extremities(edge);
        const color = config.blend_edges ?? NETWORK_DEFAULTS.blend_edges ? blendColors(
          colorOf(nodeAttributes(graph, source).community),
          colorOf(nodeAttributes(graph, target).community)
        ) : attrs.sign > 0 ? positive : attrs.sign < 0 ? negative : NEUTRAL_EDGE_COLOR;
        const over = hovered();
        return {
          ...data,
          size: EDGE_SIZE_PER_PIXEL * Math.max(MIN_EDGE_WIDTH, (attrs.weightNorm ?? 0.5) * edgeScale),
          color,
          opacity: over && source !== over && target !== over ? Math.min(edgeOpacity, 0.06) : edgeOpacity
        };
      }
    };
  }

  // src/layout/aspect.ts
  function fitAspectBox(option, aspect, width, height) {
    const grid = option.grid;
    if (!grid || Array.isArray(grid)) {
      throw new Error("A fixed-aspect panel requires one plotting grid.");
    }
    const a = aspect;
    if (![a.ratio, a.leftPx, a.rightPx, a.topPx, a.botPx].every(Number.isFinite) || a.ratio <= 0 || [a.leftPx, a.rightPx, a.topPx, a.botPx].some((v) => v < 0)) {
      throw new Error("Supply a positive aspect ratio and nonnegative pixel margins.");
    }
    const available = Math.min(width - a.leftPx - a.rightPx, (height - a.topPx - a.botPx) / a.ratio);
    const preferred = a.widthPx === void 0 || a.widthPx === null ? available : a.widthPx;
    if (!Number.isFinite(preferred) || preferred <= 0 || available <= 0) {
      throw new Error("Increase panel dimensions to leave room for the plotting grid and margins.");
    }
    const box = grid;
    box.width = Math.min(available, preferred);
    box.height = box.width * a.ratio;
    box.left = a.leftPx + (width - a.leftPx - a.rightPx - box.width) / 2;
    box.top = a.topPx + (height - a.topPx - a.botPx - box.height) / 2;
  }
  function aspectGrid(option, aspect) {
    const grid = [option.grid ?? {}].flat()[0];
    return {
      ...grid,
      left: aspect.leftPx,
      right: aspect.rightPx,
      top: aspect.topPx,
      bottom: aspect.botPx,
      width: null,
      height: null
    };
  }
  function aspectRect(rect, { ratio: ratio2 }) {
    const width = Math.min(rect.width, rect.height / ratio2);
    const height = width * ratio2;
    return {
      x: rect.x + (rect.width - width) / 2,
      y: rect.y + (rect.height - height) / 2,
      width,
      height
    };
  }
  function fitAspectAxes(chart, aspect) {
    const drawn = chart.getModel().getComponent("grid").coordinateSystem.getRect();
    const { x, y, width, height } = aspectRect(drawn, aspect);
    chart.setOption({
      grid: {
        left: x,
        top: y,
        width,
        height,
        containLabel: false,
        outerBoundsMode: "none"
      }
    });
  }

  // src/charts/radar/fit.ts
  var LEAST_RADIUS = 16;
  function widestRadius(ends, from, to) {
    let radius = Number.POSITIVE_INFINITY;
    for (const a of ends) {
      for (const b of ends) {
        const apart = b.direction - a.direction;
        if (apart > 1e-9) radius = Math.min(radius, (to - from + a.near - b.far) / apart);
      }
    }
    return radius;
  }
  function centerWithin(ends, radius, center, from, to) {
    const least = Math.max(...ends.map((e) => from - radius * e.direction - e.near));
    const most = Math.min(...ends.map((e) => to - radius * e.direction - e.far));
    return least > most ? (least + most) / 2 : Math.min(most, Math.max(least, center));
  }
  function resetRadar(chart, { option }) {
    const { center, radius } = [option.radar].flat()[0] ?? {};
    const model = chart.getModel().getComponent("radar");
    if (!model || !center || String(model.get("center")) === String(center)) return;
    chart.setOption({ radar: { center, radius } });
  }
  function fitRadar(chart, room) {
    const model = chart.getModel().getComponent("radar");
    const radar = model?.coordinateSystem;
    if (!radar) return false;
    const names = paintedExtents(chart.getViewOfComponentModel(model).group, "text");
    const axes = radar.getIndicatorAxes();
    if (names.length !== axes.length) return false;
    const { cx, cy, r } = radar;
    const ends = axes.map(({ angle }, i) => {
      const box = names[i];
      const [x, y] = [Math.cos(angle), -Math.sin(angle)];
      const span = (start, length, end) => ({
        near: Math.min(0, start - end),
        far: Math.max(0, start + length - end)
      });
      return {
        x: { direction: x, ...span(box.x, box.width, cx + r * x) },
        y: { direction: y, ...span(box.y, box.height, cy + r * y) }
      };
    });
    const [across, down] = [ends.map((end) => end.x), ends.map((end) => end.y)];
    const radius = Math.max(
      Math.min(LEAST_RADIUS, r),
      Math.min(
        r,
        widestRadius(across, room.left, room.right),
        widestRadius(down, room.top, room.bottom)
      )
    );
    const center = [
      centerWithin(across, radius, cx, room.left, room.right),
      centerWithin(down, radius, cy, room.top, room.bottom)
    ];
    const moves = [radius - r, center[0] - cx, center[1] - cy];
    if (moves.every((by) => Math.abs(by) < 0.5)) return false;
    chart.setOption({ radar: { center, radius } });
    return true;
  }

  // src/layout/caption.ts
  var ECHARTS_BOTTOM = 80;
  var list = (value) => [value ?? []].flat();
  function raised(value, height, by) {
    if (typeof value === "number") return value + by;
    if (value === "bottom") return by;
    if (typeof value === "string" && value.endsWith("%")) {
      return Number.parseFloat(value) * height / 100 + by;
    }
    return value;
  }
  function fitCaption(echarts, chart, option) {
    const titles = list(option.title);
    if (!titles.some((title) => title.id === CAPTION_ID)) {
      return { option, foot: 0, shift: 0 };
    }
    let model;
    chart.getModel().eachComponent("title", (title) => {
      if (title.get("id") === CAPTION_ID) model = title;
    });
    if (!model) return { option, foot: 0, shift: 0 };
    const height = chart.getHeight();
    const width = Math.max(1, chart.getWidth() - 2 * CAPTION_MARGIN);
    const font = model.getModel("subtextStyle").getFont();
    const measure = (text2) => echarts.format.getTextRect(text2, font).width;
    const { subtext: caption } = titles.find((title) => title.id === CAPTION_ID);
    const subtext = String(caption).split("\n").flatMap((line) => breakLines(line, measure, width)).join("\n");
    if (model.get("subtext") !== subtext) {
      chart.setOption({ title: [{ id: CAPTION_ID, subtext }] });
    }
    const text = chart.getViewOfComponentModel(model).group.getBoundingRect().height;
    const foot = Math.ceil(text) + CAPTION_MARGIN;
    const [first] = list(option.grid);
    const sliders = list(option.dataZoom).filter((zoom) => zoom.type === "slider");
    const margin = sliders.length > 0 ? DEFAULT_MARGIN : typeof first?.bottom === "number" ? first.bottom : 0;
    const spare = first && hasDefaultMargin(first, "bottom") ? Math.max(0, margin - CAPTION_MARGIN) : 0;
    const shift = foot - spare;
    const update = {};
    const next = { ...option };
    const move = (name, by, takes) => {
      const components = list(option[name]);
      if (!components.some(takes)) return;
      const bottoms = components.map(
        (component) => takes(component) ? { bottom: raised(component.bottom ?? ECHARTS_BOTTOM, height, by) } : {}
      );
      update[name] = bottoms;
      const moved = components.map((component, i) => ({ ...component, ...bottoms[i] }));
      next[name] = Array.isArray(option[name]) ? moved : moved[0];
    };
    move("grid", shift, (grid) => grid.bottom != null || grid.height == null);
    move("dataZoom", shift, (zoom) => zoom.type === "slider" && zoom.bottom != null);
    move("legend", foot, (legend) => legend.bottom != null);
    move("visualMap", foot, (scale) => scale.bottom != null);
    if (Object.keys(update).length > 0) chart.setOption(update);
    return { option: next, foot, shift };
  }

  // src/layout/legend.ts
  var LEGEND_TITLE_ID = "rtemis-legend-title";
  var LEGEND_SHARE = 1 / 3;
  function measureLegendTitle(echarts, chart, model, text, maxWidth = Number.POSITIVE_INFINITY) {
    if (!text || !echarts) return null;
    const own = model.getModel("textStyle");
    const global = chart.getModel().getModel("textStyle");
    const fontSize = own.get("fontSize") || global.getShallow("fontSize") || 12;
    const fontFamily = own.get("fontFamily") || global.getShallow("fontFamily") || "sans-serif";
    const fill2 = own.get("color") || global.getShallow("color") || "#333";
    const font = `bold ${fontSize}px ${fontFamily}`;
    const regularFont = `${fontSize}px ${fontFamily}`;
    const measure = (t) => {
      const width = echarts.format.getTextRect(t, font).width;
      return width === echarts.format.getTextRect(t, regularFont).width ? width * 1.1 : width;
    };
    const lines = wrapWords(String(text), measure, maxWidth);
    const lineHeight = Math.ceil(echarts.format.getTextRect("Mg", font).height);
    const line = Math.max(
      model.get("itemHeight") || 14,
      echarts.format.getTextRect("Mg", regularFont).height
    );
    const padding = [].concat(model.get("padding") ?? 5);
    return {
      text: lines.join("\n"),
      fontSize,
      fontFamily,
      fill: fill2,
      line,
      lineHeight,
      width: Math.ceil(Math.max(...lines.map(measure))),
      height: lines.length * lineHeight,
      padTop: padding[0],
      padLeft: padding.length === 4 ? padding[3] : padding[padding.length > 1 ? 1 : 0]
    };
  }
  function drawLegendTitle(chart, title, left, top) {
    chart.setOption({
      graphic: {
        elements: [
          {
            id: LEGEND_TITLE_ID,
            type: "text",
            left,
            top,
            silent: true,
            z: 100,
            style: {
              text: title.text,
              fontSize: title.fontSize,
              fontFamily: title.fontFamily,
              fontWeight: "bold",
              fill: title.fill,
              lineHeight: title.lineHeight
            }
          }
        ]
      }
    });
  }
  function layoutLegend(echarts, chart, context) {
    const place = context.place ?? null;
    const position = context.position ?? "";
    if (!(position || place) || context.target === "visualMap") return;
    const inside = place !== null || (context.placement || "inside") === "inside";
    const beside = place === null && isBeside(position);
    const vertical = legendOrientation(position, context.orientation, place !== null) === "vertical";
    const lower = position.startsWith("bottom");
    const right = position.endsWith("right");
    const left = position.endsWith("left");
    const width = chart.getWidth();
    const height = chart.getHeight();
    const gap = HEADER_GAP;
    const offset = context.offset ?? 0;
    const source = context.option;
    let models = [];
    chart.getModel().eachComponent("legend", (model) => {
      if (model.get("show") && model.getData().length) models.push(model);
    });
    if (!models.length) return;
    const bounds = (model) => {
      const group = chart.getViewOfComponentModel(model).group;
      const box = group.getBoundingRect().clone();
      box.applyTransform(group.getComputedTransform());
      return box;
    };
    const px = (value, extent3, fallback) => typeof value === "number" ? value : typeof value === "string" && value.endsWith("%") ? Number.parseFloat(value) * extent3 / 100 : fallback;
    let header = gap;
    const above = [];
    let titleLine = null;
    for (const type of titlePlace(chart) ? ["toolbox"] : ["title", "toolbox"]) {
      chart.getModel().eachComponent(type, (model) => {
        const box = paintedExtent(chart.getViewOfComponentModel(model).group);
        if (box && box.y < height / 2) {
          above.push(box);
          header = Math.max(header, box.y + box.height + gap);
          if (type === "title") titleLine ?? (titleLine = box.y + box.height / 2);
        }
      });
    }
    let grids = source.grid ? (Array.isArray(source.grid) ? source.grid : [source.grid]).map((g) => ({
      ...g
    })) : [];
    const aspect = context.aspect;
    if (aspect) grids = [aspectGrid(source, aspect)];
    const series = Array.isArray(source.series) ? source.series : [source.series];
    const isGantt = series.some((s) => s?.renderItem === "rtemis.gantt.v1");
    if (isGantt) {
      grids = grids.map((g) => ({ ...g, right: 16, top: Math.max(g.top, header) }));
    }
    if (grids.length && !hasGrids(chart, grids)) chart.setOption({ grid: grids });
    const area = () => {
      const model = chart.getModel().getComponent("grid");
      return model ? model.coordinateSystem.getRect() : { x: gap, y: header, width: width - 2 * gap, height: height - header - gap };
    };
    const initial = place ? { x: 0, y: 0, width, height } : area();
    const availableWidth = beside ? Math.max(60, Math.min(initial.width * 0.4, 240)) : Math.max(1, initial.width - (inside ? 2 * gap : 0));
    let title = measureLegendTitle(echarts, chart, models[0], context.title);
    const inline = !!title && !vertical && !context.titleAbove && title.width + 10 <= availableWidth / 2;
    if (title && !inline) {
      title = measureLegendTitle(
        echarts,
        chart,
        models[0],
        context.title,
        availableWidth - 2 * title.padLeft
      );
    }
    const indent = inline && title ? title.width + 10 : 0;
    const lead = title && !inline ? title.height + 2 : 0;
    const itemsWidth = availableWidth - indent;
    const share = beside || inside ? Number.POSITIVE_INFINITY : height * LEGEND_SHARE;
    const availableHeight = Math.max(
      1,
      Math.min(initial.height - (inside ? 2 * gap : 0), share) - lead
    );
    const legends = models.map((model) => {
      const font = model.getModel("textStyle").getFont();
      const natural = Math.max(
        0,
        ...model.getData().map((item) => echarts.format.getTextRect(item.get("name"), font).width)
      );
      const textWidth2 = Math.max(1, itemsWidth - model.get("itemWidth") - 15);
      return {
        id: model.id,
        orient: vertical ? "vertical" : "horizontal",
        left: 0,
        right: null,
        top: 0,
        bottom: null,
        width: itemsWidth,
        height: vertical ? availableHeight : 1e6,
        textStyle: { width: natural > textWidth2 ? textWidth2 : null, overflow: "break" }
      };
    });
    chart.setOption({ legend: legends });
    models = models.map((model) => chart.getModel().getComponent("legend", model.componentIndex));
    const boxes = models.map((model) => {
      const box = bounds(model);
      return {
        ...box,
        height: vertical ? Math.min(box.height, availableHeight) : box.height,
        width: Math.min(box.width, itemsWidth)
      };
    });
    const rows = [];
    boxes.forEach((box, index) => {
      let row = rows[rows.length - 1];
      if (!row || vertical || row.width + 16 + box.width > itemsWidth) {
        row = { items: [], width: 0, height: 0 };
        rows.push(row);
      }
      row.items.push({ index, offset: row.width + (row.items.length ? 16 : 0) });
      row.width += box.width + (row.items.length > 1 ? 16 : 0);
      row.height = Math.max(row.height, box.height);
    });
    const itemsHeight = rows.reduce((sum, row) => sum + row.height, 0) + (rows.length - 1) * 6;
    const legendHeight = itemsHeight + lead;
    const legendWidth = Math.max(
      indent + Math.max(...rows.map((row) => row.width)),
      title && !inline ? title.width + 2 * title.padLeft : 0
    );
    const extra = beside ? legendWidth + gap : legendHeight + gap + (lower ? offset : 0);
    const rowX = (w, grid2) => beside ? inside ? right ? grid2.x + grid2.width - w - gap : grid2.x + gap : right ? width - gap - w : gap : right ? grid2.x + grid2.width - w - (inside ? gap : 0) : left ? grid2.x + (inside ? gap : 0) : grid2.x + (grid2.width - w) / 2;
    const pad = [].concat(models[0].get("padding") ?? 5)[0];
    const upperTop = () => {
      const x = rowX(legendWidth, aspect ? aspectRect(area(), aspect) : area());
      const met = above.filter((b) => b.x < x + legendWidth + gap && x < b.x + b.width + gap);
      if (met.length > 0) return Math.max(...met.map((b) => b.y + b.height)) + gap - pad + offset;
      if (titleLine === null) return HEADER_TOP + offset;
      const text = models[0].getModel("textStyle").getTextRect("Mg").height;
      const line = Math.max(models[0].get("itemHeight"), text);
      return Math.max(0, titleLine - lead - pad - line / 2 + offset);
    };
    const upper = !beside && !lower && !inside ? upperTop() : 0;
    const underLegend = Math.max(header, upper + legendHeight - pad + gap);
    if (!inside) {
      grids = grids.map((g) => {
        const next = { ...g };
        if (beside) {
          const side = right ? "right" : "left";
          next[side] = px(g[side], width, 36) + extra;
        } else if (lower) {
          next.bottom = px(g.bottom, height, 36) + extra + (context.under ?? 0);
        } else if (!hasAutoTop(g)) {
          next.top = Math.max(px(g.top, height, 36), underLegend);
        }
        return next;
      });
      const update = {};
      if (grids.length) {
        if (!hasGrids(chart, grids)) update.grid = grids;
      } else {
        update.series = series.map((s) => {
          if (s?.type !== "pie") return {};
          return {
            left: gap + (beside && left ? extra : 0),
            right: gap + (beside && right ? extra : 0),
            top: !beside && !lower ? underLegend : header,
            bottom: gap + (!beside && lower ? extra : 0)
          };
        });
      }
      const zooms = source.dataZoom ? Array.isArray(source.dataZoom) ? source.dataZoom : [source.dataZoom] : null;
      if (!beside && lower && zooms) {
        update.dataZoom = zooms.map(
          (z) => z.type === "slider" ? { bottom: px(z.bottom, height, 0) + extra } : {}
        );
      } else if (zooms) {
        update.dataZoom = zooms.map((z) => z.type === "slider" ? { bottom: z.bottom ?? null } : {});
      }
      if (Object.keys(update).length > 0) chart.setOption(update);
    }
    if (aspect) fitAspectAxes(chart, aspect);
    const grid = area();
    const anchorY = inside ? lower ? grid.y + grid.height - legendHeight - gap : beside ? grid.y + (grid.height - legendHeight) / 2 : grid.y + gap : beside ? grid.y + (grid.height - legendHeight) / 2 : lower ? height - (context.foot ?? 0) - gap - legendHeight - offset : upper;
    const drawBlock = (x, y, startOf) => {
      let top = y;
      if (title) {
        drawLegendTitle(
          chart,
          title,
          x + title.padLeft,
          top + title.padTop + (inline ? (title.line - title.height) / 2 : 0)
        );
      }
      top += lead;
      const updates = [];
      for (const row of rows) {
        for (const item of row.items) {
          updates.push({
            id: models[item.index].id,
            left: startOf(row.width) + item.offset,
            right: null,
            top,
            bottom: null
          });
        }
        top += row.height + 6;
      }
      chart.setOption({ legend: updates });
    };
    if (!place) {
      const x = rowX(legendWidth, grid);
      drawBlock(x, anchorY, (w) => title ? x + indent : rowX(w, grid));
      return;
    }
    const drawn = () => {
      const box = unionOf([
        ...models.map(
          (model) => componentBox(chart, chart.getModel().getComponent("legend", model.componentIndex))
        ),
        title ? graphicBox(chart, LEGEND_TITLE_ID) : null
      ]);
      return box && { ...box, height: Math.min(box.height, legendHeight) };
    };
    drawAt(chart, place, (x, y) => drawBlock(x, y, () => x + indent), drawn);
  }

  // src/layout/title.ts
  var list2 = (value) => [value ?? []].flat();
  var BESIDE = ["legend", "visualMap", "radar"];
  var KEYS = [SIZE_KEY_ID, COLOR_KEY_TITLE_ID, LEGEND_TITLE_ID];
  function hasPlotEdges(chart, type) {
    return type !== "a3" && Boolean(chart.getModel?.().getComponent("grid"));
  }
  function drawnBoxes(chart, byPlot) {
    const model = chart.getModel();
    const boxes = [];
    const measure = (type, of) => model.eachComponent(type, (component) => {
      const view = chart.getViewOfComponentModel(component);
      if (view && component.get("show") !== false) boxes.push(paintedExtent(view.group, of));
    });
    for (const type of BESIDE) measure(type, "all");
    model.eachComponent("graphic", (graphic) => {
      const elements = chart.getViewOfComponentModel(graphic)?._elMap;
      for (const id of KEYS) {
        const element = elements?.get(id);
        if (element) boxes.push(paintedExtent(element));
      }
    });
    if (byPlot) {
      model.eachComponent("grid", (grid) => {
        boxes.push(grid.coordinateSystem?.getRect() ?? null);
      });
      measure("yAxis", "text");
    } else {
      boxes.push(...seriesBoxes(chart));
    }
    return boxes.filter((box) => box !== null && box.width > 0);
  }
  function endOf(el, of, member) {
    for (const animator of [...el.animators ?? []].reverse()) {
      if ((animator.targetName ?? "") !== of) continue;
      const end = animator.getTrack(member)?.keyframes.at(-1)?.value;
      if (end !== void 0) return end;
    }
  }
  function leftToGo(el, axis) {
    const end = endOf(el, "", axis);
    return typeof end === "number" ? end - el[axis] : 0;
  }
  var PLACED = ["x", "y", "scaleX", "scaleY"];
  function endExtent(series, group) {
    const moving = [];
    const data = series.getData();
    const points = data.getLayout("points");
    for (let i = 0; points && i < data.count(); i++) {
      const [el, x, y] = [data.getItemGraphicEl(i), points[2 * i], points[2 * i + 1]];
      if (!el || el.x === x && el.y === y) continue;
      moving.push({ el, now: { x: el.x, y: el.y } });
      el.attr({ x, y });
    }
    group.traverse((el) => {
      if (!el.animators?.length) return;
      const now = {};
      const end = {};
      for (const member of PLACED) {
        now[member] = el[member];
        end[member] = endOf(el, "", member) ?? el[member];
      }
      if (el.shape) {
        now.shape = { ...el.shape };
        end.shape = { ...el.shape };
        for (const member of Object.keys(el.shape)) {
          end.shape[member] = endOf(el, "shape", member) ?? el.shape[member];
        }
      }
      moving.push({ el, now });
      el.attr(end);
    });
    const box = paintedExtent(group);
    for (const { el, now } of moving.reverse()) el.attr(now);
    return box;
  }
  function seriesBoxes(chart) {
    const boxes = [];
    chart.getModel().eachSeries((series) => {
      const view = chart.getViewOfSeriesModel(series);
      if (!view) return;
      boxes.push(circleOf(series) ?? endExtent(series, view.group));
      view.group.traverse((el) => {
        const label = el.getTextContent?.();
        const box = label && !label.ignore ? paintedExtent(label) : null;
        if (box)
          boxes.push({ ...box, x: box.x + leftToGo(label, "x"), y: box.y + leftToGo(label, "y") });
      });
    });
    return boxes;
  }
  function seriesBox(chart, series) {
    if (series.layoutInfo?.height > 0) return series.layoutInfo;
    const view = chart.getViewOfSeriesModel(series);
    return circleOf(series) ?? (view ? endExtent(series, view.group) : null);
  }
  function contentTop(chart) {
    const boxes = seriesBoxes(chart);
    chart.getModel().eachComponent("radar", (radar) => {
      boxes.push(paintedExtent(chart.getViewOfComponentModel(radar).group));
    });
    chart.getModel().eachSeries((series) => {
      if (series.layoutInfo?.height > 0) boxes.push(series.layoutInfo);
    });
    return Math.min(...boxes.filter((box) => box !== null).map((box) => box.y));
  }
  function circleOf(series) {
    const data = series.getData();
    let circle = null;
    for (let i = 0; i < data.count(); i++) {
      const { cx, cy, r } = data.getItemLayout(i) ?? {};
      if (![cx, cy, r].every(Number.isFinite) || 2 * r <= (circle?.width ?? 0)) continue;
      circle = { x: cx - r, y: cy - r, width: 2 * r, height: 2 * r };
    }
    return circle;
  }
  function plotSpan(chart) {
    const span = { from: Infinity, to: -Infinity };
    chart.getModel().eachComponent("grid", (grid) => {
      const rect = grid.coordinateSystem?.getRect();
      if (!rect) return;
      span.from = Math.min(span.from, rect.x);
      span.to = Math.max(span.to, rect.x + rect.width);
    });
    return span.to > span.from ? span : null;
  }
  function fitTitle(echarts, chart, { option, byPlot }) {
    const titles = list2(option.title);
    if (titles.length === 0 || typeof chart.getViewOfComponentModel !== "function") return;
    const model = chart.getModel();
    const themed = model.getTheme?.().get(["title", "left"]);
    const sideOf = (title) => {
      const side = title.right == null && title.textAlign == null ? title.left ?? themed : null;
      const isAligned = title.id !== CAPTION_ID && Boolean(title.text || title.subtext);
      return isAligned && ["left", "center", "right"].includes(side) ? side : null;
    };
    if (!titles.some(sideOf)) return;
    const place = titlePlace(chart);
    if (place) {
      const free = titles.findIndex((title) => sideOf(title) !== null);
      placeTitle(chart, titles, free, place);
      return;
    }
    const surface = { x: CAPTION_MARGIN, width: chart.getWidth() - 2 * CAPTION_MARGIN };
    const drawn = option.grid3D ? [] : drawnBoxes(chart, byPlot);
    const boxes = drawn.length > 0 ? drawn : [surface];
    const names = byPlot ? riskNamesEdge(echarts, chart, option) : null;
    const west = Math.max(0, Math.min(...boxes.map((box) => box.x), names ?? Infinity));
    const east = Math.min(chart.getWidth(), Math.max(...boxes.map((box) => box.x + box.width)));
    const [first, last] = [CAPTION_MARGIN, chart.getWidth() - CAPTION_MARGIN];
    const plot = byPlot ? plotSpan(chart) : null;
    const placeOf2 = (side, width, toPlot) => {
      const isWithin = plot !== null && toPlot && width <= plot.to - plot.from;
      if (side === "left")
        return isWithin ? plot.from : Math.min(west, Math.max(first, last - width));
      if (side === "right") return isWithin ? plot.to : Math.max(east, first + width);
      const middle = toPlot && plot ? (plot.from + plot.to) / 2 : chart.getWidth() / 2;
      return width > last - first ? chart.getWidth() / 2 : Math.min(last - width / 2, Math.max(first + width / 2, middle));
    };
    let isMoved = false;
    const update = titles.map((title, i) => {
      const same = title.id === void 0 ? {} : { id: title.id };
      const side = sideOf(title);
      const own = model.getComponent("title", i);
      if (!side || !own) return same;
      const width = paintedExtent(chart.getViewOfComponentModel(own).group)?.width ?? 0;
      const padding = own.get("padding");
      const inset = Array.isArray(padding) ? padding[3] ?? padding[1] ?? padding[0] : padding;
      const edge = placeOf2(side, width, own.get("rtemisAlignTo") !== "chart");
      const left = edge - (inset ?? 0);
      if (Math.abs(own.get("left") - left) < 0.01 && own.get("textAlign") === side) return same;
      isMoved = true;
      return { ...same, left, textAlign: side };
    });
    if (isMoved) chart.setOption({ title: update });
  }
  function placeTitle(chart, titles, index, place) {
    const own = () => chart.getModel().getComponent("title", index);
    const textAlign = chart.getModel().getTheme().get(["title", "left"]) ?? "left";
    const move = (left, top) => {
      const at2 = {
        left,
        top,
        right: null,
        bottom: null,
        textAlign,
        textVerticalAlign: "top"
      };
      const update = titles.map(({ id }, i) => ({
        ...id === void 0 ? {} : { id },
        ...i === index ? at2 : {}
      }));
      chart.setOption({ title: update });
    };
    if (!own()) return;
    if (own().get("textAlign") !== textAlign || typeof own().get("left") !== "number") move(0, 0);
    const box = paintedExtent(chart.getViewOfComponentModel(own()).group);
    if (!box) return;
    const at = placeOf(place, box, { width: chart.getWidth(), height: chart.getHeight() });
    const [dx, dy] = [at.x - box.x, at.y - box.y];
    if (Math.abs(dx) > 0.1 || Math.abs(dy) > 0.1) move(own().get("left") + dx, own().get("top") + dy);
  }
  function clearTitle(chart, { option }) {
    const top = list2(option.legend)[0]?.top;
    const model = chart.getModel?.();
    const legend = model?.getComponent("legend");
    if (typeof top !== "number" || !legend || legend.get("show") === false) return;
    const extentOf = (component) => {
      const view = component && chart.getViewOfComponentModel(component);
      return view ? paintedExtent(view.group) : null;
    };
    const row = extentOf(legend);
    if (!row) return;
    const title = list2(option.title)[0]?.text && !titlePlace(chart) ? extentOf(model.getComponent("title")) : null;
    const y = row.y + top - legend.get("top");
    const below = title ? title.y + title.height + HEADER_GAP : 0;
    const isMet = title !== null && title.x < row.x + row.width + HEADER_GAP && row.x < title.x + title.width + HEADER_GAP && title.y < y + row.height && y < below;
    const place = isMet ? top + below - y : top;
    if (Math.abs(legend.get("top") - place) >= 0.01) chart.setOption({ legend: { top: place } });
  }

  // src/layout/clear.ts
  var PLACED2 = {
    funnel: ["top"],
    treemap: ["top"],
    sunburst: ["center", "radius"]
  };
  var MOST = 0.75;
  function resetPlaces(chart, { option }) {
    const built = [option.series ?? []].flat();
    let isMoved = false;
    const series = built.map((authored, i) => {
      const model = chart.getModel().getSeriesByIndex(i);
      const members = model?.subType === authored.type ? PLACED2[authored.type] ?? [] : [];
      const place = members.map((name) => [name, authored[name] ?? model.getDefaultOption()[name]]);
      isMoved || (isMoved = place.some(([name, value]) => String(model.get(name)) !== String(value)));
      return Object.fromEntries(place);
    });
    if (isMoved) chart.setOption({ series });
  }
  function clearHeader(chart, top) {
    if (contentTop(chart) > top - 0.5) return false;
    const half = Math.min(chart.getWidth(), chart.getHeight()) / 2;
    const pixels = (radius) => typeof radius === "string" && radius.endsWith("%") ? Number.parseFloat(radius) * half / 100 : Number(radius);
    const series = [];
    chart.getModel().eachSeries((model) => {
      const members = PLACED2[model.subType];
      const box = members ? seriesBox(chart, model) : null;
      if (!members || !box) return series.push({});
      const from = Math.max(box.y, Math.min(top, box.y + MOST * box.height));
      if (members.includes("top")) return series.push({ top: from });
      const radius = (box.y + box.height - from) / 2;
      const scale = 2 * radius / box.height;
      series.push({
        center: [box.x + box.width / 2, from + radius],
        radius: model.get("radius").map((value) => pixels(value) * scale)
      });
    });
    if (series.every((place) => Object.keys(place).length === 0)) return false;
    chart.setOption({ series });
    return true;
  }

  // src/layout/header.ts
  var TITLE_PADDING = 5;
  var TOLERANCE = 0.5;
  var settled = /* @__PURE__ */ new WeakMap();
  var list3 = (value) => [value ?? []].flat();
  var bottomOf = (box) => box.y + box.height;
  function wrapLegend(chart, { option, members }) {
    const [authored] = list3(option.legend);
    if (!authored || members && authored.type !== "scroll") return;
    const plot = chart.getModel().getComponent("grid")?.coordinateSystem?.getRect();
    const model = chart.getModel().getComponent("legend");
    if (!plot || !model || model.get("show") === false) return;
    const isVertical = members ? !isBeside(members.position) && legendOrientation(members.position, members.orientation, legendPlace(chart) !== null) === "vertical" : authored.orient === "vertical";
    const most = Math.floor(chart.getHeight() * LEGEND_SHARE);
    const textStyle = model.getModel("textStyle");
    const gap = model.get("itemGap");
    const line = Math.max(model.get("itemHeight"), textStyle.getTextRect("Mg").height);
    const formatter = model.get("formatter");
    const widths = model.getData().map((item) => {
      const name = String(item.get("name"));
      const text = typeof formatter === "function" ? formatter(name) : name;
      return model.get("itemWidth") + 5 + textStyle.getTextRect(text).width;
    });
    let rows = isVertical ? widths.length : 1;
    if (!isVertical) {
      let x = 0;
      for (const width of widths) {
        if (x > 0 && x + width > plot.width) {
          rows += 1;
          x = 0;
        }
        x += width + gap;
      }
    }
    const isPaged = authored.type === "scroll" && rows * (line + gap) - gap > most;
    const type = isPaged ? "scroll" : "plain";
    const size = members ? {} : isVertical ? { height: type === "scroll" ? most : null } : { width: Math.round(plot.width) };
    const isDrawn = (model.get("type") ?? "plain") === type && Object.entries(size).every(([key, value]) => (model.get(key) ?? null) === value);
    if (isDrawn) return;
    const { top, bottom, left, right } = model.option;
    const selected = model.get("selected");
    chart.setOption({ legend: { ...authored, top, bottom, left, right, selected, type, ...size } });
  }
  function isSameLine(box, width, before, after) {
    const distances = [before, after].map((x) => Math.max(box.x - x - width, x - box.x - box.width));
    return distances.every((d) => d > 2 * HEADER_GAP) || distances.every((d) => d < 0);
  }
  function titleTop(chart, option) {
    if (titlePlace(chart)) return null;
    const model = chart.getModel();
    const top = list3(option.title)[0]?.top ?? model.getTheme?.().get(["title", "top"]) ?? model.getComponent("title")?.getDefaultOption?.().top;
    return typeof top === "number" ? top : null;
  }
  function boxHeader(chart, { option, members }) {
    const top = titleTop(chart, option);
    const [authored] = list3(option.legend);
    const isPlaced = members?.position != null;
    const isAbove = isPlaced ? members?.placement === "outside" && String(members.position).startsWith("top") : typeof authored?.top === "number";
    const component = (type) => chart.getModel().getComponent(type);
    const boxOf = (type) => {
      const model = component(type);
      return model ? paintedExtent(chart.getViewOfComponentModel(model).group) : null;
    };
    const move = (title, legend, by = 0) => {
      const isMoved = (type, top2) => top2 !== null && component(type) && component(type).get("top") !== top2;
      const update = {};
      if (isMoved("title", title)) update.title = [{ top: title }];
      if (isMoved("legend", legend)) update.legend = [{ top: legend }];
      const heading = by !== 0 && legend !== null ? graphicBox(chart, LEGEND_TITLE_ID) : null;
      if (heading) {
        update.graphic = { elements: [{ id: LEGEND_TITLE_ID, top: heading.y + by }] };
      }
      if (Object.keys(update).length > 0) chart.setOption(update);
    };
    const above = () => [
      top === null ? null : boxOf("title"),
      ...isAbove ? [boxOf("legend"), graphicBox(chart, LEGEND_TITLE_ID)] : []
    ].filter((box) => box !== null);
    return {
      reset: () => move(top, isAbove && !isPlaced ? authored?.top : null),
      room: () => {
        const [width, height] = [chart.getWidth(), chart.getHeight()];
        const room = {
          left: CAPTION_MARGIN,
          right: width - CAPTION_MARGIN,
          top: Math.max(CAPTION_MARGIN, ...above().map((box) => bottomOf(box) + HEADER_GAP)),
          bottom: height - CAPTION_MARGIN
        };
        const beside = unionOf([boxOf("legend"), graphicBox(chart, LEGEND_TITLE_ID)]);
        const position = isPlaced ? String(members?.position) : "bottom";
        const isOutside = isPlaced ? members?.placement === "outside" : typeof authored?.bottom === "number";
        if (!beside || !isOutside || isAbove) return room;
        if (position.startsWith("bottom")) room.bottom = beside.y - HEADER_GAP;
        if (position === "left") room.left = beside.x + beside.width + HEADER_GAP;
        if (position === "right") room.right = beside.x - HEADER_GAP;
        return room;
      },
      drop: () => {
        const legend = isAbove ? boxOf("legend") : null;
        const boxes = above();
        if (boxes.length === 0) return;
        const by = contentTop(chart) - HEADER_GAP - Math.max(...boxes.map(bottomOf));
        if (!(by > TOLERANCE) || !Number.isFinite(by)) return;
        const at = legend ? component("legend").get("top") : null;
        move(top === null ? null : top + by, typeof at === "number" ? at + by : null, by);
      }
    };
  }
  function fitHeader(chart, context) {
    const { option, members } = context;
    const hint = context.hints?.header;
    const grids = list3(option.grid);
    const [first] = grids;
    if (!first || !(members || hint)) return null;
    const titles = list3(option.title);
    const hasOneTitle = titles.filter((title) => title.id !== CAPTION_ID).length < 2;
    const isPanelTitle = (title) => !hasOneTitle && title?.id !== CAPTION_ID && title?.textAlign != null && Boolean(title.text);
    const hasPanelTitles = titles.some(isPanelTitle);
    const isAuto = !hasPanelTitles && (hint != null || grids.some(hasAutoTop));
    const gap = hint?.gap ?? HEADER_GAP;
    const model = () => chart.getModel();
    const position = members?.position ?? "";
    const isOutside = members?.placement === "outside";
    const [authored] = list3(option.legend);
    const hasKeysAbove = hasKeys(option) && members?.target !== "visualMap" && (context.placement ? context.placement.side === "top" && !context.placement.inside : isOutside && keyPlacement(members?.position, members?.placement, false).side === "top" && drawnLegends().length === 0);
    const isAbove = members ? isOutside && position.startsWith("top") && members.target !== "visualMap" : typeof authored?.top === "number";
    const hasSlider = list3(option.dataZoom).some((zoom) => zoom.type === "slider");
    const isBelow = !hasSlider && (members ? isOutside && position.startsWith("bottom") && members.target !== "visualMap" && (hint ? hint.bottom !== void 0 : hasDefaultMargin(first, "bottom")) : typeof authored?.bottom === "number" && hint?.bottom !== void 0);
    const centered = context.hints?.aspect || context.hints?.heatmap?.squareCells;
    const px = (value, fallback) => typeof value === "number" ? value : typeof value === "string" && value.endsWith("%") ? Number.parseFloat(value) * chart.getHeight() / 100 : fallback;
    const topOf = (grid) => context.hints?.aspect?.topPx ?? px(grid.top, DEFAULT_MARGIN);
    const leastTop = (all) => Math.min(...all.filter((g) => g.top != null || hasAutoTop(g)).map(topOf));
    let builtTop = leastTop(grids);
    const shift = { top: 0, bottom: 0 };
    const settings = JSON.stringify([members, hint, context.placement]);
    const last = settled.get(chart);
    const isRefit = last?.option === option && last.settings === settings;
    function drawnLegends() {
      const legends = [];
      chart.getModel().eachComponent("legend", (legend) => {
        if (legend.get("show") !== false && legend.getData().length > 0) legends.push(legend);
      });
      return legends;
    }
    const boxOf = (component) => {
      const view = component && chart.getViewOfComponentModel(component);
      return view ? paintedExtent(view.group) : null;
    };
    const isFree = titlePlace(chart) !== null;
    const isTitled = !isFree && titles[0]?.id !== CAPTION_ID && !isPanelTitle(titles[0]);
    const titleModel = () => isTitled ? model().getComponent("title") : null;
    const legendTitle = () => graphicBox(chart, LEGEND_TITLE_ID);
    const keyBoxes = () => [
      boxOf(model().getComponent("visualMap")),
      graphicBox(chart, COLOR_KEY_TITLE_ID),
      graphicBox(chart, SIZE_KEY_ID)
    ];
    const plot = () => {
      const rects = [];
      model().eachComponent("grid", (grid) => {
        const rect = grid.coordinateSystem?.getRect();
        if (rect?.width > 0) rects.push(rect);
      });
      const [top, bottom] = [
        Math.min(...rects.map((r) => r.y)),
        Math.max(...rects.map((r) => r.y + r.height))
      ];
      const texts = [];
      for (const type of ["xAxis", "yAxis"]) {
        model().eachComponent(type, (axis) => {
          const view = chart.getViewOfComponentModel(axis);
          if (view && axis.get("show") !== false) texts.push(...paintedExtents(view.group, "text"));
        });
      }
      titles.forEach((title, i) => {
        const box = isPanelTitle(title) ? boxOf(model().getComponent("title", i)) : null;
        if (box) texts.push(box);
      });
      const above = texts.filter((box) => bottomOf(box) <= top + 1).map((box) => box.y);
      const below = texts.filter((box) => box.y >= bottom - 1).map(bottomOf);
      model().eachComponent({ mainType: "dataZoom", subType: "slider" }, (zoom) => {
        const box = zoom.get("show") !== false && zoom.get("orient") !== "vertical" && boxOf(zoom);
        if (box) below.push(bottomOf(box));
      });
      return { edge: top, top: Math.min(top, ...above), bottom: Math.max(bottom, ...below) };
    };
    const headerBoxes = () => [
      boxOf(titleModel()),
      ...isAbove ? [...drawnLegends().map(boxOf), legendTitle()] : [],
      ...hasKeysAbove ? keyBoxes() : []
    ].filter((box) => box !== null);
    const alignTools = () => {
      const tools = model().getComponent("toolbox");
      const icons = boxOf(tools);
      const top = tools?.get("top");
      if (!icons || typeof top !== "number" || bottomOf(icons) > chart.getHeight() / 2) return;
      const text = boxOf(titleModel());
      const line = text ? text.y + text.height / 2 : HEADER_TOP + TITLE_PADDING + icons.height / 2;
      const by = line - icons.y - icons.height / 2;
      if (Math.abs(by) > TOLERANCE) chart.setOption({ toolbox: { top: top + by } });
    };
    const own = titleModel();
    const authoredTop = titleTop(chart, option);
    if (own && authoredTop !== null && own.get("top") !== authoredTop) {
      chart.setOption({ title: [{ top: authoredTop }] });
    }
    if (!members && isAbove && model().getComponent("legend")?.get("top") !== authored?.top) {
      chart.setOption({ legend: { top: authored?.top } });
    }
    alignTools();
    const titled = boxOf(titleModel());
    if (isRefit) Object.assign(shift, { top: last.top, bottom: last.bottom });
    else if (isAuto && titled) shift.top = bottomOf(titled) + gap + (hint?.top ?? 0) - builtTop;
    const apply = (current) => {
      const rows = list3(current.option.grid);
      builtTop = leastTop(rows);
      if (shift.top === 0 && shift.bottom === 0 && !hint) return current;
      const isShared = rows.length > 1 && rows.every((g) => String(g.height).endsWith("%"));
      const start = topOf(rows[0]);
      const end = Math.max(...rows.map((g) => topOf(g) + px(g.height, 0)));
      const scale = isShared ? (end - start - shift.top) / (end - start) : 1;
      const grid = rows.map((g) => ({
        ...withAutoTop({ ...g }, isAuto && g.top != null),
        ...g.top != null || hasAutoTop(g) ? { top: isShared ? start + shift.top + (topOf(g) - start) * scale : topOf(g) + shift.top } : {},
        ...isShared ? { height: px(g.height, 0) * scale } : {},
        ...!members && typeof g.bottom === "number" && g.height == null ? { bottom: g.bottom + shift.bottom } : {}
      }));
      const drawn = [];
      model().eachComponent("grid", (own2) => drawn.push(own2));
      const isSet = grid.every(
        (g, i) => ["top", "bottom", "height"].every((key) => g[key] == null || drawn[i]?.get(key) === g[key])
      );
      if (!isSet && !(isRefit && hasKeysAbove)) chart.setOption({ grid });
      const deep = (box) => box && {
        ...box,
        topPx: (box.topPx ?? 0) + shift.top,
        botPx: (box.botPx ?? 0) + (members ? 0 : shift.bottom)
      };
      const { heatmap, aspect } = current.hints ?? {};
      return {
        ...current,
        option: { ...current.option, grid: Array.isArray(current.option.grid) ? grid : grid[0] },
        hints: {
          ...current.hints,
          ...heatmap ? { heatmap: deep(heatmap) } : {},
          ...aspect ? { aspect: deep(aspect) } : {}
        }
      };
    };
    let titleLeft = titled?.x ?? 0;
    const settle = () => {
      if (members?.target === "visualMap") return true;
      const title = boxOf(titleModel());
      const left = title?.x ?? 0;
      const isMoved = isAbove && Math.abs(left - titleLeft) > TOLERANCE && [...drawnLegends().map(boxOf), legendTitle()].some(
        (box) => box && title && !isSameLine(box, title.width, titleLeft, left)
      );
      titleLeft = left;
      const boxes = headerBoxes();
      const drawn = plot();
      let by = 0;
      if (!isAuto || hasKeysAbove && centered) {
      } else if (boxes.length > 0) {
        const wanted = Math.max(...boxes.map(bottomOf)) + gap + (hint?.top ?? 0);
        const top = centered ? builtTop + shift.top - (drawn.edge - drawn.top) : drawn.top;
        by = wanted - top;
      } else {
        const spare = isFree ? Math.min(0, endMargin(chart.getHeight()) - builtTop) : 0;
        by = spare - shift.top;
      }
      const legends = isBelow ? [...drawnLegends().map(boxOf), legendTitle()].filter((box) => box !== null) : [];
      const under = legends.length > 0 ? drawn.bottom + gap + (hint?.bottom ?? 0) - Math.min(...legends.map((box) => box.y)) : 0;
      if (Math.abs(by) <= TOLERANCE && Math.abs(under) <= TOLERANCE) {
        settled.set(chart, { option, settings, ...shift });
        return !isMoved;
      }
      shift.top += by;
      shift.bottom += under;
      return false;
    };
    const drop = () => {
      if (members?.target === "visualMap" && position.startsWith("top")) return;
      const keys = hasKeysAbove ? keyBoxes().filter((box) => box !== null) : [];
      const boxes = keys.length > 0 ? [boxOf(titleModel())].filter((b) => b !== null) : headerBoxes();
      if (boxes.length === 0) return;
      const under = keys.length > 0 ? Math.min(...keys.map((box) => box.y)) : plot().top;
      const by = under - gap - Math.max(...boxes.map(bottomOf));
      if (!(by > TOLERANCE)) return;
      const update = {};
      const title = titleModel();
      if (boxOf(title) && authoredTop !== null) update.title = [{ top: authoredTop + by }];
      const tools = model().getComponent("toolbox");
      const icons = boxOf(tools);
      if (icons && typeof tools.get("top") === "number" && bottomOf(icons) < chart.getHeight() / 2) {
        update.toolbox = { top: tools.get("top") + by };
      }
      if (isAbove) {
        update.legend = drawnLegends().map((legend) => ({
          id: legend.id,
          top: legend.get("top") + by
        }));
        const heading = legendTitle();
        if (heading) {
          update.graphic = { elements: [{ id: LEGEND_TITLE_ID, top: heading.y + by }] };
        }
      }
      chart.setOption(update);
    };
    return { shift, apply, settle, drop };
  }

  // src/layout/heatmap.ts
  var LABEL_PAD = 12;
  var LABEL_ROOM = 200;
  var LABEL_SHARE = 0.5;
  var list4 = (value) => [value ?? []].flat();
  function heatmapLabels(echarts, chart, context) {
    const hints = context.hints?.heatmap;
    const { labelPx } = hints ?? {};
    if (!hints || !labelPx) return null;
    const option = context.option;
    const cells = () => {
      let model;
      chart.getModel().eachSeriesByType("heatmap", (series) => {
        model ?? (model = series);
      });
      return model;
    };
    const axisOf = (dim) => cells().coordinateSystem.getAxis(dim);
    const rows = measureLabels(echarts, axisOf("y").model);
    const columns = measureLabels(echarts, axisOf("x").model);
    const columnAxis = list4(option.xAxis).at(-1);
    const angle = columnAxis.rtemisLabelAngle ?? CATEGORY_LABEL_ANGLE;
    const [sin, cos] = [Math.sin(angle * Math.PI / 180), Math.cos(angle * Math.PI / 180)];
    const side = columnAxis.position === "top" ? "top" : "bottom";
    let turned = false;
    const setLabel = (kind, label) => {
      const model = axisOf(kind === "xAxis" ? "x" : "y").model;
      if (Object.keys(label).every((key) => model.get(["axisLabel", key]) === label[key])) return;
      const before = list4(option[kind]).slice(1).map(() => ({}));
      chart.setOption({ [kind]: [...before, { axisLabel: label }] });
    };
    const size = (extra = 0) => {
      const width = chart.getWidth();
      const isFree = context.bounded === false && hints.squareCells === true;
      const room = (extent3) => Math.min(LABEL_ROOM, extent3 * LABEL_SHARE);
      const rowRoom = room(width);
      const columnRoom = room(isFree ? width : chart.getHeight());
      const depth = turned ? Math.min(columns.widest * sin + columns.height * cos, columnRoom) : columns.height;
      const grown = (fixed, label) => fixed === null ? 0 : Math.ceil(label) + LABEL_PAD - fixed;
      const left = grown(labelPx.left, Math.min(rows.widest, rowRoom));
      const deep = grown(labelPx.bottom, depth);
      const grids = list4(option.grid).map((grid) => ({
        ...grid,
        ...grid.width == null ? { left: grid.left + left } : {},
        ...grid.height == null ? { [side]: grid[side] + deep } : {}
      }));
      const key = side === "top" ? "topPx" : "botPx";
      const heatmap = {
        ...hints,
        leftPx: (hints.leftPx ?? 0) + left,
        [key]: (hints[key] ?? 0) + deep
      };
      if (labelPx.left !== null) setLabel("yAxis", { width: rowRoom, overflow: "truncate" });
      setLabel("xAxis", {
        rotate: turned ? angle : 0,
        ...labelPx.bottom === null || !turned ? { width: null, overflow: null } : { width: (columnRoom - columns.height * cos) / sin, overflow: "truncate" }
      });
      chart.setOption({ grid: grids });
      let height;
      const { leftPx = 0, rightPx = 0, topPx = 0, botPx = 0, nRows = 1, nCols = 1 } = heatmap;
      if (isFree && width > leftPx + rightPx) {
        height = Math.round(nRows * (width - leftPx - rightPx) / nCols + topPx + botPx + extra);
        if (height !== chart.getHeight()) resizeSurface(chart, { width, height });
      }
      return {
        context: {
          ...context,
          option: { ...option, grid: grids },
          hints: { ...context.hints, heatmap }
        },
        ...height === void 0 ? {} : { height }
      };
    };
    const valuesFit = (model, data, x, y) => {
      const font = model.getModel("label").getFont();
      const patterns = new Set(
        data.map((cell) => String(cell.label?.formatter ?? "").replace(/\d/g, "0"))
      );
      const { height } = echarts.format.getTextRect("0", font);
      const fits = (text) => echarts.format.getTextRect(text, font).width + LEVEL_SPACE <= x;
      return height <= y && [...patterns].every(fits);
    };
    const place = () => {
      const [x, y] = [axisOf("x").getBandWidth(), axisOf("y").getBandWidth()];
      const { interval, rotate } = placeLabels(columns, x, angle);
      if (rotate > 0 && !turned) {
        turned = true;
        return true;
      }
      setLabel("xAxis", { interval });
      setLabel("yAxis", { interval: y >= rows.height ? 0 : "auto" });
      const series = list4(option.series);
      const drawn = series.find((s) => s.type === "heatmap");
      if (drawn.label?.show && !drawn.rtemisCellNotes) {
        const model = cells();
        const show = valuesFit(model, drawn.data, x, y);
        if (model.get(["label", "show"]) !== show) {
          chart.setOption({ series: series.map((s) => s === drawn ? { label: { show } } : {}) });
        }
      }
      return false;
    };
    return { size, place };
  }

  // src/layout/margins.ts
  function fitMargins(chart, option) {
    const grids = [option.grid ?? []].flat();
    const [grid] = grids;
    if (grids.length !== 1 || !grid) return option;
    const [side, end] = [sideMargin(chart.getWidth()), endMargin(chart.getHeight())];
    const margins = {
      left: side,
      right: side,
      top: hasHeader(option) ? DEFAULT_MARGIN : end,
      bottom: end
    };
    const fitted = Object.fromEntries(
      Object.entries(margins).filter(
        ([name]) => hasDefaultMargin(grid, name) && grid[name] === DEFAULT_MARGIN
      )
    );
    if (Object.keys(fitted).length === 0) return option;
    const drawn = chart.getModel().getComponent("grid");
    if (drawn && Object.entries(fitted).some(([name, margin]) => drawn.get(name) !== margin)) {
      chart.setOption({ grid: fitted });
    }
    return { ...option, grid: { ...grid, ...fitted } };
  }
  function hasHeader(option) {
    const titles = [option.title ?? []].flat();
    return option.toolbox != null || titles.some((title) => title?.id !== CAPTION_ID && (title?.text || title?.subtext));
  }
  function narrowedAspect(aspect, option, width) {
    const [grid] = [option.grid ?? []].flat();
    if (!grid) return aspect;
    const margin = (side, set) => hasDefaultMargin(grid, side) && (set === DEFAULT_MARGIN || set === grid.staticKeys?.right) ? sideMargin(width) : set;
    return {
      ...aspect,
      // The top of a grid with a height is that of its box, centered between the margins.
      topPx: typeof grid.top === "number" && grid.height == null ? grid.top : aspect.topPx,
      leftPx: margin("left", aspect.leftPx),
      rightPx: margin("right", aspect.rightPx)
    };
  }

  // src/layout/scales.ts
  function layoutColorScale(echarts, chart, context) {
    const place = context.place ?? null;
    const position = context.position ?? "";
    const model = chart.getModel().getComponent("visualMap");
    if (!(position || place) || !model?.get("show")) return;
    const source = context.option;
    const hints = context.heatmap ?? {};
    const gap = 12;
    const width = chart.getWidth();
    const height = chart.getHeight();
    const beside = place === null && isBeside(position);
    const vertical = legendOrientation(position, context.orientation, place !== null) === "vertical";
    const inside = place !== null || context.placement === "inside";
    const right = position.endsWith("right");
    const left = position.endsWith("left");
    const lower = position.startsWith("bottom");
    const bounds = (component) => {
      const group = chart.getViewOfComponentModel(component).group;
      const box2 = group.getBoundingRect().clone();
      box2.applyTransform(group.getComputedTransform());
      return box2;
    };
    const px = (v, extent3) => typeof v === "string" && v.endsWith("%") ? Number.parseFloat(v) * extent3 / 100 : +v || 0;
    const grids = (Array.isArray(source.grid) ? source.grid : [source.grid]).map(
      (g) => ({ ...g })
    );
    const reserved2 = hints.legendReserveRight || 0;
    for (const g of grids) {
      if (g.right != null) g.right = px(g.right, width) - reserved2;
    }
    const room = vertical ? beside || place ? height - 160 : height * LEGEND_SHARE : beside ? width * 0.4 - 80 : width - 160;
    chart.setOption({
      grid: grids,
      visualMap: {
        orient: vertical ? "vertical" : "horizontal",
        left: 0,
        top: 0,
        right: null,
        bottom: null,
        itemHeight: Math.min(140, Math.max(30, room))
      }
    });
    const narrow = vertical || beside;
    const native = bounds(model);
    let barX = native.x;
    chart.getViewOfComponentModel(model).group.traverse((el) => {
      if (el.isGroup || !el.style?.fill?.colorStops) return;
      const r = el.getBoundingRect().clone();
      r.applyTransform(el.getComputedTransform());
      barX = Math.min(barX === native.x ? r.x : barX, r.x);
    });
    let title = measureLegendTitle(echarts, chart, model, context.title);
    const inline = !!title && !narrow && title.width + 10 + native.width <= width - 2 * gap;
    if (title && !inline) {
      title = measureLegendTitle(
        echarts,
        chart,
        model,
        context.title,
        narrow ? Math.max(native.width, Math.min(160, width / 4)) - 2 * title.padLeft : width - 2 * gap
      );
    }
    const indent = inline && title ? title.width + 10 : 0;
    const lead = title && !inline ? title.height + KEY_TITLE_GAP : 0;
    const box = {
      width: Math.max(native.width + indent, lead && title ? title.width + 2 * title.padLeft : 0),
      height: Math.max(native.height + lead, title ? title.height : 0)
    };
    const side = beside ? right ? "right" : "left" : lower ? "bottom" : "top";
    let header = gap;
    chart.getModel().eachComponent("title", (component) => {
      if (titlePlace(chart)) return;
      const t = bounds(component);
      if (t.width && t.height && t.y < height / 2) header = Math.max(header, t.y + t.height + gap);
    });
    const firstTop = Math.min(...grids.map((g) => px(g.top, height)));
    const isReserved = reserved2 > 0 || grids.some((g) => g.staticKeys);
    const spare = side === "right" && isReserved ? RIGHT_MARGIN : 0;
    const extra = inside ? 0 : side === "top" ? Math.max(0, header + box.height + gap - firstTop) : (beside ? box.width : box.height) + gap - spare;
    const adjusted = { ...hints, rightPx: (hints.rightPx ?? Number.NaN) - reserved2 };
    for (const g of grids) {
      if (g[side] != null) g[side] = px(g[side], beside ? width : height) + extra;
    }
    const key = { top: "topPx", bottom: "botPx", left: "leftPx", right: "rightPx" }[side];
    if (Number.isFinite(adjusted[key])) adjusted[key] += extra;
    chart.setOption({ grid: grids });
    if (hints.squareCells) {
      const cell = Math.min(
        (width - adjusted.leftPx - adjusted.rightPx) / adjusted.nCols,
        (height - adjusted.topPx - adjusted.botPx) / adjusted.nRows
      );
      if (!(cell > 0)) {
        throw new Error("Increase figure dimensions to leave room for heatmap cells and margins.");
      }
      fitHeatmap(chart, { ...source, grid: grids }, adjusted);
    }
    const areas = [];
    model.eachTargetSeries((series) => {
      if (series.coordinateSystem?.type === "cartesian2d") {
        areas.push(series.coordinateSystem.getArea());
      }
    });
    const grid = areas[0];
    if (!grid) return;
    const dx = hints.squareCells ? Math.max(0, (width - adjusted.leftPx - adjusted.rightPx - grid.width) / 2) : 0;
    let plotRight = grid.x + grid.width;
    chart.getModel().eachComponent("grid", (g) => {
      const r = g.coordinateSystem?.getRect?.();
      if (r && r.width > 0) plotRight = Math.max(plotRight, r.x + r.width);
    });
    const anchor = beside ? inside ? right ? grid.x + grid.width - box.width - gap : grid.x + gap : right ? plotRight + KEY_GAP - (barX - native.x) - (title ? 0 : native.x) : gap + dx : left ? grid.x + (inside ? gap : 0) : right ? grid.x + grid.width - box.width - (inside ? gap : 0) : grid.x + (grid.width - box.width) / 2;
    const x = beside ? anchor : Math.max(gap, Math.min(anchor, width - gap - box.width));
    const y = beside ? grid.y + (grid.height - box.height) / 2 : inside ? lower ? grid.y + grid.height - box.height - gap : grid.y + gap : lower ? height - (context.foot ?? 0) - gap - box.height : header;
    const shiftX = title ? indent - native.x : 0;
    const shiftY = title ? lead - native.y : 0;
    const drawBlock = (left2, top) => {
      if (title) {
        drawLegendTitle(
          chart,
          title,
          left2 + title.padLeft,
          top + (inline ? (native.height - title.height) / 2 : title.padTop)
        );
      }
      chart.setOption({
        visualMap: { left: left2 + shiftX, right: null, top: top + shiftY, bottom: null }
      });
    };
    if (!place) {
      drawBlock(x, y);
      return;
    }
    drawAt(
      chart,
      place,
      drawBlock,
      () => unionOf([
        componentBox(chart, chart.getModel().getComponent("visualMap")),
        title ? graphicBox(chart, LEGEND_TITLE_ID) : null
      ])
    );
  }
  function centerColorScales(chart, context) {
    const definitions = context.option.visualMap;
    if (!definitions) return;
    const maps = Array.isArray(definitions) ? definitions : [definitions];
    let changed = false;
    const updates = maps.map((definition, index) => {
      if (!["middle", "center"].includes(definition.top)) return {};
      const model = chart.getModel().getComponent("visualMap", index);
      if (!model?.get("show") || model.get("orient") !== "vertical") return {};
      const areas = [];
      model.eachTargetSeries((series) => {
        if (series.subType === "heatmap" && series.coordinateSystem?.type === "cartesian2d") {
          areas.push(series.coordinateSystem.getArea());
        }
      });
      if (!areas.length) return {};
      const top = Math.min(...areas.map((area) => area.y));
      const bottom = Math.max(...areas.map((area) => area.y + area.height));
      const view = chart.getViewOfComponentModel(model);
      const height = view.group.getBoundingRect().height;
      changed = true;
      return { top: (top + bottom - height) / 2 };
    });
    if (changed) chart.setOption({ visualMap: updates });
  }

  // src/layout/steps.ts
  var TOLERANCE2 = 0.25;
  function drawSteps(sink, points, from, to, isStart) {
    const direction = to < from ? -1 : 1;
    let penX = points[2 * from];
    let penY = points[2 * from + 1];
    if (isStart) sink.moveTo(penX, penY);
    else sink.lineTo(penX, penY);
    for (let i = from; i !== to; ) {
      i += direction;
      const x = points[2 * i];
      const y = points[2 * i + 1];
      const isNear = Math.abs(x - penX) <= TOLERANCE2 && Math.abs(y - penY) <= TOLERANCE2;
      if (isNear && i !== to || x === penX && y === penY) continue;
      if (x !== penX && y !== penY) {
        const isHorizontal = points[2 * (i - direction) + 1] === y;
        if (isHorizontal) sink.lineTo(penX, y);
        else sink.lineTo(x, penY);
      }
      sink.lineTo(x, y);
      penX = x;
      penY = y;
    }
  }
  function drawStepPath(sink, shape) {
    const { points, stackedOnPoints } = shape;
    const count2 = points.length / 2;
    const isKnown = (i) => Number.isFinite(points[2 * i]) && Number.isFinite(points[2 * i + 1]);
    for (let start = 0; start < count2; start++) {
      if (!isKnown(start)) continue;
      let end = start;
      while (end + 1 < count2 && isKnown(end + 1)) end++;
      drawSteps(sink, points, start, end, true);
      if (stackedOnPoints) {
        drawSteps(sink, stackedOnPoints, end, start, false);
        sink.closePath();
      }
      start = end;
    }
  }
  function stepElements(chart) {
    const elements = [];
    if (typeof chart?.getViewOfSeriesModel !== "function") return elements;
    chart.getModel().eachSeriesByType("line", (model) => {
      if (!model.get("step")) return;
      chart.getViewOfSeriesModel(model)?.group.traverse((el) => {
        if (el.type === "ec-polyline" || el.type === "ec-polygon") elements.push(el);
      });
    });
    return elements;
  }
  var isFitted = (el) => el.buildPath === drawStepPath;
  function hasUnfittedSteps(chart) {
    return !stepElements(chart).every(isFitted);
  }
  function fitSteps(chart) {
    for (const el of stepElements(chart)) {
      if (isFitted(el)) continue;
      el.buildPath = drawStepPath;
      el.segmentIgnoreThreshold = Number.MIN_VALUE;
      el.dirtyShape();
    }
  }

  // src/layout/fit.ts
  var FIT_EVENTS = Object.freeze([
    "legendselectchanged",
    "legendscroll",
    "datazoom",
    "restore"
  ]);
  var OWN_LAYOUT = /* @__PURE__ */ new Set(["a3"]);
  var OWN_HEADER = /* @__PURE__ */ new Set(["gantt"]);
  function fit(echarts, chart, given) {
    const context = legendPlace(chart) ? withoutPosition(chart, given) : given;
    const isBox = !hasPlotEdges(chart, context.type) && !OWN_LAYOUT.has(context.type ?? "") && !context.option.grid3D && typeof chart.getViewOfSeriesModel === "function";
    const header = isBox ? boxHeader(chart, context) : null;
    const isRadar = isBox && context.type === "radar";
    if (isRadar) resetRadar(chart, context);
    header?.reset();
    if (header) resetPlaces(chart, context);
    const { height } = holdSeries(chart, () => layOut(echarts, chart, context));
    if (!hasPlotEdges(chart, context.type)) {
      const placeHeader = () => {
        titleAndLegend(echarts, chart, context, false);
        if (isTitleMet(chart, context)) {
          holdSeries(chart, () => layOut(echarts, chart, context));
          titleAndLegend(echarts, chart, context, false);
        }
      };
      placeHeader();
      if (header && clearHeader(chart, header.room().top)) placeHeader();
      for (let pass = 0; isRadar && header && pass < MAX_PASSES; pass++) {
        if (!fitRadar(chart, header.room())) break;
        placeHeader();
      }
      header?.drop();
    }
    fitSteps(chart);
    return { state: fitState(chart), ...height === void 0 ? {} : { height } };
  }
  function withoutPosition(chart, given) {
    const model = chart.getModel();
    const hasScale = given.type !== "scatter" && !model.getComponent("legend");
    const members = given.members ?? { target: hasScale ? "visualMap" : null };
    return {
      ...given,
      placement: null,
      members: { ...members, position: null, placement: "inside" }
    };
  }
  var MAX_PASSES = 5;
  function layOut(echarts, chart, context) {
    const instance = chart;
    const { members, option } = context;
    const heatmap = heatmapLabels(echarts, instance, context);
    const isPlaced = hasPlotEdges(instance, context.type) && !OWN_HEADER.has(context.type ?? "");
    const header = isPlaced ? fitHeader(instance, context) : null;
    let height;
    for (let pass = 0; pass < MAX_PASSES; pass++) {
      const sized = heatmap?.size(
        header ? header.shift.top + header.shift.bottom : 0
      ) ?? { context };
      const current = header?.apply(sized.context) ?? sized.context;
      if (members) {
        height = fitWithMembers(echarts, chart, current, members, header?.shift.bottom ?? 0);
      } else fitWithoutMembers(echarts, chart, current);
      height = sized.height ?? height;
      const placed = plotArea(instance);
      fitTimeTicks(instance, { option });
      fitCategoryLabels(echarts, instance, { option });
      fitBinTicks(instance, { option });
      if (members) fitValueTicks(instance, { option });
      const isAgain = heatmap?.place() ?? false;
      if (header) titleAndLegend(echarts, instance, context, true);
      const isSettled = header?.settle() ?? true;
      if (!isAgain && isSettled && plotArea(instance) === placed) break;
    }
    if (members) fitEndpointLabels(instance, { option });
    fitSurvivalLabels(echarts, instance, { option });
    if (hasPlotEdges(instance, context.type)) titleAndLegend(echarts, instance, context, true);
    header?.drop();
    return { height };
  }
  function isTitleMet(chart, { members }) {
    const instance = chart;
    if (!members?.position || typeof instance.getViewOfComponentModel !== "function") return false;
    const [title, legend] = ["title", "legend"].map((type) => {
      const model = instance.getModel().getComponent(type);
      return model ? paintedExtent(instance.getViewOfComponentModel(model).group) : null;
    });
    return [legend, graphicBox(instance, LEGEND_TITLE_ID)].some(
      (box) => title && box && title.x < box.x + box.width + HEADER_GAP && box.x < title.x + title.width + HEADER_GAP && title.y < box.y + box.height && box.y < title.y + title.height
    );
  }
  function titleAndLegend(echarts, chart, { option, type, members }, byPlot) {
    fitTitle(echarts, chart, { option, byPlot });
    if (!members && !(type && OWN_LAYOUT.has(type))) clearTitle(chart, { option });
  }
  function plotArea(chart) {
    const rect = chart.getModel?.().getComponent("grid")?.coordinateSystem?.getRect();
    return rect ? [rect.x, rect.y, rect.width, rect.height].map(Math.round).join(" ") : "";
  }
  function fitWithoutMembers(echarts, chart, context) {
    const { type } = context;
    const instance = chart;
    const named = fitRiskNames(echarts, instance, context.option, true);
    const { option, foot, shift } = fitCaption(echarts, instance, named);
    const a3 = context.hints?.a3;
    if (a3) {
      fitA3(chart, { option, hints: a3, bounded: context.bounded ?? true });
    } else if (!(type && OWN_LAYOUT.has(type))) {
      const heatmap = context.hints?.heatmap;
      if (heatmap) fitHeatmap(chart, option, deepened(heatmap, shift));
      if (type === "scatter") {
        fitSymbolsAndKeys(echarts, chart, {
          option,
          foot,
          ...context.placement ? { placement: context.placement } : {}
        });
      } else {
        placeColorScale(chart, { option });
      }
      if (context.hints?.header) wrapLegend(instance, { option });
      fitLegend(chart, { option });
      if (type === "pairs") fitPairs(echarts, chart, { option });
    }
  }
  function fitWithMembers(echarts, chart, context, members, under) {
    const instance = chart;
    const { type } = context;
    const place = legendPlace(instance);
    const named = fitRiskNames(
      echarts,
      instance,
      fitMargins(instance, withoutKeyColumn(context.option))
    );
    const { option, foot, shift } = fitCaption(echarts, instance, named);
    const hints = {
      ...context.hints,
      heatmap: context.hints?.heatmap && deepened(context.hints.heatmap, shift),
      aspect: context.hints?.aspect && deepened(context.hints.aspect, shift)
    };
    const bounded = context.bounded ?? true;
    fitGantt(echarts, instance, {
      option,
      legendPosition: place ? "free" : members.position ?? null
    });
    let height;
    if (hints.a3) {
      fitA3(instance, { option, hints: hints.a3, bounded });
      if (!bounded && hints.a3.autoHeight) height = instance.getHeight();
    }
    const aspect = hints.aspect && narrowedAspect(hints.aspect, option, instance.getWidth());
    const fitBox = () => {
      if (!aspect) return;
      instance.setOption({ grid: aspectGrid(option, aspect) });
      fitAspectAxes(instance, aspect);
    };
    fitBox();
    if (hints.heatmap?.squareCells) fitSquareCells(instance, option, hints.heatmap);
    fitSankey(echarts, instance, { option });
    if (fitEndpointLabels(instance, { option })) fitBox();
    wrapLegend(instance, { option, members });
    layoutLegend(echarts, instance, {
      // The first grid of a pairs chart is its plotting area; fitPairs() places
      // the cells in what the legend leaves of it.
      option: type === "pairs" ? { ...option, grid: [option.grid].flat().slice(0, 1) } : option,
      position: members.position ?? null,
      placement: members.placement ?? null,
      place,
      orientation: members.orientation ?? null,
      title: members.title ?? null,
      titleAbove: members.titleAbove ?? false,
      target: members.target ?? null,
      aspect: aspect ?? null,
      foot,
      offset: context.hints?.header?.offset ?? 0,
      under
    });
    if (type === "pairs") fitPairs(echarts, instance, { option });
    fitPieLabels(echarts, instance, { option });
    if (type === "scatter") {
      let hasLegend = false;
      instance.getModel().eachComponent("legend", (model) => {
        if (model.get("show") && model.getData().length) hasLegend = true;
      });
      fitSymbolsAndKeys(echarts, chart, {
        option: aspect ? { ...option, grid: aspectGrid(option, aspect) } : option,
        placement: context.placement ?? keyPlacement(
          members.position,
          members.placement,
          hasLegend,
          place ? { place, orientation: members.orientation ?? null } : null
        ),
        foot,
        ...aspect ? { afterReserve: () => fitAspectAxes(instance, aspect) } : {}
      });
    } else if (members.target === "visualMap") {
      layoutColorScale(echarts, instance, {
        option,
        position: members.position ?? null,
        placement: members.placement ?? null,
        place,
        orientation: members.orientation ?? null,
        title: members.title ?? null,
        heatmap: hints.heatmap ?? null,
        foot
      });
    } else {
      centerColorScales(instance, { option });
    }
    return height;
  }
  function deepened(hints, shift) {
    return shift === 0 || hints.botPx === void 0 ? hints : { ...hints, botPx: hints.botPx + shift };
  }
  function fitSquareCells(chart, option, hints) {
    if (!hints.squareCells) return;
    const { nRows, nCols, leftPx, rightPx, topPx, botPx } = hints;
    if (![nRows, nCols].every((v) => Number.isInteger(v) && v > 0) || ![leftPx, rightPx, topPx, botPx].every((v) => Number.isFinite(v) && v >= 0)) {
      throw new Error("Supply positive heatmap dimensions and nonnegative pixel margins.");
    }
    const cell = Math.min(
      (chart.getWidth() - leftPx - rightPx) / nCols,
      (chart.getHeight() - topPx - botPx) / nRows
    );
    if (cell <= 0) {
      throw new Error("Increase figure dimensions to leave room for heatmap cells and margins.");
    }
    fitHeatmap(chart, option, hints);
  }
  function fitState(chart) {
    return hasUnfittedSteps(chart) ? `${keyState(chart)} steps` : keyState(chart);
  }

  // src/shared/canvas-title.ts
  var INSET2 = 8;
  var LINE_HEIGHT = 1.4;
  var BASELINE2 = 1.05;
  var GAP4 = 2;
  function canvasTitle(text, tokens) {
    if (!text) return null;
    const fontSize = themeFontSizes(tokens).title;
    const place = tokens.title_coordinates ?? null;
    return {
      text,
      color: tokens.title_color ?? tokens.fg_color,
      fontFamily: fontStack(tokens.font_family),
      fontSize,
      fontWeight: tokens.title_font_weight ?? 700,
      lineHeight: LINE_HEIGHT,
      align: tokens.title_position ?? "left",
      inset: INSET2,
      place,
      height: place ? 0 : INSET2 + Math.ceil(LINE_HEIGHT * fontSize) + GAP4
    };
  }
  function placeCanvasTitle(title, { width, height }, measure) {
    const { align, fontSize, inset, place } = title;
    const baseline = BASELINE2 * fontSize;
    if (place) {
      const line = { width: measure(title), height: LINE_HEIGHT * fontSize };
      const { x, y: y2, anchor } = anchorOf(place, line, { width, height });
      return { x, y: y2 + baseline, anchor };
    }
    const y = inset + baseline;
    if (align === "center") return { x: width / 2, y, anchor: "middle" };
    if (align === "right") return { x: width - inset, y, anchor: "end" };
    return { x: inset, y, anchor: "start" };
  }

  // src/shared/layers.ts
  function appendLayers(option, layers) {
    if (!layers || layers.length === 0) return option;
    const series = option.series === void 0 ? [] : [option.series].flat();
    let out = {
      ...option,
      series: [...series, ...layers.flatMap((layer) => layer.series)]
    };
    if (option.grid3D) {
      for (const layer of layers) {
        const surfaces = layer.series.filter((s) => s.type === "surface");
        out = fitSurfaceAxes(out, surfaces, layer.expand !== false);
      }
    }
    const names = layers.flatMap((layer) => layer.legend ? [layer.legend] : []);
    if (names.length > 0) {
      const legend = option.legend ?? {};
      out.legend = Array.isArray(legend.data) ? { ...legend, data: [.../* @__PURE__ */ new Set([...legend.data, ...names])] } : { ...legend, show: true };
    }
    return out;
  }

  // src/shared/renderers.ts
  var renderers = Object.freeze({
    ...boxplotRenderers,
    ...ganttRenderers,
    ...heatmapRenderers,
    ...histogramRenderers,
    ...scatterRenderers,
    ...survivalRenderers,
    ...timeSeriesRenderers
  });
  var RENDERER_NAMES = Object.freeze(Object.keys(renderers));
  function registerRenderers(echarts) {
    for (const [name, render] of Object.entries(renderers)) {
      echarts.registerCustomSeries(name, render);
    }
  }

  // src/shared/repel.ts
  var overlaps = (a, b) => a.x < b.x + b.width && b.x < a.x + a.width && a.y < b.y + b.height && b.y < a.y + a.height;
  function repelLabels() {
    let placed = [];
    let seen = /* @__PURE__ */ new Set();
    let clearQueued = false;
    const clear = () => {
      placed = [];
      seen = /* @__PURE__ */ new Set();
    };
    return (params) => {
      const key = `${params.seriesIndex}:${params.dataIndex}`;
      if (seen.has(key)) clear();
      seen.add(key);
      if (!clearQueued) {
        clearQueued = true;
        void Promise.resolve().then(() => {
          clear();
          clearQueued = false;
        });
      }
      const host = params.rect;
      const label = params.labelRect;
      const w = label.width;
      const h = label.height;
      const gap = 2;
      const step = h + gap;
      const cx = host.x + host.width / 2;
      const cy = host.y + host.height / 2;
      const above = host.y - gap - h;
      const below = host.y + host.height + gap;
      const right = host.x + host.width + gap;
      const left = host.x - gap - w;
      const candidates = [
        { x: label.x, y: label.y },
        { x: cx - w / 2, y: below },
        { x: right, y: cy - h / 2 },
        { x: left, y: cy - h / 2 }
      ];
      for (let k = 1; k <= 6; k++) {
        candidates.push(
          { x: cx - w / 2, y: above - k * step },
          { x: cx - w / 2, y: below + k * step },
          { x: right, y: cy - h / 2 - k * step },
          { x: left, y: cy - h / 2 - k * step },
          { x: right, y: cy - h / 2 + k * step },
          { x: left, y: cy - h / 2 + k * step }
        );
      }
      placed.push({ x: host.x, y: host.y, width: host.width, height: host.height });
      const fits = (c) => c.x >= 0 && c.y >= 0 && placed.every((p) => !overlaps({ x: c.x, y: c.y, width: w, height: h }, p));
      const spot = candidates.find(fits) ?? candidates[0];
      placed.push({ x: spot.x, y: spot.y, width: w, height: h });
      return { x: spot.x, y: spot.y, align: "left", verticalAlign: "top" };
    };
  }
  function applyRepelLabels(option) {
    const series = option.series;
    if (!Array.isArray(series)) return option;
    let repel = null;
    for (const s of series) {
      if (!s?.rtemisRepelLabels) continue;
      repel = repel ?? repelLabels();
      s.labelLayout = repel;
    }
    return option;
  }
  function attachLabelLayouts(option) {
    applyRepelLabels(option);
    const series = option.series;
    if (!Array.isArray(series)) return option;
    for (const s of series) {
      if (!s?.rtemisCellNotes) continue;
      s.label = { ...s.label, overflow: "truncate", ellipsis: "..." };
      s.labelLayout = (params) => ({
        width: Math.max(0, params.rect.width - 5),
        height: Math.max(0, params.rect.height - 3),
        hideOverlap: true
      });
    }
    return option;
  }

  // src/index.ts
  var builders = Object.freeze({
    a3: buildA3Option,
    bar: buildBarOption,
    boxplot: buildBoxplotOption,
    calibration: buildCalibrationOption,
    confusion: buildConfusionOption,
    density: buildDensityOption,
    funnel: buildFunnelOption,
    gantt: buildGanttOption,
    heatmap: buildHeatmapOption,
    histogram: buildHistogramOption,
    line: buildLineOption,
    pairs: buildPairsOption,
    pie: buildPieOption,
    pr: buildPrOption,
    radar: buildRadarOption,
    roc: buildRocOption,
    sankey: buildSankeyOption,
    scatter: buildScatterOption,
    scatter3d: buildScatter3DOption,
    significance: buildSignificanceOption,
    spectrogram: buildSpectrogramOption,
    sunburst: buildSunburstOption,
    survival: buildSurvivalOption,
    timeseries: buildTimeSeriesOption,
    treemap: buildTreemapOption
  });
  var aspectHints = Object.freeze({
    calibration: curveAspect,
    line: lineAspect,
    pr: curveAspect,
    roc: curveAspect,
    scatter: lineAspect
  });
  return __toCommonJS(index_exports);
})();
if (typeof module === 'object' && module.exports) module.exports = RtemisDraw;
