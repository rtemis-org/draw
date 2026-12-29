/**
 * ECharts option builders shared by rtemis.draw and rtemislive. Each builder
 * takes a chart's data and its `chart/<type>/v1` config and returns the
 * ECharts option. The network functions lay out and style a Sigma graph
 * with the Graphology libraries the host passes in, and the choropleth
 * functions join, classify, and color a MapLibre map with the
 * d3-scale-chromatic interpolators and topojson-client decoder it passes in.
 *
 * @module
 */

import { buildA3Option } from "./charts/a3/index.ts";
import { buildBarOption } from "./charts/bar/index.ts";
import { buildBoxplotOption } from "./charts/boxplot/index.ts";
import { buildCalibrationOption } from "./charts/calibration/index.ts";
import { buildConfusionOption } from "./charts/confusion/index.ts";
import { buildPrOption, buildRocOption, curveAspect } from "./charts/curves/index.ts";
import { buildDensityOption } from "./charts/density/index.ts";
import { buildFunnelOption } from "./charts/funnel/index.ts";
import { buildGanttOption } from "./charts/gantt/index.ts";
import { buildHeatmapOption } from "./charts/heatmap/index.ts";
import { buildHistogramOption } from "./charts/histogram/index.ts";
import { buildLineOption, lineAspect } from "./charts/line/index.ts";
import { buildPairsOption } from "./charts/pairs/index.ts";
import { buildPieOption } from "./charts/pie/index.ts";
import { buildRadarOption } from "./charts/radar/index.ts";
import { buildSankeyOption } from "./charts/sankey/index.ts";
import { buildScatterOption, scatterAspect } from "./charts/scatter/index.ts";
import { buildScatter3DOption } from "./charts/scatter3d/index.ts";
import { buildSignificanceOption } from "./charts/significance/index.ts";
import { buildSpectrogramOption } from "./charts/spectrogram/index.ts";
import { buildSunburstOption } from "./charts/sunburst/index.ts";
import { buildSurvivalOption } from "./charts/survival/index.ts";
import { buildTimeSeriesOption } from "./charts/timeseries/index.ts";
import { buildTreemapOption } from "./charts/treemap/index.ts";

export type {
  A3Appearance,
  A3ChartConfig,
  A3EChartsOption,
  A3FitContext,
  A3FitHints,
  A3PtmPlacement,
  A3SurfaceHints,
} from "./charts/a3/index.ts";
export {
  A3_CHART_CONFIG_MEMBERS,
  a3SurfaceHints,
  buildA3Option,
  fitA3,
} from "./charts/a3/index.ts";
export type { BarAppearance, BarChartConfig } from "./charts/bar/index.ts";
export { BAR_CHART_CONFIG_MEMBERS, buildBarOption } from "./charts/bar/index.ts";
export type {
  BoxplotAppearance,
  BoxplotCell,
  BoxplotChartConfig,
  BoxplotComparison,
  BoxplotData,
  BoxplotObservation,
  BoxplotStats,
  BoxplotStatsOptions,
} from "./charts/boxplot/index.ts";
export {
  BOXPLOT_CHART_CONFIG_MEMBERS,
  boxplotStats,
  buildBoxplotOption,
  radicalInverse,
} from "./charts/boxplot/index.ts";
export type {
  CalibrationAppearance,
  CalibrationBins,
  CalibrationChartConfig,
  CalibrationData,
  CalibrationGroup,
} from "./charts/calibration/index.ts";
export {
  buildCalibrationOption,
  CALIBRATION_CHART_CONFIG_MEMBERS,
} from "./charts/calibration/index.ts";
export type {
  ChoroplethAppearance,
  ChoroplethChartConfig,
  ChoroplethColormap,
  ChoroplethInterpolators,
  ChoroplethJoin,
  ChoroplethScale,
  ColorInterpolator,
  MapAggregate,
  MapClassification,
  MapCorner,
  MapFeature,
  MapFeatures,
  MapGeometry,
  MapInsetFeature,
  MapLegendInput,
  MapLegendItem,
  MapLegendLayout,
  MapModel,
  MapResolution,
  MapRow,
  MapTooltipField,
  PanelBox,
} from "./charts/choropleth/index.ts";
export {
  buildChoroplethScale,
  CHOROPLETH_CHART_CONFIG_MEMBERS,
  CHOROPLETH_COLORMAPS,
  CHOROPLETH_COLORS,
  CHOROPLETH_GEOMETRY,
  choroplethColor,
  choroplethFillExpression,
  choroplethView,
  coversRegion,
  drawnRegions,
  joinChoropleth,
  layoutMapLegend,
  MAP_INSET_STYLE,
  MAP_LEGEND_FONT_SIZE,
  mapFeatures,
  mapInsetLayers,
  mapInsets,
  normalizeLocation,
} from "./charts/choropleth/index.ts";
export type {
  ConfusionAppearance,
  ConfusionChartConfig,
  ConfusionData,
  ConfusionLayout,
  ConfusionPanel,
  ConfusionPayload,
  ConfusionRates,
} from "./charts/confusion/index.ts";
export {
  buildConfusionOption,
  CONFUSION_CHART_CONFIG_MEMBERS,
  confusionHeight,
  confusionLayout,
  confusionRates,
  fitConfusion,
} from "./charts/confusion/index.ts";
export type {
  Curve,
  CurveAppearance,
  CurveData,
  CurveGroup,
  PrChartConfig,
  RocChartConfig,
} from "./charts/curves/index.ts";
export {
  buildPrOption,
  buildRocOption,
  curveAspect,
  curveLabel,
  curveLegendTitle,
  PR_CHART_CONFIG_MEMBERS,
  ROC_CHART_CONFIG_MEMBERS,
} from "./charts/curves/index.ts";
export type {
  BandwidthRule,
  DensityAppearance,
  DensityChartConfig,
  DensityData,
  DensityKernel,
  DensityOptions,
  DensitySample,
  DensitySummary,
} from "./charts/density/index.ts";
export {
  buildDensityOption,
  DENSITY_CHART_CONFIG_MEMBERS,
  kernelDensity,
  ruleBandwidth,
} from "./charts/density/index.ts";
export type { FunnelAppearance, FunnelChartConfig } from "./charts/funnel/index.ts";
export {
  buildFunnelOption,
  FUNNEL_CHART_CONFIG_MEMBERS,
  funnelStages,
} from "./charts/funnel/index.ts";
export type {
  GanttAppearance,
  GanttChartConfig,
  GanttFitContext,
} from "./charts/gantt/index.ts";
export {
  buildGanttOption,
  fitGantt,
  GANTT_CHART_CONFIG_MEMBERS,
  GANTT_ROW_PX,
  ganttHeight,
} from "./charts/gantt/index.ts";
export type {
  HeatmapAppearance,
  HeatmapChart,
  HeatmapChartConfig,
  HeatmapData,
  HeatmapHints,
  HeatmapTree,
} from "./charts/heatmap/index.ts";
export {
  branchColors,
  buildHeatmapOption,
  fitHeatmap,
  HEATMAP_CHART_CONFIG_MEMBERS,
  heatmapHints,
  heatmapMargins,
} from "./charts/heatmap/index.ts";
export type {
  BreaksRule,
  HistogramAppearance,
  HistogramBinStat,
  HistogramChartConfig,
  HistogramData,
  HistogramNormalization,
  HistogramSample,
  HistogramSummary,
} from "./charts/histogram/index.ts";
export {
  buildHistogramOption,
  classCount,
  HISTOGRAM_CHART_CONFIG_MEMBERS,
  histogramEdges,
  pretty,
} from "./charts/histogram/index.ts";
export type {
  AspectHint,
  LineAppearance,
  LineChartConfig,
  LineDash,
  LineData,
} from "./charts/line/index.ts";
export {
  buildLineOption,
  LINE_CHART_CONFIG_MEMBERS,
  lineAspect,
} from "./charts/line/index.ts";
export type {
  GraphEdge,
  GraphModel,
  GraphNode,
  NetworkAppearance,
  NetworkChartConfig,
  NetworkEdgeAttributes,
  NetworkGraph,
  NetworkLayout,
  NetworkLibraries,
  NetworkNodeAttributes,
  NetworkReducers,
  NetworkRenderer,
  NetworkRendererEvent,
  NetworkSettings,
} from "./charts/network/index.ts";
export {
  attachNetworkLabels,
  buildNetworkGraph,
  NETWORK_CHART_CONFIG_MEMBERS,
  NEUTRAL_EDGE_COLOR,
  networkLabels,
  networkReducers,
  networkSettings,
} from "./charts/network/index.ts";
export type {
  CorrelationMethod,
  GroupAssociation,
  PairAssociation,
  PairsAppearance,
  PairsChartConfig,
  PairsData,
  VariableDensity,
} from "./charts/pairs/index.ts";
export {
  ASSOCIATION_SYMBOLS,
  buildPairsOption,
  DEFAULT_PAIRS_POINT_SIZE,
  fitPairs,
  PAIRS_CHART_CONFIG_MEMBERS,
} from "./charts/pairs/index.ts";
export type { PieAppearance, PieChartConfig, PieSlice } from "./charts/pie/index.ts";
export {
  buildPieOption,
  fitPieLabels,
  labeledSums,
  PIE_CHART_CONFIG_MEMBERS,
  pieSlices,
} from "./charts/pie/index.ts";
export type { RadarAppearance, RadarChartConfig, RadarSeries } from "./charts/radar/index.ts";
export {
  buildRadarOption,
  RADAR_ALL_ROWS,
  RADAR_CHART_CONFIG_MEMBERS,
  radarSeries,
} from "./charts/radar/index.ts";
export type { SankeyAppearance, SankeyChartConfig, SankeyLink } from "./charts/sankey/index.ts";
export {
  buildSankeyOption,
  fitSankey,
  SANKEY_CHART_CONFIG_MEMBERS,
  sankeyLinks,
} from "./charts/sankey/index.ts";
export type { ScatterAppearance, ScatterChartConfig, ScatterData } from "./charts/scatter/index.ts";
export {
  autoAlpha,
  buildScatterOption,
  DEFAULT_POINT_SIZE,
  MAX_SYMBOL_SIZE,
  SCATTER_CHART_CONFIG_MEMBERS,
  scatterAspect,
} from "./charts/scatter/index.ts";
export type {
  Scatter3DAppearance,
  Scatter3DChartConfig,
  Scatter3DData,
  Surface3D,
} from "./charts/scatter3d/index.ts";
export {
  buildScatter3DOption,
  fitSurfaceAxes,
  OBSERVATIONS,
  SCATTER3D_CHART_CONFIG_MEMBERS,
  surfaceSeries,
} from "./charts/scatter3d/index.ts";
export type {
  PAdjustMethod,
  SignificanceAppearance,
  SignificanceChartConfig,
  SignificanceData,
} from "./charts/significance/index.ts";
export {
  buildSignificanceOption,
  SIGNIFICANCE_CHART_CONFIG_MEMBERS,
  significanceAxisNames,
  significanceGroupNames,
} from "./charts/significance/index.ts";
export type {
  SpectrogramAppearance,
  SpectrogramChartConfig,
  SpectrogramData,
} from "./charts/spectrogram/index.ts";
export {
  buildSpectrogramOption,
  SPECTROGRAM_CHART_CONFIG_MEMBERS,
  spectrogramColors,
} from "./charts/spectrogram/index.ts";
export type { SunburstChartConfig } from "./charts/sunburst/index.ts";
export { buildSunburstOption, SUNBURST_CHART_CONFIG_MEMBERS } from "./charts/sunburst/index.ts";
export type {
  SurvivalAppearance,
  SurvivalChartConfig,
  SurvivalCurve,
  SurvivalData,
  SurvivalRisk,
} from "./charts/survival/index.ts";
export {
  buildSurvivalOption,
  layoutSurvivalRisk,
  SURVIVAL_CHART_CONFIG_MEMBERS,
  survivalMedian,
} from "./charts/survival/index.ts";
export type {
  RollFn,
  RollingMembers,
  TimeSeriesAppearance,
  TimeSeriesChartConfig,
} from "./charts/timeseries/index.ts";
export {
  axisTooltip,
  buildTimeSeriesOption,
  rollingValues,
  TIMESERIES_CHART_CONFIG_MEMBERS,
} from "./charts/timeseries/index.ts";
export type { HierarchyAppearance, TreemapChartConfig } from "./charts/treemap/index.ts";
export {
  buildTreemapOption,
  hierarchyBorder,
  hierarchyPalette,
  TREEMAP_CHART_CONFIG_MEMBERS,
} from "./charts/treemap/index.ts";
export type { AspectFitHint } from "./layout/aspect.ts";
export { fitAspectAxes, fitAspectBox } from "./layout/aspect.ts";
export { fitEndpointLabels } from "./layout/axes.ts";
export type {
  FitChart,
  FitContext,
  FitECharts,
  FitHints,
  FitLegendMembers,
  FitResult,
} from "./layout/fit.ts";
export { FIT_EVENTS, fit, fitSquareCells, fitState } from "./layout/fit.ts";
export type { HeaderHint } from "./layout/header.ts";
export type { KeyContext, KeyPlacement, KeyReserve, SizeKeySpec } from "./layout/keys.ts";
export {
  fitKeys,
  fitLegend,
  KEY_GAP,
  keyPlacement,
  keyState,
  placeColorScale,
  SIZE_KEY_ID,
  sizeKeyValues,
} from "./layout/keys.ts";
export type { LegendFitContext, LegendTitle } from "./layout/legend.ts";
export {
  drawLegendTitle,
  LEGEND_TITLE_ID,
  layoutLegend,
  measureLegendTitle,
} from "./layout/legend.ts";
export type { LayoutRect, MeasuredLayout } from "./layout/measure.ts";
export { measureLayout } from "./layout/measure.ts";
export type { Place } from "./layout/place.ts";
export { anchorOf, placeOf } from "./layout/place.ts";
export type { ColorScaleFitContext } from "./layout/scales.ts";
export { centerColorScales, layoutColorScale } from "./layout/scales.ts";
export type { CanvasTitle } from "./shared/canvas-title.ts";
export { canvasTitle, placeCanvasTitle } from "./shared/canvas-title.ts";
export type { CaptionMember } from "./shared/caption.ts";
export { colorRamp, dark3, divergingRamp, hcl } from "./shared/color.ts";
export type { ColormapName } from "./shared/colormaps.ts";
export { COLORMAPS } from "./shared/colormaps.ts";
export type { FitCurve, FitMembers } from "./shared/fit.ts";
export { FIT_MEMBERS, fitLabel } from "./shared/fit.ts";
export { ddSci, formatNumber, SIGNIFICANT_DIGITS } from "./shared/format.ts";
export type { GridlineMembers } from "./shared/gridlines.ts";
export type { HierarchyData, HierarchyMembers, HierarchyNode } from "./shared/hierarchy.ts";
export { hierarchyDepth, hierarchyFromTable, hierarchyOf } from "./shared/hierarchy.ts";
export type { Layer } from "./shared/layers.ts";
export { appendLayers } from "./shared/layers.ts";
export type { MarginMembers } from "./shared/layout.ts";
export {
  AXIS_LABEL_INSET_EM,
  axisLabelInset,
  DEFAULT_MARGIN,
  placeZoomSlider,
  ZOOM_SLIDER_IDS,
} from "./shared/layout.ts";
export type { LegendMembers, LegendOrientation } from "./shared/legend.ts";
export { legendOrientation } from "./shared/legend.ts";
export type { AxisLimits, LimitMembers } from "./shared/limits.ts";
export { calcLimits, calcLimitsFromZero, DEFAULT_PAD } from "./shared/limits.ts";
export { RENDERER_NAMES, registerRenderers } from "./shared/renderers.ts";
export type { RepelLabelParams, RepelLabelPosition } from "./shared/repel.ts";
export { applyRepelLabels, attachLabelLayouts, repelLabels } from "./shared/repel.ts";
export type { ColumnarSource, ColumnNames, ColumnType, TabularData } from "./shared/source.ts";
export { timeLabel, timeMs } from "./shared/source.ts";
export type { ChoroplethTheme, NetworkTheme } from "./theme/backends.ts";
export {
  choroplethTheme,
  DIAGRAM_GRAYS,
  DIAGRAM_SERIES,
  diagramTheme,
  flattenColor,
  networkTheme,
} from "./theme/backends.ts";
export type {
  AxisNameLocation,
  ColorScheme,
  FontWeight,
  ThemeDocument,
  ThemeOrigin,
  ThemeTokens,
  TitleAlignTo,
  TitlePosition,
} from "./theme/tokens.ts";
export {
  DEFAULT_FONT_FAMILY,
  darkThemeTokens,
  fontStack,
  lightThemeTokens,
  mergePatch,
  RTEMIS_PALETTE,
  resolveTheme,
  SERIES_THEME,
  SIGN_COLORS,
  THEME_DOCUMENT_MEMBERS,
  themeFontSizes,
  themeObject,
  themeOption,
  zoomSliderStyle,
} from "./theme/tokens.ts";

/** The builder of each chart type, by `chart/<type>/v1` type name. */
export const builders = Object.freeze({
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
  treemap: buildTreemapOption,
});

/**
 * The fixed-aspect plotting box of a built option, by chart type, for a host
 * that sizes its surface before drawing.
 */
export const aspectHints = Object.freeze({
  calibration: curveAspect,
  line: lineAspect,
  pr: curveAspect,
  roc: curveAspect,
  scatter: scatterAspect,
});

/** A chart type with a builder in this package. */
export type ChartType = keyof typeof builders;
