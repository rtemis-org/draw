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
  MapModel,
  MapRow,
  MapTooltipField,
  PanelBox,
} from "./config.ts";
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
  MAP_INSET_STYLE,
  mapFeatures,
  mapInsetLayers,
  mapInsets,
} from "./config.ts";
export type { MapLegendInput, MapLegendItem, MapLegendLayout } from "./legend.ts";
export { layoutMapLegend, MAP_LEGEND_FONT_SIZE } from "./legend.ts";
export type { MapResolution } from "./locations.ts";
export { normalizeLocation } from "./locations.ts";
