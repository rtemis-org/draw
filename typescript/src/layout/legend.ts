/**
 * The categorical legend laid out from its members against the drawn
 * geometry: `position` (an edge or a corner of the plotting area),
 * `placement` (outside the plotting area, which gives up the legend's band,
 * or inside it), `orientation` (rows or a column), and `title`. ECharts'
 * LegendView wraps the items into rows; whole legend components pack into rows
 * of their own, and a title sits before a horizontal legend's first row, or
 * above the items. ECharts
 * legends and color scales have no title field, so the title is one silent
 * graphic text element in the legend's font, bold. Reads ECharts'
 * LegendOption (component/legend/LegendModel.ts) and GridOption
 * (coord/cartesian/GridModel.ts).
 */
import type { AspectHint } from "../charts/line/config.ts";
import { HEADER_GAP, HEADER_TOP, hasAutoTop } from "../shared/layout.ts";
import { isBeside, legendOrientation } from "../shared/legend.ts";
import { aspectGrid, aspectRect, fitAspectAxes } from "./aspect.ts";
import { hasGrids } from "./hold.ts";
import type { EChartsInstance, EChartsModule, LooseOption, OptionRecord } from "./instance.ts";
import { paintedExtent } from "./measure.ts";
import { componentBox, drawAt, graphicBox, type Place, titlePlace, unionOf } from "./place.ts";
import { wrapWords } from "./wrap.ts";

/** The id of the legend title's graphic element. */
export const LEGEND_TITLE_ID = "rtemis-legend-title";

/** The share of the chart's height that a legend above or below the plot takes at the most. */
export const LEGEND_SHARE = 1 / 3;

/** A legend title measured in the legend's font, bold, and wrapped to a width. */
export interface LegendTitle {
  readonly text: string;
  readonly fontSize: number;
  readonly fontFamily: string;
  readonly fill: string;
  /** Height of one legend item line. */
  readonly line: number;
  readonly lineHeight: number;
  readonly width: number;
  readonly height: number;
  readonly padTop: number;
  readonly padLeft: number;
}

/**
 * The title `text` measured in the font of the component `model` (a legend
 * or a color scale), bold, with words wrapped greedily at `maxWidth`; a word
 * wider than it keeps its own line. `null` without a title.
 */
export function measureLegendTitle(
  echarts: EChartsModule,
  chart: EChartsInstance,
  model: EChartsInstance,
  text: string | null | undefined,
  maxWidth = Number.POSITIVE_INFINITY,
): LegendTitle | null {
  if (!text || !echarts) return null;
  const own = model.getModel("textStyle");
  const global = chart.getModel().getModel("textStyle");
  const fontSize = own.get("fontSize") || global.getShallow("fontSize") || 12;
  const fontFamily = own.get("fontFamily") || global.getShallow("fontFamily") || "sans-serif";
  const fill = own.get("color") || global.getShallow("color") || "#333";
  const font = `bold ${fontSize}px ${fontFamily}`;
  const regularFont = `${fontSize}px ${fontFamily}`;
  // Without a canvas (Node SVG export), zrender estimates widths from a
  // regular-weight Helvetica table and ignores the weight; bold Helvetica is
  // about 10% wider.
  const measure = (t: string) => {
    const width = echarts.format.getTextRect(t, font).width;
    return width === echarts.format.getTextRect(t, regularFont).width ? width * 1.1 : width;
  };
  const lines = wrapWords(String(text), measure, maxWidth);
  const lineHeight = Math.ceil(echarts.format.getTextRect("Mg", font).height);
  const line = Math.max(
    model.get("itemHeight") || 14,
    echarts.format.getTextRect("Mg", regularFont).height,
  );
  const padding = ([] as number[]).concat(model.get("padding") ?? 5);
  return {
    text: lines.join("\n"),
    fontSize,
    fontFamily,
    fill,
    line,
    lineHeight,
    width: Math.ceil(Math.max(...lines.map(measure))),
    height: lines.length * lineHeight,
    padTop: padding[0] as number,
    padLeft: (padding.length === 4 ? padding[3] : padding[padding.length > 1 ? 1 : 0]) as number,
  };
}

/** Draws a measured legend title at `left`, `top`. */
export function drawLegendTitle(
  chart: EChartsInstance,
  title: LegendTitle,
  left: number,
  top: number,
): void {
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
            lineHeight: title.lineHeight,
          },
        },
      ],
    },
  });
}

/** What the legend layout reads from its host: the legend members, and the aspect box. */
export interface LegendFitContext {
  /** The option the host set. */
  readonly option: OptionRecord;
  /** An edge or a corner of the plotting area; unset leaves the legend as built. */
  readonly position?: string | null;
  /** `outside` or `inside` the plotting area; unset is `inside`. */
  readonly placement?: string | null;
  /** A free place over the whole chart, in place of the position. */
  readonly place?: Place | null;
  /** `horizontal` or `vertical`; unset follows the position. */
  readonly orientation?: string | null;
  readonly title?: string | null;
  /** The title sits above a horizontal legend's items rather than before its first row. */
  readonly titleAbove?: boolean;
  /** `visualMap` when the legend members place the color scale instead. */
  readonly target?: string | null;
  /** The fixed-aspect plotting box, which is fitted again in the narrowed area. */
  readonly aspect?: AspectHint | null;
  /** Pixels at the bottom of the surface that the caption takes. Default 0. */
  readonly foot?: number;
  /** Pixels that a legend above or below the plot stands farther from the edge of the chart. Default 0. */
  readonly offset?: number;
  /** Pixels that the margin of a plot above the legend takes beyond the legend. Default 0. */
  readonly under?: number;
}

interface Box {
  x: number;
  y: number;
  width: number;
  height: number;
}

export function layoutLegend(
  echarts: EChartsModule,
  chart: EChartsInstance,
  context: LegendFitContext,
): void {
  const place = context.place ?? null;
  const position = context.position ?? "";
  if (!(position || place) || context.target === "visualMap") return;
  // A position without a placement keeps the inside placement of a corner. A
  // legend at a free place takes no room either.
  const inside = place !== null || (context.placement || "inside") === "inside";
  // The position decides which margin the legend takes, and the orientation
  // the arrangement of its entries.
  const beside = place === null && isBeside(position);
  const vertical = legendOrientation(position, context.orientation, place !== null) === "vertical";
  const lower = position.startsWith("bottom");
  const right = position.endsWith("right");
  const left = position.endsWith("left");
  const width = chart.getWidth();
  const height = chart.getHeight();
  const gap = HEADER_GAP;
  const offset = context.offset ?? 0;
  const source = context.option as LooseOption;
  let models: EChartsInstance[] = [];
  chart.getModel().eachComponent("legend", (model: EChartsInstance) => {
    if (model.get("show") && model.getData().length) models.push(model);
  });
  if (!models.length) return;
  const bounds = (model: EChartsInstance): Box => {
    const group = chart.getViewOfComponentModel(model).group;
    const box = group.getBoundingRect().clone();
    box.applyTransform(group.getComputedTransform());
    return box;
  };
  const px = (value: unknown, extent: number, fallback: number) =>
    typeof value === "number"
      ? value
      : typeof value === "string" && value.endsWith("%")
        ? (Number.parseFloat(value) * extent) / 100
        : fallback;
  let header = gap;
  // The title and the toolbox, which share their line with a legend that has room beside them.
  const above: Box[] = [];
  let titleLine: number | null = null;
  for (const type of titlePlace(chart) ? ["toolbox"] : ["title", "toolbox"]) {
    chart.getModel().eachComponent(type, (model: EChartsInstance) => {
      const box = paintedExtent(chart.getViewOfComponentModel(model).group);
      if (box && box.y < height / 2) {
        above.push(box);
        header = Math.max(header, box.y + box.height + gap);
        if (type === "title") titleLine ??= box.y + box.height / 2;
      }
    });
  }
  // Each pass starts from the authored margins, so repeated resizes do not
  // accumulate legend space; the aspect fit then constrains the plot.
  let grids: LooseOption[] = source.grid
    ? (Array.isArray(source.grid) ? source.grid : [source.grid]).map((g: LooseOption) => ({
        ...g,
      }))
    : [];
  const aspect = context.aspect;
  if (aspect) grids = [aspectGrid(source, aspect)];
  const series: LooseOption[] = Array.isArray(source.series) ? source.series : [source.series];
  const isGantt = series.some((s) => s?.renderItem === "rtemis.gantt.v1");
  if (isGantt) {
    grids = grids.map((g) => ({ ...g, right: 16, top: Math.max(g.top, header) }));
  }
  if (grids.length && !hasGrids(chart, grids)) chart.setOption({ grid: grids });
  const area = (): Box => {
    const model = chart.getModel().getComponent("grid");
    return model
      ? model.coordinateSystem.getRect()
      : { x: gap, y: header, width: width - 2 * gap, height: height - header - gap };
  };
  // A legend at a free place wraps at the width of the chart.
  const initial = place ? { x: 0, y: 0, width, height } : area();
  const availableWidth = beside
    ? Math.max(60, Math.min(initial.width * 0.4, 240))
    : Math.max(1, initial.width - (inside ? 2 * gap : 0));
  // A title sits before the first row of a horizontal legend, with the rows
  // indented after it, unless it takes more than half the width or the
  // context sets `titleAbove`; otherwise it sits above the items.
  let title = measureLegendTitle(echarts, chart, models[0], context.title);
  const inline =
    !!title && !vertical && !context.titleAbove && title.width + 10 <= availableWidth / 2;
  if (title && !inline) {
    title = measureLegendTitle(
      echarts,
      chart,
      models[0],
      context.title,
      availableWidth - 2 * title.padLeft,
    );
  }
  const indent = inline && title ? title.width + 10 : 0;
  const lead = title && !inline ? title.height + 2 : 0;
  const itemsWidth = availableWidth - indent;
  // A column above or below the plot continues in a further column, or in pages.
  const share = beside || inside ? Number.POSITIVE_INFINITY : height * LEGEND_SHARE;
  const availableHeight = Math.max(
    1,
    Math.min(initial.height - (inside ? 2 * gap : 0), share) - lead,
  );
  const legends = models.map((model) => {
    const font = model.getModel("textStyle").getFont();
    const natural = Math.max(
      0,
      ...model
        .getData()
        .map((item: EChartsInstance) => echarts.format.getTextRect(item.get("name"), font).width),
    );
    const textWidth = Math.max(1, itemsWidth - model.get("itemWidth") - 15);
    return {
      id: model.id,
      orient: vertical ? "vertical" : "horizontal",
      left: 0,
      right: null,
      top: 0,
      bottom: null,
      width: itemsWidth,
      height: vertical ? availableHeight : 1000000,
      textStyle: { width: natural > textWidth ? textWidth : null, overflow: "break" },
    };
  });
  chart.setOption({ legend: legends });
  models = models.map((model) => chart.getModel().getComponent("legend", model.componentIndex));
  // The bounds of a legend that turns pages hold the entries of every page.
  const boxes = models.map((model) => {
    const box = bounds(model);
    return {
      ...box,
      height: vertical ? Math.min(box.height, availableHeight) : box.height,
      width: Math.min(box.width, itemsWidth),
    };
  });
  // Annotation families stay together, and whole components pack into
  // horizontal rows rather than each taking a full-width band.
  const rows: { items: { index: number; offset: number }[]; width: number; height: number }[] = [];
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
    title && !inline ? title.width + 2 * title.padLeft : 0,
  );
  const extra = beside ? legendWidth + gap : legendHeight + gap + (lower ? offset : 0);
  /** The left edge of a row `w` pixels wide against the plotting area `grid`. */
  const rowX = (w: number, grid: Box) =>
    beside
      ? inside
        ? right
          ? grid.x + grid.width - w - gap
          : grid.x + gap
        : right
          ? width - gap - w
          : gap
      : right
        ? grid.x + grid.width - w - (inside ? gap : 0)
        : left
          ? grid.x + (inside ? gap : 0)
          : grid.x + (grid.width - w) / 2;
  // A legend's box holds the padding around its items.
  const pad = ([] as number[]).concat(models[0].get("padding") ?? 5)[0] as number;
  /** The top of the legend's rows above the plot: on the title's line, or below what they meet. */
  const upperTop = () => {
    // The aspect box narrows the plot, and the legend moves inward with its edge.
    const x = rowX(legendWidth, aspect ? aspectRect(area(), aspect) : area());
    const met = above.filter((b) => b.x < x + legendWidth + gap && x < b.x + b.width + gap);
    if (met.length > 0) return Math.max(...met.map((b) => b.y + b.height)) + gap - pad + offset;
    if (titleLine === null) return HEADER_TOP + offset;
    // The first row of the entries is centered on the title.
    const text = models[0].getModel("textStyle").getTextRect("Mg").height;
    const line = Math.max(models[0].get("itemHeight"), text);
    return Math.max(0, titleLine - lead - pad - line / 2 + offset);
  };
  const upper = !beside && !lower && !inside ? upperTop() : 0;
  /** The least top margin of a plot under that legend. */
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
    const update: LooseOption = {};
    if (grids.length) {
      if (!hasGrids(chart, grids)) update.grid = grids;
    } else {
      // Box-layout series such as a pie reserve the same outside bands.
      update.series = series.map((s) => {
        if (s?.type !== "pie") return {};
        return {
          left: gap + (beside && left ? extra : 0),
          right: gap + (beside && right ? extra : 0),
          top: !beside && !lower ? underLegend : header,
          bottom: gap + (!beside && lower ? extra : 0),
        };
      });
    }
    // A bottom legend sits below the slider controls, which move up as a band.
    const zooms: LooseOption[] | null = source.dataZoom
      ? Array.isArray(source.dataZoom)
        ? source.dataZoom
        : [source.dataZoom]
      : null;
    if (!beside && lower && zooms) {
      update.dataZoom = zooms.map((z) =>
        z.type === "slider" ? { bottom: px(z.bottom, height, 0) + extra } : {},
      );
    } else if (zooms) {
      update.dataZoom = zooms.map((z) => (z.type === "slider" ? { bottom: z.bottom ?? null } : {}));
    }
    if (Object.keys(update).length > 0) chart.setOption(update);
  }
  if (aspect) fitAspectAxes(chart, aspect);
  const grid = area();
  const anchorY = inside
    ? lower
      ? grid.y + grid.height - legendHeight - gap
      : beside
        ? grid.y + (grid.height - legendHeight) / 2
        : grid.y + gap
    : beside
      ? grid.y + (grid.height - legendHeight) / 2
      : lower
        ? height - (context.foot ?? 0) - gap - legendHeight - offset
        : upper;
  /** Draws the block with its corner at a point, and each row of it at `startOf` its width. */
  const drawBlock = (x: number, y: number, startOf: (width: number) => number) => {
    let top = y;
    if (title) {
      drawLegendTitle(
        chart,
        title,
        x + title.padLeft,
        top + title.padTop + (inline ? (title.line - title.height) / 2 : 0),
      );
    }
    top += lead;
    const updates: LooseOption[] = [];
    for (const row of rows) {
      for (const item of row.items) {
        updates.push({
          id: models[item.index].id,
          left: startOf(row.width) + item.offset,
          right: null,
          top,
          bottom: null,
        });
      }
      top += row.height + 6;
    }
    chart.setOption({ legend: updates });
  };
  // With a title, rows align to the left edge of the whole legend block.
  if (!place) {
    const x = rowX(legendWidth, grid);
    drawBlock(x, anchorY, (w) => (title ? x + indent : rowX(w, grid)));
    return;
  }
  const drawn = () => {
    const box = unionOf([
      ...models.map((model) =>
        componentBox(chart, chart.getModel().getComponent("legend", model.componentIndex)),
      ),
      title ? graphicBox(chart, LEGEND_TITLE_ID) : null,
    ]);
    // A legend that turns pages paints those that it hides as well.
    return box && { ...box, height: Math.min(box.height, legendHeight) };
  };
  drawAt(chart, place, (x, y) => drawBlock(x, y, () => x + indent), drawn);
}
