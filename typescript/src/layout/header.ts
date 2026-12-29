/**
 * The header of a chart with a plotting area: its title and a legend at the top,
 * on one line, or the legend below the title where they meet. The header stands
 * a small, constant margin below the edge of the chart, and the plot begins
 * {@link HEADER_GAP} pixels below its lowest text, by what is drawn. A legend
 * inside the plot or at its left or right takes no part in it. A legend below
 * the plot stands as far under the names of the axes.
 */
import type { Room } from "../charts/radar/fit.ts";
import { CAPTION_ID, CAPTION_MARGIN } from "../shared/caption.ts";
import {
  DEFAULT_MARGIN,
  endMargin,
  HEADER_GAP,
  HEADER_TOP,
  hasAutoTop,
  hasDefaultMargin,
  withAutoTop,
} from "../shared/layout.ts";
import { isBeside, legendOrientation } from "../shared/legend.ts";
import type { FitContext, FitHints } from "./fit.ts";
import type { EChartsInstance, LooseOption } from "./instance.ts";
import { COLOR_KEY_TITLE_ID, hasKeys, keyPlacement, SIZE_KEY_ID } from "./keys.ts";
import { LEGEND_SHARE, LEGEND_TITLE_ID } from "./legend.ts";
import { type LayoutRect, paintedExtent, paintedExtents } from "./measure.ts";
import { graphicBox, legendPlace, titlePlace, unionOf } from "./place.ts";
import { contentTop } from "./title.ts";

/** What a host's user sets of the header, beside the title and the legend members. */
export interface HeaderHint {
  /** Pixels between the header, or a legend below the plot, and the plot. Default {@link HEADER_GAP}. */
  readonly gap?: number;
  /** Pixels that the margin above the plot takes beyond the header and its gap. Default 0. */
  readonly top?: number;
  /** Pixels that the margin below the plot takes beyond a legend and its gap; unset, that margin stays as built. */
  readonly bottom?: number;
  /** Pixels that a legend of the members stands farther from the edge of the chart. Default 0. */
  readonly offset?: number;
}

/** The header around the passes of a fit. */
export interface HeaderFit {
  /**
   * Pixels that the margins above and below the plot gained so far. `apply()`
   * adds them, and `layoutLegend()` the lower one below a legend of the members.
   */
  readonly shift: { readonly top: number; readonly bottom: number };
  /** The context with the margins that the last measure asks for. */
  apply(context: FitContext): FitContext;
  /** Measures the drawn header against the plot; false where the margins change, and the layout runs again. */
  settle(): boolean;
  /** Moves the header down to a plot that begins lower, such as centered square cells. */
  drop(): void;
}

/** ECharts' padding above the text of a title. */
const TITLE_PADDING = 5;
/** Pixels by which a drawn margin can differ from the one asked for. */
const TOLERANCE = 0.5;

/**
 * The margins that the last fit of a chart settled on, and what it fitted. The
 * next fit of the same option, as after a resize, starts there and measures
 * again, so that it mostly takes one pass.
 */
const settled = new WeakMap<
  EChartsInstance,
  { option: LooseOption; settings: string; top: number; bottom: number }
>();

const list = (value: unknown) => ([value ?? []] as unknown[]).flat() as LooseOption[];
const bottomOf = (box: LayoutRect) => box.y + box.height;

/**
 * Wraps the entries of a legend above or below the plot into rows as wide as the
 * plot, or into a column. A legend of the type `scroll` whose rows take more than a third of the
 * chart's height turns pages instead; one of the type `plain` shows every entry.
 * `layoutLegend()` sets the size of a legend placed by members.
 */
export function wrapLegend(
  chart: EChartsInstance,
  { option, members }: Pick<FitContext, "option" | "members">,
): void {
  const [authored] = list(option.legend);
  if (!authored || (members && authored.type !== "scroll")) return;
  const plot = chart.getModel().getComponent("grid")?.coordinateSystem?.getRect();
  const model = chart.getModel().getComponent("legend");
  if (!plot || !model || model.get("show") === false) return;
  // Beside the plot, `layoutLegend()` gives a column the plot's height.
  const isVertical = members
    ? !isBeside(members.position) &&
      legendOrientation(members.position, members.orientation, legendPlace(chart) !== null) ===
        "vertical"
    : authored.orient === "vertical";
  const most = Math.floor(chart.getHeight() * LEGEND_SHARE);
  const textStyle = model.getModel("textStyle");
  const gap: number = model.get("itemGap");
  const line = Math.max(model.get("itemHeight"), textStyle.getTextRect("Mg").height);
  const formatter = model.get("formatter");
  const widths = (model.getData() as EChartsInstance[]).map((item) => {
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
  const size: LooseOption = members
    ? {}
    : isVertical
      ? { height: type === "scroll" ? most : null }
      : { width: Math.round(plot.width) };
  const isDrawn =
    (model.get("type") ?? "plain") === type &&
    Object.entries(size).every(([key, value]) => (model.get(key) ?? null) === value);
  if (isDrawn) return;
  // Another type is another component, which takes the whole option.
  const { top, bottom, left, right } = model.option;
  const selected = model.get("selected");
  chart.setOption({ legend: { ...authored, top, bottom, left, right, selected, type, ...size } });
}

/**
 * Whether a legend's `box` keeps its line when a title `width` pixels wide moves
 * from `before` to `after`: beside the title in both places, or below it in both.
 */
function isSameLine(box: LayoutRect, width: number, before: number, after: number): boolean {
  const distances = [before, after].map((x) => Math.max(box.x - x - width, x - box.x - box.width));
  return distances.every((d) => d > 2 * HEADER_GAP) || distances.every((d) => d < 0);
}

/** The title's place by the option or the theme, which a fit can move down; null for a title at a free place. */
function titleTop(chart: EChartsInstance, option: LooseOption): number | null {
  if (titlePlace(chart)) return null;
  const model = chart.getModel();
  const top =
    list(option.title)[0]?.top ??
    model.getTheme?.().get(["title", "top"]) ??
    model.getComponent("title")?.getDefaultOption?.().top;
  return typeof top === "number" ? top : null;
}

/**
 * The header of a chart without a plotting area, such as a pie, a radar, or a
 * treemap: `reset()` takes the title back to the place of the built option before
 * a layout, and `drop()` moves the title and a legend at the top down to
 * {@link HEADER_GAP} pixels above what the chart draws. `room()` is the part of
 * the surface that the title and a legend outside the chart leave.
 */
export function boxHeader(
  chart: EChartsInstance,
  { option, members }: Pick<FitContext, "option" | "members">,
): { reset(): void; drop(): void; room(): Room } {
  const top = titleTop(chart, option);
  const [authored] = list(option.legend);
  const isPlaced = members?.position != null;
  const isAbove = isPlaced
    ? members?.placement === "outside" && String(members.position).startsWith("top")
    : typeof authored?.top === "number";
  const component = (type: string) => chart.getModel().getComponent(type);
  const boxOf = (type: string) => {
    const model = component(type);
    return model ? paintedExtent(chart.getViewOfComponentModel(model).group) : null;
  };
  /** Moves the title and the legend to a `top`, and the title of the legend by `by` pixels. */
  const move = (title: number | null, legend: number | null, by = 0) => {
    // An update of a component that the chart lacks would create it.
    const isMoved = (type: string, top: number | null) =>
      top !== null && component(type) && component(type).get("top") !== top;
    const update: LooseOption = {};
    if (isMoved("title", title)) update.title = [{ top: title }];
    if (isMoved("legend", legend)) update.legend = [{ top: legend }];
    const heading = by !== 0 && legend !== null ? graphicBox(chart, LEGEND_TITLE_ID) : null;
    if (heading) {
      update.graphic = { elements: [{ id: LEGEND_TITLE_ID, top: heading.y + by }] };
    }
    if (Object.keys(update).length > 0) chart.setOption(update);
  };
  /** The title, and the legend with its title where it stands above the chart. */
  const above = () =>
    [
      top === null ? null : boxOf("title"),
      ...(isAbove ? [boxOf("legend"), graphicBox(chart, LEGEND_TITLE_ID)] : []),
    ].filter((box) => box !== null);
  return {
    reset: () => move(top, isAbove && !isPlaced ? authored?.top : null),
    room: () => {
      const [width, height] = [chart.getWidth(), chart.getHeight()];
      const room = {
        left: CAPTION_MARGIN,
        right: width - CAPTION_MARGIN,
        top: Math.max(CAPTION_MARGIN, ...above().map((box) => bottomOf(box) + HEADER_GAP)),
        bottom: height - CAPTION_MARGIN,
      };
      const beside = unionOf([boxOf("legend"), graphicBox(chart, LEGEND_TITLE_ID)]);
      const position = isPlaced ? String(members?.position) : "bottom";
      const isOutside = isPlaced
        ? members?.placement === "outside"
        : typeof authored?.bottom === "number";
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
    },
  };
}

/**
 * The header of a drawn chart, or null for a chart whose own layout places it.
 * Every fit measures against the built option, so repeated fits do not accumulate.
 */
export function fitHeader(chart: EChartsInstance, context: FitContext): HeaderFit | null {
  const { option, members } = context;
  const hint = context.hints?.header;
  const grids = list(option.grid);
  const [first] = grids;
  if (!first || !(members || hint)) return null;
  const titles = list(option.title);
  const hasOneTitle = titles.filter((title) => title.id !== CAPTION_ID).length < 2;
  /**
   * Whether a title names a panel, such as one of several confusion matrices, by
   * an alignment of its own. The chart's own fit places it with the plots, whose
   * margins stay, and the title of the chart stands above it.
   */
  const isPanelTitle = (title: LooseOption | undefined) =>
    !hasOneTitle && title?.id !== CAPTION_ID && title?.textAlign != null && Boolean(title.text);
  const hasPanelTitles = titles.some(isPanelTitle);
  const isAuto = !hasPanelTitles && (hint != null || grids.some(hasAutoTop));
  const gap = hint?.gap ?? HEADER_GAP;
  const model = () => chart.getModel();
  const position = members?.position ?? "";
  const isOutside = members?.placement === "outside";
  const [authored] = list(option.legend);
  /** Whether the keys of a scatter chart, its color scale among them, stand above the plot. */
  const hasKeysAbove =
    hasKeys(option) &&
    members?.target !== "visualMap" &&
    (context.placement
      ? context.placement.side === "top" && !context.placement.inside
      : isOutside &&
        keyPlacement(members?.position, members?.placement, false).side === "top" &&
        drawnLegends().length === 0);
  const isAbove = members
    ? isOutside && position.startsWith("top") && members.target !== "visualMap"
    : typeof authored?.top === "number";
  const hasSlider = list(option.dataZoom).some((zoom) => zoom.type === "slider");
  /** A legend below the plot, at whose distance the fit sets the bottom margin. */
  const isBelow =
    !hasSlider &&
    (members
      ? isOutside &&
        position.startsWith("bottom") &&
        members.target !== "visualMap" &&
        (hint ? hint.bottom !== undefined : hasDefaultMargin(first, "bottom"))
      : typeof authored?.bottom === "number" && hint?.bottom !== undefined);
  const centered = context.hints?.aspect || context.hints?.heatmap?.squareCells;
  const px = (value: unknown, fallback: number) =>
    typeof value === "number"
      ? value
      : typeof value === "string" && value.endsWith("%")
        ? (Number.parseFloat(value) * chart.getHeight()) / 100
        : fallback;
  // A host can size the box of a fixed aspect in the option before the fit; its margins are the hint's.
  const topOf = (grid: LooseOption) => context.hints?.aspect?.topPx ?? px(grid.top, DEFAULT_MARGIN);
  const leastTop = (all: LooseOption[]) =>
    Math.min(...all.filter((g) => g.top != null || hasAutoTop(g)).map(topOf));
  /** The least top margin before the shift, the labels above a heatmap included. */
  let builtTop = leastTop(grids);
  const shift = { top: 0, bottom: 0 };
  const settings = JSON.stringify([members, hint, context.placement]);
  const last = settled.get(chart);
  const isRefit = last?.option === option && last.settings === settings;

  function drawnLegends(): EChartsInstance[] {
    const legends: EChartsInstance[] = [];
    chart.getModel().eachComponent("legend", (legend: EChartsInstance) => {
      if (legend.get("show") !== false && legend.getData().length > 0) legends.push(legend);
    });
    return legends;
  }
  const boxOf = (component: EChartsInstance) => {
    const view = component && chart.getViewOfComponentModel(component);
    return view ? paintedExtent(view.group) : null;
  };
  const isFree = titlePlace(chart) !== null;
  const isTitled = !isFree && titles[0]?.id !== CAPTION_ID && !isPanelTitle(titles[0]);
  const titleModel = () => (isTitled ? model().getComponent("title") : null);
  const legendTitle = () => graphicBox(chart, LEGEND_TITLE_ID);
  const keyBoxes = () => [
    boxOf(model().getComponent("visualMap")),
    graphicBox(chart, COLOR_KEY_TITLE_ID),
    graphicBox(chart, SIZE_KEY_ID),
  ];
  /** The edges of the plots, with what the axes and the titles of panels write above and below. */
  const plot = () => {
    const rects: LayoutRect[] = [];
    model().eachComponent("grid", (grid: EChartsInstance) => {
      const rect = grid.coordinateSystem?.getRect();
      if (rect?.width > 0) rects.push(rect);
    });
    const [top, bottom] = [
      Math.min(...rects.map((r) => r.y)),
      Math.max(...rects.map((r) => r.y + r.height)),
    ];
    const texts: LayoutRect[] = [];
    for (const type of ["xAxis", "yAxis"]) {
      model().eachComponent(type, (axis: EChartsInstance) => {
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
    model().eachComponent({ mainType: "dataZoom", subType: "slider" }, (zoom: EChartsInstance) => {
      const box = zoom.get("show") !== false && zoom.get("orient") !== "vertical" && boxOf(zoom);
      if (box) below.push(bottomOf(box));
    });
    return { edge: top, top: Math.min(top, ...above), bottom: Math.max(bottom, ...below) };
  };
  const headerBoxes = () =>
    [
      boxOf(titleModel()),
      ...(isAbove ? [...drawnLegends().map(boxOf), legendTitle()] : []),
      ...(hasKeysAbove ? keyBoxes() : []),
    ].filter((box): box is LayoutRect => box !== null);

  /** Centers the icons of a toolbox at the top on the line of the title. */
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

  // The last fit can have moved the header down.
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

  const apply = (current: FitContext): FitContext => {
    const rows = list(current.option.grid);
    builtTop = leastTop(rows);
    if (shift.top === 0 && shift.bottom === 0 && !hint) return current;
    // Rows of a height in percent share the space that the header leaves them.
    const isShared = rows.length > 1 && rows.every((g) => String(g.height).endsWith("%"));
    const start = topOf(rows[0] as LooseOption);
    const end = Math.max(...rows.map((g) => topOf(g) + px(g.height, 0)));
    const scale = isShared ? (end - start - shift.top) / (end - start) : 1;
    const grid: LooseOption[] = rows.map((g) => ({
      ...withAutoTop({ ...g }, isAuto && g.top != null),
      ...(g.top != null || hasAutoTop(g)
        ? { top: isShared ? start + shift.top + (topOf(g) - start) * scale : topOf(g) + shift.top }
        : {}),
      ...(isShared ? { height: px(g.height, 0) * scale } : {}),
      ...(!members && typeof g.bottom === "number" && g.height == null
        ? { bottom: g.bottom + shift.bottom }
        : {}),
    }));
    // The later steps set a grid only where they change it themselves.
    const drawn: EChartsInstance[] = [];
    model().eachComponent("grid", (own: EChartsInstance) => drawn.push(own));
    const isSet = grid.every((g, i) =>
      ["top", "bottom", "height"].every((key) => g[key] == null || drawn[i]?.get(key) === g[key]),
    );
    // In a chart fitted before, only the top margin differs, which `fitKeys()` sets for its keys.
    if (!isSet && !(isRefit && hasKeysAbove)) chart.setOption({ grid });
    const deep = <T extends { topPx?: number; botPx?: number }>(box: T | null | undefined) =>
      box && {
        ...box,
        topPx: (box.topPx ?? 0) + shift.top,
        botPx: (box.botPx ?? 0) + (members ? 0 : shift.bottom),
      };
    const { heatmap, aspect } = current.hints ?? {};
    return {
      ...current,
      option: { ...current.option, grid: Array.isArray(current.option.grid) ? grid : grid[0] },
      hints: {
        ...current.hints,
        ...(heatmap ? { heatmap: deep(heatmap) } : {}),
        ...(aspect ? { aspect: deep(aspect) } : {}),
      } as FitHints,
    };
  };

  let titleLeft = titled?.x ?? 0;
  const settle = (): boolean => {
    if (members?.target === "visualMap") return true;
    // The legend took its line by where the title stood before the plot moved it.
    const title = boxOf(titleModel());
    const left = title?.x ?? 0;
    const isMoved =
      isAbove &&
      Math.abs(left - titleLeft) > TOLERANCE &&
      [...drawnLegends().map(boxOf), legendTitle()].some(
        (box) => box && title && !isSameLine(box, title.width, titleLeft, left),
      );
    titleLeft = left;
    const boxes = headerBoxes();
    const drawn = plot();
    let by = 0;
    if (!isAuto || (hasKeysAbove && centered)) {
      // The margin of the config stays, and the keys follow a centered plot.
    } else if (boxes.length > 0) {
      const wanted = Math.max(...boxes.map(bottomOf)) + gap + (hint?.top ?? 0);
      // Centered cells begin below their margin by a share of the spare height.
      const top = centered ? builtTop + shift.top - (drawn.edge - drawn.top) : drawn.top;
      by = wanted - top;
    } else {
      // The builder's room for a title goes with a title at a free place.
      const spare = isFree ? Math.min(0, endMargin(chart.getHeight()) - builtTop) : 0;
      by = spare - shift.top;
    }
    const legends = isBelow
      ? [...drawnLegends().map(boxOf), legendTitle()].filter((box) => box !== null)
      : [];
    const under =
      legends.length > 0
        ? drawn.bottom + gap + (hint?.bottom ?? 0) - Math.min(...legends.map((box) => box.y))
        : 0;
    if (Math.abs(by) <= TOLERANCE && Math.abs(under) <= TOLERANCE) {
      settled.set(chart, { option, settings, ...shift });
      return !isMoved;
    }
    shift.top += by;
    shift.bottom += under;
    return false;
  };

  const drop = (): void => {
    if (members?.target === "visualMap" && position.startsWith("top")) return;
    const keys = hasKeysAbove ? keyBoxes().filter((box) => box !== null) : [];
    const boxes = keys.length > 0 ? [boxOf(titleModel())].filter((b) => b !== null) : headerBoxes();
    if (boxes.length === 0) return;
    const under = keys.length > 0 ? Math.min(...keys.map((box) => box.y)) : plot().top;
    const by = under - gap - Math.max(...boxes.map(bottomOf));
    if (!(by > TOLERANCE)) return;
    const update: LooseOption = {};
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
        top: legend.get("top") + by,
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
