/**
 * The space of a chart's caption (`titleAndCaption()`): it stands at the bottom
 * of the surface, wrapped to its width, and what the chart draws under the plot
 * moves up by its height.
 */
import { CAPTION_ID, CAPTION_MARGIN } from "../shared/caption.ts";
import { DEFAULT_MARGIN, hasDefaultMargins } from "../shared/layout.ts";
import type { EChartsInstance, EChartsModule, LooseOption, OptionRecord } from "./instance.ts";
import { lineMeasure } from "./line.ts";
import { wrapWords } from "./wrap.ts";

/** ECharts' bottom margin of a grid that sets none (`GridModel.ts`). */
const ECHARTS_BOTTOM = 80;

/** What a caption leaves to the later steps of a fit. */
export interface CaptionFit {
  /** The option with the caption's height in every bottom margin. */
  readonly option: OptionRecord;
  /** Pixels at the bottom of the surface that the caption takes; 0 without one. */
  readonly foot: number;
  /** Pixels by which the plot's bottom margin grows. */
  readonly shift: number;
}

const list = (value: unknown) => ([value ?? []] as unknown[]).flat() as LooseOption[];

/** The bottom anchor `value` of a component on a surface `height` pixels high, moved up by `by` pixels. */
function raised(value: unknown, height: number, by: number): unknown {
  if (typeof value === "number") return value + by;
  if (value === "bottom") return by;
  if (typeof value === "string" && value.endsWith("%")) {
    return (Number.parseFloat(value) * height) / 100 + by;
  }
  return value;
}

/**
 * Wraps the caption of a drawn chart to its width and reserves its height: the
 * grids and the zoom slider move up, and so do a legend and a color scale at the
 * bottom. A bottom margin of the config keeps its size above the caption; the
 * default margin narrows to the caption's, since the caption takes its place.
 * Every pass starts from the built option, so repeated fits do not accumulate.
 */
export function fitCaption(
  echarts: EChartsModule,
  chart: EChartsInstance,
  option: OptionRecord,
): CaptionFit {
  const titles = list(option.title);
  if (!titles.some((title) => title.id === CAPTION_ID)) {
    return { option, foot: 0, shift: 0 };
  }
  let model: EChartsInstance;
  chart.getModel().eachComponent("title", (title: EChartsInstance) => {
    if (title.get("id") === CAPTION_ID) model = title;
  });
  if (!model) return { option, foot: 0, shift: 0 };
  const height = chart.getHeight();
  const width = Math.max(1, chart.getWidth() - 2 * CAPTION_MARGIN);
  const font = model.getModel("subtextStyle").getFont();
  const measure = lineMeasure(echarts, font);
  const { subtext: caption } = titles.find((title) => title.id === CAPTION_ID) as LooseOption;
  const subtext = String(caption)
    .split("\n")
    .flatMap((line) => wrapWords(line, measure, width))
    .join("\n");
  if (model.get("subtext") !== subtext || model.get(["subtextStyle", "width"]) !== width) {
    // `break` divides a word that is wider than the chart.
    chart.setOption({
      title: [{ id: CAPTION_ID, subtext, subtextStyle: { width, overflow: "break" } }],
    });
  }
  // The group's bounds hold the padding under the text.
  const text = chart.getViewOfComponentModel(model).group.getBoundingRect().height;
  const foot = Math.ceil(text) + CAPTION_MARGIN;
  const [first] = list(option.grid);
  const sliders = list(option.dataZoom).filter((zoom) => zoom.type === "slider");
  // With a slider, the grid's margin holds the default one below it.
  const margin =
    sliders.length > 0 ? DEFAULT_MARGIN : typeof first?.bottom === "number" ? first.bottom : 0;
  const spare = first && hasDefaultMargins(first) ? Math.max(0, margin - CAPTION_MARGIN) : 0;
  const shift = foot - spare;
  const update: Record<string, LooseOption[]> = {};
  const next: OptionRecord = { ...option };
  const move = (name: string, by: number, takes: (component: LooseOption) => boolean) => {
    const components = list(option[name]);
    if (!components.some(takes)) return;
    const bottoms = components.map((component) =>
      takes(component)
        ? { bottom: raised(component.bottom ?? ECHARTS_BOTTOM, height, by) }
        : ({} as LooseOption),
    );
    update[name] = bottoms;
    const moved = components.map((component, i) => ({ ...component, ...bottoms[i] }));
    next[name] = Array.isArray(option[name]) ? moved : moved[0];
  };
  // A grid placed by its top and its height keeps its place.
  move("grid", shift, (grid) => grid.bottom != null || grid.height == null);
  move("dataZoom", shift, (zoom) => zoom.type === "slider" && zoom.bottom != null);
  move("legend", foot, (legend) => legend.bottom != null);
  move("visualMap", foot, (scale) => scale.bottom != null);
  if (Object.keys(update).length > 0) chart.setOption(update);
  return { option: next, foot, shift };
}
