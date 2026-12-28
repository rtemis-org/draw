/**
 * The labels of a survival chart keep clear of the drawn curves, of the lines
 * at the medians and the landmarks, and of each other. Where a label has room
 * depends on the plot's size in pixels, so this runs after every layout change.
 */
import type {
  EChartsInstance,
  EChartsModule,
  LooseOption,
  OptionRecord,
} from "../../layout/instance.ts";
import { NAME_MARGIN, type RiskPayload, SURVIVAL_RISK } from "./renderers.ts";

/** The left margin of the built option in pixels: the y axis's labels and name. */
export const GRID_LEFT = 70;
/** The most of the chart's width that the margin takes for the names of the rows at risk. */
const NAME_SHARE = 0.3;

/** Which label a scatter series of the builder draws at its points. */
export type SurvivalLabel = "median" | "landmark";

/** Pixels between a label and the line or the point it belongs to. */
const GAP = 3;
/** Radius in pixels of a landmark's point. */
export const LANDMARK_RADIUS = 3;
/** Pixels by which each further place of a label is moved. */
const STEP = 8;
/** The most places a landmark's label is moved outward by {@link STEP}. */
const LANDMARK_STEPS = 4;

/** The offset of a landmark's label from the top of its point: above it and to its right, where its own curve does not run. */
export const LANDMARK_OFFSET: readonly [number, number] = [LANDMARK_RADIUS + GAP, 0];
/**
 * The offset of a median's label from the foot of its line. ECharts turns the
 * offset with the text, which reads upward: the first number is the distance
 * above the time axis, and the second the distance from the line, negative on
 * its left.
 */
export const MEDIAN_OFFSET: readonly [number, number] = [GAP + 1, -GAP];

/** A rectangle in pixels of the chart's surface. */
interface Box {
  readonly x: number;
  readonly y: number;
  readonly width: number;
  readonly height: number;
}

/** A box that a label keeps clear of. */
interface Obstacle extends Box {
  /** How much worse a covered pixel of it is than one of a line. Default 1. */
  readonly weight?: number;
}

/** The weight of what makes a label unreadable: the edge of the plot, and another label. */
const UNREADABLE = 10;

const overlap = (a: Box, b: Box) =>
  Math.max(0, Math.min(a.x + a.width, b.x + b.width) - Math.max(a.x, b.x)) *
  Math.max(0, Math.min(a.y + a.height, b.y + b.height) - Math.max(a.y, b.y));

/**
 * The index of the first of `boxes` that covers the least of `obstacles`, by
 * weighted area. The part of a box outside `bounds` counts as covered, at the
 * weight {@link UNREADABLE}.
 */
export function clearest(
  boxes: readonly Box[],
  obstacles: readonly Obstacle[],
  bounds: Box,
): number {
  let best = 0;
  let least = Number.POSITIVE_INFINITY;
  boxes.forEach((box, i) => {
    const outside = box.width * box.height - overlap(box, bounds);
    const covered = obstacles.reduce(
      (sum, o) => sum + (o.weight ?? 1) * overlap(box, o),
      UNREADABLE * outside,
    );
    if (covered < least - 1e-6) {
      best = i;
      least = covered;
    }
  });
  return best;
}

/**
 * The pixels above and below the digits and the capitals of a line of text
 * `height` pixels high in `font`: a line is higher than its font size, by a
 * share that depends on the font.
 */
function blankOf(height: number, font: string): number {
  const size = Number(/([\d.]+)px/.exec(font)?.[1] ?? height);
  return 1 + Math.max(0, height - size) / 2;
}

/** The box of a horizontal or vertical line `width` pixels thick. */
function lineBox(a: readonly number[], b: readonly number[], width: number): Box {
  const [ax, ay, bx, by] = [...a, ...b] as [number, number, number, number];
  return {
    x: Math.min(ax, bx) - width / 2,
    y: Math.min(ay, by) - width / 2,
    width: Math.abs(ax - bx) + width,
    height: Math.abs(ay - by) + width,
  };
}

/** The steps of a line of `points`, each held until the next. */
function stepBoxes(points: readonly (readonly number[])[], width: number): Box[] {
  return points.slice(1).flatMap((next, i) => {
    const point = points[i] as readonly number[];
    const corner = [next[0] as number, point[1] as number];
    return [lineBox(point, corner, width), lineBox(corner, next, width)];
  });
}

/**
 * Widens the left margin of the builder to the names of the rows at risk, up to
 * {@link NAME_SHARE} of the chart; a longer name is shortened. A margin that the
 * host set stays, unless it `isLeast`, the least one, as that of a host whose
 * grid moves for its axis labels as well. Returns the option with the margin, from which the later steps
 * lay the chart out.
 */
export function fitRiskNames(
  echarts: EChartsModule,
  chart: EChartsInstance,
  option: OptionRecord,
  isLeast = false,
): OptionRecord {
  const grid = option.grid as LooseOption | undefined;
  if (!(grid?.left === GRID_LEFT || (isLeast && typeof grid?.left === "number"))) return option;
  const room = namesRoom(echarts, chart, option);
  if (room === 0) return option;
  const widest = Math.min(NAME_MARGIN + Math.ceil(room) + 1, NAME_SHARE * chart.getWidth());
  const left = Math.max(grid.left, Math.round(widest));
  if (chart.getModel().getComponent("grid").get("left") !== left)
    chart.setOption({ grid: { left } });
  return { ...option, grid: { ...grid, left } };
}

/** The rows of the option's strip at risk, one per curve. */
const riskRows = (option: OptionRecord) =>
  ([] as LooseOption[])
    .concat((option.series as LooseOption[]) ?? [])
    .filter((s) => s?.renderItem === SURVIVAL_RISK)
    .map((s) => s.itemPayload as RiskPayload);

/**
 * The pixels that the names of the strip and the heading over them take at the
 * left of the plot, in the font of the theme; 0 without names.
 */
function namesRoom(echarts: EChartsModule, chart: EChartsInstance, option: OptionRecord): number {
  const theme = chart.getModel().getModel("textStyle");
  const [weight, family] = ["fontWeight", "fontFamily"].map((key) => theme.get(key));
  const rows = riskRows(option).filter(({ name }) => name);
  return Math.max(
    0,
    ...rows.flatMap(({ name, heading, nameGap, fontSize }) => {
      const font = `${weight ?? "normal"} ${fontSize}px ${family ?? "sans-serif"}`;
      return [name as string, heading].map(
        (text) => nameGap + (echarts.format.getTextRect(text, font) as Box).width,
      );
    }),
  );
}

/**
 * The left edge in pixels of the names of the rows at risk and of the heading
 * over them, or null without names. A name longer than the margin begins {@link NAME_MARGIN} from the edge
 * of the chart, where its row shortens it.
 */
export function riskNamesEdge(
  echarts: EChartsModule,
  chart: EChartsInstance,
  option: OptionRecord,
): number | null {
  const room = namesRoom(echarts, chart, option);
  if (room === 0) return null;
  const plot = chart.getModel().getComponent("grid").coordinateSystem.getRect() as Box;
  return Math.max(NAME_MARGIN, plot.x - room);
}

/**
 * Moves the labels of the medians and of the landmarks to the place nearest
 * their own that covers nothing: a median's label beside its line, on the left
 * or the right, and higher along it; a landmark's label beside its point, in
 * the four corners around it, and further out. Where every place covers
 * something, a label takes the one that covers least.
 */
export function fitSurvivalLabels(
  echarts: EChartsModule,
  chart: EChartsInstance,
  context: { readonly option: OptionRecord },
): void {
  const series = ([] as LooseOption[]).concat((context.option.series as LooseOption[]) ?? []);
  if (!series.some((s) => s?.rtemisSurvivalLabel) || typeof chart?.getModel !== "function") return;
  const model = chart.getModel();
  const plot = model.getComponent("grid").coordinateSystem.getRect() as Box;
  // A label at the end of the follow-up can use the margin beside the plot.
  const beside = { ...plot, width: chart.getWidth() - plot.x };
  const obstacles: Obstacle[] = [];
  const labels: { kind: SurvivalLabel; index: number; item: number; at: number[]; text: string }[] =
    [];
  series.forEach((s, index) => {
    const drawn = model.getSeriesByIndex(index);
    if (!drawn || model.isSeriesFiltered(drawn)) return;
    const pixel = (value: number[]) => drawn.coordinateSystem.dataToPoint(value) as number[];
    if (s.rtemisSurvivalLabel) {
      (s.data as { value: number[]; name: string }[]).forEach(({ value, name }, item) => {
        const at = pixel(value);
        labels.push({ kind: s.rtemisSurvivalLabel, index, item, at, text: name });
        if (s.rtemisSurvivalLabel === "landmark") {
          obstacles.push(lineBox(at, at, 2 * LANDMARK_RADIUS));
        }
      });
    } else if (s.type === "line" && s.step && !s.stack) {
      const points = (s.data as number[][]).map((d) => pixel(d.slice(0, 2)));
      obstacles.push(...stepBoxes(points, s.lineStyle?.width ?? 2));
    }
    for (const mark of (s.markLine?.data ?? []) as { xAxis?: number }[]) {
      if (mark.xAxis === undefined) continue;
      const [x] = pixel([mark.xAxis, 0]) as [number];
      obstacles.push(lineBox([x, plot.y], [x, plot.y + plot.height], 1));
    }
  });
  // A median's label has the fewer places, so the medians come first, from left to right.
  labels.sort(
    (a, b) =>
      Number(a.kind === "landmark") - Number(b.kind === "landmark") ||
      (a.at[0] as number) - (b.at[0] as number),
  );
  const update: LooseOption[] = series.map(() => ({}));
  let isChanged = false;
  for (const { kind, index, item, at, text } of labels) {
    const datum = model.getSeriesByIndex(index).getData().getItemModel(item);
    const font: string = datum.getModel("label").getFont();
    const { width, height } = echarts.format.getTextRect(text, font) as Box;
    const blank = blankOf(height, font);
    const [x, y] = at as [number, number];
    const offsets: [number, number][] = [];
    let box: (offset: readonly [number, number]) => Box;
    if (kind === "median") {
      // Upright text: its height runs across, and its width up.
      box = ([above, beside]) => ({
        x: x + beside - height + blank,
        y: y - above - width,
        width: height - 2 * blank,
        height: width,
      });
      const [foot, side] = MEDIAN_OFFSET;
      // The gap is between the line and the digits, not the blank beside them.
      const left = side + blank - 1;
      const top = plot.height / 2 - width;
      for (let up = 0; up === 0 || up <= top; up += STEP) {
        offsets.push([foot + up, left], [foot + up, height - left]);
      }
    } else {
      box = ([dx, dy]) => ({
        x: x + dx,
        y: y - LANDMARK_RADIUS + dy - height + blank,
        width,
        height: height - 2 * blank,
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
          [right + out, below + out],
        );
      }
    }
    const boxes = offsets.map(box);
    const chosen = clearest(boxes, obstacles, kind === "median" ? plot : beside);
    const offset = offsets[chosen] as [number, number];
    obstacles.push({ ...(boxes[chosen] as Box), weight: UNREADABLE });
    const row = update[index] as LooseOption;
    row.data ??= ((series[index] as LooseOption).data as LooseOption[]).map((d) => ({ ...d }));
    row.data[item].label = { offset };
    if (String(datum.get(["label", "offset"])) !== String(offset)) isChanged = true;
  }
  if (isChanged) chart.setOption({ series: update });
}
