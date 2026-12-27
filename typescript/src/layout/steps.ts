/**
 * The path of a step line and of its area. ECharts leaves out a vertex that
 * lies near the one before it: by less than 0.71 pixels where it lays a line
 * out (chart/line/poly.ts), and by less than 2 device pixels where a canvas
 * draws it (`segmentIgnoreThreshold`). The vertex left out can be the corner of
 * a step, whose neighbors a slanted segment then joins. The paths here hold a
 * corner in place of every such pair, so each segment is horizontal or vertical.
 */
import type { EChartsInstance } from "./instance.ts";

/** The part of a canvas context that a path of straight segments takes. */
interface PathSink {
  moveTo(x: number, y: number): void;
  lineTo(x: number, y: number): void;
  closePath(): void;
}

/** The shape of ECharts' `ec-polyline` and `ec-polygon`: x and y in turn. */
interface StepShape {
  readonly points: ArrayLike<number>;
  readonly stackedOnPoints?: ArrayLike<number>;
}

/** Pixels up to which a vertex is left out, from the last one drawn. */
const TOLERANCE = 0.25;

/**
 * Draws the vertices `from` to `to` of a step line, in either direction. A
 * vertex within {@link TOLERANCE} of the last one drawn waits; where the next
 * one drawn shares no coordinate with it, a corner joins the two.
 */
function drawSteps(
  sink: PathSink,
  points: ArrayLike<number>,
  from: number,
  to: number,
  isStart: boolean,
): void {
  const direction = to < from ? -1 : 1;
  let penX = points[2 * from] as number;
  let penY = points[2 * from + 1] as number;
  if (isStart) sink.moveTo(penX, penY);
  else sink.lineTo(penX, penY);
  for (let i = from; i !== to; ) {
    i += direction;
    const x = points[2 * i] as number;
    const y = points[2 * i + 1] as number;
    const isNear = Math.abs(x - penX) <= TOLERANCE && Math.abs(y - penY) <= TOLERANCE;
    if ((isNear && i !== to) || (x === penX && y === penY)) continue;
    if (x !== penX && y !== penY) {
      // The segment that ends here keeps its direction.
      const isHorizontal = points[2 * (i - direction) + 1] === y;
      if (isHorizontal) sink.lineTo(penX, y);
      else sink.lineTo(x, penY);
    }
    sink.lineTo(x, y);
    penX = x;
    penY = y;
  }
}

/** Draws a step line, or the area between it and its base, with a gap at each unknown value. */
export function drawStepPath(sink: PathSink, shape: StepShape): void {
  const { points, stackedOnPoints } = shape;
  const count = points.length / 2;
  const isKnown = (i: number) =>
    Number.isFinite(points[2 * i] as number) && Number.isFinite(points[2 * i + 1] as number);
  for (let start = 0; start < count; start++) {
    if (!isKnown(start)) continue;
    let end = start;
    while (end + 1 < count && isKnown(end + 1)) end++;
    drawSteps(sink, points, start, end, true);
    if (stackedOnPoints) {
      drawSteps(sink, stackedOnPoints, end, start, false);
      sink.closePath();
    }
    start = end;
  }
}

/** The drawn lines and areas of the step series of `chart`. */
function stepElements(chart: EChartsInstance): EChartsInstance[] {
  const elements: EChartsInstance[] = [];
  if (typeof chart?.getViewOfSeriesModel !== "function") return elements;
  chart.getModel().eachSeriesByType("line", (model: EChartsInstance) => {
    if (!model.get("step")) return;
    chart.getViewOfSeriesModel(model)?.group.traverse((el: EChartsInstance) => {
      if (el.type === "ec-polyline" || el.type === "ec-polygon") elements.push(el);
    });
  });
  return elements;
}

const isFitted = (el: EChartsInstance) => el.buildPath === drawStepPath;

/** Whether a step series is drawn with ECharts' own path, as after its legend entry shows it again. */
export function hasUnfittedSteps(chart: EChartsInstance): boolean {
  return !stepElements(chart).every(isFitted);
}

/**
 * Gives the lines and the areas of the step series the path of
 * {@link drawStepPath}. An element keeps it while ECharts moves its points; a
 * series that ECharts draws anew has new elements, which the next fit takes.
 */
export function fitSteps(chart: EChartsInstance): void {
  for (const el of stepElements(chart)) {
    if (isFitted(el)) continue;
    el.buildPath = drawStepPath;
    // A canvas path takes a threshold above 0 alone, and otherwise keeps the
    // one it has.
    el.segmentIgnoreThreshold = Number.MIN_VALUE;
    el.dirtyShape();
  }
}
