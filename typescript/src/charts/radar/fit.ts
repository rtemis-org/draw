/**
 * The radar chart's fit: the web takes the largest radius, up to the built one,
 * at which the names of the indicators stand inside the room that the title and
 * the legend leave, and its center moves only as far as they ask. Reads ECharts'
 * RadarOption (coord/radar/RadarModel.ts) and the drawn names
 * (component/radar/RadarView.ts).
 */
import type { EChartsInstance, LooseOption, OptionRecord } from "../../layout/instance.ts";
import { paintedExtents } from "../../layout/measure.ts";

/** The edges in pixels of the part of a surface that a chart can draw in. */
export interface Room {
  readonly left: number;
  readonly right: number;
  readonly top: number;
  readonly bottom: number;
}

/** The least radius in pixels, on a surface without room for the names. */
const LEAST_RADIUS = 16;

/**
 * An end of an indicator's axis with its name, along one dimension: at radius `r`
 * around a center `c`, it spans `c + r * direction + near` to
 * `c + r * direction + far`.
 */
export interface NamedEnd {
  readonly direction: number;
  readonly near: number;
  readonly far: number;
}

/** The largest radius at which every end lies between `from` and `to` around some center. */
export function widestRadius(ends: readonly NamedEnd[], from: number, to: number): number {
  let radius = Number.POSITIVE_INFINITY;
  for (const a of ends) {
    for (const b of ends) {
      const apart = b.direction - a.direction;
      if (apart > 1e-9) radius = Math.min(radius, (to - from + a.near - b.far) / apart);
    }
  }
  return radius;
}

/** The center nearest to `center` at which every end lies between `from` and `to` at `radius`. */
function centerWithin(
  ends: readonly NamedEnd[],
  radius: number,
  center: number,
  from: number,
  to: number,
): number {
  const least = Math.max(...ends.map((e) => from - radius * e.direction - e.near));
  const most = Math.min(...ends.map((e) => to - radius * e.direction - e.far));
  return least > most ? (least + most) / 2 : Math.min(most, Math.max(least, center));
}

/** Takes the radar back to the center and the radius of the built option. */
export function resetRadar(
  chart: EChartsInstance,
  { option }: { readonly option: OptionRecord },
): void {
  const { center, radius } = ([option.radar].flat()[0] ?? {}) as LooseOption;
  const model = chart.getModel().getComponent("radar");
  if (!model || !center || String(model.get("center")) === String(center)) return;
  chart.setOption({ radar: { center, radius } });
}

/** Fits the drawn radar into `room`; false where it stands there already. */
export function fitRadar(chart: EChartsInstance, room: Room): boolean {
  const model = chart.getModel().getComponent("radar");
  const radar = model?.coordinateSystem;
  if (!radar) return false;
  const names = paintedExtents(chart.getViewOfComponentModel(model).group, "text");
  const axes: EChartsInstance[] = radar.getIndicatorAxes();
  if (names.length !== axes.length) return false;
  const { cx, cy, r } = radar;
  const ends = axes.map(({ angle }, i) => {
    const box = names[i] as (typeof names)[number];
    const [x, y] = [Math.cos(angle), -Math.sin(angle)];
    /** The offsets of the name from the end of its axis, which the name can stand clear of. */
    const span = (start: number, length: number, end: number) => ({
      near: Math.min(0, start - end),
      far: Math.max(0, start + length - end),
    });
    return {
      x: { direction: x, ...span(box.x, box.width, cx + r * x) },
      y: { direction: y, ...span(box.y, box.height, cy + r * y) },
    };
  });
  const [across, down] = [ends.map((end) => end.x), ends.map((end) => end.y)];
  const radius = Math.max(
    Math.min(LEAST_RADIUS, r),
    Math.min(
      r,
      widestRadius(across, room.left, room.right),
      widestRadius(down, room.top, room.bottom),
    ),
  );
  const center = [
    centerWithin(across, radius, cx, room.left, room.right),
    centerWithin(down, radius, cy, room.top, room.bottom),
  ] as const;
  const moves = [radius - r, center[0] - cx, center[1] - cy];
  if (moves.every((by) => Math.abs(by) < 0.5)) return false;
  chart.setOption({ radar: { center, radius } });
  return true;
}
