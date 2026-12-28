/**
 * Custom-series renderer of the survival chart's number-at-risk strip,
 * registered by name so the built option stays JSON. See
 * CustomSeriesRenderItem in ECharts src/chart/custom/CustomSeries.ts.
 */

interface Api {
  coord(value: number[]): number[];
  value(dimension: number): number;
  visual(name: string): string;
  /** A CSS font with the family and the weight of the theme. */
  font(style: { readonly fontSize: number }): string;
}
interface Params {
  readonly itemPayload: RiskPayload;
  readonly dataIndex: number;
}

/** What the strip series carries for its renderer. */
export interface RiskPayload {
  /** Pixels from the plot's bottom edge (survival 0) to the strip's first row of counts. */
  readonly offset: number;
  /** Height of one row in pixels. */
  readonly lineHeight: number;
  /** Rows: one per curve. */
  readonly rows: number;
  readonly fontSize: number;
  /** Count text by data index. */
  readonly labels: readonly string[];
  /** The row's group, written at the left of its counts; `null` for a chart of
   *  one unnamed curve. */
  readonly name: string | null;
  /** Pixels between the plot's left edge and the end of the names. */
  readonly nameGap: number;
  /** What the strip shows. Over the names it is level; without names it is
   *  drawn rotated `headingOffset` pixels left of the plot's left edge, beside
   *  the rows. */
  readonly heading: string;
  readonly headingOffset: number;
  readonly textColor: string;
}

/** Pixels between the chart's left edge and the names of the strip's rows. */
export const NAME_MARGIN = 4;

/** Renderer name of the number-at-risk strip. */
export const SURVIVAL_RISK = "rtemis.survival_risk.v1";

/** The survival chart's renderers, by name. */
export const survivalRenderers: Readonly<Record<string, (params: Params, api: Api) => unknown>> = {
  // Data: [time, row]; row -1 is the heading, and a row's last datum, past its
  // counts, is its name. A row's series is its curve's, and its text takes the
  // curve's color. The counts sit under the time axis's own coordinate of each time, so they stay aligned with its ticks
  // through resizing; the rows start `offset` pixels below the plot's bottom
  // edge, the coordinate of survival 0. The data of the heading and of the
  // names are at the time axis's minimum, so their coordinate is the plot's
  // left edge.
  [SURVIVAL_RISK]: (params, api) => {
    const p = params.itemPayload;
    const [x, edge] = api.coord([api.value(0), 0]) as [number, number];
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
          fill: p.textColor,
        },
      };
    }
    if (row < 0) {
      return {
        type: "text",
        x: x - p.headingOffset,
        y: top + (p.rows * p.lineHeight) / 2,
        rotation: Math.PI / 2,
        style: {
          text: p.heading,
          align: "center",
          verticalAlign: "middle",
          font,
          fill: p.textColor,
        },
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
          ellipsis: "…",
          font,
          fill: api.visual("color"),
        },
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
        fill: api.visual("color"),
      },
    };
  },
};
