/**
 * The vertical Sankey diagram's fit: the labels of sinks stand below their
 * nodes and every other above, each wrapped to its drawn node. Where a word is
 * wider than its node, the label takes the word's width, and the gap between
 * the nodes and the margins at the sides grow to hold it. The series' top and
 * bottom margins hold the tallest label on each side. A label position or
 * width, or a node gap, that the option sets stays. Reads ECharts'
 * SankeyNodeItemOption and the drawn node geometry (chart/sankey/
 * SankeySeries.ts and SankeyView.ts).
 */
import type {
  EChartsInstance,
  EChartsModule,
  LooseOption,
  OptionRecord,
} from "../../layout/instance.ts";

/** Pixels between two labels of a layer: several spaces of a word, so that two read apart. */
const LABEL_GAP = 16;

/** Pixels between a label and the chart's edge, and by which a node is wider than its label. */
const EDGE_GAP = 4;

/** ECharts' gap between two nodes of a layer (`SankeySeries.ts`). */
const NODE_GAP = 8;

/** The most of the diagram's width that the gaps of one layer take. */
const MOST_GAPS = 0.5;

/** Pixels that a gap or a margin grows beyond the need, which the passes otherwise only approach. */
const SPARE = 1;

/** Passes over the layout: a wider gap narrows the nodes, which can widen a need. */
const MOST_PASSES = 4;

/** What a label wraps after: the characters where zrender breaks a line (`parseText.ts`). */
const WORD_END = /(?<=[,&?/;\] ])/;

/** A label centered on its node, in the row of one layer. */
export interface CenteredLabel {
  readonly center: number;
  /** The width it has in any case, no wider than its node. */
  readonly least: number;
  /** The width at which no word of it breaks. */
  readonly wanted: number;
}

/**
 * The widths of the labels of one row, from left to right, on a chart `width`
 * pixels wide. A label grows from its least width towards the wanted one, up to
 * its neighbors and the chart's edges. Two neighbors that both want the room
 * between them get half of it each, and one that wants less leaves the rest.
 */
export function labelWidths(labels: readonly CenteredLabel[], width: number): number[] {
  // Every quantity is half a label, on one side of its center.
  const extra = labels.map((label) => Math.max(0, label.wanted - label.least) / 2);
  const between = (i: number) => {
    const [a, b] = [labels[i] as CenteredLabel, labels[i + 1] as CenteredLabel];
    return Math.max(0, b.center - a.center - (a.least + b.least) / 2 - LABEL_GAP);
  };
  const share = (room: number, other: number) => Math.max(room / 2, room - other);
  return labels.map((label, i) => {
    const edge = Math.min(label.center, width - label.center) - label.least / 2 - EDGE_GAP;
    const left = i > 0 ? share(between(i - 1), extra[i - 1] as number) : edge;
    const right = i < labels.length - 1 ? share(between(i), extra[i + 1] as number) : edge;
    return label.least + 2 * Math.max(0, Math.min(extra[i] as number, edge, left, right));
  });
}

/**
 * The most pixels that two neighbors of a row lack for their wanted widths;
 * negative where none do. Two labels within their nodes lack none.
 */
function shortage(row: readonly CenteredLabel[]): number {
  return row.slice(1).reduce((most, b, i) => {
    const a = row[i] as CenteredLabel;
    if (a.wanted <= a.least && b.wanted <= b.least) return most;
    return Math.max(most, (a.wanted + b.wanted) / 2 + LABEL_GAP - (b.center - a.center));
  }, Number.NEGATIVE_INFINITY);
}

const hasOwnLabel = (node: LooseOption) =>
  node.label?.position != null || node.label?.width != null;

export function fitSankey(
  echarts: EChartsModule,
  chart: EChartsInstance,
  context: { readonly option: OptionRecord },
): void {
  const option = context.option as LooseOption;
  const sources: LooseOption[] = Array.isArray(option.series) ? option.series : [option.series];
  sources.forEach((source, index) => {
    if (
      source?.type !== "sankey" ||
      source.orient !== "vertical" ||
      source.label?.position != null ||
      source.label?.width != null
    ) {
      return;
    }
    const update = (series: LooseOption) =>
      chart.setOption({ series: sources.map((_, i) => (i === index ? series : {})) });
    const pixels = (value: unknown, whole: number) =>
      typeof value === "string" && value.endsWith("%")
        ? (Number.parseFloat(value) * whole) / 100
        : Number(value) || 0;
    const model = () => chart.getModel().getSeriesByIndex(index);
    // ECharts draws a label in the global text style where its own leaves a member unset.
    const styles = [model().getModel("label"), chart.getModel().getModel("textStyle")];
    const styleOf = (key: string) => styles[0].getShallow(key) || styles[1].getShallow(key);
    const fontSize = styleOf("fontSize") || 12;
    const font = {
      fontSize,
      fontFamily: styleOf("fontFamily") || "sans-serif",
      fontStyle: styleOf("fontStyle"),
      fontWeight: styleOf("fontWeight"),
    };
    const sizeOf = (text: string, style: LooseOption = {}) =>
      new echarts.graphic.Text({ style: { text, ...font, ...style } }).getBoundingRect();
    const charFont: string = (styles[0] as EChartsInstance).getFont();
    /** The width at which zrender keeps `text` on one line: it sums its letters, without their kerning. */
    const lengthOf = (text: string): number => {
      let length = 0;
      for (const char of text) length += echarts.format.getTextRect(char, charFont).width;
      return Math.ceil(length);
    };
    const all = source.data as LooseOption[];
    const origins = new Set(source.links.map((edge: LooseOption) => edge.source));
    const targets = new Set(source.links.map((edge: LooseOption) => edge.target));
    const texts = all.map((node) => {
      const words = String(node.name).split(WORD_END);
      return {
        whole: lengthOf(String(node.name)),
        word: Math.max(...words.map((word) => lengthOf(word.trimEnd()))),
      };
    });

    /** The labels of each layer from left to right, as its nodes are drawn. */
    const rowsOf = () => {
      const series = model();
      const data = series.getData();
      const rows = new Map<number, { i: number; label: CenteredLabel }[]>();
      all.forEach((node, i) => {
        const { x, y, dx } = data.getItemLayout(i);
        const { whole, word } = texts[i] as { whole: number; word: number };
        const least = Math.max(1, Math.min(dx - EDGE_GAP, whole));
        const label = {
          center: series.layoutInfo.x + x + dx / 2,
          least,
          wanted: hasOwnLabel(node) ? least : Math.max(least, word),
        };
        const row = rows.get(Math.round(y));
        if (row) row.push({ i, label });
        else rows.set(Math.round(y), [{ i, label }]);
      });
      for (const row of rows.values()) row.sort((a, b) => a.label.center - b.label.center);
      return [...rows.values()];
    };

    const width = chart.getWidth();
    const box = {
      nodeGap: Number(source.nodeGap ?? NODE_GAP),
      left: pixels(source.left, width),
      right: pixels(source.right, width),
    };
    // An earlier fit of the chart may have left a wider gap and margins.
    update(box);
    let rows = rowsOf();
    for (let pass = 1; pass < MOST_PASSES; pass++) {
      const labels = rows.map((row) => row.map(({ label }) => label));
      const most = Math.max(...labels.map((row) => row.length)) - 1;
      const widest = (MOST_GAPS * (width - box.left - box.right)) / Math.max(1, most);
      const grown = (side: number, lacks: readonly number[]) => {
        const lack = Math.max(...lacks);
        return lack > 0 ? side + lack + SPARE : side;
      };
      const wider = {
        nodeGap:
          source.nodeGap == null
            ? Math.max(box.nodeGap, Math.min(widest, grown(box.nodeGap, labels.map(shortage))))
            : box.nodeGap,
        left: grown(
          box.left,
          labels.map(([a]) => (a ? a.wanted / 2 + EDGE_GAP - a.center : 0)),
        ),
        right: grown(
          box.right,
          labels.map((row) => {
            const b = row[row.length - 1];
            return b ? b.center + b.wanted / 2 + EDGE_GAP - width : 0;
          }),
        ),
      };
      const sides = Object.keys(box) as (keyof typeof box)[];
      if (sides.every((side) => wider[side] - box[side] < 0.5)) break;
      Object.assign(box, wider);
      update(box);
      rows = rowsOf();
    }

    const widths: number[] = [];
    for (const row of rows) {
      const fitted = labelWidths(
        row.map(({ label }) => label),
        width,
      );
      row.forEach(({ i }, k) => {
        widths[i] = fitted[k] as number;
      });
    }
    let top = 0;
    let bottom = 0;
    const nodes = all.map((node, i) => {
      if (hasOwnLabel(node)) return node;
      const wrapped = { width: widths[i], overflow: "break", lineHeight: fontSize + 2 };
      const position = origins.has(node.name) ? "top" : "bottom";
      const height = sizeOf(node.name, wrapped).height + 12;
      if (!targets.has(node.name)) top = Math.max(top, height);
      if (!origins.has(node.name)) bottom = Math.max(bottom, height);
      return { ...node, label: { ...node.label, position, ...wrapped } };
    });
    update({
      data: nodes,
      top: Math.max(pixels(source.top, chart.getHeight()), top),
      bottom: Math.max(pixels(source.bottom, chart.getHeight()), bottom),
    });
  });
}
