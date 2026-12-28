import { existsSync } from "node:fs";
import { createRequire } from "node:module";
import { describe, expect, it } from "vitest";
import { heatmapHints } from "../src/charts/heatmap/config.ts";
import { builders, legendOrientation } from "../src/index.ts";
import { type FitContext, fit as fitChart } from "../src/layout/fit.ts";
import { type LayoutRect, paintedExtent } from "../src/layout/measure.ts";
import { registerRenderers } from "../src/shared/renderers.ts";

// biome-ignore lint/suspicious/noExplicitAny: the R package's ECharts bundle carries no types.
function loadECharts(): any {
  const path = new URL("../../r/inst/htmlwidgets/lib/echarts/echarts.min.js", import.meta.url)
    .pathname;
  return existsSync(path) ? createRequire(import.meta.url)(path) : null;
}
const echarts = loadECharts();
if (echarts) registerRenderers(echarts);

type Option = Record<string, unknown>;
/** A bar chart of `n` series. */
const bars = (n: number) => {
  const names = Array.from({ length: n }, (_, i) => `category ${i + 1}`);
  return builders.bar({ columns: { x: names.map(() => "one"), y: names.map(() => 1), g: names } }, {
    x: "x",
    y: "y",
    group: "g",
  } as never) as Option;
};
const matrix = {
  values: [
    [1, 0.2, -0.4],
    [0.2, 1, 0.1],
    [-0.4, 0.1, 1],
  ],
};

function draw(option: Option, context: Partial<FitContext>, type: "legend" | "visualMap") {
  const size = { width: 640, height: 420 };
  const chart = echarts.init(null, null, { renderer: "svg", ssr: true, ...size });
  chart.setOption({ ...option, animation: false });
  const measure = () => {
    fitChart(echarts, chart, { option, ...context });
    const model = chart.getModel().getComponent(type);
    return {
      box: paintedExtent(chart.getViewOfComponentModel(model).group) as LayoutRect,
      orient: model.get("orient"),
      plot: chart.getModel().getComponent("grid").coordinateSystem.getRect() as LayoutRect,
    };
  };
  const first = measure();
  const second = measure();
  // A second fit leaves everything in its place.
  expect(second.box.y).toBeCloseTo(first.box.y, 0);
  expect(second.plot.y).toBeCloseTo(first.plot.y, 0);
  chart.dispose();
  return first;
}

describe("legendOrientation", () => {
  it("follows the position where unset", () => {
    expect(legendOrientation("left", null)).toBe("vertical");
    expect(legendOrientation("right", undefined)).toBe("vertical");
    for (const position of ["top", "bottom", "top-right", "bottom-left", null]) {
      expect(legendOrientation(position, null)).toBe("horizontal");
    }
    expect(legendOrientation("top", "vertical")).toBe("vertical");
    expect(legendOrientation("right", "horizontal")).toBe("horizontal");
  });
});

describe.skipIf(!echarts)("the orientation of a legend placed by members", () => {
  const legend = (n: number, position: string, orientation: string | null) =>
    draw(
      bars(n),
      { type: "bar", members: { position, placement: "outside", orientation } },
      "legend",
    );

  it("stacks the entries above or below the plot", () => {
    for (const position of ["top", "bottom", "top-right"]) {
      const rows = legend(3, position, null);
      const column = legend(3, position, "vertical");
      expect(column.box.height).toBeGreaterThan(2 * rows.box.height);
      expect(column.box.width).toBeLessThan(rows.box.width / 2);
      const gap = position.startsWith("top")
        ? column.plot.y - column.box.y - column.box.height
        : column.box.y - column.plot.y - column.plot.height;
      expect(gap, position).toBeGreaterThan(0);
    }
  });

  it("takes at most a third of the height with a column above the plot", () => {
    expect(legend(40, "top", "vertical").box.height).toBeLessThanOrEqual(141);
  });

  it("sets the entries in rows beside the plot", () => {
    const column = legend(4, "right", null);
    const rows = legend(4, "right", "horizontal");
    expect(column.orient).toBe("vertical");
    expect(rows.orient).toBe("horizontal");
    expect(rows.box.height).toBeLessThan(column.box.height);
    expect(rows.box.x).toBeGreaterThan(rows.plot.x + rows.plot.width);
  });
});

describe.skipIf(!echarts)("the orientation of a heatmap's color scale", () => {
  const scale = (position: "right" | "bottom" | "top", orientation: null | "vertical") => {
    const config = { legend_position: position, legend_orientation: orientation };
    return draw(
      builders.heatmap(matrix, config as never) as Option,
      {
        type: "heatmap",
        hints: { heatmap: heatmapHints(matrix, config) },
        members: { position, placement: "outside", orientation, target: "visualMap" },
      },
      "visualMap",
    );
  };

  it("is built for the legend's position", () => {
    for (const [config, orient] of [
      [{}, "vertical"],
      [{ legend_position: "bottom" }, "horizontal"],
      [{ legend_position: "bottom", legend_orientation: "vertical" }, "vertical"],
    ] as const) {
      const option = builders.heatmap(matrix, config as never) as Option;
      expect(option.visualMap).toMatchObject({ orient });
    }
  });

  it("stands outside the cells in either orientation", () => {
    for (const orientation of [null, "vertical"] as const) {
      const { box, plot, orient } = scale("bottom", orientation);
      expect(orient).toBe(orientation ?? "horizontal");
      expect(box.y).toBeGreaterThan(plot.y + plot.height);
      expect(box.y + box.height).toBeLessThanOrEqual(420);
    }
  });
});
