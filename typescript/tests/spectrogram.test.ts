import { readFileSync } from "node:fs";
import { join } from "node:path";
import { describe, expect, it } from "vitest";
import {
  buildSpectrogramOption,
  niceBinTicks,
  type SpectrogramChartConfig,
  type SpectrogramData,
  spectrogramColors,
} from "../src/charts/spectrogram/config.ts";
import { COLORMAPS } from "../src/shared/colormaps.ts";

// rtemis.draw's spectrogram_option() output for each case, written before the
// builder replaced it, with the values it drew (after the dB conversion).
const parity = JSON.parse(
  readFileSync(join(__dirname, "fixtures/spectrogram/r-parity.json"), "utf8"),
) as {
  cases: {
    name: string;
    config: SpectrogramChartConfig;
    data: SpectrogramData;
    option: Record<string, unknown>;
  }[];
};

// jsonlite writes 15 significant digits, and R wrote margins as text.
const rounded = (v: unknown): unknown =>
  typeof v === "number"
    ? Number(v.toPrecision(12))
    : Array.isArray(v)
      ? v.map(rounded)
      : v && typeof v === "object"
        ? Object.fromEntries(Object.entries(v).map(([k, x]) => [k, rounded(x)]))
        : v;
const channels = (hex: string) => [1, 3, 5].map((i) => Number.parseInt(hex.slice(i, i + 2), 16));

// The axes label the bins nearest their round values, where R let ECharts
// choose the labeled bins; the labels are compared in their own test. The
// name location is the theme's.
const withoutLabels = (axis: unknown) => {
  const {
    axisLabel: _label,
    axisTick: _tick,
    nameLocation: _location,
    ...rest
  } = axis as Record<string, unknown>;
  return rest;
};

function comparable(option: Record<string, unknown>) {
  // The builder also states how ECharts draws a long series, which R left at
  // ECharts' defaults; progressive.test.ts checks it.
  const {
    tooltip,
    grid,
    visualMap,
    xAxis,
    yAxis,
    progressive: _progressive,
    progressiveThreshold: _threshold,
    progressiveChunkMode: _chunkMode,
    ...others
  } = option as Record<string, Record<string, unknown>>;
  const rest = { ...others, xAxis: withoutLabels(xAxis), yAxis: withoutLabels(yAxis) };
  const { inRange, ...map } = visualMap as Record<string, unknown>;
  return {
    rest: rounded(rest),
    tooltip: { trigger: (tooltip as Record<string, unknown>).trigger },
    grid: Object.fromEntries(
      ["left", "right", "top", "bottom"].flatMap((k) =>
        grid?.[k] == null ? [] : [[k, Number(grid[k])]],
      ),
    ),
    map: rounded(map),
    colors: (inRange as { color: string[] }).color.map((c) => c.toUpperCase()),
  };
}

describe("buildSpectrogramOption", () => {
  it("holds a column at the right for a color scale that is drawn", () => {
    const { data, config } = parity.cases[0] as (typeof parity.cases)[number];
    const right = (own: object) =>
      (buildSpectrogramOption(data, { ...config, ...own }).grid as { right: number }).right;
    expect(right({})).toBe(90);
    expect(right({ show_colorbar: false })).toBe(36);
    expect(right({ margin_right: 12 })).toBe(12);
  });

  for (const c of parity.cases) {
    it(`reproduces rtemis.draw's option: ${c.name}`, () => {
      const got = comparable(buildSpectrogramOption(c.data, c.config));
      const want = comparable(c.option);
      expect(got.rest).toEqual(want.rest);
      expect(got.tooltip).toEqual(want.tooltip);
      // A side that the config leaves out keeps the default, where R left ECharts' own.
      const right = c.config.show_colorbar === false ? 36 : 90;
      expect(got.grid).toEqual({ right, bottom: 36, ...want.grid });
      // Values other than dB take one decimal more than a round interval of
      // the color scale, where R wrote three.
      // The labels sit right of the bar, where R left ECharts to place them.
      const { precision: gotPrecision, align, ...gotMap } = got.map as Record<string, unknown>;
      expect(align).toBe("left");
      const { precision: wantPrecision, ...wantMap } = want.map as Record<string, unknown>;
      expect(gotMap).toEqual(wantMap);
      if ((c.config.db ?? true) === true) expect(gotPrecision).toBe(wantPrecision);
      // Colors agree to one unit per channel: R interpolates viridisLite's
      // maps in Lab with a spline, the builder its 256 colors in RGB.
      expect(got.colors).toHaveLength(want.colors.length);
      got.colors.forEach((color, i) => {
        const a = channels(color);
        const b = channels(want.colors[i] as string);
        a.forEach((x, k) => {
          expect(Math.abs(x - (b[k] as number))).toBeLessThanOrEqual(1);
        });
      });
    });
  }

  const data: SpectrogramData = {
    time: [0, 1],
    frequency: [0, 10],
    values: [
      [1, 2],
      [3, 4],
    ],
  };

  it("names each tooltip line after its axis", () => {
    const option = buildSpectrogramOption(data, { db: false, colorbar_title: "Energy" });
    const formatter = (option.tooltip as { formatter: (p: unknown) => string }).formatter;
    expect(formatter({ value: [1, 0, 2] })).toBe(
      "Time (s): 1.000<br/>Frequency (Hz): 0.0<br/>Energy: 2.0",
    );
    expect(formatter({ value: [1, 0, null] })).toBe("N/A");
  });

  it("writes the axis and scale titles as text in the tooltip", () => {
    const option = buildSpectrogramOption(data, {
      db: false,
      xlab: "<img src=x>",
      ylab: "<b>f</b>",
      colorbar_title: "<i>",
    });
    const formatter = (option.tooltip as { formatter: (p: unknown) => string }).formatter;
    expect(formatter({ value: [1, 0, 2] })).toBe(
      "&lt;img src=x&gt;: 1.000<br/>&lt;b&gt;f&lt;/b&gt;: 0.0<br/>&lt;i&gt;: 2.0",
    );
  });

  it("orders frequencies and times that the data gives in another order", () => {
    const rising = {
      time: [0, 1, 2],
      frequency: [1, 10, 100],
      values: [
        [1, 2, 3],
        [4, 5, 6],
        [7, 8, 9],
      ],
    };
    const falling = {
      time: [2, 0, 1],
      frequency: [100, 10, 1],
      values: [
        [9, 7, 8],
        [6, 4, 5],
        [3, 1, 2],
      ],
    };
    for (const freq_scale of ["linear", "log"] as const) {
      const drawn = [rising, falling].map((d) => {
        const option = buildSpectrogramOption(d, { db: false, freq_scale });
        return [option.series, (option.yAxis as { data: unknown }).data];
      });
      expect(drawn[1]).toEqual(drawn[0]);
    }
  });

  it("rounds values other than dB to a decimal past the scale's nice interval", () => {
    const option = buildSpectrogramOption(
      {
        time: [0, 1],
        frequency: [1, 2],
        values: [
          [-36.2, 44.1],
          [0, 1],
        ],
      },
      { db: false },
    );
    expect((option.visualMap as { precision: number }).precision).toBe(1);
  });

  it("stops on mismatched values, empty ranges, and an unknown colormap", () => {
    expect(() => buildSpectrogramOption({ ...data, values: [[1, 2]] }, {})).toThrow(
      "one row of values",
    );
    expect(() => buildSpectrogramOption(data, { freq_range: [100, 200] })).toThrow(
      "No frequency bins",
    );
    expect(() => buildSpectrogramOption(data, { time_range: [5, 6] })).toThrow("No time frames");
    expect(() => buildSpectrogramOption(data, { colormap: "jet" })).toThrow("not 'jet'");
    expect(() =>
      buildSpectrogramOption(
        {
          ...data,
          values: [
            [null, null],
            [null, null],
          ],
        },
        {},
      ),
    ).toThrow("finite value");
  });
});

describe("niceBinTicks", () => {
  it("labels the bins nearest the nice values of a linear axis", () => {
    const time = Array.from({ length: 60 }, (_, i) => 0.016 + i * 0.032);
    const ticks = niceBinTicks(time, false);
    expect([...ticks.values()]).toEqual(["0.5", "1.0", "1.5"]);
    expect([...ticks.keys()]).toEqual([15, 31, 46]);
  });

  it("labels 1, 2, and 5 times the powers of ten on a log axis", () => {
    const freq = Array.from({ length: 50 }, (_, i) => 50 * 80 ** (i / 49));
    expect([...niceBinTicks(freq, true).values()]).toEqual([
      "50",
      "100",
      "200",
      "500",
      "1000",
      "2000",
    ]);
  });

  it("formats the labels of a spectrogram's axes", () => {
    const option = buildSpectrogramOption(
      {
        time: [0, 0.5, 1, 1.5, 2],
        frequency: [0, 1000, 2000],
        values: [
          [1, 2, 3, 4, 5],
          [1, 2, 3, 4, 5],
          [1, 2, 3, 4, 5],
        ],
      },
      { db: false, freq_unit: "kHz" },
    );
    const y = option.yAxis as {
      axisLabel: { interval: (i: number) => boolean; formatter: (v: unknown, i: number) => string };
    };
    expect(
      [0, 1, 2].filter((i) => y.axisLabel.interval(i)).map((i) => y.axisLabel.formatter("", i)),
    ).toEqual(["0.0", "1.0", "2.0"]);
  });
});

describe("spectrogramColors", () => {
  it("takes a named scheme's 256 colors as they are, reversed on request", () => {
    expect(spectrogramColors("magma", 256, false, [0, 1])).toEqual(COLORMAPS.magma);
    expect(spectrogramColors("magma", 256, true, [0, 1])[0]).toBe(COLORMAPS.magma[255]);
  });

  it("centers the diverging scale's midpoint on the background", () => {
    const colors = spectrogramColors("theme", 5, false, [-1, 3], { background: "#FFFFFF" });
    expect(colors).toHaveLength(5);
    expect(colors[2]).toBe("#FFFFFF");
  });
});
