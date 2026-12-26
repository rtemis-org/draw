// charts.mjs
// ::rtemis.draw::
// 2026- EDG rtemis.org

// Times the pages `bench/charts.R` wrote, in a headless Chrome with its own
// data directory, which this script starts and removes.
//
//   node bench/charts.mjs <directory of charts.R> [another directory ...]
//     [--chrome=binary] [--runs=3] [--only=pattern] [--limit=60] [--png=directory]
//
// With several directories, such as the pages of two versions of the package,
// the runs of a case alternate between them, in the reverse order every second
// run, so what else the computer does falls on each alike.
//
// Prints one line per case and directory, and writes `browser.csv` into each
// directory. Times are in milliseconds, the median of the runs:
//   build    the @rtemis/draw builder, with the parse of the data
//   fit      the layout after the first setOption
//   drawn    from the start of the widget's render to its last frame
//   blocked  the longest time the page does not answer in one piece
//   page     from the request of the page to the last frame
//   heap_mb  the JavaScript heap after the last frame, before a collection
//   rss_mb   the highest memory of the renderer process
// Animation is off, so the last frame ends the drawing and not a transition.

import { spawn, execFileSync } from "node:child_process";
import {
  existsSync,
  mkdirSync,
  mkdtempSync,
  readdirSync,
  readFileSync,
  rmSync,
  writeFileSync,
} from "node:fs";
import { tmpdir } from "node:os";
import { basename, join, resolve } from "node:path";
import { pathToFileURL } from "node:url";

const flags = Object.fromEntries(
  process.argv.slice(2).flatMap((a) => {
    const m = /^--(\w+)=(.*)$/.exec(a);
    return m ? [[m[1], m[2]]] : [];
  }),
);
const dirs = process.argv
  .slice(2)
  .filter((a) => !a.startsWith("--"))
  .map((a) => resolve(a));
if (dirs.length === 0) throw new Error("Name the directory that bench/charts.R wrote.");
const runs = Number(flags.runs ?? 3);
const limit = Number(flags.limit ?? 60) * 1000;
const only = new RegExp(flags.only ?? ".");
const binary =
  flags.chrome ??
  [
    "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome",
    "/usr/bin/google-chrome",
    "/usr/bin/chromium",
  ].find(existsSync);
if (!binary) throw new Error("Name a Chrome or Chromium binary.");

// Runs in the page before its scripts. The widget's `echarts` and
// `RtemisDraw` globals are wrapped as they are assigned.
const probe = `(() => {
  const bench = { build: 0, fit: 0, start: null, end: null, errors: [], blocked: 0, busy: 0 };
  window.bench = bench;
  addEventListener("error", (e) => bench.errors.push(e.message));
  addEventListener("load", () => { bench.busy = Math.max(bench.busy, performance.now()); });
  new PerformanceObserver((list) => {
    for (const e of list.getEntries()) {
      bench.blocked = Math.max(bench.blocked, e.duration);
      bench.busy = Math.max(bench.busy, e.startTime + e.duration);
    }
  }).observe({ type: "longtask", buffered: true });
  const timed = (target, name, key) => {
    const f = target[name];
    return function (...a) {
      const t = performance.now();
      try { return f.apply(this, a); } finally { bench[key] += performance.now() - t; }
    };
  };
  const hook = (name, wrap) => {
    let value;
    Object.defineProperty(window, name, {
      configurable: true,
      get: () => value,
      set: (v) => { value = wrap(v); },
    });
  };
  hook("RtemisDraw", (api) => {
    const builders = Object.fromEntries(
      Object.keys(api.builders).map((k) => [k, timed(api.builders, k, "build")]),
    );
    const fit = timed(api, "fit", "fit");
    return new Proxy({}, { get: (_, k) => k === "builders" ? builders : k === "fit" ? fit : api[k],
      has: (_, k) => k in api });
  });
  document.addEventListener("DOMContentLoaded", () => {
    bench.start = performance.now();
    const init = window.echarts?.init;
    if (!init) return;
    window.echarts.init = (...a) => {
      const chart = init(...a);
      const set = chart.setOption;
      chart.setOption = function (option, ...rest) {
        return set.call(this, { ...option, animation: false }, ...rest);
      };
      chart.on("finished", () => { bench.end = performance.now(); });
      return chart;
    };
  }, true);
})();`;

// %% the browser ----
const data = mkdtempSync(join(tmpdir(), "charts-bench-"));
const chrome = spawn(
  binary,
  [
    "--headless=new",
    "--remote-debugging-port=0",
    `--user-data-dir=${data}`,
    "--no-first-run",
    "--no-default-browser-check",
    "--disable-extensions",
    "--disable-background-networking",
    "--hide-scrollbars",
    "--force-device-scale-factor=2",
    "--window-size=1000,800",
    "about:blank",
  ],
  { stdio: "ignore" },
);
const stop = () => {
  chrome.kill("SIGKILL");
  rmSync(data, { recursive: true, force: true, maxRetries: 10, retryDelay: 100 });
};
process.on("exit", stop);
for (const signal of ["SIGINT", "SIGTERM"]) process.on(signal, () => process.exit(1));
const wait = (ms) => new Promise((r) => setTimeout(r, ms));

const portFile = join(data, "DevToolsActivePort");
for (let i = 0; i < 100 && !existsSync(portFile); i++) await wait(100);
const [port, path] = readFileSync(portFile, "utf8").split("\n");

const socket = new WebSocket(`ws://127.0.0.1:${port}${path}`);
await new Promise((ok, fail) => {
  socket.onopen = ok;
  socket.onerror = fail;
});
let last = 0;
const pending = new Map();
socket.onmessage = (event) => {
  const message = JSON.parse(event.data);
  const call = pending.get(message.id);
  if (!call) return;
  pending.delete(message.id);
  if (message.error) call.fail(new Error(message.error.message));
  else call.ok(message.result);
};
const send = (method, params = {}, sessionId = undefined) =>
  new Promise((ok, fail) => {
    const id = ++last;
    pending.set(id, { ok, fail });
    socket.send(JSON.stringify({ id, method, params, ...(sessionId ? { sessionId } : {}) }));
  });

// The highest resident memory of this browser's renderer processes, in MB.
function rendererMemory() {
  const table = execFileSync("ps", ["-axo", "pid=,ppid=,rss=,command="], {
    encoding: "utf8",
    maxBuffer: 1e8,
  });
  const sizes = table
    .split("\n")
    .filter((line) => line.includes("--type=renderer") && line.includes(data))
    .map((line) => Number(line.trim().split(/\s+/)[2]) / 1024);
  return Math.max(0, ...sizes);
}

// No frame for 400 ms after the last one: the drawing has ended.
const drawn = (state) => state != null && state.end !== null && state.now - state.end > 400;

// %% one page ----
async function measure(dir, file) {
  const { targetId } = await send("Target.createTarget", { url: "about:blank" });
  const { sessionId } = await send("Target.attachToTarget", { targetId, flatten: true });
  const page = (method, params) => send(method, params, sessionId);
  await page("Page.enable");
  await page("Performance.enable");
  await page("Page.addScriptToEvaluateOnNewDocument", { source: probe });
  let memory = 0;
  const sampler = setInterval(() => {
    memory = Math.max(memory, rendererMemory());
  }, 250);
  const evaluate = async (expression) =>
    (await page("Runtime.evaluate", { expression, returnByValue: true, awaitPromise: true })).result
      .value;
  const began = Date.now();
  let state = null;
  try {
    await page("Page.navigate", { url: pathToFileURL(join(dir, file)).href });
    // A question the page answers only between its tasks, so the last answer
    // before the limit tells whether the drawing ended.
    while (Date.now() - began < limit) {
      const answer = evaluate(
        "window.bench && ({...bench, now: performance.now(), charts: !!window.echarts})",
      );
      const late = Symbol("late");
      const got = await Promise.race([answer, wait(limit - (Date.now() - began)).then(() => late)]);
      if (got === late) break;
      state = got ?? state;
      // Networks and maps draw without ECharts: the end is the end of the last
      // long task or of the load event.
      if (state?.start != null && !state.charts && state.busy > 0) state.end = state.busy;
      if (state && (drawn(state) || state.errors.length > 0)) break;
      await wait(100);
    }
    const done = drawn(state);
    const row = {
      build: state?.build,
      fit: state?.fit,
      drawn: done ? state.end - state.start : null,
      blocked: done ? state.blocked : null,
      page: done ? state.end : null,
      heap_mb: null,
      rss_mb: null,
      error: state?.errors[0] ?? (done ? "" : `not drawn in ${limit / 1000} s`),
    };
    if (done) {
      const { metrics } = await page("Performance.getMetrics");
      row.heap_mb = metrics.find((m) => m.name === "JSHeapUsedSize").value / 1e6;
      row.rss_mb = Math.max(memory, rendererMemory());
      if (flags.png) {
        const { data: image } = await page("Page.captureScreenshot", { format: "png" });
        const images = join(flags.png, basename(dir));
        mkdirSync(images, { recursive: true });
        writeFileSync(join(images, file.replace(".html", ".png")), image, "base64");
      }
    }
    return row;
  } finally {
    clearInterval(sampler);
    await Promise.race([send("Target.closeTarget", { targetId }), wait(5000)]);
  }
}

// %% all pages ----
const median = (values) => {
  const v = values.filter((x) => typeof x === "number").sort((a, b) => a - b);
  return v.length === 0 ? null : v[Math.floor((v.length - 1) / 2)];
};
const keys = ["build", "fit", "drawn", "blocked", "page", "heap_mb", "rss_mb"];
const [first] = dirs;
const order = existsSync(join(first, "r.csv"))
  ? readFileSync(join(first, "r.csv"), "utf8")
      .split("\n")
      .slice(1)
      .map((line) => `${line.split(",")[0].replaceAll('"', "")}.html`)
  : [];
const files = readdirSync(first)
  .filter((f) => f.endsWith(".html") && only.test(f))
  .sort((a, b) => order.indexOf(a) - order.indexOf(b));
const tables = new Map(dirs.map((dir) => [dir, [["case", ...keys, "error"].join(",")]]));
const heads = ["case".padEnd(28), "directory".padEnd(12), ...keys.map((k) => k.padStart(9))];
console.log(heads.join(""));
if (files.length > 0) await measure(first, files[0]);
for (const file of files) {
  const rows = new Map(dirs.map((dir) => [dir, []]));
  for (let i = 0; i < runs; i++) {
    for (const dir of i % 2 === 0 ? dirs : dirs.toReversed()) {
      const got = rows.get(dir);
      // A case past the limit, or slow, is measured once in its directory.
      if (got.length > 0 && (got[0].error || got[0].page > 5000)) continue;
      got.push(await measure(dir, file));
    }
  }
  const name = file.replace(".html", "");
  const cell = (v) => (v === null ? "-" : v < 10 ? v.toFixed(1) : v.toFixed(0));
  for (const [dir, got] of rows) {
    const row = Object.fromEntries(keys.map((k) => [k, median(got.map((r) => r[k]))]));
    const error = got.map((r) => r.error).find(Boolean) ?? "";
    const label = [name.padEnd(28), basename(dir).slice(0, 11).padEnd(12)];
    console.log([...label, ...keys.map((k) => cell(row[k]).padStart(9)), " ", error].join(""));
    tables.get(dir).push([name, ...keys.map((k) => row[k] ?? ""), JSON.stringify(error)].join(","));
  }
}
for (const [dir, lines] of tables) writeFileSync(join(dir, "browser.csv"), `${lines.join("\n")}\n`);
process.exit(0);
