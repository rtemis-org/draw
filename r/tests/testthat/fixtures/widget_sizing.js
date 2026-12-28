// Execute the real browser binding with a minimal DOM to verify that chart
// geometry follows the element's content box and the host's height.
const assert = require('node:assert/strict');
const fs = require('node:fs');
const path = require('node:path');
const vm = require('node:vm');
const source = fs.readFileSync(process.argv[2], 'utf8');
const directory = path.join(path.dirname(process.argv[2]), 'lib/draw');
const panels = require(path.join(directory, 'panels.js'));

function mount(element, fail = () => {}) {
  const inits = [], resizes = [], options = [], events = [], handlers = {};
  class Surface {
    painter = {getRenderedCanvas() {}};
    on() {}
    off() {}
    flush() {events.push('paint');}
  }
  const zr = new Surface();
  const chart = {
    // ECharts paints at the end of setOption().
    setOption(option) {options.push(option); zr.flush();}, dispose() {events.push('dispose');},
    on(type, handler) {handlers[type] = handler;},
    resize(size) {resizes.push(size);}, getWidth: () => element.clientWidth,
    getHeight: () => resizes.at(-1)?.height ?? inits[0].height,
    getZr: () => zr,
    getDom: () => element, convertToPixel: () => [0, 0],
    getModel: () => ({getComponent: () => null}),
  };
  class Observer {observe() {} disconnect() {}}
  const body = {style: {}, classList: {contains: () => false}, children: []};
  const context = {
    document: {body, documentElement: {style: {}}, createElement: () => ({style: {}})},
    window: {MutationObserver: Observer}, MutationObserver: Observer,
    HTMLWidgets: {widget(definition) {context.definition = definition;}},
    AbortController,
    console: {error(...args) {events.push(['error', ...args]);}},
    rtemisA3: {fit() {}},
    rtemisPanels: {...panels, fitAxes() {}, fitHeatmap() {}, positionLegend() {},
      centerVisualMaps() {}, fitGantt() {}, fitEndpointLabels() {}, fitChart() { events.push('fit'); fail(); zr.flush(); return {}; }},
    echarts: {registerTheme() {}, init(_, __, size) {inits.push(size); return chart;}},
  };
  vm.createContext(context);
  vm.runInContext(fs.readFileSync(path.join(directory, 'theme_watch.js'), 'utf8'), context);
  vm.runInContext(source, context);
  vm.runInContext(fs.readFileSync(path.join(directory, 'panel_widget.js'), 'utf8'), context);
  return {context, inits, resizes, options, events, handlers};
}

const element = (style, clientWidth) => ({style, clientWidth, parentElement: {style: {}},
  isConnected: true, children: [], replaceChildren() {this.children = [];},
  appendChild(child) {this.children.push(child);},
  removeChild(child) {this.children.splice(this.children.indexOf(child), 1);},
  addEventListener() {}});

// A fixed pixel width inside a full-width htmlwidgets container.
{
  const el = element({width: '900px', height: '500px'}, 900);
  const {context, inits, resizes} = mount(el);
  const widget = context.definition.factory(el, 1100, 500);
  widget.renderValue({option: {}});
  assert.equal(inits[0].width, 900);
  widget.resize(1300, 500);
  assert.equal(resizes.at(-1).width, 900);
}

// An element without a measured box falls back to the reported dimensions.
{
  const el = element({}, 0);
  const {context, inits, resizes} = mount(el);
  const widget = context.definition.factory(el, 1100, 500);
  widget.renderValue({option: {}});
  assert.equal(inits[0].width, 1100);
  widget.resize(700, 500);
  assert.equal(resizes.at(-1).width, 700);
}

const aspect = () => ({option: {grid: {left: 60, right: 40, top: 20, bottom: 60}},
  aspect: {ratio: 1, leftPx: 60, rightPx: 40, topPx: 20, botPx: 60}});

// An aspect chart in a filled host keeps the host height and fits the grid.
{
  const el = element({width: '100%', height: '100%'}, 1100);
  const {context, inits, resizes} = mount(el);
  const payload = aspect();
  const widget = context.definition.factory(el, 1100, 700);
  widget.renderValue(payload);
  assert.equal(el.style.height, '100%');
  assert.equal(inits[0].height, 700);
  assert.ok(payload.option.grid.height <= 700 - 20 - 60);
  assert.equal(payload.option.grid.width, payload.option.grid.height);
  widget.resize(1100, 400);
  assert.equal(el.style.height, '100%');
  assert.equal(resizes.at(-1).height, 400);
  assert.ok(payload.option.grid.height <= 400 - 20 - 60);
}

// An aspect chart in a document grows with the width instead.
{
  const el = element({width: '100%', height: '500px'}, 1100);
  const {context, inits} = mount(el);
  const payload = aspect();
  context.definition.factory(el, 1100, 500).renderValue(payload);
  assert.equal(el.style.height, '1080px');
  assert.equal(inits[0].height, 1080);
}

// A square-cell heatmap in a filled host keeps the host height.
{
  const el = element({width: '100%', height: '100%'}, 1100);
  const {context, inits} = mount(el);
  const payload = {option: {}, squareCells: {nRows: 150, nCols: 4, leftPx: 60, rightPx: 40,
    topPx: 20, botPx: 20}};
  Object.assign(payload, payload.squareCells);
  context.definition.factory(el, 1100, 700).renderValue(payload);
  assert.equal(el.style.height, '100%');
  assert.equal(inits[0].height, 700);
}

// In a document the cells take the height that the fit returns, also at a new width.
{
  const el = element({width: '100%', height: '500px'}, 1100);
  const {context} = mount(el);
  const fits = [];
  context.rtemisPanels.fitChart = (_, __, ___, bounded) => {
    fits.push(bounded);
    return {height: 800 - 100 * fits.length};
  };
  const widget = context.definition.factory(el, 1100, 500);
  widget.renderValue({option: {}, squareCells: true});
  assert.equal(el.style.height, '700px');
  widget.resize(600, 500);
  assert.equal(el.style.height, '600px');
  assert.deepEqual(fits, [false, false]);
}

// The first paint waits for the fit, which paints as before.
{
  const el = element({width: '100%', height: '500px'}, 1100);
  const {context, events} = mount(el);
  context.definition.factory(el, 1100, 500).renderValue({option: {}});
  assert.deepEqual(events, ['fit', 'paint']);
}

// The toolbox's reset draws the option as it was before the fit, so it is fitted
// again; a zoom keeps the layout.
{
  const el = element({width: '100%', height: '500px'}, 1100);
  const {context, events, handlers} = mount(el);
  context.definition.factory(el, 1100, 500).renderValue({option: {toolbox: {}}});
  events.length = 0;
  handlers.datazoom();
  assert.deepEqual(events, []);
  handlers.restore();
  assert.deepEqual(events, ['fit', 'paint']);
}

// The listeners of a chart end with it.
{
  const el = element({width: '100%', height: '500px'}, 1100);
  const live = new Set();
  el.addEventListener = (type, handler, {signal}) => {
    live.add(handler);
    signal.addEventListener('abort', () => live.delete(handler));
  };
  const {context, events} = mount(el);
  const widget = context.definition.factory(el, 1100, 500);
  widget.renderValue({option: {}});
  const first = live.size;
  assert.ok(first > 0);
  widget.renderValue({option: {}});
  assert.equal(live.size, first);
  assert.ok(events.includes('dispose'));
  widget.dispose();
  assert.equal(live.size, 0);
}

// A failure stays in its element as text, so the page's loop reaches the next
// widget, and the next size draws the chart again.
{
  const el = element({width: '100%', height: '500px'}, 1100);
  let failing = true;
  const {context, inits} = mount(el, () => {
    if (failing) throw new Error('no room for <b>cells</b>');
  });
  const widget = context.definition.factory(el, 1100, 500);
  widget.renderValue({option: {}});
  assert.equal(el.children.length, 1);
  assert.equal(el.children[0].textContent, 'Chart error: no room for <b>cells</b>');
  assert.equal(widget.getChart(), null);
  failing = false;
  widget.resize(1100, 600);
  assert.equal(el.children.length, 0);
  assert.equal(inits.length, 2);
  assert.ok(widget.getChart());
}

// An element without a width, as in a hidden tab, draws when it is shown.
{
  const el = element({width: '100%', height: '500px'}, 0);
  const {context, inits, events} = mount(el);
  const widget = context.definition.factory(el, 0, 0);
  widget.renderValue({option: {}});
  widget.resize(0, 0);
  assert.equal(inits.length, 0);
  el.clientWidth = 900;
  widget.resize(900, 500);
  assert.deepEqual([inits.length, inits[0].width, inits[0].height], [1, 900, 500]);
  assert.deepEqual(events, ['fit', 'paint']);
}

// A reset after a resize keeps the grid box of the present width.
{
  const el = element({width: '100%', height: '100%'}, 800);
  const {context, options, handlers} = mount(el);
  const payload = aspect();
  payload.option.toolbox = {};
  const widget = context.definition.factory(el, 800, 600);
  widget.renderValue(payload);
  el.clientWidth = 400;
  widget.resize(400, 300);
  const box = {...payload.option.grid};
  assert.ok(box.width <= 300);
  options.length = 0;
  handlers.restore();
  assert.deepEqual({...options.at(-1).grid}, box);
}

// Panels without a width, or too small for their cells, leave the page to the
// later widgets, and are drawn at the first size that holds them.
{
  const el = element({width: '100%', height: '500px'}, 0);
  el.clientHeight = 0;
  const {context, inits, resizes} = mount(el);
  const widget = context.definition.factory(el, 0, 0);
  widget.renderValue({panels: [{option: {}}, {option: {}}], layout: {ncol: 2, gap: 12, padding: 0}});
  widget.resize(0, 0);
  assert.deepEqual([inits.length, el.children.length], [0, 0]);
  Object.assign(el, {clientWidth: 5, clientHeight: 400});
  widget.resize(5, 400);
  assert.match(el.children[0].textContent, /^Chart error: Increase figure dimensions/);
  el.clientWidth = 900;
  widget.resize(900, 400);
  assert.deepEqual([inits.length, el.children.length], [2, 2]);
  el.clientWidth = 700;
  widget.resize(700, 400);
  assert.deepEqual([inits.length, resizes.length], [2, 2]);
}

console.log('Widget content box and host height sizing passed');
