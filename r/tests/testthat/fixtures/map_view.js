// Execute the map's browser binding with a stub of MapLibre and a minimal DOM:
// the map opens in the view of its panel, and a new size fits it again until
// the reader moves it.
const assert = require('node:assert/strict');
const fs = require('node:fs');
const path = require('node:path');
const vm = require('node:vm');
const root = process.argv[2];
const widgets = path.join(root, 'htmlwidgets');
const builders = require(path.join(widgets, 'lib/draw/rtemis-draw-builders.js'));

const maps = [];
class Map_ {
  handlers = {};
  jumps = [];
  constructor(options) {this.options = options; maps.push(this);}
  on(type, layer, handler) {this.handlers[type] = handler ?? layer;}
  resize() {}
  remove() {}
  jumpTo(view) {this.jumps.push(view);}
  getCenter() {return this.center;}
  getZoom() {return this.zoom;}
}
let resized, themeChanged, isDark = false;
class ResizeObserver {
  constructor(callback) {resized = callback;}
  observe() {}
  disconnect() {}
}
const element = () => ({style: {}, appendChild() {}, clientWidth: 420, clientHeight: 320});
const context = {
  document: {createElement: element, body: {classList: {contains: () => false}}},
  HTMLWidgets: {widget(definition) {context.definition = definition;}},
  ResizeObserver, console, Map, String,
};
context.window = context;
context.RtemisDraw = builders;
context.RtemisMap = {maplibregl: {Map: Map_}, topojsonFeature: () => ({type: 'FeatureCollection', features: []}), chromatic: new Proxy({}, {get: () => () => '#336699'})};
context.RtemisThemeWatch = {isDark: () => isDark, watch(_, change) {themeChanged = change;}};
vm.createContext(context);
vm.runInContext(fs.readFileSync(path.join(widgets, 'lib/draw/vector_theme.js'), 'utf8'), context);
vm.runInContext(fs.readFileSync(path.join(widgets, 'rtemis-map.js'), 'utf8'), context);

const view = (width, height) => builders.choroplethView('state', width, height);
const same = (actual, expected) => assert.deepEqual(
  JSON.parse(JSON.stringify({center: actual.center, zoom: actual.zoom})), expected);
const el = element();
const theme = builders.lightThemeTokens({}), themeDark = builders.darkThemeTokens({});
const payload = {
  model: {resolution: 'state', rows: []}, config: {}, autoTheme: true, theme, themeDark,
  geo: {topojson: JSON.stringify({objects: {states: {}}}), object: 'states'},
};
const widget = context.definition.factory(el, 420, 320);
widget.renderValue(payload);
same(maps[0].options, view(420, 320));

// A narrower panel, after a move without an event, which is not of the reader.
maps[0].handlers.movestart({});
el.clientWidth = 300;
resized();
same(maps[0].jumps.at(-1), view(300, 320));
assert(view(300, 320).zoom < view(420, 320).zoom);

// The reader moves the map: a new size and a new theme leave it there.
maps[0].handlers.movestart({originalEvent: {}});
el.clientWidth = 700;
resized();
assert.equal(maps[0].jumps.length, 1);
Object.assign(maps[0], {center: [-120, 40], zoom: 5});
isDark = true;
themeChanged();
same(maps[1].options, {center: [-120, 40], zoom: 5});
resized();
assert.equal(maps[1].jumps.length, 0);

// A new payload starts from the view of the panel.
widget.renderValue(payload);
same(maps[2].options, view(700, 320));
resized();
assert.equal(maps[2].jumps.length, 1);
console.log('Map view checks passed');
