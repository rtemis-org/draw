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
// The panel's size, which its map container takes over.
const panel = {width: 420, height: 320};
const element = () => ({
  style: {setProperty() {}}, offsetTop: 0, offsetHeight: 0, children: [], appendChild(child) {this.children.push(child);},
  get clientWidth() {return panel.width;}, get clientHeight() {return panel.height;},
});
const context = {
  document: {createElement: element, body: {classList: {contains: () => false}}},
  HTMLWidgets: {widget(definition) {context.definition = definition;}},
  ResizeObserver, console, Map, String,
};
context.window = context;
context.RtemisDraw = builders;
context.RtemisMap = {maplibregl: {Map: Map_}, topojsonFeature: () => ({type: 'FeatureCollection', features: [{id: '06', geometry: {type: 'Polygon', coordinates: []}}]}), chromatic: new Proxy({}, {get: () => () => '#336699'})};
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
// The binding hands the config to the function that places the insets.
let configured;
context.RtemisDraw = {...builders, mapFeatures: (...of) => {configured = of[3]; return builders.mapFeatures(...of);}};
const widget = context.definition.factory(el, 420, 320);
widget.renderValue(payload);
assert.equal(configured, payload.config);
same(maps[0].options, view(420, 320));

// A narrower panel, after a move without an event, which is not of the reader.
maps[0].handlers.movestart({});
panel.width = 300;
resized();
same(maps[0].jumps.at(-1), view(300, 320));
assert(view(300, 320).zoom < view(420, 320).zoom);

// The reader moves the map: a new size and a new theme leave it there.
maps[0].handlers.movestart({originalEvent: {}});
panel.width = 700;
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

// With insets, the view holds their frames, which are a source and two layers
// of their own over the regions.
const inset = {...payload, config: {show_insets: true}};
widget.renderValue(inset);
const drawnMap = maps.at(-1), sources = {}, layers = [];
same(drawnMap.options, builders.choroplethView('state', 700, 320, inset.config));
assert(drawnMap.options.zoom < view(700, 320).zoom);
Object.assign(drawnMap, {
  addSource: (id, source) => {sources[id] = source.data;},
  addLayer: layer => layers.push(layer),
});
drawnMap.handlers.load();
assert.deepEqual(layers.map(layer => layer.source), ['regions', 'regions', 'insets', 'insets']);
assert.deepEqual(sources.insets.features.map(f => f.properties.label).filter(Boolean), ['Alaska\n1/2 scale', 'Hawaii']);
widget.renderValue(payload);

// A map begins below its title, of one line or of two, and fills the panel without one.
const container = el.children[0], title = el.children[3];
assert.equal(container.style.inset, '0px 0px 0px');
widget.renderValue({...payload, title: 'T'});
assert.equal(container.style.inset, '34px 0px 0px');
Object.assign(title, {offsetTop: 6, offsetHeight: 40});
resized();
assert.equal(container.style.inset, '46px 0px 0px');
Object.assign(title, {offsetTop: 0, offsetHeight: 0});

// A legend over a state becomes a row, and the map ends above it.
const legend = el.children[1];
Object.assign(legend, {offsetLeft: 180, offsetTop: 90, offsetWidth: 108, offsetHeight: 34});
context.RtemisDraw = {...builders, coversRegion: () => true};
widget.renderValue({...payload, title: 'T', model: {...payload.model, rows: [{location: 'CA', value: 1}]}});
assert.equal(legend.style.display, 'flex');
assert.deepEqual([container.style.inset, container.style.bottom], ['34px 0px 0px', '50px']);
console.log('Map view checks passed');
