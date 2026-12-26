// Reproduce htmlwidgets reporting the viewport size for a narrower host.
const assert = require('node:assert/strict');
const fs = require('node:fs');
const vm = require('node:vm');
const path = require('node:path');
const directory = process.argv[2];
const chartSizes = [];
const host = {clientWidth: 900, clientHeight: 420, style: {},
  children: [], replaceChildren() {this.children = [];},
  appendChild(child) {this.children.push(child);}};
const context = {
  document: {createElement() {return {style: {}};}},
  rtemisDrawSurface: () => ({paint() {}, restore() {}}),
  rtemisDrawIsDarkMode: () => false,
  rtemisDrawGuard: () => ({run(step) {step();}, clear() {}}),
  rtemisPanels: require(path.join(directory, 'panels.js')),
  rtemisDrawFactory(element, width, height, bounded) {
    assert.equal(bounded, true);
    const state = {width, height};
    chartSizes.push(state);
    return {renderValue() {}, dispose() {}, resize(w,h) {state.width=w;state.height=h;}};
  }
};
context.AbortController = AbortController;
vm.createContext(context);
vm.runInContext(fs.readFileSync(path.join(directory, 'panel_widget.js'), 'utf8'), context);
const figure = context.rtemisPanelFactory(host, 1450, 1000);
figure.renderValue({panels: [{},{}], layout: {ncol: 2, gap: 20, padding: 10}});
assert.deepEqual(chartSizes, [{width:430,height:400},{width:430,height:400}]);
assert.equal(host.children[1].style.left, '460px');
host.clientWidth = 700; host.clientHeight = 360;
figure.resize(1450,1000);
assert.deepEqual(chartSizes, [{width:330,height:340},{width:330,height:340}]);
assert.equal(host.children[1].style.left, '360px');
const background = context.rtemisPanels.background;
assert.equal(background({panels:[{option:{},autoTheme:true,theme:{bg_color:'#fff'},themeDark:{bg_color:'#181818'}}]},true),'#181818');
assert.equal(background({panels:[{option:{backgroundColor:'#123456'},theme:{bg_color:'#fff'}}]}),'#123456');
assert.equal(background({panels:[{option:{backgroundColor:{type:'linear',colorStops:[]}}}]}),'transparent');
assert.equal(background({panels:[{option:{},theme:{bg_color:'#fff'}},{option:{},theme:{bg_color:'#181818'}}]}),'transparent');
console.log('Host geometry passed');
