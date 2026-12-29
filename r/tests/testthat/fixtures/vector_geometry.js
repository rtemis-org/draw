const assert = require('node:assert/strict');
const fs = require('node:fs');
const path = require('node:path');
const root = process.argv[2];
const v = require(path.join(root, 'node/vector.js'));
const builders = require(path.join(root, 'htmlwidgets/lib/draw/rtemis-draw-builders.js'));
const graphDeps = require(path.join(root, 'node/graph-deps.js'));
const mapDeps = require(path.join(root, 'node/map-deps.js'));
const theme = require(path.join(root, 'htmlwidgets/lib/draw/vector_theme.js'));
assert.equal(theme.isDark('#181818'), true);
assert.equal(theme.isDark('#fff'), false);
assert.equal(theme.escape('<A & "B">'), '&lt;A &amp; &quot;B&quot;&gt;');
const model = {nodes:[{id:'A',value:2},{id:'B',value:1},{id:'C',value:3}],edges:[{source:'A',target:'B',weight:1,sign:1},{source:'B',target:'C',weight:0.5,sign:-1}]};
for (const layout of ['force','circular','circlepack','random']) {
  const x={model,config:{layout,color_by_group:true,palette:['#123456','#abcdef']},width:800,height:600};
  const a=v.graphGeometry(x), b=v.graphGeometry(x);
  assert.deepEqual(a,b,layout+' is deterministic');
  assert.equal(a.nodes.length,3); assert.equal(a.edges.length,2);
  assert(a.nodes.every(n=>Number.isFinite(n.x)&&Number.isFinite(n.y)&&n.size>0));
  const g=builders.buildNetworkGraph(model,x.config,graphDeps);
  const n=builders.networkReducers(g,x.config).nodeReducer('A',g.getNodeAttributes('A'));
  assert.equal(n.labelPosition,a.nodes[0].labelPosition); assert.equal(n.size,a.nodes[0].size); assert.equal(n.color,a.nodes[0].color);
  assert(!/<image|NaN|Infinity/.test(v.graphSVG(x)));
}
// The network starts below a title at a side, and fills the page under one at a free place.
const spread = x => { const y=v.graphGeometry(x).nodes.map(n=>n.y); return [Math.min(...y),Math.max(...y)]; };
const page = {model,config:{layout:'circular'},width:800,height:600};
const [bareTop,bareBottom] = spread(page), [top,bottom] = spread({...page,title:'T'});
assert(Math.abs(bareTop-30)<1e-3 && Math.abs(top-64)<1e-3);
assert(Math.abs(bottom-bareBottom)<1e-3);
const free = {...page,title:'T',theme:{title_coordinates:[0,1],palette:['#123456']}};
assert.deepEqual(theme.resolve(free.theme).title('T').place,[0,1]);
assert.deepEqual(spread(free),[bareTop,bareBottom]);
// The title takes its type from the theme, and the network starts lower under a larger one.
const large_title = {...page,title:'A & B',theme:{palette:['#123456'],title_font_size:40,title_font_weight:400,title_color:'#d62728',title_position:'right'}};
assert.match(v.graphSVG(large_title), /<text x="792" y="50" text-anchor="end" font-size="40" font-weight="400" fill="#d62728">A &amp; B<\/text>/);
assert.match(v.graphSVG({...page,title:'T'}), /<text x="8" y="25.85" text-anchor="start" font-size="17" font-weight="700" fill="#1a1a1a">T<\/text>/);
assert(Math.abs(spread(large_title)[0]-96)<1e-3);
const loop = v.graphSVG({model:{nodes:[{id:'A'}],edges:[{source:'A',target:'A'}]},config:{},width:800,height:600});
assert.match(loop, /d="M[^"]+C/);
for (const [raw,res,id] of [['CA','state','06'],['California','state','06'],[1001,'county','01001'],['US','country','USA']]) assert.equal(builders.normalizeLocation(raw,res),id);
for (const classification of ['quantile','equal','jenks']) {
  const scale=builders.buildChoroplethScale([1,2,3,4,5,6,7,8,9,10,null],{classification,colormap:'viridis',num_classes:3},{},mapDeps.chromatic);
  assert.equal(builders.choroplethColor(scale,null),scale.missingColor);
  scale.thresholds.forEach((t,i)=>assert.equal(builders.choroplethColor(scale,t),scale.colors[i+1]));
}
for (const [resolution,file,object] of [['country','countries.topo.json','countries'],['state','us-10m.topo.json','states'],['county','us-10m.topo.json','counties']]) {
  const geo={topojson:fs.readFileSync(path.join(root,'htmlwidgets/lib/geo',file),'utf8'),object};
  const x={geo,model:{resolution,rows:[{location:resolution==='country'?'US':resolution==='state'?'CA':'01001',value:2}],valueLabel:'Rate'},config:{},width:800,height:600};
  const regions=builders.mapFeatures(JSON.parse(geo.topojson),resolution,mapDeps.topojsonFeature);
  assert.equal(builders.joinChoropleth(x.model,regions.ids).matched,1);
  assert(regions.features.features.length>40);
  const svg=v.mapSVG(x);
  assert(svg.includes('data-region-id=')); assert(!/<image|NaN|Infinity/.test(svg));
}
const camera=v.mapCamera({width:800,height:800});
assert.equal(camera.world,800); assert.equal(camera.cy,0.5);
// A narrow export opens in the view of the widget, which holds the contiguous states.
const narrow=v.mapCamera({width:420,height:320,model:{resolution:'state'}});
assert(Math.abs(narrow.world-512*2**builders.choroplethView('state',420,320).zoom)<1e-6);
assert(narrow.world<v.mapCamera({width:800,height:600,model:{resolution:'state'}}).world);
// The legend covers no state: a row under the map of a narrow export, wrapped
// inside its width, and the corner of a wide one.
const states={geo:{topojson:fs.readFileSync(path.join(root,'htmlwidgets/lib/geo/us-10m.topo.json'),'utf8')},title:'T',
  model:{resolution:'state',rows:[{location:'CA',value:1},{location:'TX',value:2}],valueLabel:'Rate'},config:{}};
const small=v.mapSVG({...states,width:420,height:320}), large=v.mapSVG({...states,width:720,height:420});
assert.match(small,/height="253\.\d+"\/><\/clipPath><\/defs><g transform="translate\(0,34\)"/);
assert(!small.includes('rx="6"')); assert(large.includes('rx="6"'));
// The map takes the height below its title, and all of it without a title at a side.
const viewport=svg=>svg.match(/height="([\d.]+)"\/><\/clipPath><\/defs><g transform="translate\(0,([\d.]+)\)"/).slice(1).map(Number);
assert.deepEqual(viewport(large),[386,34]);
for (const x of [{title:null},{theme:{scheme:'light',bg_color:'#ffffff',fg_color:'#000000',title_coordinates:[0.5,0.5]}},{config:{show_legend:false},title:null}])
  assert.deepEqual(viewport(v.mapSVG({...states,...x,width:720,height:420})),[420,0]);
assert.deepEqual(viewport(v.mapSVG({...states,config:{show_legend:false},width:720,height:420})),[386,34]);
// Hawaii stands in the export as an inset alone.
const hawaii=config=>v.mapSVG({...states,config,width:720,height:420}).match(/<path[^>]*data-region-id="15"[^>]*>/)[0];
const firstX=path=>Number(path.match(/ d="M(-?[\d.]+)/)[1]);
assert(firstX(hawaii({}))<0); assert(firstX(hawaii({show_insets:true}))>0);
console.log('Vector contracts passed');
