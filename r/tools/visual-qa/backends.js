window.__qaErrors=[];
window.addEventListener('error',e=>window.__qaErrors.push(e.message));
window.backendQA={
  el(){return document.querySelector('.rtemis-graph,.rtemis-map');},
  renderer(){const el=this.el();return el && window.HTMLWidgets?.find('#'+el.id)?.getRenderer?.();},
  isMap(){return this.el()?.classList.contains('rtemis-map');},
  ready(){const r=this.renderer();return !!r && (this.isMap()?r.loaded() && !!r.getSource('regions'):r.getGraph().order>0);},
  scene(){const r=this.renderer(),rect=this.el().getBoundingClientRect();
    if(this.isMap())return {width:rect.width,height:rect.height,count:r.queryRenderedFeatures({layers:['regions-fill']}).length,zoom:r.getZoom(),center:r.getCenter(),errors:window.__qaErrors};
    // The surface of a network begins below its title.
    const above=r.getContainer().getBoundingClientRect().top-rect.top;
    const nodes={};r.getGraph().forEachNode((id,a)=>{const {x,y}=r.graphToViewport(a);nodes[id]={x,y:y+above};});
    return {width:rect.width,height:rect.height,count:r.getGraph().order,nodes,errors:window.__qaErrors};
  },
  hoverPoint(){const r=this.renderer(),rect=(this.isMap()?this.el():r.getContainer()).getBoundingClientRect();let p;
    if(this.isMap()) {
      // Search actual visible geometry, including world/county maps at narrow widths.
      outer:for(let y=80;y<rect.height-80;y+=15)for(let x=40;x<rect.width-180;x+=15){
        const features=r.queryRenderedFeatures([x,y],{layers:['regions-fill']});
        if(features.length){p={x,y};break outer;}
      }
      if(!p)throw new Error('No visible region hover target');
    } else { const graph=r.getGraph();p=r.graphToViewport(graph.getNodeAttributes(graph.nodes()[1])); }
    return {x:rect.x+p.x,y:rect.y+p.y};
  },
  tooltip(){const el=this.el();return [...el.children].filter(e=>e.style.pointerEvents==='none'&&getComputedStyle(e).display!=='none'&&e.innerText).map(e=>e.innerText).filter(t=>!t.includes('Trait network')).join('\n');},
  // The edges of a network's title and of the surface it is drawn on, from the widget's upper left corner.
  title(text){const el=this.el(),from=el.getBoundingClientRect();
    const edges=e=>{const box=e.getBoundingClientRect();return {left:box.left-from.left,right:box.right-from.left,top:box.top-from.top,bottom:box.bottom-from.top};};
    return {title:edges([...el.children].find(e=>e.textContent===text)),surface:edges(this.renderer().getContainer())};
  },
  zoom(){const r=this.renderer();return this.isMap()?r.getZoom():r.getCamera().getState().ratio;}
};
