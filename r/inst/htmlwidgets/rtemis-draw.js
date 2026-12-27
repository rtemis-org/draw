// Kept as a global because panel_widget.js calls it; detection lives in
// lib/draw/theme_watch.js, shared with the Sigma.js and MapLibre bindings.
function rtemisDrawIsDarkMode() {
  return RtemisThemeWatch.isDark();
}

// Own only a standalone widget document; embedded reports retain page CSS.
// Record every changed style so replacing/detaching a widget restores its host.
function rtemisDrawSurface(el, bounded = false) {
  const saved = new Map();
  const paintElement = (element, color) => {
    if (!saved.has(element)) saved.set(element, element.style.backgroundColor);
    element.style.backgroundColor = color;
  };
  // vscode-R embeds saved head metadata beside the widget in #webview-content.
  const isSoleContent = (container, child) =>
    Array.from(container.children).every(node => node === child ||
      ["SCRIPT", "STYLE", "LINK", "META", "TITLE"].includes(node.tagName));
  return {
    paint(color) {
      paintElement(el, color);
      const host = el.parentElement;
      if (!host || bounded || host === document.body || host === document.documentElement) return;
      paintElement(host, color);
      let pageHost = host;
      if (host.parentElement?.id === "webview-content" && isSoleContent(host.parentElement, host)) {
        pageHost = host.parentElement;
      }
      if (host.id === "htmlwidget_container" && pageHost.parentElement === document.body &&
          host.children.length === 1 && isSoleContent(document.body, pageHost)) {
        paintElement(document.documentElement, color);
        paintElement(document.body, color);
      }
    },
    restore() {
      saved.forEach((color, element) => {element.style.backgroundColor = color;});
      saved.clear();
    }
  };
}

// The custom-series renderers of the charts @rtemis/draw builds (the
// boxplot's), registered once with the page's ECharts.
if (typeof RtemisDraw !== 'undefined' && typeof echarts !== 'undefined') {
  RtemisDraw.registerRenderers(echarts);
}

// The theme tokens a builder reads at build time: the neutral color of
// reference lines and the A3 annotation colors.
function themeAppearance(theme) {
  if (!theme) return {};
  return {
    ...(typeof theme.neutral_color === 'string' ? {neutral: theme.neutral_color} : {}),
    ...(theme.a3 && typeof theme.a3 === 'object' ? {a3: theme.a3} : {}),
  };
}

// Build the ECharts option of a payload that carries a build request, with the
// @rtemis/draw builders (rtemis-draw-builders.js), for the current color
// scheme. The A3 surface hints come from the same package; flags set in R
// (autoHeight, autoGrid) take precedence. A grid set in R replaces the built
// margins, and the request's layers follow the built series.
function rtemisDrawBuild(x, dark) {
  const request = x.build;
  const builder = RtemisDraw.builders[request.type];
  if (!builder) throw new Error(`No @rtemis/draw builder for chart type '${request.type}'.`);
  const data = typeof request.data === 'string' ? JSON.parse(request.data) : request.data;
  // The background of the theme document the widget applies, which a
  // treemap's and a sunburst's borders take.
  const theme = x.autoTheme && dark ? x.themeDark : x.theme;
  const background = theme && typeof theme.bg_color === 'string' ? theme.bg_color : undefined;
  // An explicit theme states the scheme the builder draws in; the automatic
  // theme follows the page.
  const scheme = !x.autoTheme && theme ? theme.scheme === 'dark' : dark;
  const appearance = {
    ...request.appearance,
    dark: scheme,
    ...(background ? {background} : {}),
    ...themeAppearance(theme),
  };
  const option = {...builder(data, request.config, appearance)};
  // The builders leave the background to the host; the widget paints the theme's.
  delete option.backgroundColor;
  if (request.appearance?.grid) option.grid = {...option.grid, ...request.appearance.grid};
  // Layers added in R (draw_add_fit(), draw_annotate()) follow every build.
  x.option = RtemisDraw.appendLayers(option, request.layers);
  x.builtDark = dark;
  if (request.type === 'a3') {
    x.a3 = {...RtemisDraw.a3SurfaceHints(data, request.config, appearance), ...x.a3};
  }
  // The package places the scatter chart's color scale and size key.
  if (request.type === 'scatter') x.fitKeys = true;
  // The package lays out the heatmap's cells; the widget fits them square.
  if (request.type === 'heatmap') Object.assign(x, RtemisDraw.heatmapHints(data, request.config));
  const aspect = RtemisDraw.aspectHints[request.type]?.(option, request.config);
  if (aspect) x.aspect = aspect;
}

// Runs the steps of a widget. A failure stays in its element: htmlwidgets
// renders the widgets of a page in one loop, so an error thrown there would
// leave every later widget undrawn. The message takes the place of the chart,
// which `discard` removes; it holds text of the data and is written as text.
function rtemisDrawGuard(el, discard) {
  let notice = null;
  const clear = () => {
    if (notice) el.removeChild(notice);
    notice = null;
  };
  return {
    clear,
    run(step) {
      try {
        step();
      } catch (error) {
        console.error("rtemis-draw:", error);
        discard();
        clear();
        notice = document.createElement("pre");
        notice.style.cssText = "margin:0;padding:12px;white-space:pre-wrap;font-size:12px;" +
          "color:#e45756;";
        notice.textContent = `Chart error: ${error?.message ?? error}`;
        el.appendChild(notice);
      }
    }
  };
}

function rtemisDrawFactory(el, width, height, bounded = false, onBackground = () => {}) {
    let currentWidth = width;
    let currentHeight = height;
    let chart = null;
    let currentPayload = null;
    let renderedDark = null;
    let currentTheme = null;
    let injectedVisualMapColor = false;
    const surface = rtemisDrawSurface(el, bounded);
    // A host that owns the height clips or crops anything taller than itself:
    // panel cells, and the percentage height of a filled viewer or browser.
    const hostOwnsHeight = bounded || el.style.height === '100%';

    // ECharts consumes every wheel event over a chart with an inside dataZoom,
    // including events without the modifier key it zooms on, and pans on a
    // one-finger touch drag. When every inside dataZoom zooms on Shift+wheel
    // only, page gestures stop at this element in the capture phase, before
    // they reach ECharts, and their default action scrolls the page:
    // - a wheel event without Shift;
    // - a one-finger touch drag, unless it starts on a slider or box zoom is
    //   active. Taps still show tooltips and two-finger pinches still zoom.
    let pageGestures = false;
    let boxZoomActive = false;
    let touchScrolls = false;
    const shiftWheelOnly = (option) => {
      const zooms = [].concat(option?.dataZoom || []).filter((z) => z?.type === "inside");
      const roams = option?.geo || [].concat(option?.series || []).some((s) => s?.roam);
      return zooms.length > 0 && !roams && zooms.some((z) => z.zoomOnMouseWheel === "shift") &&
        zooms.every((z) => (z.zoomOnMouseWheel === "shift" || z.zoomOnMouseWheel === false) &&
          !z.moveOnMouseWheel);
    };
    const onSlider = (touch) => {
      if (!chart) return false;
      const rect = el.getBoundingClientRect();
      const x = touch.clientX - rect.left, y = touch.clientY - rect.top;
      let hit = false;
      chart.getModel().eachComponent({ mainType: "dataZoom", subType: "slider" }, (model) => {
        const group = chart.getViewOfComponentModel(model)?.group;
        if (!group) return;
        const box = group.getBoundingRect().clone();
        box.applyTransform(group.getComputedTransform());
        if (box.contain(x, y)) hit = true;
      });
      return hit;
    };
    // The next chart of this element has listeners of its own: these end with
    // this chart, whose `pageGestures` they read.
    // Optional calls: the Node geometry fixtures pass element stubs without
    // addEventListener.
    const listeners = new AbortController();
    const { signal } = listeners;
    ["wheel", "mousewheel", "DOMMouseScroll"].forEach((type) => {
      el.addEventListener?.(type, (e) => {
        if (pageGestures && !e.shiftKey) e.stopPropagation();
      }, { capture: true, signal });
    });
    el.addEventListener?.("touchstart", (e) => {
      touchScrolls = pageGestures && !boxZoomActive && e.touches.length === 1 && !onSlider(e.touches[0]);
    }, { capture: true, passive: true, signal });
    el.addEventListener?.("touchmove", (e) => {
      if (touchScrolls && e.touches.length === 1) e.stopPropagation();
    }, { capture: true, passive: true, signal });
    // For square-cell heatmaps: compute the required height given a container
    // width, so that grid cells are perfectly square.
    const squareCellHeight = (x, containerWidth) => {
      const gridWidth = containerWidth - x.leftPx - x.rightPx;
      const cellPx = gridWidth / x.nCols;
      return Math.round(x.nRows * cellPx + x.topPx + x.botPx);
    };

    // For `aspect` charts: size the plotting grid from the measured container
    // width so that the grid keeps a fixed height:width ratio.
    //
    // R cannot compute this. Equal axis scaling (one data unit =
    // the same number of pixels on both axes) is a constraint on the *pixel*
    // geometry of the grid, ECharts has no option for it, and R does not know
    // how wide the container will be. So R sends the ratio it needs and the
    // padding the axis labels require, and the browser solves for the box.
    //
    // `widthPx` is the preferred grid width: the box stays that size wherever
    // there is room and shrinks to fit only when there is not, so a wide page
    // centers a fixed-size figure rather than inflating it to fill the column.
    const aspectBox = (a, containerWidth) => {
      const avail = containerWidth - a.leftPx - a.rightPx;
      const preferred = a.widthPx || avail;
      const gridWidth = Math.max(1, Math.min(preferred, avail));
      const gridHeight = gridWidth * a.ratio;
      return {
        gridWidth,
        gridHeight,
        height: Math.round(gridHeight + a.topPx + a.botPx)
      };
    };

    // ECharts accepts `visualMap` as a single component or an array of them.
    // Both post-processing steps below have to reach every one, so they iterate
    // this rather than assuming the single-component shape.
    const visualMaps = (option) => {
      const vm = option?.visualMap;
      if (!vm) return [];
      return Array.isArray(vm) ? vm : [vm];
    };

    const {run: guarded, clear: clearNotice} = rtemisDrawGuard(el, () => {
      chart?.dispose();
      chart = null;
    });

    const renderChart = (x) => {
      clearNotice();
      if (chart) {
        chart.dispose();
        chart = null;
      }

      let themeName = null;
      let themeObj = null;
      const dark = rtemisDrawIsDarkMode();
      // renderValue builds first so the aspect box is sized from the built
      // option; a change of scheme since then rebuilds and sizes it again.
      if (x.build && x.builtDark !== dark) {
        rtemisDrawBuild(x, dark);
        const aspectHeight = applyAspect(x, currentWidth);
        if (aspectHeight !== null) currentHeight = aspectHeight;
      }

      // The theme document (R's `Theme`), light or dark by the page when
      // automatic, projected to the ECharts theme object by @rtemis/draw.
      const themeDoc = x.autoTheme && dark ? x.themeDark : x.theme;
      if (themeDoc) themeObj = RtemisDraw.themeObject(themeDoc);
      renderedDark = dark;
      currentTheme = themeObj;
      // The package fits a confusion chart's square cells and strips.
      if (x.confusion) {
        if (!bounded) {
          currentHeight = RtemisDraw.confusionHeight(echarts, x, themeObj, currentWidth);
          el.style.height = `${currentHeight}px`;
        }
        RtemisDraw.fitConfusion(echarts, x, themeObj, currentWidth, currentHeight);
      }

      if (themeObj) {
        // Propagate the global theme text color to visualMap labels.
        // ECharts does not automatically inherit global textStyle into
        // visualMap.textStyle, so it is injected here before registering.
        // `injectedVisualMapColor` distinguishes a color written on an earlier
        // render (which must be replaced when the theme flips) from one the
        // caller set in R (which must not be touched).
        const fgColor = themeObj.textStyle?.color;
        if (fgColor) {
          visualMaps(x.option).forEach((vm) => {
            if (!vm.textStyle) vm.textStyle = {};
            if (!vm.textStyle.color || injectedVisualMapColor) {
              vm.textStyle.color = fgColor;
              injectedVisualMapColor = true;
            }
          });
        }

        echarts.registerTheme("custom_theme", themeObj);
        themeName = "custom_theme";
      }

      const bgColor = x.option?.backgroundColor || themeObj?.backgroundColor || 'transparent';
      surface.paint(bgColor);
      rtemisPanels.prepareLabels(x);

      chart = echarts.init(el, themeName, {
        renderer: x.renderer || "canvas",
        width: currentWidth,
        height: currentHeight
      });

      if (x.option.grid3D) rtemisScatter3D.prepare(x.option, themeObj, currentWidth, currentHeight);
      // setOption() paints at once. The paint waits for the fit below, which
      // moves what this first pass places; the next frame paints a chart the
      // fit leaves as it is.
      const zr = chart.getZr();
      zr.flush = () => {};
      try {
        chart.setOption(x.option, true);
      } finally {
        delete zr.flush;
      }
      if (x.option.grid3D) rtemisScatter3D.dottedGuides(chart);
      // The package's fit lays the chart out on its surface; an unbounded A3
      // surface takes the diagram's height.
      const fitted = rtemisPanels.fitChart(echarts, chart, x, bounded);
      if (fitted?.height !== undefined) {
        currentHeight = fitted.height;
        el.style.height = `${currentHeight}px`;
      }
      onBackground();
      // Zoom changes the axis extents, which the endpoint labels follow. The
      // toolbox's reset draws the option as it was before the fit, so the whole
      // layout is fitted again.
      if (x.option?.dataZoom || x.option?.toolbox) {
        chart.on("datazoom", () => rtemisPanels.fitEndpointLabels(chart, x));
        chart.on("restore", () => {
          // The option before the fit holds the grid box of the first width.
          if (x.aspect && x.option.grid) chart.setOption({ grid: x.option.grid });
          rtemisPanels.fitChart(echarts, chart, x, bounded);
        });
      }

      // Double-click resets any dataZoom (e.g. the gantt's inside zoom) back to
      // the full view -- a familiar gesture, in addition to the toolbox reset.
      // No-op when the chart has no dataZoom, so it's safe for every chart type.
      // Re-apply the option's own dataZoom components with start/end = 0/100:
      // setOption merges by index onto exactly those components, resetting every
      // axis (the toolbox's internal dataZoom shift dispatchAction indices, so
      // index-based dispatch would miss an axis). Legend selection is untouched.
      pageGestures = shiftWheelOnly(x.option);
      boxZoomActive = false;
      if (pageGestures) {
        chart.on("globalcursortaken", (p) => {
          boxZoomActive = p?.key === "dataZoomSelect" && !!p.dataZoomSelectActive;
        });
      }
      const zoomDefs = x.option?.dataZoom;
      if (zoomDefs?.length) {
        chart.getZr().on("dblclick", () => {
          chart.setOption({
            dataZoom: zoomDefs.map((d) =>
              Object.assign({}, d, { start: 0, end: 100 })
            )
          });
        });
      }
    };

    // Re-render when the effective color scheme changes. The guard compares
    // against the scheme last rendered, so unrelated body-class churn --
    // which the watcher reports a lot of -- does not cost a re-render.
    const stopWatchingTheme = RtemisThemeWatch.watch(
      el,
      () => {
        if (!currentPayload?.autoTheme) return;
        if (rtemisDrawIsDarkMode() === renderedDark) return;
        // A chart that waits for its size takes the scheme when it is drawn.
        if (currentWidth > 0) guarded(() => renderChart(currentPayload));
      },
      () => {
        // ECharts holds every chart that is not disposed.
        chart?.dispose();
        chart = null;
        surface.restore();
        onBackground();
      }
    );

    // Resolve the grid box and container height for an `aspect` chart at the
    // current container width, writing the result into the option so that the
    // next setOption() uses it. Returns the container height, or null when the
    // payload declares no aspect.
    const applyAspect = (x, containerWidth) => {
      if (!x?.aspect || !x.option?.grid) return null;
      // A multi-grid option is out of scope: aspect describes one plotting box.
      if (Array.isArray(x.option.grid)) return null;
      if (hostOwnsHeight) {
        rtemisPanels.fit(x, containerWidth, currentHeight);
        return currentHeight;
      }
      const box = aspectBox(x.aspect, containerWidth);
      x.option.grid.width = box.gridWidth;
      x.option.grid.height = box.gridHeight;
      el.style.height = `${box.height}px`;
      return box.height;
    };

    const render = (x) => {
      // A build request yields the option and, for a heatmap, the cell
      // layout the square-cell sizing below reads.
      if (x.build) rtemisDrawBuild(x, rtemisDrawIsDarkMode());

      // Square-cell heatmaps: enforce the correct height by deriving it
      // from the actual container width and the heatmap's layout margins.
      // This overrides whatever height htmlwidgets allocated for the container,
      // ensuring cells are always square regardless of viewer window dimensions.
      if (x.squareCells && !hostOwnsHeight) {
        const newHeight = squareCellHeight(x, currentWidth);
        el.style.height = `${newHeight}px`;
        currentHeight = newHeight;
      }

      const aspectHeight = applyAspect(x, currentWidth);
      if (aspectHeight !== null) currentHeight = aspectHeight;

      renderChart(x);
    };

    const refit = (width, height) => {
      if (currentPayload?.option?.grid3D && chart) {
        rtemisScatter3D.prepare(currentPayload.option, currentTheme, width, height);
        chart.resize({width, height});
        chart.setOption({grid3D:{left:currentPayload.option.grid3D.left,width:currentPayload.option.grid3D.width,height:currentPayload.option.grid3D.height,viewControl:{orthographicSize:currentPayload.option.grid3D.viewControl.orthographicSize,distance:currentPayload.option.grid3D.viewControl.distance,maxDistance:currentPayload.option.grid3D.viewControl.maxDistance}},
          xAxis3D:currentPayload.option.xAxis3D,yAxis3D:currentPayload.option.yAxis3D,zAxis3D:currentPayload.option.zAxis3D,graphic:currentPayload.option.graphic});
        rtemisPanels.fitChart(echarts, chart, currentPayload, bounded);
        return;
      }
      if (currentPayload?.a3 && chart) {
        chart.resize({width, height});
        rtemisPanels.fitChart(echarts, chart, currentPayload, bounded);
        currentHeight = chart.getHeight();
        if (!bounded && currentPayload.a3.autoHeight) el.style.height = `${currentHeight}px`;
        return;
      }

      if (currentPayload?.confusion) {
        if (!bounded) {
          currentHeight = RtemisDraw.confusionHeight(echarts, currentPayload, currentTheme, width);
          el.style.height = `${currentHeight}px`;
        }
        RtemisDraw.fitConfusion(echarts, currentPayload, currentTheme, width, currentHeight);
        if (chart) {
          chart.resize({width, height: currentHeight});
          chart.setOption(currentPayload.option, true);
          rtemisPanels.fitChart(echarts, chart, currentPayload, bounded);
        }
        return;
      }

      if (currentPayload?.squareCells) {
        // Recompute height to keep cells square at the new width
        const newHeight = hostOwnsHeight ? height : squareCellHeight(currentPayload, width);
        el.style.height = `${newHeight}px`;
        currentHeight = newHeight;
        if (chart) {
          chart.resize({ width, height: newHeight });
          rtemisPanels.fitChart(echarts, chart, currentPayload, bounded);
        }
        return;
      }

      // Re-solve the grid box at the new width, then push it onto the live
      // chart: resizing alone would stretch the grid and break the scale.
      // `applyAspect` returns null for a payload it does not solve, which
      // falls through to the plain resize rather than handing ECharts a null
      // height.
      const aspectHeight = applyAspect(currentPayload, width);
      if (aspectHeight !== null) {
        currentHeight = aspectHeight;
        if (chart) {
          chart.resize({ width, height: aspectHeight });
          chart.setOption({ grid: currentPayload.option.grid });
          rtemisPanels.fitChart(echarts, chart, currentPayload, bounded);
        }
      } else if (chart) {
        chart.resize({ width, height });
        rtemisPanels.fitChart(echarts, chart, currentPayload, bounded);
      }
    };

    return {
      // An element in a hidden tab or a collapsed section has no width: its
      // chart is drawn by the resize that follows when it is shown.
      renderValue: (x) => {
        currentPayload = x;
        if (currentWidth > 0) guarded(() => render(x));
      },

      resize: (width, height) => {
        currentWidth = width;
        currentHeight = height;
        if (!currentPayload || !(width > 0)) return;
        guarded(() => (chart ? refit(width, height) : render(currentPayload)));
      },

      dispose: () => {
        listeners.abort();
        stopWatchingTheme();
        clearNotice();
        surface.restore();
        if (chart) chart.dispose();
        chart = null;
        currentPayload = null;
      },
      getChart: () => chart
    };
}

// Keep one widget binding for standalone drawings and compositions, including
// drawOutput()/renderDraw() in Shiny. Children keep independent chart instances.
HTMLWidgets.widget({
  name: "rtemis-draw", type: "output",
  factory: function(el, width, height) {
    let instance = null;
    return {
      renderValue: function(x) {
        if (instance) instance.dispose();
        el.replaceChildren();
        width = el.clientWidth || width;
        instance = x.panels ? rtemisPanelFactory(el, width, height) :
          rtemisDrawFactory(el, width, height);
        instance.renderValue(x);
      },
      resize: function(w, h) {
        // Standalone hosts report the width of their full-width container. The
        // element's content box owns the width, including a fixed pixel width.
        width = el.clientWidth || w; height = h;
        if (instance) instance.resize(width, h);
      },
      getChart: () => instance?.getChart?.() || null,
      getCharts: () => instance?.getCharts?.() || (instance?.getChart?.() ? [instance.getChart()] : []),
      dispose: () => { if (instance) instance.dispose(); instance = null; }
    };
  }
});
