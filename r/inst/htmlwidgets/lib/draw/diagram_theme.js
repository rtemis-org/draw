// Pele CSS variables from a theme document, shared by the rtemis-diagram widget
// and SVG export. No DOM dependency.
(function(root, factory) {
  if (typeof module === 'object' && module.exports) module.exports = factory();
  else root.RtemisDiagramTheme = factory();
})(typeof globalThis !== 'undefined' ? globalThis : this, function() {
  // Pele cycles its categorical colors over eight variables.
  const SERIES = 8;

  // Variable values (names without the `--pele-` prefix) for `theme`, a theme
  // document (R's `Theme`) projected by @rtemis/draw's `diagramTheme()` on the
  // `RtemisDraw` global, and `style`, the widget payload's style, whose palette
  // and critical color take precedence. A null theme sets only the colors the
  // payload states.
  function vars(theme, style) {
    const s = style || {};
    const out = theme ? globalThis.RtemisDraw.diagramTheme(theme) : {};
    const palette = s.palette || (theme && theme.palette) || null;
    // A palette shorter than eight colors is recycled, so every categorical
    // color comes from it.
    if (palette && palette.length) {
      for (let i = 0; i < SERIES; i++) {
        out['series-' + (i + 1)] = palette[i % palette.length];
      }
      out.accent = palette[0];
    }
    if (s.criticalColor) out.critical = s.criticalColor;
    return out;
  }

  // Pele render options for the payload's style and the theme's font.
  function options(style, theme, idPrefix) {
    const s = style || {};
    const out = {autoDirection: !!s.autoDirection};
    if (s.fontSize != null) out.fontSize = s.fontSize;
    if (s.padding != null) out.padding = s.padding;
    if (theme) out.fontFamily = globalThis.RtemisDraw.fontStack(theme.font_family);
    if (idPrefix) out.idPrefix = idPrefix;
    return out;
  }

  function attr(value) {
    return String(value).replace(/[&<>"]/g, c =>
      ({'&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;'}[c]));
  }

  function unescapeAttr(value) {
    return String(value).replace(/&(amp|lt|gt|quot|#39|apos);/g, (all, name) =>
      ({amp: '&', lt: '<', gt: '>', quot: '"', '#39': "'", apos: "'"}[name]));
  }

  // Index of the `</g>` that closes the group whose content starts at `from`.
  function groupEnd(svg, from) {
    const tag = /<g\b[^>]*?(\/)?>|<\/g>/g;
    tag.lastIndex = from;
    let depth = 1;
    let t;
    while ((t = tag.exec(svg))) {
      if (t[0] === '</g>') {
        if (--depth === 0) return t.index;
      } else if (!t[1]) {
        depth++;
      }
    }
    return svg.length;
  }

  // Color the nodes named in `colors` (node id -> CSS color). Within each
  // `pele-node` group whose `data-id` is named, the neutral border becomes the
  // color and the neutral fill becomes the color at `alpha` opacity; labels
  // keep the theme text color. Fills and borders set in the source are not
  // neutral references and are kept.
  function colorNodes(svg, colors, alpha) {
    if (!colors || !Object.keys(colors).length) return svg;
    const opacity = alpha == null ? 0.1 : alpha;
    const open = /<g\b[^>]*\bclass="pele-node\b[^"]*"[^>]*\bdata-id="([^"]*)"[^>]*>/g;
    let out = '';
    let last = 0;
    let m;
    while ((m = open.exec(svg))) {
      const id = unescapeAttr(m[1]);
      if (!Object.prototype.hasOwnProperty.call(colors, id)) continue;
      const start = m.index + m[0].length;
      const end = groupEnd(svg, start);
      const color = attr(colors[id]);
      const body = svg.slice(start, end)
        .replace(/fill="var\(--_s\)"/g, `fill="${color}" fill-opacity="${opacity}"`)
        .replace(/stroke="var\(--_b\)"/g, `stroke="${color}"`);
      out += svg.slice(last, start) + body;
      last = end;
      open.lastIndex = end;
    }
    return out + svg.slice(last);
  }

  // The title of a Pele SVG at the free place that `theme` gives it, or at the
  // left or the right edge, `padding` pixels inside it; Pele centers the title
  // over the diagram. `measure(text, font)` returns the width in pixels of a
  // text in a CSS font.
  function placeTitle(svg, theme, padding, measure) {
    const position = theme?.title_position;
    const place = theme?.title_coordinates;
    if (place) return freeTitle(svg, place, position, theme, measure);
    if (position === 'center') return svg;
    const right = position === 'right';
    const width = sizeOf(svg).width;
    const inset = padding == null ? 8 : padding;
    if (right && !Number.isFinite(width)) return svg;
    return svg.replace(/<text\b[^>]*\bclass="pele-title"[\s\S]*?<\/text>/, text => text
      .replace(/ x="[^"]*"/g, ` x="${right ? width - inset : inset}"`)
      .replace('text-anchor="middle"', `text-anchor="${right ? 'end' : 'start'}"`));
  }

  // The size of a Pele SVG in its own units.
  function sizeOf(svg) {
    const [, width, height] =
      /<svg\b[^>]*\bviewBox="[\d.-]+ [\d.-]+ ([\d.]+) ([\d.]+)"/.exec(svg) || [];
    return {width: Number(width), height: Number(height)};
  }

  // The anchor point of lines that `position` aligns in a box at a point.
  function alignedIn({x, y}, width, position) {
    if (position === 'center') return {x: x + width / 2, y, anchor: 'middle'};
    if (position === 'right') return {x: x + width, y, anchor: 'end'};
    return {x, y, anchor: 'start'};
  }

  // The title at a free place. Pele sets a line 1.5 times the font size high,
  // with its baseline 1.1 times the font size below its top. `position` aligns
  // the lines of a longer title with one another.
  function freeTitle(svg, place, position, theme, measure) {
    const size = Number((/<svg\b[^>]*\bfont:([\d.]+)px/.exec(svg) || [])[1]);
    const surface = sizeOf(svg);
    if (!size || !Number.isFinite(surface.width)) return svg;
    const values = vars(theme);
    const font = `${values['title-weight'] || 'bold'} ${size}px ${values.font || 'sans-serif'}`;
    return svg.replace(/<text\b[^>]*\bclass="pele-title"[\s\S]*?<\/text>/, text => {
      const lines = [...text.matchAll(/<tspan\b[^>]*\by="[^>]*>([\s\S]*?)(?=<tspan\b[^>]*\by="|<\/text>)/g)]
        .map(line => unescapeAttr(line[1].replace(/<[^>]*>/g, '')));
      const box = {width: Math.max(0, ...lines.map(line => measure(line, font))),
        height: 1.5 * size * lines.length};
      const at = lines.length > 1
        ? alignedIn(globalThis.RtemisDraw.placeOf(place, box, surface), box.width, position)
        : globalThis.RtemisDraw.anchorOf(place, box, surface);
      let line = 0;
      return text
        .replace(/ x="[^"]*"/g, ` x="${Number(at.x.toFixed(2))}"`)
        .replace(/ y="[^"]*"/g, () =>
          ` y="${Number((at.y + (1.1 + 1.5 * line++) * size).toFixed(2))}"`)
        .replace('text-anchor="middle"', `text-anchor="${at.anchor}"`);
    });
  }

  // Replace every CSS variable reference in a Pele SVG with a literal value:
  // `--pele-*` references take the theme value or their fallback, and the
  // `--_*` aliases Pele declares on the root element take what they alias.
  // Editors and converters that do not evaluate CSS variables then see the
  // themed colors.
  function inline(svg, values) {
    const v = values || {};
    const pele = /var\(--pele-([a-z0-9-]+)(?:,([^()]*))?\)/g;
    let out = svg.replace(pele, (all, name, fallback) =>
      attr(v[name] !== undefined ? v[name] : (fallback || '').trim()));
    const aliases = {};
    out = out.replace(/(<svg\b[^>]*\sstyle=")([^"]*)"/, (all, head, style) => {
      const kept = style.split(';').filter(decl => {
        const m = /^\s*(--_[a-z0-9]+)\s*:(.*)$/i.exec(decl);
        if (!m) return decl.trim() !== '';
        aliases[m[1]] = m[2].trim();
        return false;
      });
      return head + kept.join(';') + '"';
    });
    return out.replace(/var\((--_[a-z0-9]+)\)/gi, (all, name) =>
      aliases[name] !== undefined ? aliases[name] : all);
  }

  return {SERIES, vars, options, colorNodes, placeTitle, inline};
});
