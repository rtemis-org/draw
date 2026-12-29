// Theme and XML text utilities shared by vector backends. No DOM dependency.
// A theme is a theme document (R's `Theme`), read through @rtemis/draw's
// `choroplethTheme()` on the `RtemisDraw` global, which the browser bundle and
// render_svg.js define.
(function(root, factory) {
  if (typeof module === 'object' && module.exports) module.exports = factory();
  else root.RtemisVectorTheme = factory();
})(typeof globalThis !== 'undefined' ? globalThis : this, function() {
  function isDark(color) {
    let hex = String(color || '').replace('#', '');
    if (hex.length === 3) hex = [...hex].map(c => c + c).join('');
    if (!/^[0-9a-f]{6}$/i.test(hex)) return false;
    return (0.299 * parseInt(hex.slice(0,2),16) + 0.587 * parseInt(hex.slice(2,4),16) + 0.114 * parseInt(hex.slice(4,6),16)) < 127.5;
  }
  function escape(value) {
    return String(value).replace(/[&<>"']/g, c => ({'&':'&amp;','<':'&lt;','>':'&gt;','"':'&quot;',"'":'&apos;'}[c]));
  }
  // The background, text color, font stack, and scheme of a theme document, the
  // place of its legend, and `title()`, the title of a text in it, as
  // @rtemis/draw's `canvasTitle()` gives it, or null without a text. Without a
  // document (`theme = NA` in R), neutral defaults.
  function resolve(doc) {
    const t = doc ? globalThis.RtemisDraw.choroplethTheme(doc)
      : {background:'#ffffff', scheme:'light', foreground:'#1a1a1a', font_family:'sans-serif'};
    const tokens = {base_font_size:14, fg_color:t.foreground, font_family:t.font_family, ...doc};
    return {bg:t.background, dark:t.scheme === 'dark', fg:t.foreground, fontFamily:t.font_family,
      title:text => globalThis.RtemisDraw.canvasTitle(text, tokens),
      legendPlace:doc?.legend_coordinates || null};
  }
  // Shows a title of `resolve().title()` in an absolutely positioned element, at
  // its side or its free place on the element that holds it; null hides it.
  // Returns the pixels that it takes at the top: more where a narrow chart breaks
  // it into lines, and none at a free place.
  function showTitle(element, holder, title) {
    element.style.display = title ? 'block' : 'none';
    if (!title) return 0;
    element.textContent = title.text;
    Object.assign(element.style, {color:title.color, fontFamily:title.fontFamily,
      fontSize:title.fontSize + 'px', fontWeight:String(title.fontWeight),
      lineHeight:String(title.lineHeight), textAlign:title.align});
    if (title.place) { placeElement(element, holder, title.place); return 0; }
    Object.assign(element.style, {inset:`${title.inset}px ${title.inset}px auto`,
      width:'fit-content', maxWidth:'', margin:'0',
      marginLeft:title.align === 'left' ? '0' : 'auto',
      marginRight:title.align === 'right' ? '0' : 'auto'});
    return Math.max(title.height, element.offsetTop + element.offsetHeight);
  }
  // Puts an absolutely positioned element at a free place on the element that
  // holds it, by the size of its text.
  function placeElement(element, holder, place) {
    Object.assign(element.style, {inset:'auto', left:'0px', top:'0px', width:'max-content',
      maxWidth:'100%', margin:'0', lineHeight:'1.4'});
    const at = globalThis.RtemisDraw.placeOf(place,
      {width:element.offsetWidth, height:element.offsetHeight},
      {width:holder.clientWidth, height:holder.clientHeight});
    element.style.left = at.x + 'px';
    element.style.top = at.y + 'px';
  }
  return {isDark, escape, resolve, showTitle, placeElement};
});
