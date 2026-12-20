# Styles and script of the unified HTML report ([sparks_report()]).
#
# They live here, as R strings, so the report is built from package code alone:
# no files under inst/, no template lookup, nothing to copy next to the HTML.
# Raw strings (R >= 4.0) keep the CSS / JavaScript verbatim; edit them in place.

.SPARKS_REPORT_CSS <- r"---(
/* SPARKS unified report -- design tokens, layout and components.
   Colours follow the validated palette: categorical hues are applied by JS in
   fixed order; chrome (surface / ink / grid) swaps between light and dark. */
:root {
  color-scheme: light;
  --page: #f9f9f7;
  --surface: #fcfcfb;
  --text: #0b0b0b;
  --text-2: #52514e;
  --muted: #898781;
  --grid: #e1e0d9;
  --axis: #c3c2b7;
  --ring: rgba(11, 11, 11, 0.10);
  --accent: #2a78d6;
  --accent-ink: #ffffff;
  --accent-soft: #e7f0fc;
  --good: #006300;
  --warn: #8a5a00;
  --radius: 10px;
  --font: system-ui, -apple-system, "Segoe UI", sans-serif;
  --mono: ui-monospace, SFMono-Regular, Menlo, Consolas, monospace;
}
@media (prefers-color-scheme: dark) {
  :root:where(:not([data-theme="light"])) {
    color-scheme: dark;
    --page: #0d0d0d; --surface: #1a1a19; --text: #f0efec; --text-2: #c3c2b7;
    --muted: #898781; --grid: #2c2c2a; --axis: #383835;
    --ring: rgba(255, 255, 255, 0.10); --accent: #3987e5; --accent-ink: #0b0b0b;
    --accent-soft: #1c2a3d; --good: #0ca30c; --warn: #fab219;
  }
}
:root[data-theme="dark"] {
  color-scheme: dark;
  --page: #0d0d0d; --surface: #1a1a19; --text: #f0efec; --text-2: #c3c2b7;
  --muted: #898781; --grid: #2c2c2a; --axis: #383835;
  --ring: rgba(255, 255, 255, 0.10); --accent: #3987e5; --accent-ink: #0b0b0b;
  --accent-soft: #1c2a3d; --good: #0ca30c; --warn: #fab219;
}

* { box-sizing: border-box; }
html { scroll-behavior: smooth; }
body {
  margin: 0; background: var(--page); color: var(--text);
  font: 14px/1.5 var(--font); -webkit-font-smoothing: antialiased;
}
a { color: var(--accent); }
h1, h2, h3 { margin: 0; font-weight: 600; letter-spacing: -0.01em; }
h2 { font-size: 18px; } h3 { font-size: 14px; }
code, pre { font-family: var(--mono); font-size: 12px; }
pre { margin: 0; padding: 12px; overflow: auto; background: var(--page);
      border: 1px solid var(--ring); border-radius: 8px; max-height: 420px; }
.muted { color: var(--muted); } .small { font-size: 12px; }
.sr-only { position: absolute; width: 1px; height: 1px; overflow: hidden; clip: rect(0 0 0 0); }

/* ---- Header & tabs ---- */
.top { background: var(--surface); border-bottom: 1px solid var(--ring); }
.top-inner { max-width: 1440px; margin: 0 auto; padding: 14px 16px 0; }
.title-row { display: flex; align-items: center; gap: 12px; flex-wrap: wrap; }
.title-row h1 { font-size: 20px; }
.badge { display: inline-flex; align-items: center; gap: 6px; padding: 2px 10px;
         border-radius: 999px; background: var(--accent-soft); color: var(--text-2);
         font-size: 12px; border: 1px solid var(--ring); }
.badge.demo { background: transparent; border-color: var(--warn); color: var(--warn); font-weight: 600; }
.spacer { flex: 1; }
.tabs { display: flex; gap: 2px; overflow-x: auto; scrollbar-width: thin; margin-top: 10px; }
.tab { appearance: none; border: 0; background: none; color: var(--text-2); font: inherit;
       padding: 10px 14px; cursor: pointer; border-bottom: 2px solid transparent;
       white-space: nowrap; border-radius: 6px 6px 0 0; }
.tab:hover { background: var(--accent-soft); color: var(--text); }
.tab[aria-selected="true"] { color: var(--text); border-bottom-color: var(--accent); font-weight: 600; }
.tab:focus-visible, button:focus-visible, select:focus-visible, input:focus-visible {
  outline: 2px solid var(--accent); outline-offset: 2px; }
main { max-width: 1440px; margin: 0 auto; padding: 16px; }
.panel[hidden] { display: none; }

/* ---- Cards, grids, controls ---- */
.card { background: var(--surface); border: 1px solid var(--ring); border-radius: var(--radius);
        padding: 14px; min-width: 0; }
.card > header { display: flex; align-items: baseline; gap: 8px; margin-bottom: 8px; flex-wrap: wrap; }
.card > header .hint { margin-left: auto; }
.grid { display: grid; gap: 12px; }
.g2 { grid-template-columns: repeat(2, minmax(0, 1fr)); }
.g3 { grid-template-columns: repeat(3, minmax(0, 1fr)); }
.g-main { grid-template-columns: minmax(0, 1fr) 360px; align-items: start; }
.stack { display: flex; flex-direction: column; gap: 12px; }
.toolbar { display: flex; gap: 12px; flex-wrap: wrap; align-items: flex-end; margin-bottom: 12px; }
.field { display: flex; flex-direction: column; gap: 3px; font-size: 12px; color: var(--text-2); min-width: 0; max-width: 100%; }
.field.inline { flex-direction: row; align-items: center; gap: 6px; }
select, input[type="text"], input[type="number"], input[type="search"] {
  font: inherit; color: var(--text); background: var(--surface); border: 1px solid var(--axis);
  border-radius: 6px; padding: 5px 8px; min-width: 120px; max-width: 280px; }
input[type="range"] { accent-color: var(--accent); }
button.btn { font: inherit; padding: 5px 12px; border-radius: 6px; cursor: pointer;
             border: 1px solid var(--axis); background: var(--surface); color: var(--text); }
button.btn:hover { background: var(--accent-soft); }
button.btn.primary { background: var(--accent); border-color: var(--accent); color: var(--accent-ink); }
button.btn[disabled] { opacity: 0.45; cursor: not-allowed; }
.plot { width: 100%; min-height: 360px; }
.plot.tall { min-height: 560px; } .plot.short { min-height: 280px; }
.empty { padding: 28px 12px; text-align: center; color: var(--muted); }

/* ---- Stat tiles ---- */
.tiles { display: grid; gap: 12px; grid-template-columns: repeat(auto-fit, minmax(150px, 1fr)); }
.tile { background: var(--surface); border: 1px solid var(--ring); border-radius: var(--radius); padding: 12px 14px; }
.tile .v { font-size: 26px; font-weight: 600; letter-spacing: -0.02em; }
.tile .l { color: var(--text-2); font-size: 12px; }

/* ---- Legend (HTML so categories can be toggled) ---- */
.legend { display: flex; flex-wrap: wrap; gap: 4px 12px; margin-top: 8px; font-size: 12px; color: var(--text-2); }
.legend button { appearance: none; border: 0; background: none; font: inherit; color: inherit;
                 display: inline-flex; gap: 6px; align-items: center; cursor: pointer; padding: 2px 4px; border-radius: 4px; }
.legend button:hover { background: var(--accent-soft); }
.legend button[aria-pressed="false"] { opacity: 0.4; text-decoration: line-through; }
.swatch { width: 10px; height: 10px; border-radius: 3px; display: inline-block; }

/* ---- Tables ---- */
.tbl-wrap { overflow: auto; border: 1px solid var(--ring); border-radius: 8px; max-height: 520px; }
table.tbl { border-collapse: collapse; width: 100%; font-size: 12.5px; }
.tbl th, .tbl td { padding: 5px 10px; text-align: left; white-space: nowrap; border-bottom: 1px solid var(--grid); }
.tbl th { position: sticky; top: 0; background: var(--surface); cursor: pointer; user-select: none;
          font-weight: 600; color: var(--text-2); border-bottom: 1px solid var(--axis); z-index: 1; }
.tbl th[aria-sort="ascending"]::after { content: " \25B2"; font-size: 9px; }
.tbl th[aria-sort="descending"]::after { content: " \25BC"; font-size: 9px; }
.tbl td.num { text-align: right; font-variant-numeric: tabular-nums; }
.tbl tbody tr:hover { background: var(--accent-soft); }
.tbl-bar { display: flex; gap: 10px; align-items: center; margin: 8px 0; flex-wrap: wrap; }
.pager { display: inline-flex; gap: 6px; align-items: center; margin-left: auto; }

/* ---- Selection panel ---- */
.bars { display: flex; flex-direction: column; gap: 5px; }
.bar-row { display: grid; grid-template-columns: 110px 1fr 70px; gap: 8px; align-items: center; font-size: 12px; }
.bar-row .lab { overflow: hidden; text-overflow: ellipsis; white-space: nowrap; color: var(--text-2); }
.bar-track { background: var(--grid); border-radius: 4px; height: 10px; overflow: hidden; }
.bar-fill { height: 100%; border-radius: 4px 4px 4px 4px; }
.note { font-size: 12px; color: var(--muted); }
.kv { display: grid; grid-template-columns: max-content 1fr; gap: 3px 14px; font-size: 12.5px; }
.kv dt { color: var(--text-2); } .kv dd { margin: 0; overflow-wrap: anywhere; }

/* ---- Gallery ---- */
.gallery { display: grid; gap: 12px; grid-template-columns: repeat(auto-fill, minmax(280px, 1fr)); }
.shot { background: var(--surface); border: 1px solid var(--ring); border-radius: 8px; overflow: hidden; margin: 0; }
.shot button { all: unset; display: block; cursor: zoom-in; width: 100%; }
.shot img { display: block; width: 100%; height: 190px; object-fit: contain; background: #fff; }
.shot figcaption { padding: 6px 10px; font-size: 12px; color: var(--text-2); overflow-wrap: anywhere; }
.shot .nopreview { height: 190px; display: grid; place-items: center; color: var(--muted); background: var(--page); }
dialog.lightbox { border: 0; padding: 0; background: transparent; max-width: 96vw; max-height: 96vh; }
dialog.lightbox::backdrop { background: rgba(0, 0, 0, 0.7); }
dialog.lightbox img { max-width: 96vw; max-height: 92vh; background: #fff; border-radius: 8px; display: block; }

@media (max-width: 1000px) { .g-main, .g2, .g3 { grid-template-columns: minmax(0, 1fr); } }
@media (max-width: 720px) { main { padding: 12px; } .bar-row { grid-template-columns: 80px 1fr 56px; } }
@media print {
  .tabs, .toolbar, .btn { display: none !important; }
  .panel[hidden] { display: block !important; }
  .card { break-inside: avoid; }
}
@media (forced-colors: active) { .bar-fill, .swatch { forced-color-adjust: none; } }

/* ---- Additions: notices, lazy images, section spacing ---- */
.notice { font-size: 12.5px; color: var(--text-2); background: var(--accent-soft);
          border: 1px solid var(--ring); border-radius: 8px; padding: 8px 12px; }
.notice.warn { border-color: var(--warn); }
.mt { margin-top: 12px; }
.shot img[data-pending] { opacity: 0; }
.shot img { transition: opacity .15s; }

/* ---- Tab guide: how to read the data on each tab ---- */
.guide { display: flex; align-items: flex-start; gap: 8px; margin: 0 0 12px;
         font-size: 12.5px; color: var(--text-2); background: var(--surface);
         border: 1px solid var(--ring); border-left: 3px solid var(--accent);
         border-radius: 8px; padding: 8px 12px; }
.guide .ic { flex: none; line-height: 1.35; color: var(--accent); font-weight: 600; }
.guide b { color: var(--text); }
.guide .ic::after { content: "i"; display: inline-block; width: 15px; height: 15px;
                    border-radius: 50%; background: var(--accent-soft);
                    color: var(--accent); font-size: 10.5px; font-style: italic;
                    text-align: center; line-height: 15px; }
.idfilter { border: 1px solid var(--ring); border-radius: var(--radius); padding: 6px 12px; margin-bottom: 12px; background: var(--surface); }
.idfilter > summary { cursor: pointer; padding: 2px 0; }
.idfilter[open] > summary { margin-bottom: 8px; }
.idfilter .idgroups button[aria-pressed="false"] { opacity: 0.75; text-decoration: none; border: 1px solid var(--ring); border-radius: 12px; }
.idfilter .idgroups button[aria-pressed="true"] { border: 1px solid var(--accent); border-radius: 12px; background: var(--accent-soft); }
)---"

.SPARKS_REPORT_JS <- r"---(
/* SPARKS unified report -- client-side app.
   Reads the small JSON index in #sparks-data. Heavy payloads (datasets, tables,
   figure specs, the file list, run information, images) live in their own inert
   <script> blocks and are decoded on first use. Plots are only drawn once they
   come near the viewport (see whenVisible()), so opening a tab costs what is on
   screen, not what the tab contains. Every figure is drawn with the inlined
   plotly.js; no network access is needed. */
(function () {
  'use strict';

  // ------------------------------------------------------------------ data & utils
  var DATA = JSON.parse(document.getElementById('sparks-data').textContent);
  var $ = function (s, r) { return (r || document).querySelector(s); };
  var $$ = function (s, r) { return Array.prototype.slice.call((r || document).querySelectorAll(s)); };

  // Inert payload blocks: 'sd-<id>' datasets and tables, 'sf-<id>' figure specs,
  // 'sr-run' / 'sr-files' run information and file list, 'si-<id>' images.
  var blobCache = {};
  function blob(id) {
    if (blobCache[id] !== undefined) return blobCache[id];
    var el = document.getElementById(id), v = null;
    if (el) { try { v = JSON.parse(el.textContent); } catch (e) { if (window.console) console.error(e); } el.textContent = ''; }
    blobCache[id] = v; return v;
  }
  // Merge a lazily decoded payload into its always-present head object.
  function lazyFields(head, id, fallback) {
    if (!head._loaded) {
      var b = blob(id) || fallback || {};
      Object.keys(b).forEach(function (k) { head[k] = b[k]; });
      head._loaded = true;
    }
    return head;
  }
  function figData(f) { return lazyFields(f, 'sf-' + f.id); }
  function imgSrc(im) {
    if (!im.embedded) return null;
    if (im._src) return im._src;
    var el = document.getElementById('si-' + im.id);
    im._src = el ? el.textContent : null;
    return im._src;
  }
  // Tables: header is in DATA.tables, columns are decoded on first use.
  function tdata(T) {
    if (!T.data) T.data = blob('sd-' + T.id) || {};
    T.cols.forEach(function (c) { if (!T.data[c]) T.data[c] = []; });
    return T;
  }

  function h(tag, attrs) {
    var el = document.createElement(tag);
    if (attrs) Object.keys(attrs).forEach(function (k) {
      var v = attrs[k];
      if (v === null || v === undefined || v === false) return;
      if (k === 'class') el.className = v;
      else if (k === 'text') el.textContent = v;
      else if (k.slice(0, 2) === 'on' && typeof v === 'function') el.addEventListener(k.slice(2), v);
      else if (k === 'style' && typeof v === 'object') Object.assign(el.style, v);
      else el.setAttribute(k, v === true ? '' : v);
    });
    for (var i = 2; i < arguments.length; i++) append(el, arguments[i]);
    return el;
  }
  function append(el, kid) {
    if (kid === null || kid === undefined || kid === false) return;
    if (Array.isArray(kid)) kid.forEach(function (k) { append(el, k); });
    else if (kid.nodeType) el.appendChild(kid);
    else el.appendChild(document.createTextNode(String(kid)));
  }
  function clear(el) { while (el.firstChild) el.removeChild(el.firstChild); return el; }
  function range(n) { var a = new Array(n); for (var i = 0; i < n; i++) a[i] = i; return a; }
  function uniq(a) { var s = new Set(), o = []; a.forEach(function (v) { if (!s.has(v)) { s.add(v); o.push(v); } }); return o; }
  function isNum(v) { return typeof v === 'number' && isFinite(v); }
  function median(a) {
    if (!a.length) return NaN;
    var s = a.slice().sort(function (p, q) { return p - q; }), m = s.length >> 1;
    return s.length % 2 ? s[m] : (s[m - 1] + s[m]) / 2;
  }
  function fmtInt(n) { return Number(n).toLocaleString('en-US'); }
  function fmt(v) {
    if (v === null || v === undefined || (typeof v === 'number' && !isFinite(v))) return '';
    if (typeof v !== 'number') return String(v);
    if (Number.isInteger(v)) return String(v);
    if (v !== 0 && Math.abs(v) < 1e-3) return v.toExponential(2);
    return String(Number(v.toPrecision(4)));
  }
  function bytes(n) {
    if (n < 1024) return n + ' B';
    if (n < 1048576) return (n / 1024).toFixed(0) + ' KB';
    return (n / 1048576).toFixed(1) + ' MB';
  }
  function download(name, text, type) {
    var blobObj = new Blob([text], { type: type || 'text/csv;charset=utf-8' });
    var a = h('a', { href: URL.createObjectURL(blobObj), download: name });
    document.body.appendChild(a); a.click();
    setTimeout(function () { URL.revokeObjectURL(a.href); a.remove(); }, 0);
  }
  function csvField(v) {
    var s = v === null || v === undefined ? '' : String(v);
    return /[",\n\r\t]/.test(s) ? '"' + s.replace(/"/g, '""') + '"' : s;
  }
  function toCSV(cols, rowFn, n) {
    var lines = [cols.map(csvField).join(',')];
    for (var i = 0; i < n; i++) lines.push(cols.map(function (c) { return csvField(rowFn(c, i)); }).join(','));
    return lines.join('\n') + '\n';
  }
  function store(key, val) {
    try { if (val === undefined) return window.localStorage.getItem(key); window.localStorage.setItem(key, val); } catch (e) { /* storage may be unavailable */ }
    return null;
  }
  // <option> nodes for a list of values (text defaults to the value itself).
  function options(values, textFn) {
    return values.map(function (v, i) { return h('option', { value: v, text: textFn ? textFn(v, i) : v }); });
  }
  function fillSelect(sel, values, textFn) { clear(sel); append(sel, options(values, textFn)); return sel; }
  function scType(n, limit) { return n > (limit || 8000) ? 'scattergl' : 'scatter'; }
  function rafThrottle(fn) {
    var queued = false;
    return function () { if (queued) return; queued = true; requestAnimationFrame(function () { queued = false; fn(); }); };
  }

  // ------------------------------------------------------------------ theme & palette
  var CHROME = {
    light: { surface: '#fcfcfb', text: '#0b0b0b', secondary: '#52514e', muted: '#898781', grid: '#e1e0d9', axis: '#c3c2b7', mid: '#f0efec' },
    dark: { surface: '#1a1a19', text: '#f0efec', secondary: '#c3c2b7', muted: '#898781', grid: '#2c2c2a', axis: '#383835', mid: '#383835' }
  };
  var CAT = {
    light: ['#2a78d6', '#eb6834', '#1baf7a', '#eda100', '#e87ba4', '#008300', '#6250d6', '#e34948'],
    dark: ['#3987e5', '#d95926', '#199e70', '#c98500', '#d55181', '#008300', '#9085e9', '#e66767']
  };
  var SEQ = ['#cde2fb', '#9ec5f4', '#6da7ec', '#3987e5', '#256abf', '#184f95', '#0d366b'];
  var DIV = ['#e34948', '#f0a3a2', '#f0efec', '#9ec5f4', '#2a78d6'];
  var FONT = "system-ui, -apple-system, 'Segoe UI', sans-serif";
  var SEQ_SCALE = SEQ.map(function (c, i) { return [i / (SEQ.length - 1), c]; });

  var themePref = store('sparks-theme') || 'auto';
  function resolved() {
    if (themePref === 'light' || themePref === 'dark') return themePref;
    return window.matchMedia && window.matchMedia('(prefers-color-scheme: dark)').matches ? 'dark' : 'light';
  }
  function applyThemeAttr() {
    if (themePref === 'auto') document.documentElement.removeAttribute('data-theme');
    else document.documentElement.setAttribute('data-theme', themePref);
  }
  function tint(hex, amt, toward) {
    if (!amt) return hex;
    var n = function (s) { return [1, 3, 5].map(function (i) { return parseInt(s.slice(i, i + 2), 16); }); };
    var a = n(hex), b = n(toward);
    return '#' + a.map(function (v, i) { return ('0' + Math.round(v + (b[i] - v) * amt).toString(16)).slice(-2); }).join('');
  }
  // First eight levels use the validated palette in fixed order; further levels recycle it
  // with lighter tints (documented deviation) and are always direct-labelled.
  var colorCache = {};
  function catColors(n, theme) {
    var key = theme + n;
    if (colorCache[key]) return colorCache[key];
    var base = CAT[theme], out = [], tints = [0, 0.38, 0.62];
    for (var i = 0; i < n; i++) {
      out.push(tint(base[i % 8], tints[Math.min(Math.floor(i / 8), 2)], theme === 'light' ? '#ffffff' : '#000000'));
    }
    colorCache[key] = out; return out;
  }
  var themeRegex = null, themeMap = null;
  function reEscape(s) { return s.replace(/[.*+?^${}()|[\]\\]/g, '\\$&'); }
  // Fresh deep copy of a (cached) plotly spec -- plotly mutates what it is given --
  // with the light-theme colours swapped for their dark equivalents when needed.
  function themed(obj, theme) {
    var json = JSON.stringify(obj);
    if (theme === 'dark') {
      if (!themeRegex) {
        themeMap = {};
        Object.keys(DATA.theme_map || {}).forEach(function (k) { themeMap[k.toLowerCase()] = DATA.theme_map[k]; });
        var keys = Object.keys(themeMap);
        themeRegex = keys.length ? new RegExp(keys.map(reEscape).join('|'), 'gi') : null;
      }
      if (themeRegex) json = json.replace(themeRegex, function (m) { return themeMap[m.toLowerCase()] || m; });
    }
    return JSON.parse(json);
  }

  // ------------------------------------------------------------------ plotly helpers
  var registry = [];
  var CONFIG = { displaylogo: false, responsive: true, modeBarButtonsToRemove: ['autoScale2d'] };

  function baseLayout(t, o) {
    o = o || {};
    var c = CHROME[t];
    var ax = function (label, extra) {
      return Object.assign({
        title: { text: label || '', font: { color: c.secondary } },
        gridcolor: c.grid, zerolinecolor: c.axis, linecolor: c.axis,
        tickfont: { color: c.muted }, automargin: true
      }, extra || {});
    };
    return {
      title: o.title ? { text: o.title, x: 0, xanchor: 'left', font: { size: 14, color: c.text } } : undefined,
      paper_bgcolor: 'rgba(0,0,0,0)', plot_bgcolor: 'rgba(0,0,0,0)',
      font: { family: FONT, size: 12, color: c.secondary },
      xaxis: ax(o.xlab, o.xaxis), yaxis: ax(o.ylab, o.yaxis),
      showlegend: !!o.legend,
      legend: { orientation: 'h', y: -0.22, font: { color: c.secondary } },
      margin: o.margin || { l: 56, r: 16, t: o.title ? 44 : 16, b: 48 },
      hoverlabel: { font: { family: FONT } },
      annotations: o.annotations, shapes: o.shapes, barmode: o.barmode, dragmode: o.dragmode, bargap: o.bargap
    };
  }
  // Run fn now when el is on (or just below) the screen, otherwise as soon as it
  // scrolls near. Elements in a hidden tab or not yet attached count as off screen.
  // This is what keeps tabs with many figures quick to open: only what can be seen
  // is computed and drawn, the rest waits for the reader to scroll.
  var viewObs = null;
  function nearView(el) {
    var r = el.getBoundingClientRect();
    return r.width > 0 && r.height > 0 && r.bottom > -300 && r.top < (window.innerHeight || 800) + 300;
  }
  function whenVisible(el, fn) {
    if (!('IntersectionObserver' in window) || nearView(el)) { cancelWait(el); fn(); return; }
    el._wait = fn;
    if (!viewObs) {
      viewObs = new IntersectionObserver(function (es) {
        es.forEach(function (e) {
          if (!e.isIntersecting) return;
          viewObs.unobserve(e.target);
          var f = e.target._wait; e.target._wait = null;
          if (f) f();
        });
      }, { rootMargin: '300px' });
    }
    viewObs.observe(el);
  }
  function cancelWait(el) { if (el._wait) { el._wait = null; if (viewObs) viewObs.unobserve(el); } }
  // Plotly adds .on() only once it has drawn; until then queue handlers and replay them.
  function queueHandlers(div) {
    if (div.on) return;
    div._stub = true;
    div.on = function (ev, cb) { (div._pending = div._pending || []).push([ev, cb]); return div; };
  }
  // build(theme) -> {data, layout, config}
  function plot(div, build) {
    if (div._note) { clear(div); div._note = false; }
    div._render = function () {
      var s = build(resolved());
      var cfg = Object.assign({}, CONFIG, s.config || {});
      s.layout.autosize = true;
      div._w = div.clientWidth;
      window.Plotly.react(div, s.data, s.layout, cfg);
      div._dirty = false;
      if (div._stub) {   // plotly has just replaced the stub with its real emitter
        var q = div._pending || []; div._pending = null; div._stub = false;
        q.forEach(function (p) { div.on(p[0], p[1]); });
      }
    };
    if (registry.indexOf(div) < 0) registry.push(div);
    queueHandlers(div);
    whenVisible(div, div._render);
    return div;
  }
  function specPlot(div, spec) {
    plot(div, function (t) {
      var s = themed(spec, t);
      s.layout = s.layout || {};
      delete s.layout.width; delete s.layout.height; delete s.layout.title;   // the card header carries the title
      if (s.layout.margin) s.layout.margin.t = Math.min(s.layout.margin.t || 16, 16);
      s.config = Object.assign({}, s.config || {});
      s.data = s.data || [];
      return s;
    });
  }
  var themeListeners = [];
  function rerenderAll() {
    registry = registry.filter(function (d) { return document.body.contains(d) && d._render; });
    // Plots still waiting to scroll into view pick the new theme up when they draw.
    registry.forEach(function (d) { if (d._wait) return; if (d.offsetParent !== null) d._render(); else d._dirty = true; });
    themeListeners.forEach(function (cb) { cb(); });
  }
  // Replace a figure with a plain-text note (no stale plotly state left behind).
  function showNote(div, text) {
    cancelWait(div);
    if (window.Plotly) window.Plotly.purge(div);
    clear(div); div._render = null; div._note = true; div._dirty = false; div._bound = false; div._pending = null;
    if (div._stub) { delete div.on; div._stub = false; }
    div.appendChild(emptyNote(text));
  }
  function refreshVisible(root) {
    $$('.plot', root).forEach(function (d) {
      if (!d._render || d._wait) return;
      if (d._dirty) d._render();
      else if (window.Plotly && d.data && d.clientWidth !== d._w) { d._w = d.clientWidth; window.Plotly.Plots.resize(d); }
    });
  }
  function plotBox(cls) { return h('div', { class: 'plot ' + (cls || '') }); }
  function emptyNote(text) { return h('div', { class: 'empty', text: text }); }
  function notice(text, warn) { return h('p', { class: 'notice' + (warn ? ' warn' : ''), text: text }); }
  // Short "how to read this tab" note rendered at the top of every panel.
  // children: further nodes appended after the intro text (optional).
  function guide(text, children) {
    return h('div', { class: 'guide' }, h('span', { class: 'ic', 'aria-hidden': 'true' }), h('div', null, text, children || null));
  }

  // ------------------------------------------------------------------ tables
  function colType(T, c) {
    var arr = T.data[c];
    for (var i = 0; i < arr.length; i++) { if (arr[i] !== null && arr[i] !== undefined) return typeof arr[i]; }
    return 'string';
  }
  // Build a table object from plain columns: {col: [..]}.
  function makeTable(cols, data, extra) {
    var n = cols.length ? (data[cols[0]] || []).length : 0;
    return Object.assign({ cols: cols, data: data, n: n }, extra || {});
  }
  // T = {cols, data: {col: [..]}, n}. opts: filename, pageSize, render: {col: fn(value,i)->node}, sort: [col, 'asc'|'desc']
  function tableView(host, T, opts) {
    opts = opts || {};
    tdata(T);
    var n = T.n, pageSize = opts.pageSize || 25, page = 0, filter = '', pred = null;
    var sortCol = opts.sort ? opts.sort[0] : null, sortDir = opts.sort ? opts.sort[1] : 'asc';
    var types = {}; T.cols.forEach(function (c) { types[c] = colType(T, c); });
    var idx = range(n);
    var search = h('input', { type: 'search', placeholder: 'Filter rows…', 'aria-label': 'Filter rows' });
    var count = h('span', { class: 'muted small' });
    var pager = h('span', { class: 'pager' });
    var tbody = h('tbody'), thead = h('thead');
    var table = h('table', { class: 'tbl' }, thead, tbody);
    var wrap = h('div', { class: 'tbl-wrap' }, table);
    var dl = h('button', { class: 'btn', type: 'button', text: 'Download CSV', onclick: function () {
      download((opts.filename || 'table') + '.csv', toCSV(T.cols, function (c, k) { return T.data[c][idx[k]]; }, idx.length));
    } });
    host.appendChild(h('div', { class: 'tbl-bar' }, n > 10 ? search : null, count, dl, pager));
    host.appendChild(wrap);
    if (opts.note) host.appendChild(h('div', { class: 'note', text: opts.note }));

    function recompute() {
      var f = filter.toLowerCase();
      idx = [];
      for (var i = 0; i < n; i++) {
        if (pred && !pred(i)) continue;
        if (f) {
          var hit = false;
          for (var j = 0; j < T.cols.length && !hit; j++) {
            var v = T.data[T.cols[j]][i];
            if (v !== null && v !== undefined && String(v).toLowerCase().indexOf(f) >= 0) hit = true;
          }
          if (!hit) continue;
        }
        idx.push(i);
      }
      if (sortCol) {
        var arr = T.data[sortCol], dir = sortDir === 'asc' ? 1 : -1, num = types[sortCol] === 'number';
        idx.sort(function (a, b) {
          var x = arr[a], y = arr[b];
          var xm = x === null || x === undefined || (num && !isFinite(x)), ym = y === null || y === undefined || (num && !isFinite(y));
          if (xm || ym) return xm === ym ? 0 : (xm ? 1 : -1);
          return (num ? x - y : String(x).localeCompare(String(y), undefined, { numeric: true })) * dir;
        });
      }
      page = Math.min(page, Math.max(0, Math.ceil(idx.length / pageSize) - 1));
      draw();
    }
    function draw() {
      var tr = h('tr');
      T.cols.forEach(function (c) {
        tr.appendChild(h('th', {
          scope: 'col', tabindex: '0', text: c, 'aria-sort': sortCol === c ? (sortDir === 'asc' ? 'ascending' : 'descending') : 'none',
          onclick: function () { sortDir = sortCol === c && sortDir === 'asc' ? 'desc' : 'asc'; sortCol = c; recompute(); },
          onkeydown: function (e) { if (e.key === 'Enter') this.click(); }
        }));
      });
      clear(thead).appendChild(tr);
      var frag = document.createDocumentFragment();
      var start = page * pageSize, end = Math.min(idx.length, start + pageSize);
      for (var k = start; k < end; k++) {
        var i = idx[k], row = h('tr');
        T.cols.forEach(function (c) {
          var v = T.data[c][i], r = opts.render && opts.render[c];
          row.appendChild(h('td', { class: types[c] === 'number' ? 'num' : '' }, r ? r(v, i) : fmt(v)));
        });
        frag.appendChild(row);
      }
      clear(tbody).appendChild(frag);
      count.textContent = fmtInt(idx.length) + (idx.length === n ? '' : ' of ' + fmtInt(n)) + ' rows' + (T.truncated ? ' (truncated from ' + fmtInt(T.n_total) + ')' : '');
      var pages = Math.max(1, Math.ceil(idx.length / pageSize));
      clear(pager);
      if (pages > 1) {
        pager.appendChild(h('button', { class: 'btn', type: 'button', text: '‹', 'aria-label': 'Previous page', disabled: page === 0, onclick: function () { page--; draw(); } }));
        pager.appendChild(h('span', { class: 'small', text: (page + 1) + ' / ' + pages }));
        pager.appendChild(h('button', { class: 'btn', type: 'button', text: '›', 'aria-label': 'Next page', disabled: page >= pages - 1, onclick: function () { page++; draw(); } }));
      }
    }
    var timer = null;
    search.addEventListener('input', function () {
      clearTimeout(timer);
      timer = setTimeout(function () { filter = search.value; page = 0; recompute(); }, 120);
    });
    recompute();
    return { setPredicate: function (fn) { pred = fn; page = 0; recompute(); }, refresh: recompute };
  }

  // ------------------------------------------------------------------ datasets
  var state = { ds: 0, listeners: [] };
  // Dataset header (always present) merged with its payload (decoded on first use).
  function dsAt(i) {
    return lazyFields(DATA.datasets[i], 'sd-' + DATA.datasets[i].id,
      { cells: [], x: [], y: [], meta: {}, genes: {}, default_genes: [] });
  }
  function ds() { return dsAt(state.ds); }
  function onDataset(cb) { state.listeners.push(cb); }
  function datasetSelect() {
    if (DATA.datasets.length < 2) return null;
    var sel = h('select', { 'aria-label': 'Dataset', 'data-role': 'dataset' }, DATA.datasets.map(function (d, i) {
      return h('option', { value: i, text: d.label + (d.kind === 'subset' ? ' (subset, ' : ' (') + fmtInt(d.n_cells) + ' cells)' });
    }));
    sel.value = state.ds;
    sel.addEventListener('change', function () {
      state.ds = +sel.value;
      $$('select[data-role="dataset"]').forEach(function (o) { o.value = state.ds; });
      state.listeners.forEach(function (cb) { cb(); });
    });
    return h('label', { class: 'field' }, 'Dataset', sel);
  }
  function catCols(d) { return Object.keys(d.meta).filter(function (k) { return d.meta[k].type === 'cat'; }); }
  function numCols(d) { return Object.keys(d.meta).filter(function (k) { return d.meta[k].type === 'num'; }); }
  function geneNames(d) { return Object.keys(d.genes); }
  function preferredGroup(d, cats) {
    cats = cats || catCols(d);
    var pref = ['cell_type', 'celltype', 'singleR_labels_main', 'SingleR_main', 'seurat_clusters', 'cluster', 'orig.ident'];
    for (var i = 0; i < pref.length; i++) if (cats.indexOf(pref[i]) >= 0) return pref[i];
    return cats[0];
  }
  var geneCache = {};
  function geneVec(d, g) {
    var key = d.id + '|' + g;
    if (geneCache[key]) return geneCache[key];
    var v = new Float32Array(d.cells.length), e = d.genes[g];
    if (e) for (var i = 0; i < e.i.length; i++) v[e.i[i]] = e.v[i];
    geneCache[key] = v; return v;
  }
  function numVec(d, key) {
    var m = d.meta[key];
    if (m && m.type === 'num') return Float64Array.from(m.values, function (v) { return v === null ? NaN : v; });
    return geneVec(d, key);
  }
  function labelsOf(d, col) {
    var m = d.meta[col];
    return m.codes.map(function (c) { return m.levels[c]; });
  }

  // ------------------------------------------------------------------ figure builders (client side)
  function volcano(div, V, o) {
    plot(div, function (t) {
      var c = CHROME[t];
      var up = { x: [], y: [], t: [] }, dn = { x: [], y: [], t: [] }, ns = { x: [], y: [], t: [] }, lab = [];
      for (var i = 0; i < V.lfc.length; i++) {
        var l = V.lfc[i], p = V.p[i];
        if (!isNum(l) || !isNum(p)) continue;
        var y = -Math.log10(Math.max(p, 1e-300)), k = ns;
        if (p < o.pCut && l >= o.lfcCut) k = up; else if (p < o.pCut && l <= -o.lfcCut) k = dn;
        k.x.push(l); k.y.push(y); k.t.push(V.genes[i]);
        if (k !== ns) lab.push({ x: l, y: y, g: V.genes[i], up: k === up });
      }
      var type = scType(V.lfc.length, 4000);
      var mk = function (name, s, color, opac) {
        return { type: type, mode: 'markers', name: name + ' (' + s.x.length + ')', x: s.x, y: s.y, text: s.t,
          marker: { color: color, size: 6, opacity: opac }, hovertemplate: '%{text}<br>log2FC %{x:.2f}<br>-log10 p %{y:.1f}<extra></extra>' };
      };
      var anns = [];
      [true, false].forEach(function (isUp) {
        lab.filter(function (a) { return a.up === isUp; }).sort(function (a, b) { return b.y - a.y; }).slice(0, o.labelTop).forEach(function (a) {
          anns.push({ x: a.x, y: a.y, text: a.g, showarrow: false, xanchor: a.x > 0 ? 'left' : 'right', yanchor: 'bottom', font: { size: 10, color: c.secondary } });
        });
      });
      var line = { color: c.axis, width: 1, dash: 'dot' };
      var shapes = [
        { type: 'line', x0: -o.lfcCut, x1: -o.lfcCut, y0: 0, y1: 1, yref: 'paper', line: line },
        { type: 'line', x0: o.lfcCut, x1: o.lfcCut, y0: 0, y1: 1, yref: 'paper', line: line }];
      if (o.pCut > 0 && o.pCut <= 1) shapes.push({ type: 'line', x0: 0, x1: 1, xref: 'paper', y0: -Math.log10(o.pCut), y1: -Math.log10(o.pCut), line: line });
      return {
        data: [mk('Not significant', ns, c.muted, 0.45), mk('Down', dn, DIV[4], 0.85), mk('Up', up, DIV[0], 0.85)],
        layout: baseLayout(t, { title: o.title, xlab: 'log2 fold change', ylab: '-log10 adjusted p', legend: true, annotations: anns, shapes: shapes })
      };
    });
  }

  function violin(div, d, values, groupCol, title, ylab) {
    var m = d.meta[groupCol], levels = m.levels;
    var by = levels.map(function () { return []; });
    for (var i = 0; i < values.length; i++) { var v = values[i]; if (isNum(v)) by[m.codes[i]].push(v); }
    plot(div, function (t) {
      var cols = catColors(levels.length, t);
      var data = [];
      levels.forEach(function (lv, k) {
        var v = by[k];
        if (!v.length) return;
        if (v.length > 3000) { var step = v.length / 3000; v = range(3000).map(function (j) { return v[Math.floor(j * step)]; }); }
        data.push({ type: 'violin', y: v, x: v.map(function () { return lv; }), name: lv, points: false, spanmode: 'hard', scalemode: 'width',
          width: 0.85, fillcolor: cols[k], line: { color: cols[k], width: 1 }, meanline: { visible: true }, opacity: 0.9, hoverinfo: 'y+name' });
      });
      return { data: data, layout: baseLayout(t, { title: title, xlab: groupCol, ylab: ylab || 'Expression (log-normalised)', legend: false, xaxis: { type: 'category' } }) };
    });
  }

  function dotplot(div, d, genes, groupCol) {
    var m = d.meta[groupCol], levels = m.levels, cells = d.cells.length;
    var rows = [];
    genes.forEach(function (g) {
      var v = geneVec(d, g), sum = levels.map(function () { return 0; }), pos = sum.slice(), cnt = sum.slice();
      for (var i = 0; i < cells; i++) { var k = m.codes[i]; cnt[k]++; sum[k] += v[i]; if (v[i] > 0) pos[k]++; }
      var mean = sum.map(function (s, k) { return cnt[k] ? s / cnt[k] : 0; });
      var mu = mean.reduce(function (a, b) { return a + b; }, 0) / mean.length;
      var sd = Math.sqrt(mean.reduce(function (a, b) { return a + (b - mu) * (b - mu); }, 0) / Math.max(1, mean.length - 1));
      levels.forEach(function (lv, k) { rows.push({ g: g, lv: lv, mean: mean[k], pct: cnt[k] ? 100 * pos[k] / cnt[k] : 0, z: sd > 0 ? (mean[k] - mu) / sd : 0 }); });
    });
    var lim = rows.reduce(function (a, r) { return Math.max(a, Math.abs(r.z)); }, 1);
    plot(div, function (t) {
      return {
        data: [{ type: 'scatter', mode: 'markers', x: rows.map(function (r) { return r.g; }), y: rows.map(function (r) { return r.lv; }),
          text: rows.map(function (r) { return r.g + ' / ' + r.lv + '<br>mean ' + fmt(r.mean) + '<br>' + Math.round(r.pct) + '% of cells'; }), hoverinfo: 'text',
          marker: { size: rows.map(function (r) { return 4 + 0.22 * r.pct; }), sizemode: 'diameter', color: rows.map(function (r) { return r.z; }), cmin: -lim, cmax: lim,
            colorscale: SEQ_SCALE, colorbar: { title: { text: 'Scaled mean' }, thickness: 10, len: 0.6 },
            line: { color: CHROME[t].surface, width: 1 } } }],
        layout: baseLayout(t, { ylab: groupCol, legend: false, xaxis: { type: 'category', categoryarray: genes }, yaxis: { type: 'category', autorange: 'reversed' }, margin: { l: 110, r: 16, t: 16, b: 80 } })
      };
    });
  }

  function stackedBars(div, xLabels, series, o) {
    plot(div, function (t) {
      var c = CHROME[t], cols = catColors(series.length, t);
      var data = series.map(function (s, k) {
        return { type: 'bar', name: s.name, x: xLabels, y: s.values, marker: { color: cols[k], line: { color: c.surface, width: 2 } },
          customdata: s.counts, hovertemplate: '%{x}<br>' + s.name + ': %{y:.1f}' + (o.percent ? '% (%{customdata} cells)' : '') + '<extra></extra>' };
      });
      return { data: data, layout: baseLayout(t, { title: o.title, xlab: o.xlab, ylab: o.percent ? 'Share of cells' : 'Cells', legend: true, barmode: 'stack', bargap: 0.3,
        xaxis: { type: 'category' }, yaxis: o.percent ? { range: [0, 100], ticksuffix: '%' } : {} }) };
    });
  }

  function scatterQC(div, d, xKey, yKey, groupCol) {
    var x = numVec(d, xKey), y = numVec(d, yKey), m = groupCol ? d.meta[groupCol] : null;
    plot(div, function (t) {
      var levels = m ? m.levels : ['All cells'], cols = catColors(levels.length, t);
      var tr = levels.map(function (lv) { return { x: [], y: [] }; });
      for (var i = 0; i < x.length; i++) {
        if (!isFinite(x[i]) || !isFinite(y[i])) continue;
        var k = m ? m.codes[i] : 0; tr[k].x.push(x[i]); tr[k].y.push(y[i]);
      }
      var type = scType(x.length, 4000);
      return {
        data: levels.map(function (lv, k) {
          return { type: type, mode: 'markers', name: lv, x: tr[k].x, y: tr[k].y, marker: { color: cols[k], size: 3, opacity: 0.5 },
            hovertemplate: lv + '<br>' + xKey + ' %{x}<br>' + yKey + ' %{y}<extra></extra>' };
        }),
        layout: baseLayout(t, { xlab: xKey, ylab: yKey, legend: levels.length > 1 && levels.length <= 30 })
      };
    });
  }

  // ---- Clustering & correlation builders ---------------------------------------------
  // Interactive elbow plot: stdev of each PC, cumulative variance on a second
  // axis, and a shaded band over the dims the run actually used for clustering.
  function elbowPlot(div, pca, o) {
    o = o || {};
    plot(div, function (t) {
      var c = CHROME[t];
      var n = pca.dims.length;
      var hover = pca.dims.map(function (dm, i) {
        return 'PC ' + dm + '<br>stdev ' + fmt(pca.stdev[i]) +
               '<br>variance ' + fmt(pca.var_pct[i]) + '%<br>cumulative ' + fmt(pca.cum_var[i]) + '%';
      });
      var traces = [{
        type: 'scatter', mode: 'lines+markers', x: pca.dims, y: pca.stdev,
        name: 'Stdev', text: hover, hoverinfo: 'text',
        line: { color: CAT[t][0], width: 2 }, marker: { size: 5, color: CAT[t][0] }
      }];
      if (o.showCum !== false) {
        traces.push({
          type: 'scatter', mode: 'lines', x: pca.dims, y: pca.cum_var, yaxis: 'y2',
          name: 'Cumulative variance (%)', text: hover, hoverinfo: 'text',
          line: { color: CAT[t][2], width: 1.5, dash: 'dot' }
        });
      }
      var shapes = [];
      if (o.used_from && o.used_to) {
        shapes.push({
          type: 'rect', x0: o.used_from - 0.5, x1: o.used_to + 0.5, yref: 'paper', y0: 0, y1: 1,
          fillcolor: t === 'light' ? 'rgba(42,120,214,0.10)' : 'rgba(57,135,229,0.18)',
          line: { width: 0 }
        });
      }
      var anns = [];
      if (o.used_from && o.used_to) {
        anns.push({
          x: o.used_to, y: 1, yref: 'paper', xanchor: 'center', yanchor: 'bottom', showarrow: false,
          text: 'dims used: ' + o.used_from + '-' + o.used_to +
                (o.used_var_pct !== undefined && o.used_var_pct !== null ? ' (' + fmt(o.used_var_pct) + '% of var.)' : ''),
          font: { size: 11, color: c.secondary }
        });
      }
      var L = baseLayout(t, {
        xlab: 'Principal component', ylab: 'Standard deviation',
        legend: o.showCum !== false, annotations: anns, shapes: shapes,
        xaxis: { tickmode: 'linear', dtick: n > 40 ? 5 : (n > 20 ? 2 : 1) },
        margin: { l: 56, r: 20, t: 20, b: 48 }
      });
      if (o.showCum !== false) L.yaxis2 = {
        title: { text: 'Cumulative variance (%)', font: { color: c.secondary } },
        gridcolor: c.grid, overlaying: 'y', side: 'right', tickfont: { color: c.muted },
        rangemode: 'tozero', automargin: true
      };
      return { data: traces, layout: L };
    });
  }


  // ------------------------------------------------------------ identity filter
  // Optional, OFF by default. Restricts the Clustering and Embedding views to
  // cells whose identity (any categorical column: SingleR labels, cell_type, ...)
  // is ticked. Identities can be grouped (Immune cells, ...) from the presets and
  // `report: identity_groups` in the config. State is per dataset and shared
  // between the two tabs. `off` holds the UNticked identities, so switching the
  // filter on starts from "everything ticked" and never blanks the plot.
  var IDF = {}, idWidgets = [];
  function idState(d) {
    return IDF[d.id] || (IDF[d.id] = { active: false, col: null, off: {}, custom: [], ver: 0, mask: null, maskVer: -1, nKept: null });
  }
  // Uint8Array of kept cells, or null when the filter is inactive (= every cell).
  function idKeep(d) {
    var s = idState(d), m = s.active && s.col ? d.meta[s.col] : null;
    if (!m || m.type !== 'cat') return null;
    if (s.maskVer === s.ver) return s.mask;
    var n = d.cells.length, mask = new Uint8Array(n), kept = 0;
    var ok = m.levels.map(function (lv) { return !s.off[lv]; });
    for (var i = 0; i < n; i++) { var k = m.codes[i]; if (k !== null && k !== undefined && ok[k]) { mask[i] = 1; kept++; } }
    s.mask = mask; s.maskVer = s.ver; s.nKept = kept;
    return mask;
  }
  onDataset(function () { idWidgets = idWidgets.filter(function (w) { return document.body.contains(w.el); }); idWidgets.forEach(function (w) { w.render(); }); });
  function idCount(d) { var k = idKeep(d); return k ? idState(d).nKept : d.cells.length; }
  function idVer(d) { return idState(d).ver; }
  // Levels matching a group's patterns (case-insensitive regex; a pattern that
  // is not a valid regex falls back to an exact, case-insensitive name match).
  function idGroupLevels(levels, pats) {
    var res = (Array.isArray(pats) ? pats : [pats]).map(function (p) {
      try { return new RegExp(String(p), 'i'); } catch (e) { var q = String(p).toLowerCase(); return { test: function (x) { return String(x).toLowerCase() === q; } }; }
    });
    return levels.filter(function (lv) { return res.some(function (r) { return r.test(lv); }); });
  }
  function idGroups(d, col) {
    var m = d.meta[col], out = [];
    if (!m) return out;
    var defs = DATA.identity_groups || {}, s = idState(d);
    Object.keys(defs).forEach(function (name) {
      var lv = idGroupLevels(m.levels, defs[name]);
      if (lv.length) out.push({ name: name, levels: lv });
    });
    s.custom.forEach(function (g) {
      var lv = g.levels.filter(function (x) { return m.levels.indexOf(x) >= 0; });
      if (lv.length) out.push({ name: g.name, levels: lv, custom: true });
    });
    return out;
  }
  function idChanged(d) {
    idState(d).ver++;
    idWidgets = idWidgets.filter(function (w) { return document.body.contains(w.el); });
    idWidgets.forEach(function (w) { w.render(); if (w.getD() === d) w.change(); });
  }
  // Group values of a differential-expression table -> predicate "is this group
  // kept by the identity filter?". The values are matched to a categorical
  // column of the dataset (the table's grouping, the filter column, any other);
  // a group is kept when its identity is ticked (filter column) or when at
  // least half of its cells are kept. null = filter off; {pass: null} = the
  // groups match no metadata column, so the table cannot be filtered.
  function idGroupPass(d, vals, grouping) {
    var keep = d ? idKeep(d) : null;
    if (!keep) return null;
    var s = idState(d), cats = catCols(d);
    var cand = [grouping, s.col].concat(cats).filter(function (c, i, a) { return c && cats.indexOf(c) >= 0 && a.indexOf(c) === i; });
    for (var q = 0; q < cand.length; q++) {
      var col = cand[q], m = d.meta[col];
      if (!vals.every(function (v) { return m.levels.indexOf(v) >= 0; })) continue;
      if (col === s.col) return { pass: function (v) { return !s.off[v]; }, col: col };
      var tot = m.levels.map(function () { return 0; }), kept = tot.slice();
      for (var i = 0; i < d.cells.length; i++) { var k = m.codes[i]; if (k === null || k === undefined) continue; tot[k]++; if (keep[i]) kept[k]++; }
      return { pass: function (v) { var k = m.levels.indexOf(v); return tot[k] > 0 && kept[k] / tot[k] >= 0.5; }, col: col };
    }
    return { pass: null, col: null };
  }
  // The dataset a table was computed on (same comparison), else the current one.
  function idDatasetOf(T) {
    var c = DATA.datasets.filter(function (d) { return d.comparison && d.comparison === T.comparison; });
    c = c.filter(function (d) { return d.kind === 'merged'; }).concat(c)[0];
    return c ? dsAt(DATA.datasets.indexOf(c)) : (DATA.datasets.length ? ds() : null);
  }
  // The widget: one per tab, all bound to the dataset current when rendered.
  function identityFilter(change, getD) {
    getD = getD || ds;
    var body = h('div', { class: 'stack' }), summary = h('span', { class: 'muted small' });
    var el = h('details', { class: 'idfilter' }, h('summary', null, h('strong', { text: 'Identity filter' }), ' ', summary), body);
    function render() {
      var d = getD(), s = idState(d), cats = catCols(d);
      clear(body);
      if (!cats.length) { summary.textContent = '(no categorical columns)'; return; }
      if (!s.col || cats.indexOf(s.col) < 0) {
        s.col = ['singleR_labels_main', 'SingleR_main', 'cell_type', 'celltype'].filter(function (c) { return cats.indexOf(c) >= 0; })[0] || preferredGroup(d, cats);
      }
      var m = d.meta[s.col], counts = {}, total = d.cells.length;
      m.levels.forEach(function (lv) { counts[lv] = 0; });
      for (var i = 0; i < total; i++) { var k = m.codes[i]; if (k !== null && k !== undefined) counts[m.levels[k]]++; }
      var shown = m.levels.filter(function (lv) { return counts[lv] > 0; });
      var nOn = shown.filter(function (lv) { return !s.off[lv]; }).length;
      summary.textContent = s.active ? '(on: ' + nOn + ' of ' + shown.length + ' ' + s.col + ' identities, ' + fmtInt(idCount(d)) + ' cells)' : '(off \u2014 all cells shown)';
      var act = h('input', { type: 'checkbox', 'aria-label': 'Filter by identity' });
      act.checked = s.active;
      act.addEventListener('change', function () { s.active = act.checked; idChanged(d); });
      var colSel = h('select', { 'aria-label': 'Identity column' }, options(cats)); colSel.value = s.col;
      colSel.addEventListener('change', function () { s.col = colSel.value; s.off = {}; idChanged(d); });
      var setAll = function (on) { s.off = {}; if (!on) shown.forEach(function (lv) { s.off[lv] = true; }); s.active = true; idChanged(d); };
      body.appendChild(h('div', { class: 'toolbar' },
        h('label', { class: 'field inline' }, act, ' Filter by identity'),
        h('label', { class: 'field' }, 'Identity column', colSel),
        h('button', { class: 'btn', type: 'button', text: 'All', onclick: function () { setAll(true); } }),
        h('button', { class: 'btn', type: 'button', text: 'None', onclick: function () { setAll(false); } })));
      var groups = idGroups(d, s.col);
      if (groups.length) {
        var gh = h('div', { class: 'legend idgroups', role: 'group', 'aria-label': 'Identity groups' });
        groups.forEach(function (g) {
          var n = g.levels.reduce(function (a, lv) { return a + counts[lv]; }, 0);
          var on = s.active && shown.every(function (lv) { return (g.levels.indexOf(lv) >= 0) === !s.off[lv]; });
          gh.appendChild(h('button', { type: 'button', 'aria-pressed': on ? 'true' : 'false', 'data-group': g.name,
            title: g.levels.join(', ') + '\nClick: keep only this group. Shift-click: add or remove it.',
            onclick: function (ev) {
              if (ev.shiftKey && s.active) {
                var allOn = g.levels.every(function (lv) { return !s.off[lv]; });
                g.levels.forEach(function (lv) { if (allOn) s.off[lv] = true; else delete s.off[lv]; });
              } else {
                s.off = {}; shown.forEach(function (lv) { if (g.levels.indexOf(lv) < 0) s.off[lv] = true; });
              }
              s.active = true; idChanged(d);
            } }, g.name, h('span', { class: 'muted small', text: ' ' + fmtInt(n) + ' \u00b7 ' + g.levels.length + (g.levels.length === 1 ? ' identity' : ' identities') })));
        });
        body.appendChild(gh);
        body.appendChild(h('p', { class: 'note', text: 'Click a group to keep only its identities; Shift-click adds or removes it. Groups come from the SPARKS presets and report: identity_groups in the config.' }));
      }
      var chips = h('div', { class: 'legend idchips' });
      body.appendChild(chips);
      legendButtons(chips, shown, s.off, function () { s.active = true; idChanged(d); }, { all: m.levels, counts: counts });
      var nameIn = h('input', { type: 'text', placeholder: 'Group name', 'aria-label': 'New group name' });
      body.appendChild(h('div', { class: 'toolbar' }, nameIn,
        h('button', { class: 'btn', type: 'button', text: 'Save ticked identities as a group', onclick: function () {
          var nm = nameIn.value.replace(/^\s+|\s+$/g, '');
          if (!nm) { nameIn.focus(); return; }
          s.custom = s.custom.filter(function (g) { return g.name !== nm; });
          s.custom.push({ name: nm, levels: shown.filter(function (lv) { return !s.off[lv]; }) });
          idChanged(d);
        } }), h('span', { class: 'muted small', text: 'Session only; lasting groups belong in report: identity_groups.' })));
    }
    idWidgets.push({ el: el, render: render, change: change, getD: getD });
    render();
    el._render = render;
    return el;
  }

  // PCA space (PC1 x PC2) coloured by a categorical column. PC coordinates are
  // down-sampled with the panel cells, like the embedding.
  function pcaScatter(div, d, o) {
    o = o || {};
    var m = o.color && d.meta[o.color] ? d.meta[o.color] : null;
    plot(div, function (t) {
      var levels = m ? m.levels : ['All cells'], cols = catColors(levels.length, t);
      var pcs = d.pcs || { pc1: [], pc2: [] };
      var tr = levels.map(function () { return { x: [], y: [], c: [] }; }), keep = idKeep(d);
      for (var i = 0; i < pcs.pc1.length; i++) {
        if (keep && !keep[i]) continue;
        if (!isFinite(pcs.pc1[i]) || !isFinite(pcs.pc2[i])) continue;
        var k = m ? m.codes[i] : 0;
        if (k === null || k === undefined) continue;
        tr[k].x.push(pcs.pc1[i]); tr[k].y.push(pcs.pc2[i]); tr[k].c.push(d.cells[i]);
      }
      var type = scType(pcs.pc1.length);
      return {
        data: levels.map(function (lv, k) {
          if (!tr[k].x.length) return { type: 'scatter', mode: 'markers', x: [], y: [], name: lv };
          return {
            type: type, mode: 'markers', name: lv, x: tr[k].x, y: tr[k].y,
            customdata: tr[k].c, hovertemplate: '%{customdata}<br>' + lv +
              '<br>PC1 %{x}<br>PC2 %{y}<extra></extra>',
            marker: { color: cols[k], size: 4, opacity: 0.7 }
          };
        }),
        layout: baseLayout(t, { xlab: 'PC 1', ylab: 'PC 2', legend: levels.length > 1 && levels.length <= 40,
          xaxis: { showgrid: false, zeroline: false }, yaxis: { showgrid: false, zeroline: false, scaleanchor: 'x' },
          margin: { l: 48, r: 16, t: 8, b: 40 } })
      };
    });
  }

  // Cluster overview UMAP: direct labels at centroids, an HTML legend with
  // toggle buttons (the Loupe "clusters" view pattern) and a small selection
  // readout so lasso sweeps give instant feedback.
  function clusterUmap(div, legendHost, selHost, d, clusterCol) {
    var m = d.meta[clusterCol];
    if (!m || m.type !== 'cat') { showNote(div, 'Column "' + clusterCol + '" is not categorical.'); return; }
    var hidden = {}, cnt = 0;
    function renderSel(cnt) {
      if (!selHost) return;
      clear(selHost);
      if (!cnt) {
        selHost.appendChild(h('p', { class: 'note', text: 'Lasso-select cells here for a quick count; use the Embedding tab for the full selection breakdown.' }));
      } else {
        var nk = idCount(d);
        selHost.appendChild(h('p', null, h('strong', { text: fmtInt(cnt) }), ' cells selected (' + (100 * cnt / nk).toFixed(1) + '%' + (nk < d.cells.length ? ' of the ' + fmtInt(nk) + ' kept by the identity filter' : '') + ')'));
      }
    }
    function draw() {
      var lv = m.levels, codes = m.codes, n = d.cells.length, keep = idKeep(d);
      var present = lv;
      if (keep) {
        var seen = lv.map(function () { return false; });
        for (var j = 0; j < n; j++) { var kj = codes[j]; if (keep[j] && kj !== null && kj !== undefined) seen[kj] = true; }
        present = lv.filter(function (x, k) { return seen[k]; });
      }
      legendButtons(legendHost, present, hidden, draw, { all: lv });
      plot(div, function (t) {
        var cols = catColors(lv.length, t);
        var type = scType(n);
        var ord = range(n).filter(function (i) { return !keep || keep[i]; });
        var marker = {
          size: 4, opacity: ord.map(function (i) { return hidden[lv[codes[i]]] ? 0.04 : 0.8; }),
          color: ord.map(function (i) { return cols[codes[i]]; })
        };
        var text = ord.map(function (i) { return d.cells[i] + '<br>' + clusterCol + ': ' + lv[codes[i]]; });
        // Direct labels at cluster medians (identity never rests on colour alone).
        var xs = lv.map(function () { return []; }), ys = lv.map(function () { return []; });
        for (var q = 0; q < ord.length; q++) { var ci = codes[ord[q]]; if (ci === null || ci === undefined) continue; xs[ci].push(d.x[ord[q]]); ys[ci].push(d.y[ord[q]]); }
        var anns = [];
        lv.forEach(function (name, k) {
          if (hidden[name] || !xs[k].length) return;
          anns.push(centroidLabel(median(xs[k]), median(ys[k]), name, t));
        });
        var L = embedLayout(t, d, { annotations: anns });
        L.uirevision = d.id + '|clusterview|' + idVer(d);
        return { data: [{ type: type, mode: 'markers', x: ord.map(function (i) { return d.x[i]; }),
          y: ord.map(function (i) { return d.y[i]; }), customdata: ord, text: text, hoverinfo: 'text',
          marker: marker, selected: { marker: { opacity: 1 } }, unselected: { marker: { opacity: 0.12 } } }],
          layout: L };
      });
    }
    // Bind the selection handlers *after* the first draw: a bare div only
    // gains .on() once plotly has rendered into it (same pattern as the
    // Embedding tab).
    draw();
    if (!div._bound && div.on) {
      div.on('plotly_selected', function (ev) { cnt = ev && ev.points ? ev.points.length : 0; renderSel(cnt); });
      div.on('plotly_deselect', function () { cnt = 0; renderSel(0); });
      div._bound = true;
      renderSel(0);
    }
    // Handle for the identity filter: redraw over the kept cells, drop the old selection.
    return function () { cnt = 0; renderSel(0); draw(); };
  }

  // Horizontal bars of cells per group (exact counts from the run's facts when
  // available, panel counts otherwise).
  function groupSizeBars(div, d, col) {
    var facts = (d.facts && d.facts.counts && d.facts.counts[col]) || null, keep = idKeep(d);
    var labels, values, exact;
    if (facts && !keep) { labels = facts.levels.slice(); values = facts.counts.slice(); exact = true; }
    else {
      var m = d.meta[col];
      if (!m || m.type !== 'cat') { showNote(div, 'No "' + col + '" column.'); return; }
      labels = m.levels; values = m.levels.map(function () { return 0; });
      for (var i = 0; i < d.cells.length; i++) { var k = m.codes[i]; if (keep && !keep[i]) continue; if (k !== null && k !== undefined) values[k]++; }
      exact = false;
    }
    var order = values.map(function (v, i) { return i; }).filter(function (i) { return !keep || values[i] > 0; })
      .sort(function (a, b) { return values[b] - values[a]; }).slice(0, 40).reverse();
    plot(div, function (t) {
      var cols = catColors(labels.length, t);
      return {
        data: [{
          type: 'bar', orientation: 'h',
          x: order.map(function (i) { return values[i]; }),
          y: order.map(function (i) { return String(labels[i]); }),
          marker: { color: order.map(function (i) { return cols[i]; }) },
          hovertemplate: '%{y}: %{x:,} cells<extra></extra>'
        }],
        layout: baseLayout(t, { xlab: 'Cells', legend: false,
          yaxis: { type: 'category', automargin: true },
          margin: { l: 90, r: 16, t: 8, b: 48 } })
      };
    });
    return { exact: exact };
  }

  // Gene x gene scatter with a least-squares fit line and the Pearson r.
  function corrScatter(div, d, o) {
    o = o || {};
    var gx = geneVec(d, o.x), gy = geneVec(d, o.y);
    var m = o.color && d.meta[o.color] ? d.meta[o.color] : null;
    plot(div, function (t) {
      var levels = m ? m.levels : ['All cells'], cols = catColors(levels.length, t);
      var tr = levels.map(function () { return { x: [], y: [], c: [] }; });
      var sx = 0, sy = 0, sxx = 0, syy = 0, sxy = 0, n = 0;
      for (var i = 0; i < d.cells.length; i++) {
        var xv = gx[i], yv = gy[i];
        if (!isFinite(xv) || !isFinite(yv)) continue;
        var k = m ? m.codes[i] : 0;
        if (k === null || k === undefined) continue;
        tr[k].x.push(xv); tr[k].y.push(yv); tr[k].c.push(d.cells[i]);
        sx += xv; sy += yv; sxx += xv * xv; syy += yv * yv; sxy += xv * yv; n++;
      }
      var r = null, slope = null, icept = null;
      if (n > 2) {
        var cov = sxy / n - (sx / n) * (sy / n);
        var vx = sxx / n - (sx / n) * (sx / n), vy = syy / n - (sy / n) * (sy / n);
        if (vx > 0 && vy > 0) {
          r = cov / Math.sqrt(vx * vy);
          slope = cov / vx; icept = sy / n - slope * (sx / n);
        }
      }
      var type = scType(d.cells.length, 4000);
      var data = levels.map(function (lv, k) {
        if (!tr[k].x.length) return { type: 'scatter', mode: 'markers', x: [], y: [], name: lv };
        return {
          type: type, mode: 'markers', name: lv, x: tr[k].x, y: tr[k].y,
          customdata: tr[k].c, hovertemplate: '%{customdata}<br>' + o.x + ' %{x:.2f}<br>' + o.y + ' %{y:.2f}<extra></extra>',
          marker: { color: cols[k], size: 4, opacity: 0.6 }
        };
      });
      if (slope !== null) {
        var flat = tr.reduce(function (a, s) { return a.concat(s.x); }, []);
        if (flat.length) {
          var xmin = Math.min.apply(null, flat), xmax = Math.max.apply(null, flat);
          data.push({
            type: 'scatter', mode: 'lines', x: [xmin, xmax],
            y: [icept + slope * xmin, icept + slope * xmax],
            name: 'OLS fit', hoverinfo: 'skip', showlegend: false,
            line: { color: CHROME[t].text, width: 1.5, dash: 'dash' }
          });
        }
      }
      var anns = [];
      if (r !== null) {
        anns.push({ x: 0, xref: 'paper', y: 1, yref: 'paper', xanchor: 'left', yanchor: 'bottom',
          showarrow: false, text: 'Pearson r = ' + r.toFixed(3) + ' (n = ' + fmtInt(n) + ' cells)',
          font: { size: 11, color: CHROME[t].secondary } });
      }
      return {
        data: data,
        layout: baseLayout(t, { xlab: o.x, ylab: o.y, legend: levels.length > 1 && levels.length <= 30,
          annotations: anns })
      };
    });
  }

  // Gene-gene correlation heatmap over the genes embedded in the report.
  function corrMatrix(div, corr) {
    heatmapPlot(div, corr.values, corr.genes, corr.genes, { xaxis: { tickangle: 45 }, pad: 110 });
  }

  // ---- Shared builders ----------------------------------------------------------------
  // Layout of every embedding scatter: lasso, no grid, square aspect.
  function embedLayout(t, d, o) {
    var name = d.reduction.toUpperCase();
    return baseLayout(t, Object.assign({
      xlab: name + ' 1', ylab: name + ' 2', legend: false, dragmode: 'lasso',
      xaxis: { showgrid: false, zeroline: false },
      yaxis: { showgrid: false, zeroline: false, scaleanchor: 'x' },
      margin: { l: 48, r: 16, t: 8, b: 40 }
    }, o || {}));
  }
  // Diverging blue-white-red scale (NES, correlations); `simple` keeps three stops.
  function divScale(c, simple) {
    return simple ? [[0, DIV[4]], [0.5, c.mid], [1, DIV[0]]]
      : [[0, DIV[4]], [0.25, DIV[3]], [0.5, c.mid], [0.75, DIV[1]], [1, DIV[0]]];
  }
  // Correlation heatmap (r in [-1, 1]); gene names on both axes.
  function heatmapPlot(div, z, xs, ys, o) {
    plot(div, function (t) {
      return {
        data: [{
          type: 'heatmap', z: z, x: xs, y: ys, zmin: -1, zmax: 1, colorscale: divScale(CHROME[t]),
          colorbar: { title: { text: 'r' }, thickness: 10, len: 0.6 }, xgap: 1, ygap: 1,
          hovertemplate: '%{y} \u00d7 %{x}<br>r = %{z}<extra></extra>'
        }],
        layout: baseLayout(t, { legend: false,
          xaxis: Object.assign({ type: 'category', automargin: true }, o.xaxis),
          yaxis: { type: 'category', autorange: 'reversed', automargin: true },
          margin: { l: o.pad, r: 16, t: 8, b: o.pad } })
      };
    });
  }
  // Toggle buttons for the levels of a categorical column; hidden = {level: true}.
  // opt.all: the full level list when `levels` is a subset, so colours stay
  // those of the unfiltered plot; opt.counts: {level: n} appended to the label.
  function legendButtons(host, levels, hidden, redraw, opt) {
    opt = opt || {};
    clear(host);
    var all = opt.all || levels, cols = catColors(all.length, resolved());
    levels.forEach(function (name, k) {
      var ci = opt.all ? all.indexOf(name) : k;
      host.appendChild(h('button', { type: 'button', 'aria-pressed': hidden[name] ? 'false' : 'true', title: 'Toggle ' + name,
        onclick: function () { hidden[name] = !hidden[name]; redraw(); } },
        h('span', { class: 'swatch', style: { background: cols[ci] } }), name,
        opt.counts && opt.counts[name] !== undefined ? h('span', { class: 'muted small', text: ' ' + fmtInt(opt.counts[name]) }) : null));
    });
  }
  var LABEL_BG = { light: 'rgba(252,252,251,0.7)', dark: 'rgba(26,26,25,0.7)' };
  function centroidLabel(x, y, text, t) {
    return { x: x, y: y, text: text, showarrow: false, font: { size: 11, color: CHROME[t].text }, bgcolor: LABEL_BG[t] };
  }

  // ------------------------------------------------------------------ tabs
  var TABS = [];
  function tab(id, label, available, build) { TABS.push({ id: id, label: label, available: available, build: build, built: false }); }
  function card(title, hint, body) {
    return h('section', { class: 'card' }, h('header', null, h('h3', { text: title }), hint ? h('span', { class: 'muted small hint', text: hint }) : null), body);
  }
  // A card whose body is several stacked parts (controls, plot, notes).
  function tabCard(title, hint) { return card(title, hint, Array.prototype.slice.call(arguments, 2)); }
  function tablesOfKind(kinds) { return DATA.tables.filter(function (t) { return kinds.indexOf(t.kind) >= 0; }); }
  function figuresOf(tabId, group) { return DATA.figures.filter(function (f) { return f.tab === tabId && (group === undefined || (f.group || '') === group); }); }
    // Cards for a list of figure specs. Recognised kinds:
  //   * default            -> a pre-built plotly spec (`f.spec`)
  //   * gsea_projection    -> an interactive embedding coloured by group-level
  //                           NES, with a pathway selector; drawn client-side
  //                           from DATA.datasets + f.by_pathway (no PNG, no server).
  //   * escape_projection  -> an interactive embedding coloured by the *per-cell*
  //                           score of a pathway (escape.UCell / escape.AUCell
  //                           assays embedded as numeric metadata), with a
  //                           pathway selector.
  //   * corr_table_heatmap -> the pipeline's Correlations_*.tsv tables as
  //                           interactive heatmaps (method + group selectors).
  function figureCards(figs, cls) {
    return figs.map(function (f) {
      if (f.kind === 'gsea_projection') return gseaProjectionCard(f, cls);
      if (f.kind === 'escape_projection') return escapeProjectionCard(f, cls);
      if (f.kind === 'corr_table_heatmap') return corrTableCard(f, cls);
      var box = plotBox(cls || '');
      whenVisible(box, function () { specPlot(box, figData(f).spec); });
      return card(f.title, f.group || '', box);
    });
  }

  // Interactive GSEA projection: a UMAP whose cells are coloured by their
  // group's NES on the current pathway. Uses the same diverging scale as the
  // volcano plot (DIV[4] .. c.mid .. DIV[0]) so the meaning of colour is
  // consistent across the report, and the same lasso / dragmode as the
  // Embedding tab.
  function gseaProjectionCard(f, cls) {
    var sel = h('select', { 'aria-label': 'Pathway' },
      f.pathways.map(function (p) { return h('option', { value: p, text: p }); }));
    var box = plotBox(cls || 'tall');
    var desc = h('p', { class: 'note gsea-desc' });
    var card = tabCard(f.title, f.group || '',
      h('div', { class: 'toolbar' }, h('label', { class: 'field' }, 'Pathway', sel)), box, desc);
    var draw = function () {
      var ds = dsAt(f.dataset_index);
      var m = ds.meta[f.grouping_col];
      if (!m || m.type !== 'cat') {
        showNote(box, 'Grouping column "' + f.grouping_col +
                      '" is not in the embedded panel.');
        return;
      }
      var lv = m.levels, codes = m.codes, n = ds.cells.length;
      var pw = figData(f).by_pathway[sel.value];
      if (!pw) { showNote(box, 'No data for this pathway.'); return; }
      var map = {};
      pw.groups.forEach(function (g, k) { map[g] = { NES: pw.NES[k], padj: pw.padj[k] }; });
      var vals = new Float64Array(n);
      for (var i = 0; i < n; i++) {
        var rec = map[lv[codes[i]]];
        vals[i] = rec && isFinite(rec.NES) ? rec.NES : NaN;
      }
      var lim = 1e-6;
      vals.forEach(function (v) { if (isFinite(v)) lim = Math.max(lim, Math.abs(v)); });
      desc.textContent = lv.map(function (g) {
        var r = map[g];
        return r ? (g + ': NES ' + fmt(r.NES) + ' (padj ' + fmt(r.padj) + ')')
                 : (g + ': NES NA');
      }).join(' \u00b7 ');
      plot(box, function (t) {
        var c = CHROME[t];
        var type = scType(n);
        var data = [{
          type: type, mode: 'markers', x: ds.x, y: ds.y, customdata: ds.cells,
          text: ds.cells.map(function (cname, i) {
            return cname + '<br>' + f.grouping_col + ': ' + lv[codes[i]] +
                   '<br>NES: ' + (isFinite(vals[i]) ? fmt(vals[i]) : 'NA');
          }),
          hoverinfo: 'text',
          marker: {
            size: 4, opacity: 0.85,
            color: vals, cmin: -lim, cmax: lim,
            colorscale: divScale(c, true),
            colorbar: { title: { text: 'NES' }, thickness: 10, len: 0.6 }
          }
        }];
        var L = embedLayout(t, ds);
        L.uirevision = ds.id + '|' + sel.value;
        return { data: data, layout: L };
      });
    };
    sel.addEventListener('change', draw);
    whenVisible(box, draw);
    return card;
  }

  // Interactive per-cell pathway-score projection: a UMAP whose cells are
  // coloured by the score the escape assay assigned to *that cell* (MSigDB
  // Hallmark sets scored with UCell / AUCell and embedded as numeric panel
  // columns). This is the per-cell analogue of gseaProjectionCard above (which
  // paints every cell of a group with the group's NES) and the pathway
  // counterpart of the Embedding tab's colour-by-gene.
  // A "Show subcluster" slider picks ONE cluster of a categorical column
  // (seurat_clusters / cell type / condition): the UMAP then scores only that
  // subcluster, so all cells are coloured (never a whole-group NES repeated),
  // and the colour scale is recomputed from the selected cells alone. "All"
  // (the default) keeps every cell on one shared scale.
  function escapeProjectionCard(f, cls) {
    var shortName = function (p) { return p.replace(/^HALLMARK_/, '').replace(/\s*\[[^\]]*\]\s*$/, ''); };
    var sel = h('select', { 'aria-label': 'Pathway' },
      f.pathways.map(function (p) { return h('option', { value: p, text: shortName(p) }); }));
    var box = plotBox(cls || 'tall');
    // -- subcluster slider ---------------------------------------------------
    // level 0 = All (no filter); levels 1..N = the N levels of the chosen
    // categorical column. The dropdown also jumps directly to a level.
    var cats = (function () {
      var d = dsAt(f.dataset_index);
      return catCols(d).filter(function (k) { return (d.meta[k].levels || []).length > 0; });
    })();
    var catSel = cats.length ? h('select', { 'aria-label': 'Subcluster column' },
      cats.map(function (c) { return h('option', { value: c, text: c }); })) : null;
    var lvSel = h('select', { 'aria-label': 'Subcluster', style: { maxWidth: '160px' } });
    var lvRange = h('input', { type: 'range', min: 0, max: 0, step: 1, value: 0, 'aria-label': 'Subcluster' });
    var lvRangeLabel = h('span', { class: 'small', style: { whiteSpace: 'nowrap', color: 'var(--text-2)' }, text: 'All' });
    var curLevels = null;
    var fillLevels = function () {
      if (!catSel) { clear(lvSel); lvRange.max = 0; lvRange.value = 0; lvRange.disabled = true; lvSel.disabled = true; return; }
      var m = dsAt(f.dataset_index).meta[catSel.value];
      curLevels = m ? m.levels : [];
      lvRange.max = Math.max(0, curLevels.length);
      lvRange.disabled = false; lvSel.disabled = false;
      clear(lvSel);
      lvSel.appendChild(h('option', { value: 0, text: 'All' }));
      curLevels.forEach(function (lv, k) { lvSel.appendChild(h('option', { value: k + 1, text: lv })); });
      syncFromRange();
    };
    var syncFromRange = function () {
      var k = +lvRange.value;
      if (lvSel.value !== String(k)) lvSel.value = String(Math.min(k, curLevels ? curLevels.length : 0));
      lvRangeLabel.textContent = k < 1 || !curLevels ? 'All' : curLevels[k - 1];
    };
    var syncFromSelect = function () {
      lvRange.value = lvSel.value; syncFromRange();
    };
    if (catSel) {
      // sensible default: the column the Clustering tab would use
      var pref = ['seurat_clusters', 'cluster', 'cell_type', 'celltype', 'singleR_labels_main', 'SingleR_main', 'condition', 'orig.ident'];
      for (var pi = 0; pi < pref.length; pi++) if (cats.indexOf(pref[pi]) >= 0) { catSel.value = pref[pi]; break; }
      catSel.addEventListener('change', function () { lvRange.value = 0; fillLevels(); draw(); });
    }
    lvRange.addEventListener('input', function () { syncFromRange(); drawSoon(); });
    lvSel.addEventListener('change', function () { syncFromSelect(); draw(); });
    var drawSoon = rafThrottle(function () { draw(); });
    // -------------------------------------------------------------------------
    var card = tabCard(f.title, (f.group || '') + ' - per-cell pathway scores, colour = low to high',
      h('div', { class: 'toolbar' },
        h('label', { class: 'field' }, 'Pathway', sel),
        catSel ? h('label', { class: 'field' }, 'Subcluster column', catSel) : null,
        h('label', { class: 'field' }, 'Subcluster', h('div', { class: 'field inline', style: { flexWrap: 'nowrap' } }, lvRange, lvRangeLabel)),
        h('label', { class: 'field' }, 'Jump to', lvSel)),
      box);
    var draw = function () {
      var ds = dsAt(f.dataset_index);
      var col = sel.value;
      if (!ds.meta[col]) { showNote(box, 'Pathway scores for "' + col + '" are not embedded in this report.'); return; }
      var v = numVec(ds, col), n = ds.cells.length;
      // Index set of the subcluster currently chosen by the slider ("All" = every cell).
      var lvl = +lvRange.value, chosen = null;
      if (catSel && lvl > 0 && curLevels && lvl <= curLevels.length) {
        chosen = curLevels[lvl - 1];
      }
      var keep = null;
      if (chosen !== null) {
        var codes = ds.meta[catSel.value].codes;
        keep = new Uint8Array(n);
        for (var i = 0; i < n; i++) if (codes[i] !== null && codes[i] !== undefined && ds.meta[catSel.value].levels[codes[i]] === chosen) keep[i] = 1;
      }
      var fin = [];
      for (var j = 0; j < n; j++) if (!keep || keep[j]) { if (isFinite(v[j])) fin.push(v[j]); }
      if (!fin.length) { showNote(box, 'All scores are missing for this pathway.'); return; }
      var zmin = Math.min.apply(null, fin), zmax = Math.max.apply(null, fin);
      if (zmax - zmin < 1e-9) { zmax = zmin + 1; }
      var shown = keep ? (function () { var c = 0; for (var q = 0; q < n; q++) if (keep[q]) c++; return c; })() : n;
      plot(box, function (t) {
        var type = scType(n);
        var xs = [], ys = [], text = [], cd = [], vals = [];
        for (var i = 0; i < n; i++) {
          if (keep && !keep[i]) continue;
          var cname = ds.cells[i], grp = catSel ? (function (c) { return c === null || c === undefined ? 'NA' : (ds.meta[catSel.value].levels[c] || 'NA'); })(ds.meta[catSel.value].codes[i]) : null;
          xs.push(ds.x[i]); ys.push(ds.y[i]); cd.push(cname); vals.push(isFinite(v[i]) ? v[i] : null);
          text.push(cname + '<br>' + col + ': ' + (isFinite(v[i]) ? fmt(v[i]) : 'NA') + (grp ? '<br>' + catSel.value + ': ' + grp : ''));
        }
        var data = [{
          type: type, mode: 'markers', x: xs, y: ys, customdata: cd,
          text: text, hoverinfo: 'text',
          marker: {
            size: 4, opacity: 0.85,
            color: vals, cmin: zmin, cmax: zmax, colorscale: SEQ_SCALE,
            colorbar: { title: { text: 'Score' }, thickness: 10, len: 0.6 }
          }
        }];
        var L = embedLayout(t, ds);
        L.title = { text: (chosen !== null ? chosen + ' only \u00b7 ' + fmtInt(shown) + ' of ' + fmtInt(n) + ' cells' : 'All cells \u00b7 ' + fmtInt(n) + ' cells'), font: { size: 12 }, x: 0, xanchor: 'left', y: 0.995, yanchor: 'top' };
        L.uirevision = ds.id + '|escape|' + col + '|' + (chosen === null ? 'all' : chosen);
        return { data: data, layout: L };
      });
    };
    sel.addEventListener('change', draw);
    fillLevels();
    whenVisible(box, draw);
    return card;
  }

  // Interactive heatmaps built from the pipeline's Correlations_*.tsv tables
  // (gene set X vs gene set Y, globally and per group x condition). One card
  // per (comparison, unit, grouping); a method dropdown (Pearson / Spearman)
  // and a scope dropdown (Global + each cluster | condition) pick the matrix.
  function corrTableCard(f, cls) {
    var methods = f.methods || [];
    var mSel = h('select', { 'aria-label': 'Method' }, options(range(methods.length), function (i) { return methods[i]; }));
    var sSel = h('select', { 'aria-label': 'Group' });
    var box = plotBox(cls || 'tall');
    var card = tabCard(f.title, f.group || '',
      h('div', { class: 'toolbar' },
        h('label', { class: 'field' }, 'Method', mSel),
        h('label', { class: 'field' }, 'Group', sSel)),
      box);
    function current() {
      var m = (figData(f).data || [])[+mSel.value];
      return m && m.scopes && m.scopes[+sSel.value] ? m : null;
    }
    var draw = function () {
      var m = current();
      if (!m) { showNote(box, 'No correlation matrix available.'); return; }
      var sc = m.scopes[+sSel.value];
      heatmapPlot(box, sc.values, m.genes_y, m.genes_x, { pad: 90 });
    };
    var fillScopes = function () {
      var m = (figData(f).data || [])[+mSel.value], sc = m ? m.scopes : [];
      fillSelect(sSel, range(sc.length), function (i) { return sc[i].scope; });
    };
    mSel.addEventListener('change', function () { fillScopes(); draw(); });
    sSel.addEventListener('change', draw);
    // the scope list and the first draw wait until the card is on screen (its
    // matrices are decoded then, not when the tab is opened)
    whenVisible(box, function () { fillScopes(); draw(); });
    return card;
  }

  // A card with a select of tables and a tableView of the chosen one.
  // o: field (label), aria, view(T) -> tableView options.
  function tableBrowser(title, hint, sets, o) {
    var host = h('div');
    var sel = h('select', { 'aria-label': o.aria || o.field, style: { maxWidth: 'min(520px, 100%)' } },
      options(range(sets.length), function (i) { return sets[i].label; }));
    var show = function () {
      clear(host); var T = sets[+sel.value];
      tableView(host, T, o.view ? o.view(T) : { filename: T.id });
    };
    sel.addEventListener('change', show);
    show();
    return card(title, hint, h('div', null, h('label', { class: 'field' }, o.field, sel), host));
  }
  function nav(id) { activate(id, true); }
  function pickCol(T, cands) { for (var i = 0; i < cands.length; i++) if (T.cols.indexOf(cands[i]) >= 0) return cands[i]; return null; }
  var RUN = (DATA.settings && DATA.settings.run) || {};
  function ranOff(flag) { return RUN[flag] === false; }
  function kv(pairs) {
    var dl = h('dl', { class: 'kv' });
    pairs.forEach(function (p) { if (p[1] === null || p[1] === undefined || p[1] === '') return; dl.appendChild(h('dt', { text: p[0] })); dl.appendChild(h('dd', { text: Array.isArray(p[1]) ? p[1].join(', ') : String(p[1]) })); });
    return dl;
  }
  function countsTable(c, label) {
    var tot = c.counts.reduce(function (a, b) { return a + b; }, 0);
    return makeTable([label, 'cells', 'percent'], {
      [label]: c.levels.slice(), cells: c.counts.slice(),
      percent: c.counts.map(function (v) { return tot ? Math.round(1000 * v / tot) / 10 : 0; }) });
  }

  // ---- Overview
  tab('overview', 'Overview', function () { return true; }, function (root) {
    root.appendChild(guide(h('span', null, 'One page per run: ', h('b', { text: 'tiles' }), ' are totals over all cells on disk (not the sampled cells embedded in this report); ', h('b', { text: 'top markers' }), ' lists each group\u2019s strongest marker genes by average log2 fold-change; ', h('b', { text: 'Jump to' }), ' navigates to the detailed tab for each analysis.')));
    var S = DATA.summary;
    var tiles = [['cells', 'Cells'], ['samples', 'Samples'], ['conditions', 'Conditions'], ['genes', 'Genes'], ['clusters', 'Clusters'], ['tables', 'Result tables'], ['files', 'Files']];
    root.appendChild(h('div', { class: 'tiles' }, tiles.filter(function (t) { return S[t[0]] !== null && S[t[0]] !== undefined; }).map(function (t) {
      return h('div', { class: 'tile' }, h('div', { class: 'v', text: fmtInt(S[t[0]]) }), h('div', { class: 'l', text: t[1] }));
    })));
    var left = figureCards(figuresOf('overview'), 'short'), right = [];
    if (DATA.datasets.length) {
      var dsRows = DATA.datasets.map(function (d) { return d; });
      left.push(card('Datasets', 'objects saved by the run', (function () {
        var host = h('div');
        tableView(host, makeTable(['dataset', 'kind', 'comparison', 'cells', 'genes', 'clusters'], {
          dataset: dsRows.map(function (d) { return d.label; }), kind: dsRows.map(function (d) { return d.kind; }),
          comparison: dsRows.map(function (d) { return d.comparison || ''; }), cells: dsRows.map(function (d) { return d.facts.cells; }),
          genes: dsRows.map(function (d) { return d.facts.genes; }), clusters: dsRows.map(function (d) { return d.facts.clusters_n === undefined ? null : d.facts.clusters_n; }) }),
          { filename: 'sparks_datasets', pageSize: 10 });
        return host;
      })()));
    }
    var marks = tablesOfKind(['markers_all', 'cluster_markers', 'deg_sig'])[0];
    if (marks) {
      tdata(marks);
      var gc = pickCol(marks, ['gene', 'Gene']), cc = pickCol(marks, ['cluster', 'group']), lc = pickCol(marks, ['avg_log2FC', 'logFC']);
      if (gc && cc && lc) {
        var byG = {};
        for (var i = 0; i < marks.n; i++) { var g = String(marks.data[cc][i]); (byG[g] = byG[g] || []).push(i); }
        var dl = h('dl', { class: 'kv' });
        Object.keys(byG).sort(function (a, b) { return a.localeCompare(b, undefined, { numeric: true }); }).forEach(function (g) {
          var ii = byG[g].filter(function (i) { return isNum(marks.data[lc][i]); }).sort(function (a, b) { return marks.data[lc][b] - marks.data[lc][a]; }).slice(0, 4);
          dl.appendChild(h('dt', { text: g })); dl.appendChild(h('dd', { text: ii.map(function (i) { return marks.data[gc][i]; }).join(', ') }));
        });
        right.push(card('Top markers', marks.label, dl));
      }
    }
    var cmp = S.comparisons || [];
    right.push(card('Run', null, kv([['Results folder', DATA.meta.results_dir_name], ['Comparisons', cmp.length ? cmp : '—'],
      ['Species', DATA.meta.species || '—'], ['Generated', DATA.meta.generated], ['SPARKS', DATA.meta.version]])));
    var jump = TABS.filter(function (t) { return t.id !== 'overview' && t.available(); }).map(function (t) {
      return h('button', { class: 'btn', type: 'button', text: t.label, onclick: function () { nav(t.id); } });
    });
    right.push(card('Jump to', null, h('div', { class: 'toolbar', style: { marginBottom: 0 } }, jump)));
    root.appendChild(h('div', { class: 'grid g2 mt' }, h('div', { class: 'stack' }, left), h('div', { class: 'stack' }, right)));
  });

  // ---- QC
  tab('qc', 'QC', function () {
    return figuresOf('qc').length > 0 || DATA.datasets.length > 0 || !!DATA.settings || !!(DATA.qc && DATA.qc.retention) ||
      DATA.images.some(function (i) { return i.category === 'QC'; });
  }, function (root) {
    root.appendChild(guide(h('span', null, 'How to read: each ', h('b', { text: 'violin' }), ' is the distribution of one QC metric per sample after filtering \u2014 wide violins or differing medians mean uneven library quality across samples; ', h('b', { text: 'percent.mt' }), ' rising with nCount_RNA suggests stressed or dying cells. The ', h('b', { text: 'retention table' }), ' compares cells before and after QC + doublet removal: a sample losing a large share was low-quality.')));
    var Sx = DATA.settings, top = [];
    if (Sx) {
      var q = Sx.qc || {};
      top.push(card('Filtering thresholds', 'from config_used.yaml', h('div', null, kv([
        ['Min detected genes (>)', q.min_features], ['Max detected genes (<)', q.max_features], ['Max counts (<)', q.max_counts],
        ['Max mitochondrial % (<)', q.max_mt_percent], ['Min cells per gene', q.min_cells], ['Mitochondrial pattern', Sx.mt_pattern],
        ['Gene removal pattern', Sx.gene_removal_pattern]]), h('p', { class: 'note', text: 'Doublets were removed with scDblFinder after these filters.' }))));
    }
    var R = DATA.qc || {};
    if (R.retention) {
      var hostR = h('div');
      tableView(hostR, makeTable(R.retention.cols, R.retention.data), { filename: 'sparks_cell_retention', pageSize: 15 });
      top.push(card('Cell retention by sample', 'before filtering → after QC and doublet removal', hostR));
    }
    if (top.length) root.appendChild(h('div', { class: 'grid g2' }, top));
    var figs = figuresOf('qc', '');
    if (figs.length) root.appendChild(h('div', { class: 'grid g2 mt' }, figureCards(figs)));

    if (DATA.datasets.length) {
      var host = h('div', { class: 'stack' }), sel = datasetSelect();
      root.appendChild(h('div', { class: 'mt' }, card('Per-sample QC (after filtering)', 'violins from the embedded cells; summary table from all cells', h('div', { class: 'stack' }, sel, host))));
      var draw = function () {
        var d = ds(), F = d.facts || {};
        clear(host);
        var g = d.meta['orig.ident'] ? 'orig.ident' : (d.meta.condition ? 'condition' : preferredGroup(d));
        var metrics = ['nFeature_RNA', 'nCount_RNA', 'percent.mt'].filter(function (m) { return d.meta[m] && d.meta[m].type === 'num'; });
        if (F.samples) {
          var S = F.samples, cols = ['sample', 'cells'].concat(S.condition ? ['condition'] : [], S.quant_format ? ['input format'] : []);
          var tbl = makeTable(cols, { sample: S.sample, cells: S.cells, condition: S.condition, 'input format': S.quant_format });
          var hs = h('div'); tableView(hs, tbl, { filename: 'sparks_samples', pageSize: 15 });
          var note = Sx && Sx.input && Sx.input.save_raw_matrix ? 'Raw, pre-QC count matrices were saved per sample under <comparison_group>/RawMatrix/<folder_id>/ (' + (Sx.input.raw_matrix_format || 'mtx') + ').' : null;
          host.appendChild(h('div', null, h('h3', { text: 'Samples and input data' }), hs, note ? h('p', { class: 'note', text: note }) : null));
        }
        if (F.qc) {
          var hq = h('div'); tableView(hq, makeTable(F.qc.cols, F.qc.data), { filename: 'sparks_qc_summary', pageSize: 15 });
          host.appendChild(h('div', null, h('h3', { text: 'QC summary (median, Q1, Q3)' }), hq));
        }
        if (!metrics.length || !g) { host.appendChild(emptyNote('No QC metric columns in this dataset.')); return; }
        var row = h('div', { class: 'grid g3' });
        metrics.forEach(function (m) {
          var b = plotBox('short'); row.appendChild(b);
          violin(b, d, d.meta[m].values, g, m, m);
        });
        host.appendChild(row);
        if (d.meta.nCount_RNA && d.meta.nCount_RNA.type === 'num') {
          var sc = h('div', { class: 'grid g2' });
          ['percent.mt', 'nFeature_RNA'].filter(function (m) { return d.meta[m] && d.meta[m].type === 'num'; }).forEach(function (m) {
            var b = plotBox('short'); sc.appendChild(b);
            scatterQC(b, d, 'nCount_RNA', m, g);
          });
          host.appendChild(sc);
        }
        var cc = F.counts || {}, blocks = [];
        [['Phase', 'Cell cycle phase', 'cell_cycle'], ['Assigned_Sex', 'Sex assignment', 'sex_scoring'], ['scDblFinder.class', 'Doublet class', null]].forEach(function (p) {
          if (cc[p[0]]) { var hh = h('div'); tableView(hh, countsTable(cc[p[0]], p[0]), { filename: 'sparks_' + p[0] }); blocks.push(card(p[1], 'all cells', hh)); }
          else if (p[2] && RUN[p[2]]) blocks.push(card(p[1], null, notice('Enabled in the configuration but no ' + p[0] + ' column was found in this object.', true)));
        });
        if (blocks.length) host.appendChild(h('div', { class: 'grid g3' }, blocks));
        else host.appendChild(notice('Cell cycle and sex scoring were not run for this dataset.'));
      };
      draw(); onDataset(draw);
    }
    var alevin = figuresOf('qc', 'Alevin barcode diagnostics');
    if (alevin.length) root.appendChild(h('div', { class: 'mt' }, card('Alevin barcode-level diagnostics', 'whitelisted barcodes are opaque', h('div', { class: 'grid g3' }, figureCards(alevin)))));
    var qcImgs = DATA.images.filter(function (i) { return i.category === 'QC'; });
    if (qcImgs.length) root.appendChild(h('div', { class: 'mt' }, card('Pipeline QC figures', qcImgs.length + ' images (pre / post filtering)', gallery(qcImgs, false))));
  });

  // ---- Clustering (Loupe "clusters"-style overview: elbow + PCA + clusters) ----
  tab('clustering', 'Clustering', function () {
    // heads only: categorical columns are those with exact counts in `facts`
    return DATA.datasets.some(function (d) {
      return (d.pca && d.pca.dims && d.pca.dims.length > 1) || (d.facts && d.facts.counts && Object.keys(d.facts.counts).length > 0);
    });
  }, function (root) {
    if (!DATA.datasets.length) { root.appendChild(emptyNote('No datasets in this report.')); return; }
    root.appendChild(guide(h('span', null, 'How to read: the ', h('b', { text: 'elbow plot' }), ' shows the standard deviation of each principal component \u2014 clustering uses the components up to the shaded bend, where the curve flattens. On the ', h('b', { text: 'UMAP and PCA panels' }), ' each colour is one group of the selected column; compact, well-separated colours mean distinct populations. The ', h('b', { text: 'size bars' }), ' give cell counts per group (exact counts over all cells).')));
    var dsSel = datasetSelect();
    if (dsSel) root.appendChild(h('div', { class: 'toolbar' }, dsSel));
    var host = h('div', { class: 'stack' });
    root.appendChild(host);
    var lastClusterCol = null;
    var draw = function () {
      var d = ds();
      clear(host);
      var cats = catCols(d);
      var clusterCol = lastClusterCol && cats.indexOf(lastClusterCol) >= 0 ? lastClusterCol
        : (cats.indexOf('seurat_clusters') >= 0 ? 'seurat_clusters' : preferredGroup(d, cats));
      lastClusterCol = clusterCol;
      if (!clusterCol) {
        host.appendChild(notice('This dataset has no categorical metadata to cluster by.'));
        return;
      }
      // Row 1: elbow plot (interactive) + run info.
      if (d.pca && d.pca.dims && d.pca.dims.length > 1) {
        var elbowBox = plotBox('tall');
        var infoHost = h('div', { class: 'stack' });
        host.appendChild(h('div', { class: 'grid g-main' },
          card('Elbow plot (PCA)', 'stdev per principal component; shaded band = dims used; hover for variance',
            h('div', null, elbowBox, infoHost)),
          h('section', { class: 'card' }, h('header', null, h('h3', { text: 'Dimensionality' })),
            h('div', { class: 'stack' },
              kv([['PCA dimensions stored', d.pca.dims.length],
                  ['Dims used for clustering', d.pca.used_from && d.pca.used_to ? d.pca.used_from + '-' + d.pca.used_to : null],
                  ['Variance in used dims', d.pca.used_var_pct !== undefined && d.pca.used_var_pct !== null ? d.pca.used_var_pct + '%' : null],
                  ['Clustering reduction', d.pca.cluster_reduction || null],
                  ['Embedding shown here', d.reduction.toUpperCase()],
                  ['Clusters (' + clusterCol + ')', (d.meta[clusterCol] && d.meta[clusterCol].levels.length) || null]]),
              h('p', { class: 'note', text: d.pca.cluster_reduction && d.pca.cluster_reduction !== 'pca'
                ? 'Clustering ran on Harmony-corrected dimensions (' + d.pca.cluster_reduction + '); the elbow below is the raw PCA of this object, so treat it as indicative.'
                : 'Clustering and this elbow use the same PCA space.' })))));
        elbowPlot(elbowBox, d.pca, { used_from: d.pca.used_from, used_to: d.pca.used_to, used_var_pct: d.pca.used_var_pct });
      }
      // Row 2: cluster UMAP + PCA scatter, both coloured by the cluster column.
      var refresh = function () {
        if (d.pcs && d.pcs.pc1 && d.pcs.pc1.length) pcaScatter(pcaBox, d, { color: pcaSel.value });
        if (redrawUmap) redrawUmap();
        drawSizes();
      };
      var redrawUmap = null;
      host.appendChild(identityFilter(function () { if (host.contains(umapBox)) refresh(); }));
      var colSel = h('select', { 'aria-label': 'Colour clusters by' }, options(cats));
      colSel.value = clusterCol;
      colSel.addEventListener('change', function () { lastClusterCol = colSel.value; draw(); });
      var umapBox = plotBox('tall'), legend = h('div', { class: 'legend' }), selRead = h('div');
      var pcaBox = plotBox('tall');
      var pcaSel = h('select', { 'aria-label': 'Colour PCA by' }, options(cats));
      pcaSel.value = clusterCol;
      pcaSel.addEventListener('change', function () { pcaScatter(pcaBox, d, { color: pcaSel.value }); });
      host.appendChild(h('div', { class: 'grid g2' },
        card('Clusters on the embedding', 'toggle clusters in the legend; lasso for a quick count',
          h('div', null,
            h('div', { class: 'toolbar' }, h('label', { class: 'field' }, 'Cluster column', colSel)),
            umapBox, legend, selRead)),
        card('PCA space (PC1 x PC2)', 'the same cells in PCA space',
          h('div', null,
            h('div', { class: 'toolbar' }, h('label', { class: 'field' }, 'Colour by', pcaSel)),
            pcaBox))));
      if (d.pcs && d.pcs.pc1 && d.pcs.pc1.length) pcaScatter(pcaBox, d, { color: pcaSel.value });
      else showNote(pcaBox, 'PC coordinates are not embedded for this dataset.');
      redrawUmap = clusterUmap(umapBox, legend, selRead, d, clusterCol);
      // Row 3: cluster sizes (exact counts when the run saved them).
      var sizeBox = plotBox('short'), sizeNote = h('p', { class: 'note' });
      function drawSizes() {
        var res = groupSizeBars(sizeBox, d, clusterCol);
        if (res && res.exact) sizeNote.textContent = 'Exact cell counts over all ' + fmtInt(d.facts ? d.facts.cells : d.cells.length) + ' cells.';
        else if (idCount(d) < d.cells.length) sizeNote.textContent = 'Counts over the ' + fmtInt(idCount(d)) + ' cells kept by the identity filter (of ' + fmtInt(d.cells.length) + ' embedded in this report).';
        else sizeNote.textContent = 'Counts over the ' + fmtInt(d.cells.length) + ' cells embedded in this report.';
      }
      drawSizes();
      host.appendChild(h('div', { class: 'mt' }, card('Cells per ' + clusterCol, null,
        h('div', null, sizeBox, sizeNote))));
    };
    draw();
    onDataset(draw);
    themeListeners.push(function () { if (document.body.contains(host)) draw(); });
  });

  // ---- Embedding explorer
  tab('embedding', 'Embedding', function () { return DATA.datasets.length > 0; }, function (root) {
    root.appendChild(guide(h('span', null, 'How to read: every point is one cell placed on the ', h('b', { text: 'UMAP' }), ' (neighbourhood-preserving; distances between clusters are qualitative, not metric). ', h('b', { text: 'Colour by' }), ' any metadata, QC metric, ', h('b', { text: 'pathway score' }), ' or embedded ', h('b', { text: 'gene' }), ' (blue = low, dark = high). ', h('b', { text: 'Lasso' }), ' or box-select cells to break them down by category, compare genes, and export barcodes; legend entries hide a category.')));
    var hidden = {}, sel = [], selSet = null, cache = {};
    var plotDiv = plotBox('tall'), legend = h('div', { class: 'legend' });
    var colorSel = h('select', { 'aria-label': 'Colour by' }), size = h('input', { type: 'range', min: 1, max: 10, step: 0.5, value: 4, 'aria-label': 'Point size' });
    var opac = h('input', { type: 'range', min: 0.1, max: 1, step: 0.05, value: 0.8, 'aria-label': 'Opacity' });
    var selBody = h('div', { class: 'stack' });
    var dsSel = datasetSelect();

    function fillColor() {
      var d = ds(), cats = catCols(d), nums = numCols(d), genes = geneNames(d);
      // Per-cell pathway scores (escape assays) are numeric metadata; group them
      // under their own heading so the QC metrics stay findable.
      var pathways = (d.pathway_cols || []).filter(function (k) { return nums.indexOf(k) >= 0; });
      nums = nums.filter(function (k) { return pathways.indexOf(k) < 0; });
      clear(colorSel);
      var add = function (label, items) { if (items.length) colorSel.appendChild(h('optgroup', { label: label }, options(items))); };
      add('Categories', cats); add('QC & numeric', nums); add('Pathway scores', pathways); add('Genes', genes);
      colorSel.value = preferredGroup(d, cats) || (nums[0] || genes[0]);
      hidden = {}; sel = []; selSet = null; cache = {};
    }
    // Label positions (per-level medians) over all cells or over the kept ones.
    function centersOf(d, key, keep) {
      var levels = d.meta[key].levels, centers = {};
      if (levels.length > 1 && levels.length <= 40) {
        var xs = levels.map(function () { return []; }), ys = levels.map(function () { return []; }), codes = d.meta[key].codes;
        for (var i = 0; i < d.cells.length; i++) { if (keep && !keep[i]) continue; var c = codes[i]; if (c === null || c === undefined) continue; xs[c].push(d.x[i]); ys[c].push(d.y[i]); }
        levels.forEach(function (lv, k) { if (xs[k].length) centers[lv] = [median(xs[k]), median(ys[k])]; });
      }
      return centers;
    }
    // Per (dataset, colour key): draw order, labels and label positions. Computed once.
    function prep(d, key) {
      var ck = d.id + '|' + key;
      if (cache[ck]) return cache[ck];
      var n = d.cells.length, isCat = d.meta[key] && d.meta[key].type === 'cat';
      var vals = isCat ? null : numVec(d, key);
      var ord = range(n);
      if (!isCat) ord.sort(function (a, b) { var x = vals[a], y = vals[b]; x = isFinite(x) ? x : -Infinity; y = isFinite(y) ? y : -Infinity; return x - y; });
      var pos = new Int32Array(n); ord.forEach(function (c, p) { pos[c] = p; });
      var labels = isCat ? labelsOf(d, key) : null, levels = isCat ? d.meta[key].levels : [];
      var centers = isCat ? centersOf(d, key, null) : {};
      var text = ord.map(function (i) { return d.cells[i] + '<br>' + (isCat ? labels[i] : key + ': ' + fmt(vals[i])); });
      cache[ck] = { isCat: isCat, vals: vals, ord: ord, pos: pos, labels: labels, levels: levels, centers: centers, text: text,
        x: ord.map(function (i) { return d.x[i]; }), y: ord.map(function (i) { return d.y[i]; }) };
      return cache[ck];
    }
    function draw() {
      var d = ds(), key = colorSel.value;
      if (!key) { showNote(plotDiv, 'No metadata or genes to colour by.'); return; }
      var P = prep(d, key), n = d.cells.length, keep = idKeep(d);
      // View = the cached draw order, restricted to the cells kept by the identity filter.
      var V = { ord: P.ord, pos: P.pos, x: P.x, y: P.y, text: P.text, centers: P.centers, levels: P.levels };
      if (keep) {
        V = { ord: [], pos: new Int32Array(n).fill(-1), x: [], y: [], text: [], centers: P.isCat ? centersOf(d, key, keep) : {}, levels: P.levels };
        for (var p = 0; p < P.ord.length; p++) {
          var ci = P.ord[p];
          if (!keep[ci]) continue;
          V.pos[ci] = V.ord.length; V.ord.push(ci); V.x.push(P.x[p]); V.y.push(P.y[p]); V.text.push(P.text[p]);
        }
        if (P.isCat) {
          var codes0 = d.meta[key].codes, seen = P.levels.map(function () { return false; });
          V.ord.forEach(function (i) { var k = codes0[i]; if (k !== null && k !== undefined) seen[k] = true; });
          V.levels = P.levels.filter(function (lv, k) { return seen[k]; });
        }
      }
      renderLegend(V.levels, P.levels);
      plot(plotDiv, function (t) {
        var cols = P.isCat ? catColors(P.levels.length, t) : null;
        var marker = { size: +size.value };
        if (P.isCat) {
          var codes = d.meta[key].codes;
          marker.color = V.ord.map(function (i) { return cols[codes[i]]; });
          marker.opacity = V.ord.map(function (i) { return hidden[P.labels[i]] ? 0.04 : +opac.value; });
        } else {
          marker.color = V.ord.map(function (i) { var v = P.vals[i]; return isFinite(v) ? v : null; }); marker.opacity = +opac.value;
          marker.colorscale = SEQ_SCALE;
          marker.colorbar = { title: { text: key }, thickness: 10, len: 0.6 };
        }
        var trace = {
          type: scType(V.ord.length), mode: 'markers', x: V.x, y: V.y,
          customdata: V.ord, marker: marker, hoverinfo: 'text', text: V.text,
          selected: { marker: { opacity: 1 } }, unselected: { marker: { opacity: 0.12 } }
        };
        if (selSet) trace.selectedpoints = sel.map(function (i) { return V.pos[i]; });
        var anns = [];
        Object.keys(V.centers).forEach(function (lv) {
          if (hidden[lv]) return;
          anns.push(centroidLabel(V.centers[lv][0], V.centers[lv][1], lv, t));
        });
        var L = embedLayout(t, d, { annotations: anns });
        L.uirevision = d.id + '|' + idVer(d);
        return { data: [trace], layout: L };
      });
      if (!plotDiv._bound) {
        plotDiv._bound = true;
        plotDiv.on('plotly_selected', function (ev) {
          if (!ev || !ev.points) return;
          sel = ev.points.map(function (p) { return p.customdata; }); selSet = sel.length ? new Set(sel) : null; renderSel();
        });
        plotDiv.on('plotly_deselect', function () { sel = []; selSet = null; renderSel(); });
      }
      renderSel();
    }
    var drawSoon = rafThrottle(draw);
    var lastLevels = [], lastAll = null;
    function renderLegend(levels, all) {
      lastLevels = levels; lastAll = all;
      legendButtons(legend, levels, hidden, draw, { all: all });
    }
    var groupSel = h('select', { 'aria-label': 'Break selection down by' });
    var groupChoice = null;
    groupSel.addEventListener('change', function () { groupChoice = groupSel.value; renderSel(); });
    function renderSel() {
      var d = ds(), n = d.cells.length, keep = idKeep(d), nk = idCount(d);
      clear(selBody);
      if (!sel.length) {
        selBody.appendChild(h('p', { class: 'note', text: 'Use the lasso or box tool in the plot toolbar to select cells. Double-click the plot to clear. Click a legend entry to hide a category.' }));
        return;
      }
      var isSel = new Uint8Array(n); sel.forEach(function (i) { isSel[i] = 1; });
      selBody.appendChild(h('p', null, h('strong', { text: fmtInt(sel.length) }), ' cells selected (' + (100 * sel.length / nk).toFixed(1) + '% of ' + fmtInt(nk) + (nk < n ? ' kept by the identity filter' : '') + ')'));
      var cats = catCols(d);
      if (cats.length) {
        fillSelect(groupSel, cats);
        groupSel.value = groupChoice && cats.indexOf(groupChoice) >= 0 ? groupChoice : preferredGroup(d, cats);
        selBody.appendChild(h('label', { class: 'field' }, 'Break down by', groupSel));
        var m = d.meta[groupSel.value], cnt = m.levels.map(function () { return 0; }), tot = cnt.slice();
        for (var i = 0; i < n; i++) { if (keep && !keep[i]) continue; var ck = m.codes[i]; if (ck === null || ck === undefined) continue; tot[ck]++; if (isSel[i]) cnt[ck]++; }
        var cols = catColors(m.levels.length, resolved()), bars = h('div', { class: 'bars' });
        m.levels.forEach(function (lv, k) {
          if (!cnt[k]) return;
          bars.appendChild(h('div', { class: 'bar-row', title: cnt[k] + ' of ' + tot[k] + ' ' + lv + ' cells' }, h('span', { class: 'lab', text: lv }),
            h('span', { class: 'bar-track' }, h('span', { class: 'bar-fill', style: { width: (100 * cnt[k] / sel.length) + '%', background: cols[k], display: 'block' } })),
            h('span', { class: 'small', text: (100 * cnt[k] / sel.length).toFixed(1) + '%' })));
        });
        selBody.appendChild(bars);
      }
      // Quick look: panel genes, selection vs rest.
      var gl = geneNames(d), rows = gl.map(function (g) {
        var v = geneVec(d, g), a = 0, b = 0;
        for (var i = 0; i < n; i++) { if (isSel[i]) a += v[i]; else if (!keep || keep[i]) b += v[i]; }
        var ma = a / sel.length, mb = nk > sel.length ? b / (nk - sel.length) : 0;
        return { g: g, a: ma, b: mb, d: ma - mb };
      }).sort(function (p, q) { return q.d - p.d; });
      if (rows.length && nk > sel.length) {
        var tb = h('table', { class: 'tbl' }, h('thead', null, h('tr', null, ['Gene', 'Selected', 'Rest', 'Δ'].map(function (x) { return h('th', { text: x }); }))),
          h('tbody', null, rows.slice(0, 8).map(function (r) { return h('tr', null, h('td', { text: r.g }), h('td', { class: 'num', text: fmt(r.a) }), h('td', { class: 'num', text: fmt(r.b) }), h('td', { class: 'num', text: fmt(r.d) })); })));
        selBody.appendChild(h('div', null, h('h3', { text: 'Higher in selection' }), h('div', { class: 'tbl-wrap', style: { maxHeight: '240px' } }, tb),
          h('p', { class: 'note', text: 'Quick look over the ' + gl.length + ' genes embedded in this report (mean log-normalised expression). Run full differential expression on a selection in the explorer app.' })));
      }
      var mk = function () { return sel.map(function (i) { return d.cells[i]; }); };
      selBody.appendChild(h('div', { class: 'toolbar', style: { marginBottom: 0 } },
        h('button', { class: 'btn primary', type: 'button', text: 'Download barcodes', onclick: function () {
          var gcol = cats.length ? groupSel.value : null, g = gcol ? labelsOf(d, gcol) : null;
          var cols = gcol ? ['barcode', gcol] : ['barcode'];
          download('sparks_selection.csv', toCSV(cols, function (c, k) { return c === 'barcode' ? d.cells[sel[k]] : g[sel[k]]; }, sel.length));
        } }),
        h('button', { class: 'btn', type: 'button', text: 'Copy', onclick: function (e) {
          var btn = e.currentTarget, txt = mk().join('\n');
          var done = function () { btn.textContent = 'Copied'; setTimeout(function () { btn.textContent = 'Copy'; }, 1200); };
          if (navigator.clipboard && navigator.clipboard.writeText) navigator.clipboard.writeText(txt).then(done, function () { download('sparks_selection.txt', txt, 'text/plain'); });
          else download('sparks_selection.txt', txt, 'text/plain');
        } }),
        h('button', { class: 'btn', type: 'button', text: 'Clear', onclick: function () { sel = []; selSet = null; draw(); } })));
      selBody.appendChild(h('p', { class: 'note', text: 'Import the CSV in the explorer app (Selection → Import barcodes) to run DE, re-cluster or score a signature on exactly these cells.' }));
    }
    colorSel.addEventListener('change', function () { hidden = {}; draw(); });
    themeListeners.push(function () { if (document.body.contains(plotDiv)) { renderSel(); renderLegend(lastLevels, lastAll); } });
    size.addEventListener('input', drawSoon); opac.addEventListener('input', drawSoon);
    onDataset(function () { fillColor(); draw(); });
    root.appendChild(h('div', { class: 'toolbar' }, dsSel, h('label', { class: 'field' }, 'Colour by', colorSel),
      h('label', { class: 'field' }, 'Point size', size), h('label', { class: 'field' }, 'Opacity', opac)));
    root.appendChild(identityFilter(function () { sel = []; selSet = null; draw(); }));
    root.appendChild(h('div', { class: 'grid g-main' }, card('Embedding', 'lasso-select cells to inspect them', h('div', null, plotDiv, legend)), h('section', { class: 'card' }, h('header', null, h('h3', { text: 'Selection' })), selBody)));
    fillColor(); draw();
  });

  // ---- Genes
  tab('genes', 'Genes', function () { return DATA.datasets.some(function (d) { return d.n_genes_embedded > 0; }); }, function (root) {
    root.appendChild(guide(h('span', null, 'How to read: ', h('b', { text: 'violins' }), ' show the log-normalised expression of one gene per group \u2014 the white dot is the mean, so a shifted dot means that group expresses the gene more. In the ', h('b', { text: 'dot plot' }), ' the dot\u2019s ', h('b', { text: 'size' }), ' is the share of cells expressing the gene and its ', h('b', { text: 'colour' }), ' is the scaled mean level; this only covers the genes embedded in the report, any other gene is available in the explorer app.')));
    var geneIn = h('input', { type: 'text', list: 'sparks-genes', 'aria-label': 'Gene', autocomplete: 'off' });
    var dl = h('datalist', { id: 'sparks-genes' });
    var groupSel = h('select', { 'aria-label': 'Group by' });
    var multi = h('input', { type: 'text', 'aria-label': 'Gene list', style: { minWidth: '320px' } });
    var vBox = plotBox(), dBox = plotBox();
    var dsSel = datasetSelect();
    function fill() {
      var d = ds(), g = geneNames(d);
      clear(dl); g.forEach(function (x) { dl.appendChild(h('option', { value: x })); });
      fillSelect(groupSel, catCols(d));
      groupSel.value = preferredGroup(d) || '';
      geneIn.value = (d.default_genes && d.default_genes[0]) || g[0] || '';
      multi.value = (d.default_genes && d.default_genes.length ? d.default_genes : g).slice(0, 10).join(', ');
    }
    function draw() {
      var d = ds(), g = geneIn.value.trim(), grp = groupSel.value;
      if (!grp || !d.meta[grp]) { showNote(vBox, 'This dataset has no categorical metadata to group by.'); showNote(dBox, ''); return; }
      if (d.genes[g]) violin(vBox, d, geneVec(d, g), grp, g + ' by ' + grp);
      else showNote(vBox, 'Gene "' + g + '" is not embedded in this report (' + geneNames(d).length + ' genes available). Use the explorer app for any gene.');
      var list = uniq(multi.value.split(/[\s,;]+/).filter(Boolean).filter(function (x) { return d.genes[x]; }));
      if (list.length) dotplot(dBox, d, list, grp); else showNote(dBox, 'No matching genes for the dot plot.');
    }
    [geneIn, groupSel, multi].forEach(function (el) { el.addEventListener('change', draw); });
    onDataset(function () { fill(); draw(); });
    root.appendChild(h('div', { class: 'toolbar' }, dsSel, h('label', { class: 'field' }, 'Gene', geneIn, dl), h('label', { class: 'field' }, 'Group by', groupSel),
      h('label', { class: 'field' }, 'Dot plot genes (comma-separated)', multi)));
    root.appendChild(h('div', { class: 'grid g2' }, card('Expression distribution', 'violin, mean marked', vBox), card('Dot plot', 'size = % of cells expressing; colour = scaled mean', dBox)));
    fill(); draw();
  });

  // ---- Correlation (gene pairs, gene-gene matrix, pipeline correlation tables) --
  tab('correlation', 'Correlation', function () {
    return DATA.datasets.some(function (d) { return d.n_corr_genes > 1 || d.n_genes_embedded > 1; }) ||
      figuresOf('correlation').length > 0 || tablesOfKind(['correlation']).length > 0;
  }, function (root) {
    root.appendChild(guide(h('span', null, 'How to read: the ', h('b', { text: 'scatter' }), ' plots one gene against another per cell (log-normalised); the line is the least-squares fit and ', h('b', { text: 'r' }), ' is Pearson correlation \u2014 lasso a region to recompute both on those cells only. The ', h('b', { text: 'heatmap' }), ' is the gene-gene correlation matrix: warm = co-expressed, cold = mutually exclusive.')));
    var hasGenes = DATA.datasets.some(function (d) { return d.n_genes_embedded > 1; });
    if (DATA.datasets.length && hasGenes) {
      var dsSel = datasetSelect();
      var xSel = h('select', { 'aria-label': 'X gene' }), ySel = h('select', { 'aria-label': 'Y gene' });
      var colorSel = h('select', { 'aria-label': 'Colour by' });
      var scBox = plotBox('tall'), mxBox = plotBox('tall');
      var fill = function () {
        var d = ds(), genes = geneNames(d);
        if (genes.length < 2) { showNote(scBox, 'Only ' + genes.length + ' gene(s) embedded in this report; the correlation view needs at least two.'); showNote(mxBox, ''); return false; }
        var fillSel = function (sel, preferred) {
          fillSelect(sel, genes);
          sel.value = genes.indexOf(preferred) >= 0 ? preferred : genes[0];
        };
        // Default pair: the first two default genes, or the first two embedded.
        var dg = (d.default_genes && d.default_genes.length >= 2) ? d.default_genes : genes.slice(0, 2);
        fillSel(xSel, dg[0]); fillSel(ySel, dg[1]);
        fillSelect(colorSel, catCols(d));
        colorSel.value = preferredGroup(d) || '';
        return true;
      };
      var draw = function () {
        var d = ds();
        if (xSel.value && ySel.value) corrScatter(scBox, d, { x: xSel.value, y: ySel.value, color: colorSel.value || null });
        if (d.corr && d.corr.genes && d.corr.genes.length > 1) corrMatrix(mxBox, d.corr);
        else showNote(mxBox, 'No gene-gene correlation matrix for this dataset.');
      };
      [xSel, ySel, colorSel].forEach(function (el) { el.addEventListener('change', draw); });
      onDataset(function () { if (fill()) draw(); });
      root.appendChild(h('div', { class: 'toolbar' }, dsSel,
        h('label', { class: 'field' }, 'Gene X', xSel),
        h('label', { class: 'field' }, 'Gene Y', ySel),
        h('label', { class: 'field' }, 'Colour by', colorSel)));
      root.appendChild(h('div', { class: 'grid g2' },
        card('Gene-gene scatter', 'least-squares fit and Pearson r update with the selection', scBox),
        card('Gene-gene correlation matrix', 'Pearson r over the genes embedded in this report', mxBox)));
      fill(); draw();
    }
    var figs = figuresOf('correlation');
    if (figs.length) root.appendChild(h('div', { class: 'mt grid g2' }, figureCards(figs)));
    var corrTables = tablesOfKind(['correlation']);
    if (corrTables.length) {
      root.appendChild(h('div', { class: 'mt' }, tableBrowser('Correlation tables', 'the long-format tables behind the heatmaps above', corrTables, { field: 'Table', aria: 'Correlation table' })));
    } else if (!hasGenes && !figs.length) {
      root.appendChild(notice('No correlation output: set genes$corr_genes_x / corr_genes_y in the configuration to compute gene-set correlations, or embed genes in the report.'));
    }
  });

  // ---- Markers & DE
  var DE_KINDS = ['markers_all', 'deg_sig', 'cluster_markers', 'pseudobulk_deg', 'explorer'];
  function deSets() {
    return tablesOfKind(DE_KINDS).filter(function (t) { return t.kind !== 'explorer' || t.cols.indexOf('avg_log2FC') >= 0; });
  }
  function summaryFor(T) { return DATA.tables.filter(function (s) { return s.kind === 'deg_summary' && s.summary_of === T.id; })[0]; }
  tab('de', 'Markers & DE', function () { return deSets().length > 0 || figuresOf('de').length > 0 || tablesOfKind(['deg_counts']).length > 0 || ranOff('deg'); }, function (root) {
    root.appendChild(guide(h('span', null, 'How to read: the ', h('b', { text: 'volcano plot' }), ' places one dot per gene \u2014 right of centre = higher in this group, left = lower; height = statistical confidence (log10 adj. p), colour marks the genes passing the thresholds below, which you can change live. A ', h('b', { text: 'marker' }), ' is a gene both strongly shifted (|log2FC|) and significant (adj. p). Pick a group and threshold, then read those genes off the table.')));
    if (ranOff('deg')) root.appendChild(h('div', { style: { marginBottom: '12px' } }, notice('Between-condition DEG was disabled (deg$run = false). Cluster markers, if present, are shown below.')));
    var sets = deSets();
    // Prefer the full table over its significant-only subset for the same analysis.
    var RANK = { markers_all: 3, deg_sig: 2, cluster_markers: 1, pseudobulk_deg: 3, explorer: 3 };
    var keyOf = function (t) { return t.kind === 'explorer' || t.kind === 'pseudobulk_deg' ? t.id : [t.comparison, t.unit, t.grouping].join('|'); };
    var best = {};
    sets.forEach(function (t) { var k = keyOf(t); best[k] = Math.max(best[k] || 0, RANK[t.kind]); });
    var taken = {};
    sets = sets.filter(function (t) { var k = keyOf(t); if (taken[k] || RANK[t.kind] !== best[k]) return false; taken[k] = true; return true; });
    if (!sets.length) {
      if (figuresOf('de').length) root.appendChild(h('div', { class: 'grid g2' }, figureCards(figuresOf('de'))));
      else if (!ranOff('deg')) root.appendChild(notice('No cell-level DEG tables are available. This happens when comparisons had fewer than two conditions, groups had too few cells, or no test produced results.'));
      return;
    }
    var setSel = h('select', { 'aria-label': 'Result set', style: { maxWidth: 'min(520px, 100%)' } }, sets.map(function (t, i) { return h('option', { value: i, text: t.label }); }));
    var clusterSel = h('select', { 'aria-label': 'Group' });
    var lfcIn = h('input', { type: 'number', value: 0.25, step: 0.05, min: 0, style: { minWidth: '80px', width: '90px' }, 'aria-label': 'log2FC threshold' });
    var pIn = h('input', { type: 'number', value: 0.05, step: 0.01, min: 0, max: 1, style: { minWidth: '80px', width: '90px' }, 'aria-label': 'Adjusted p threshold' });
    var topIn = h('input', { type: 'number', value: window.innerWidth < 600 ? 4 : 8, step: 1, min: 0, max: 30, style: { minWidth: '70px', width: '80px' }, 'aria-label': 'Labels' });
    var vBox = plotBox('tall'), tblHost = h('div'), sumHost = h('div'), info = h('div', { class: 'note' });
    var cur = null, view = null, curKey = null, sumView = null;
    var draw = function () {
      var T = tdata(sets[+setSel.value]), lc = pickCol(T, ['avg_log2FC', 'logFC', 'avg_logFC', 'log2FoldChange']), pc = pickCol(T, ['p_val_adj', 'padj', 'FDR', 'adj.P.Val', 'p_val', 'PValue']);
      var gc = pickCol(T, ['gene', 'Gene']), cc = pickCol(T, ['cluster', 'group', 'Group', 'contrast']);
      // Identity filter: only the groups (clusters / cell types) it keeps stay selectable.
      var fd = idDatasetOf(T), allG = cc ? uniq(T.data[cc].map(String)) : [];
      var gp = cc ? idGroupPass(fd, allG, T.grouping) : null;
      var passG = gp && gp.pass ? gp.pass : function () { return true; };
      var fkey = fd ? fd.id + '|' + idVer(fd) + '|' + (idKeep(fd) ? 1 : 0) : '';
      if (cur !== T || fkey !== curKey) {
        var prev = clusterSel.value, sameT = cur === T;
        cur = T; curKey = fkey; clear(clusterSel);
        var gl = allG.filter(passG).sort(function (a, b) { return a.localeCompare(b, undefined, { numeric: true }); });
        gl.forEach(function (g) { clusterSel.appendChild(h('option', { value: g, text: g })); });
        if (sameT && gl.indexOf(prev) >= 0) clusterSel.value = prev;
        clusterSel.disabled = !cc;
        if (!view || !sameT) { clear(tblHost); view = null; }
        clear(sumHost); sumView = null;
        var S = summaryFor(T);
        if (S) {
          sumView = tableView(sumHost, S, { filename: S.id + '_summary', pageSize: 15, note: 'Counts use the adjusted p-value column of the full table on disk with a 0.05 cutoff; no test is re-run.' });
          var sc = pickCol(S, ['cluster', 'group', 'Group', 'contrast']);
          if (sc && gp && gp.pass) sumView.setPredicate(function (i) { return passG(String(S.data[sc][i])); });
        } else sumHost.appendChild(emptyNote('No summary for this table.'));
      }
      var fnote = '';
      if (gp && gp.pass) fnote = ' Identity filter on: ' + gl_count(allG, passG) + ' of ' + allG.length + ' groups kept' + (gp.col !== idState(fd).col ? ' (a group is kept when at least half of its cells are, by ' + gp.col + ')' : '') + '.';
      else if (gp) fnote = ' Identity filter on, but this table\u2019s groups match no metadata column, so it is not filtered.';
      var lfcCut = Math.max(0, +lfcIn.value || 0), pCut = Math.min(1, Math.max(0, +pIn.value || 0));
      var idx = range(T.n).filter(function (i) { return !cc || (clusterSel.value !== '' && String(T.data[cc][i]) === clusterSel.value); });
      if (cc && !clusterSel.options.length) {
        showNote(vBox, 'No group of this table is kept by the identity filter.');
        info.textContent = '0 genes.' + fnote;
        if (!view) view = tableView(tblHost, T, { filename: T.id, sort: pc ? [pc, 'asc'] : null });
        view.setPredicate(function () { return false; });
        return;
      }
      if (lc && pc) {
        var V = { lfc: idx.map(function (i) { return T.data[lc][i]; }), p: idx.map(function (i) { return T.data[pc][i]; }), genes: idx.map(function (i) { return gc ? T.data[gc][i] : String(i); }) };
        volcano(vBox, V, { lfcCut: lfcCut, pCut: pCut, labelTop: Math.max(0, +topIn.value || 0), title: (cc ? clusterSel.value + ' — ' : '') + T.label });
      } else showNote(vBox, 'This table has no fold-change / p-value columns; see the table below.');
      var nsig = lc && pc ? idx.filter(function (i) { var p = T.data[pc][i], l = T.data[lc][i]; return isNum(p) && isNum(l) && p < pCut && Math.abs(l) >= lfcCut; }).length : 0;
      info.textContent = fmtInt(idx.length) + ' genes in this group, ' + fmtInt(nsig) + ' pass the thresholds' + (T.truncated ? ' (table truncated in the report to the strongest rows; see the results folder for the full file)' : '') + '.' + fnote;
      if (!view) view = tableView(tblHost, T, { filename: T.id, sort: pc ? [pc, 'asc'] : null });
      view.setPredicate(function (i) { return !cc || String(T.data[cc][i]) === clusterSel.value; });
    };
    function gl_count(all, pass) { return all.filter(pass).length; }
    [setSel, clusterSel, lfcIn, pIn, topIn].forEach(function (el) { el.addEventListener('change', draw); });
    var deFilter = identityFilter(function () { draw(); }, function () { return idDatasetOf(tdata(sets[+setSel.value])); });
    setSel.addEventListener('change', function () { deFilter._render(); });
    root.appendChild(h('div', { class: 'toolbar' }, h('label', { class: 'field' }, 'Result set', setSel), h('label', { class: 'field' }, 'Group', clusterSel),
      h('label', { class: 'field' }, '|log2FC| ≥', lfcIn), h('label', { class: 'field' }, 'adj. p <', pIn), h('label', { class: 'field' }, 'Labels / side', topIn)));
    if (idDatasetOf(tdata(sets[0]))) root.appendChild(deFilter);
    root.appendChild(h('div', { class: 'grid g-main' }, card('Volcano', 'thresholds update live', h('div', null, vBox, info)),
      h('div', { class: 'stack' }, card('Per-group summary', 'all genes on disk', sumHost), figureCards(figuresOf('de'), 'short'))));
    root.appendChild(h('div', { class: 'mt' }, card('Results table', null, tblHost)));
    draw();
  });

  // ---- Enrichment
  tab('enrichment', 'Enrichment', function () {
    return figuresOf('enrichment').length > 0 || tablesOfKind(['gsea', 'escape']).length > 0 || !!(DATA.notes && DATA.notes.gsea_status) ||
      RUN.gsea === true || RUN.escape === true || DATA.datasets.some(function (d) { return d.facts && d.facts.escape_assays && d.facts.escape_assays.length; });
  }, function (root) {
    root.appendChild(guide(h('span', null, 'How to read: ', h('b', { text: 'GSEA' }), ' tables give one row per pathway and group \u2014 a positive ', h('b', { text: 'NES' }), ' with small ', h('b', { text: 'padj' }), ' means the pathway is up in that group (negative = down); the GSEA projection repeats a group\u2019s NES across its cells. ', h('b', { text: 'Pathway scores (per cell)' }), ' instead colour each cell by its own UCell/AUCell score \u2014 compare which subcluster runs the pathway with the ', h('b', { text: 'Subcluster slider' }), ': drag it (or pick a level from the dropdown) to score one cluster at a time; \u201cAll\u201d keeps every cell on one shared scale.')));
    var notes = [];
    var st = DATA.notes && DATA.notes.gsea_status;
    if (st) {
      var hs = h('div');
      tableView(hs, makeTable(['file', 'message'], { file: st.file, message: st.text }), { filename: 'sparks_gsea_status' });
      notes.push(card('GSEA diagnostics', 'skip reasons written by the run', hs));
    }
    if (!tablesOfKind(['gsea']).length) {
      notes.push(notice(RUN.gsea === false ? 'Ranked GSEA was disabled in the configuration (gsea$run = false).' :
        'No ranked GSEA tables for MSigDB collection "' + ((DATA.settings && DATA.settings.gsea_collection) || 'H') + '". GSEA needs edgeR pseudobulk ranks, two conditions with biological replicates and gene sets; see the diagnostics and the Run tab.'));
    }
    var assays = uniq([].concat.apply([], DATA.datasets.map(function (d) { return (d.facts && d.facts.escape_assays) || []; })));
    if (assays.length) notes.push(notice('Per-cell pathway scores are embedded in this report (' + assays.join(', ') + ', MSigDB "' + ((DATA.settings && DATA.settings.gsea_collection) || 'H') + '"): see "Pathway scores on the embedding (per cell)" below, and the Pathway scores group in the Embedding tab colour-by menu.'));
    else if (!tablesOfKind(['escape']).length) notes.push(notice(RUN.escape === false ? 'Per-cell pathway scoring was disabled (escape$run = false).' : 'No escape assay or score table is available; check the escape / msigdb packages and the Run tab.'));
    if (notes.length) root.appendChild(h('div', { class: 'stack', style: { marginBottom: '12px' } }, notes));
    root.appendChild(h('div', { class: 'grid g2' }, figureCards(figuresOf('enrichment'), 'tall')));
    var sets = tablesOfKind(['gsea', 'escape']);
    if (sets.length) {
      root.appendChild(h('div', { class: 'mt' }, tableBrowser('Enrichment tables', null, sets, { field: 'Table', view: function (T) {
        return { filename: T.id, sort: T.cols.indexOf('padj') >= 0 ? ['padj', 'asc'] : null };
      } })));
    }
    var imgs = DATA.images.filter(function (i) { return /^(Escape_Heatmap_|GSEA_Projection_)/.test(i.label); });
    if (imgs.length) root.appendChild(h('div', { class: 'mt' }, card('Enrichment figures', 'GSEA projections show group-level NES repeated across cells, not per-cell scores', gallery(imgs, false))));
  });

  // ---- Composition
  tab('composition', 'Composition', function () { return DATA.datasets.length > 0 || figuresOf('composition').length > 0 || tablesOfKind(['proportions', 'prop_test']).length > 0; }, function (root) {
    root.appendChild(guide(h('span', null, 'How to read: each bar is one ', h('b', { text: 'sample' }), ' or ', h('b', { text: 'condition' }), ' stacked by the cell groups of the chosen column \u2014 compare bar shapes to spot a cell type gained or lost between conditions (work in ', h('b', { text: 'Proportions (%)' }), ' so bars of unequal totals are comparable, ', h('b', { text: 'counts' }), ' to see library sizes). The ', h('b', { text: 'proportion tests' }), ' below flag group shifts that hold across replicate samples.')));
    if (DATA.datasets.length) {
      var dsSel = datasetSelect(), box = plotBox('tall');
      var stackSel = h('select', { 'aria-label': 'Stack by' }), xSel = h('select', { 'aria-label': 'Compare across' });
      var modeSel = h('select', { 'aria-label': 'Scale' }, h('option', { value: 'percent', text: 'Proportions (%)' }), h('option', { value: 'count', text: 'Cell counts' }));
      var sizeSel = h('select', { 'aria-label': 'Column' }), sizeHost = h('div');
      var fill = function () {
        var d = ds(), cats = catCols(d);
        [stackSel, xSel].forEach(function (s) { fillSelect(s, cats); });
        stackSel.value = preferredGroup(d, cats) || '';
        var alt = cats.filter(function (c) { return c !== stackSel.value; });
        xSel.value = alt.indexOf('condition') >= 0 ? 'condition' : (alt.indexOf('orig.ident') >= 0 ? 'orig.ident' : (alt[0] || cats[0] || ''));
        var cc = (d.facts && d.facts.counts) || {};
        fillSelect(sizeSel, Object.keys(cc));
        sizeSel.value = Object.keys(cc).indexOf(stackSel.value) >= 0 ? stackSel.value : (Object.keys(cc)[0] || '');
      };
      var draw = function () {
        var d = ds(), a = d.meta[stackSel.value], b = d.meta[xSel.value];
        if (!a || !b) { showNote(box, 'Needs two categorical columns.'); return; }
        var cnt = a.levels.map(function () { return b.levels.map(function () { return 0; }); });
        for (var i = 0; i < d.cells.length; i++) {
          // Belt and braces: null codes (NA metadata) are mapped to an "NA"
          // level in sparks_panel() now, but a stale report must not crash here.
          if (a.codes[i] === null || a.codes[i] === undefined) continue;
          if (b.codes[i] === null || b.codes[i] === undefined) continue;
          cnt[a.codes[i]][b.codes[i]]++;
        }
        var tot = b.levels.map(function (_, j) { return cnt.reduce(function (s, r) { return s + r[j]; }, 0); });
        var pct = modeSel.value === 'percent';
        stackedBars(box, b.levels, a.levels.map(function (lv, k) {
          return { name: lv, values: cnt[k].map(function (v, j) { return pct ? (tot[j] ? 100 * v / tot[j] : 0) : v; }), counts: cnt[k] };
        }), { percent: pct, xlab: xSel.value, title: stackSel.value + ' composition by ' + xSel.value });
      };
      var sizes = function () {
        var d = ds(), c = d.facts && d.facts.counts && d.facts.counts[sizeSel.value];
        clear(sizeHost);
        if (!c) { sizeHost.appendChild(emptyNote('No categorical columns.')); return; }
        tableView(sizeHost, countsTable(c, sizeSel.value), { filename: 'sparks_sizes_' + sizeSel.value, sort: ['cells', 'desc'] });
      };
      [stackSel, xSel, modeSel].forEach(function (s) { s.addEventListener('change', draw); });
      sizeSel.addEventListener('change', sizes);
      onDataset(function () { fill(); draw(); sizes(); });
      root.appendChild(h('div', { class: 'toolbar' }, dsSel, h('label', { class: 'field' }, 'Stack by', stackSel), h('label', { class: 'field' }, 'Compare across', xSel), h('label', { class: 'field' }, 'Scale', modeSel)));
      root.appendChild(h('div', { class: 'grid g-main' }, card('Composition', 'embedded cells (down-sampled above the report limit)', box),
        card('Group sizes', 'exact counts over all cells', h('div', null, h('label', { class: 'field' }, 'Column', sizeSel), sizeHost))));
      fill(); draw(); sizes();
    }
    var figs = figuresOf('composition');
    if (figs.length) root.appendChild(h('div', { class: 'grid g2 mt' }, figureCards(figs)));
    var pt = tablesOfKind(['prop_test']);
    if (pt.length) root.appendChild(h('div', { class: 'mt' }, tableBrowser('Proportion tests (scProportionTest)', null, pt, { field: 'Test', aria: 'Proportion test' })));
  });

  // ---- All tables
  tab('tables', 'Tables', function () { return DATA.tables.length > 0; }, function (root) {
    root.appendChild(guide(h('span', null, 'How to read: pick a ', h('b', { text: 'kind' }), ' and a table \u2014 these are exactly the TSV files the pipeline wrote, so column names and rows match the results folder. Use the filter box to find a gene or group, sort by clicking a column header, and ', h('b', { text: 'Download CSV' }), ' to export what you see. Very large tables are truncated here; the file on disk is complete.')));
    var kinds = uniq(DATA.tables.map(function (t) { return t.kind; }));
    var kindSel = h('select', { 'aria-label': 'Kind' }, options(kinds, function (k) { return (DATA.kind_labels[k] || k) + ' (' + DATA.tables.filter(function (t) { return t.kind === k; }).length + ')'; }));
    var tSel = h('select', { 'aria-label': 'Table', style: { maxWidth: 'min(520px, 100%)' } }), host = h('div');
    var list = function () {
      var ids = range(DATA.tables.length).filter(function (i) { return DATA.tables[i].kind === kindSel.value; });
      fillSelect(tSel, ids, function (i) { return DATA.tables[i].label; });
      show();
    };
    var show = function () {
      clear(host);
      if (tSel.value === '') { host.appendChild(emptyNote('No tables.')); return; }
      var T = DATA.tables[+tSel.value];
      tableView(host, T, { filename: T.id });
    };
    kindSel.addEventListener('change', list); tSel.addEventListener('change', show);
    root.appendChild(h('div', { class: 'toolbar' }, h('label', { class: 'field' }, 'Kind', kindSel), h('label', { class: 'field' }, 'Table', tSel)));
    root.appendChild(card('Result table', 'every table the pipeline wrote (large ones are truncated here; files on disk are complete)', host));
    list();
  });

  // ---- Gallery
  var lightbox = null;
  function lazyImg(img, im) {
    img.setAttribute('data-pending', '');
    whenVisible(img, function () { img.src = imgSrc(im); img.removeAttribute('data-pending'); });
    return img;
  }
  function gallery(images, withFilters) {
    var host = h('div'), grid = h('div', { class: 'gallery' });
    var q = h('input', { type: 'search', placeholder: 'Filter figures…', 'aria-label': 'Filter figures' });
    var cat = h('select', { 'aria-label': 'Category' }, h('option', { value: '', text: 'All categories' }), uniq(images.map(function (i) { return i.category || ''; })).filter(Boolean).map(function (c) { return h('option', { value: c, text: c }); }));
    var grp = h('select', { 'aria-label': 'Analysis' }, h('option', { value: '', text: 'All analyses' }), uniq(images.map(function (i) { return i.group || ''; })).filter(Boolean).map(function (c) { return h('option', { value: c, text: c }); }));
    var count = h('span', { class: 'muted small' });
    var limit = 120;
    var draw = function () {
      clear(grid);
      var f = q.value.toLowerCase(), shown = images.filter(function (im) {
        return (!cat.value || im.category === cat.value) && (!grp.value || im.group === grp.value) && (!f || (im.label + ' ' + im.rel).toLowerCase().indexOf(f) >= 0);
      });
      shown.slice(0, limit).forEach(function (im) {
        var body = im.embedded ? h('button', { type: 'button', 'aria-label': 'Enlarge ' + im.label, onclick: function () { openLightbox(im); } }, lazyImg(h('img', { alt: im.label, decoding: 'async' }), im))
          : h('div', { class: 'nopreview' }, im.href ? h('a', { href: im.href, text: 'Open file (' + bytes(im.bytes) + ')', target: '_blank', rel: 'noopener' }) : h('span', { text: 'Not embedded (' + bytes(im.bytes) + ')' }));
        grid.appendChild(h('figure', { class: 'shot' }, body, h('figcaption', { text: im.label + (im.group ? ' — ' + im.group : '') })));
      });
      count.textContent = shown.length + ' figures' + (shown.length > limit ? ' (showing ' + limit + ')' : '');
      if (shown.length > limit) grid.appendChild(h('button', { class: 'btn', type: 'button', text: 'Show more', onclick: function () { limit += 120; draw(); } }));
    };
    [q, cat, grp].forEach(function (el) { el.addEventListener('input', function () { limit = 120; draw(); }); });
    if (withFilters !== false) host.appendChild(h('div', { class: 'toolbar' }, q, h('label', { class: 'field' }, 'Category', cat), h('label', { class: 'field' }, 'Analysis', grp), count));
    host.appendChild(grid); draw();
    return host;
  }
  function openLightbox(im) {
    if (!lightbox) { lightbox = h('dialog', { class: 'lightbox', 'aria-label': 'Figure preview' }); lightbox.addEventListener('click', function () { lightbox.close(); }); document.body.appendChild(lightbox); }
    clear(lightbox).appendChild(h('img', { src: imgSrc(im), alt: im.label }));
    if (lightbox.showModal) lightbox.showModal();
  }
  tab('figures', 'Figures', function () { return DATA.images.length > 0; }, function (root) {
    root.appendChild(guide(h('span', null, 'How to read: every static PNG the pipeline wrote, grouped by ', h('b', { text: 'category' }), ' (QC, clustering\u2026) and ', h('b', { text: 'analysis' }), '. Click a thumbnail to enlarge it; filter by label text to find one figure. Not-embedded figures are too large for the single-file report and open from the results folder instead.')));
    var embedded = DATA.images.filter(function (i) { return i.embedded; }).length;
    root.appendChild(card('Pipeline figures', embedded + ' embedded of ' + DATA.images.length + (embedded < DATA.images.length ? ' (the rest are linked)' : ''), gallery(DATA.images, true)));
  });

  // ---- Files
  tab('files', 'Files', function () { return DATA.files && DATA.files.n > 0; }, function (root) {
    root.appendChild(guide(h('span', null, 'How to read: the complete list of result files with kind, category and size \u2014 file names link to the actual files while this report sits next to the results folder (the links break if the report is moved away). Use this to find which TSV / RDS / PNG backs any view in the other tabs.')));
    var F = lazyFields(DATA.files, 'sr-files');
    var T = makeTable(['file', 'kind', 'category', 'size'], { file: F.rel, kind: F.kind, category: F.category, size: F.size });
    var host = h('div');
    tableView(host, T, { filename: 'sparks_files', pageSize: 50, render: {
      file: function (v, i) { return F.href[i] ? h('a', { href: F.href[i], target: '_blank', rel: 'noopener', text: v }) : document.createTextNode(v); },
      size: function (v) { return bytes(v); } } });
    root.appendChild(card('Result files', 'links work while this report sits next to the results folder', host));
  });

  // ---- Run
  tab('run', 'Run', function () { return true; }, function (root) {
    root.appendChild(guide(h('span', null, 'How to read: the audit trail of the run \u2014 ', h('b', { text: 'diagnostics' }), ' lists warnings, errors and analyses skipped (with the reason), the ', h('b', { text: 'configuration used' }), ' records every setting the run actually applied, and the ', h('b', { text: 'log tail' }), ' and ', h('b', { text: 'session info' }), ' capture how the run ended and with which package versions.')));
    var R = lazyFields(DATA.run, 'sr-run'), blocks = [];
    var D = R.diagnostics;
    if (D && D.message && D.message.length) {
      var hd = h('div');
      tableView(hd, makeTable(['type', 'message'], { type: D.type, message: D.message }), { filename: 'sparks_diagnostics', pageSize: 20 });
      blocks.push(card('Pipeline diagnostics (' + D.message.length + ')', 'warnings, errors and skipped analyses from pipeline.log', hd));
    } else blocks.push(card('Pipeline diagnostics', null, notice(R.has_log ? 'No warnings, errors or skipped analyses were logged.' : 'pipeline.log is not available.')));
    if (R.warnings && R.warnings.length) blocks.push(card('Warnings (' + R.warnings.length + ')', null, h('pre', { text: R.warnings.join('\n') })));
    if (R.config_yaml) blocks.push(card('Configuration used', null, h('pre', { text: R.config_yaml })));
    if (R.log_tail && R.log_tail.length) blocks.push(card('Pipeline log (tail)', null, h('pre', { text: R.log_tail.join('\n') })));
    if (R.session_info && R.session_info.length) blocks.push(card('Session info', null, h('pre', { text: R.session_info.join('\n') })));
    root.appendChild(h('div', { class: 'stack' }, blocks));
  });

  // ------------------------------------------------------------------ shell
  var panels = {}, tabButtons = {}, active = null;
  function activate(id, push) {
    var t = TABS.filter(function (x) { return x.id === id && panels[x.id]; })[0] || TABS.filter(function (x) { return panels[x.id]; })[0];
    if (!t) return;
    id = t.id;
    Object.keys(panels).forEach(function (k) {
      var on = k === id; panels[k].hidden = !on;
      tabButtons[k].setAttribute('aria-selected', on ? 'true' : 'false'); tabButtons[k].tabIndex = on ? 0 : -1;
    });
    if (!t.built) {
      t.built = true;
      try { t.build(panels[id]); } catch (e) { panels[id].appendChild(h('div', { class: 'empty', text: 'This tab could not be built: ' + e.message })); if (window.console) console.error(e); }
    } else refreshVisible(panels[id]);
    // Newly built plots in this tab need a layout pass once visible.
    setTimeout(function () { refreshVisible(panels[id]); }, 60);
    active = id;
    if (push) { try { history.replaceState(null, '', '#tab=' + id); } catch (e) { /* file:// may refuse */ } }
  }
  function init() {
    applyThemeAttr();
    document.title = DATA.meta.title;
    var tabsEl = $('#tabs'), main = $('#panels'), boot = $('#boot');
    if (boot) boot.remove();
    if (!window.Plotly) { main.appendChild(emptyNote('plotly.js failed to load; figures are unavailable.')); }
    var avail = TABS.filter(function (t) { try { return t.available(); } catch (e) { return false; } });
    avail.forEach(function (t, i) {
      var b = h('button', { class: 'tab', role: 'tab', id: 'tab-' + t.id, 'aria-controls': 'panel-' + t.id, 'aria-selected': 'false', tabindex: '-1', type: 'button', text: t.label,
        onclick: function () { activate(t.id, true); },
        onkeydown: function (e) {
          var k = e.key === 'ArrowRight' ? 1 : e.key === 'ArrowLeft' ? -1 : 0;
          if (!k) return; e.preventDefault();
          var nx = avail[(i + k + avail.length) % avail.length]; activate(nx.id, true); tabButtons[nx.id].focus();
        } });
      tabButtons[t.id] = b; tabsEl.appendChild(b);
      panels[t.id] = h('section', { class: 'panel', role: 'tabpanel', id: 'panel-' + t.id, 'aria-labelledby': 'tab-' + t.id, hidden: true });
      main.appendChild(panels[t.id]);
    });
    var btn = $('#theme-btn');
    var label = function () { btn.textContent = 'Theme: ' + themePref; };
    label();
    btn.addEventListener('click', function () {
      themePref = themePref === 'auto' ? 'light' : themePref === 'light' ? 'dark' : 'auto';
      store('sparks-theme', themePref); applyThemeAttr(); label(); rerenderAll();
    });
    if (window.matchMedia) {
      var mq = window.matchMedia('(prefers-color-scheme: dark)');
      var onChange = function () { if (themePref === 'auto') rerenderAll(); };
      if (mq.addEventListener) mq.addEventListener('change', onChange); else if (mq.addListener) mq.addListener(onChange);
    }
    var m = /tab=([\w-]+)/.exec(location.hash);
    activate(m ? m[1] : 'overview', false);
    window.addEventListener('hashchange', function () { var mm = /tab=([\w-]+)/.exec(location.hash); if (mm && mm[1] !== active) activate(mm[1], false); });
    document.documentElement.setAttribute('data-ready', '1');
  }
  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', init); else init();
})();
)---"
