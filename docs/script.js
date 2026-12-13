'use strict';
// All numbers come from data.js (created by docs/build/website_data.R from our replication output).
// Map outlines come from map-shapes.js (docs/build/build_map_shapes.py, IBGE microregions).
// Nothing on this page is simulated. The only hand-typed numbers are the paper's published Table 1,
// entered in website_data.R for the replication check.
const D = window.SITE_DATA;
const $ = id => document.getElementById(id);
const esc = s => String(s).replace(/[&<>"']/g, c => ({'&':'&amp;','<':'&lt;','>':'&gt;','"':'&quot;',"'":'&#39;'}[c]));
const MINUS = '−';
const sgn = v => v >= 0 ? '+' : MINUS;
const pct = (b, d = 1) => sgn(b) + Math.abs(b * 100).toFixed(d) + '%';
const num3 = b => (b < 0 ? MINUS : '') + Math.abs(b).toFixed(3);
const sd = (v, d = 2) => sgn(v) + Math.abs(v).toFixed(d);
const stars = p => p < 0.01 ? '**' : p < 0.05 ? '*' : '';
const sig = p => p < 0.05;
const r3 = x => { const v = Math.round((Math.abs(x) + 1e-12) * 1000) / 1000 * Math.sign(x); return Object.is(v, -0) || v === 0 ? 0 : v; };
const f3 = x => (r3(x) < 0 ? MINUS : '') + Math.abs(r3(x)).toFixed(3);
const CITIES = ['São Paulo', 'Rio de Janeiro', 'Belo Horizonte', 'Porto Alegre', 'Salvador', 'Recife', 'Fortaleza', 'Curitiba', 'Manaus'].map(n => D.map.find(d => d.name === n)).filter(Boolean);
const COL = {all: '#2d817b', without_soy: '#7f9690', soy_only: '#d9714c', US: '#4c6f96'};
const LABEL = {all: 'All industries', without_soy: 'Excluding soybeans', soy_only: 'Soybeans only', us: 'US tariffs'};
const yr = (version, year, outcome = 'employment', term = 'CH') =>
  D.yearly.find(d => d.version === version && d.year === year && d.outcome === outcome && d.term === term);
const t1 = (panel, term) => D.table1.find(d => d.panel === panel && d.term === term);
const widthOf = (id, max, min = 300) => Math.round(Math.min(max, Math.max(min, $(id).clientWidth || max)));
// "nice" axis limits that always contain every value (no clipping)
function niceAxis(lo, hi, maxTicks = 7) {
  lo = Math.min(lo, 0); hi = Math.max(hi, 0);
  const raw = (hi - lo) / maxTicks, mag = Math.pow(10, Math.floor(Math.log10(raw)));
  const step = [1, 2, 2.5, 5, 10].map(m => m * mag).find(s => s >= raw);
  return {min: Math.floor(lo / step) * step, max: Math.ceil(hi / step) * step, step};
}
const ticks = ax => { const t = []; for (let v = ax.min; v <= ax.max + ax.step / 1e3; v += ax.step) t.push(Math.abs(v) < 1e-12 ? 0 : v); return t; };

// ---------------- shared tooltip (mouse, touch and keyboard) ----------------
const tip = $('tip');
function placeTip(x, y) {
  const w = tip.offsetWidth, h = tip.offsetHeight;
  let left = x + 14, top = y - h - 12;
  if (left + w > window.innerWidth - 8) left = x - w - 14;
  if (left < 8) left = 8;
  if (top < 8) top = y + 18;
  tip.style.left = left + 'px'; tip.style.top = top + 'px';
}
function bindTips(root) {
  root.querySelectorAll('[data-tip]').forEach(el => {
    const show = (x, y) => { tip.innerHTML = el.dataset.tip; tip.hidden = false; placeTip(x, y); };
    el.addEventListener('mousemove', e => show(e.clientX, e.clientY));
    el.addEventListener('mouseleave', () => tip.hidden = true);
    el.addEventListener('click', e => { show(e.clientX, e.clientY); e.stopPropagation(); });
    el.addEventListener('focus', () => { const r = el.getBoundingClientRect(); show(r.left + r.width / 2, r.top); });
    el.addEventListener('blur', () => tip.hidden = true);
  });
}
document.addEventListener('click', () => tip.hidden = true);
window.addEventListener('scroll', () => { const a = document.activeElement; if (!(a && a.dataset && a.dataset.tip)) tip.hidden = true; }, {passive: true});

function toggleGroup(attr, onChange) {
  document.querySelectorAll(`[data-${attr}]`).forEach(b => b.addEventListener('click', () => setToggle(attr, b.dataset[attr], onChange)));
}
function setToggle(attr, value, onChange) {
  document.querySelectorAll(`[data-${attr}]`).forEach(x => { const on = x.dataset[attr] === value; x.classList.toggle('active', on); x.setAttribute('aria-pressed', String(on)); });
  if (onChange) onChange(value);
}

// =====================================================================
// 2) MAP
// =====================================================================
const CATS = [
  {lo: -Infinity, hi: -0.5, col: '#e0efe8', lab: 'below −0.5'},
  {lo: -0.5, hi: 0.5, col: '#b7d7c9', lab: '−0.5 to +0.5', avg: true},
  {lo: 0.5, hi: 1, col: '#80b5a5', lab: '+0.5 to +1'},
  {lo: 1, hi: 2, col: '#388e80', lab: '+1 to +2'},
  {lo: 2, hi: Infinity, col: '#12574f', lab: 'above +2'}
];
const ZERO_COL = '#78838a';
const MEASURE = {
  all: {title: "Which regions were most exposed to China's tariffs?", name: "China's tariffs on US goods", what: "China's tariffs on competing US goods"},
  us: {title: 'Which regions were most exposed to US tariffs?', name: 'US tariffs on Chinese goods', what: 'US tariffs on competing Chinese goods'},
  soy_only: {title: "Our extension: where was the soybean part of China-tariff exposure?", name: "China's tariffs, soybeans only (our extension)", what: "China's tariffs on US soybeans and other oilseeds"},
  without_soy: {title: "Our extension: China-tariff exposure through other industries", name: "China's tariffs, excluding soybeans (our extension)", what: "China's tariffs on US goods other than soybeans"}
};
let mapV = 'all', selected = null;
const byId = new Map(D.map.map(d => [String(d.id), d]));
const isZero = (d, v) => d['zero_' + v] === true;      // raw (unstandardized) exposure exactly 0
const catOf = v => CATS.find(c => v >= c.lo && v < c.hi);
const colorOf = d => isZero(d, mapV) ? ZERO_COL : catOf(d[mapV]).col;
function statsOf(v) {
  const x = D.map.map(d => d[v]).sort((a, b) => a - b), n = x.length;
  const mean = x.reduce((s, a) => s + a, 0) / n;
  const median = n % 2 ? x[(n - 1) / 2] : (x[n / 2 - 1] + x[n / 2]) / 2;
  const top = D.map.reduce((m, d) => d[v] > m[v] ? d : m);
  return {mean, median, min: x[0], max: x[n - 1], n, above: x.filter(a => a > 0).length, top, zeros: D.map.filter(d => isZero(d, v)).length};
}
const STATS = {all: statsOf('all'), us: statsOf('us'), soy_only: statsOf('soy_only'), without_soy: statsOf('without_soy')};
const pctBelow = d => Math.round(D.map.filter(x => x[mapV] < d[mapV]).length / D.map.length * 100);
function compare(d, v) {
  if (isZero(d, v)) return v === 'soy_only' ? 'no soybean or oilseed employment in 2016, so no exposure through soybeans' : 'no 2016 employment in industries hit by these tariffs, so no exposure';
  const x = d[v];
  if (Math.abs(x) < 0.1) return 'close to the national average';
  return `${Math.abs(x).toFixed(2)} SD ${x > 0 ? 'above' : 'below'} the national average`;
}
function drawLegend() {
  const st = STATS[mapV];
  let h = `<div class="lg-title">Exposure to ${MEASURE[mapV].name} · standard deviations from the national average</div>
    <div class="lg-bar">${CATS.map(c => `<i class="${c.avg ? 'avg' : ''}" style="background:${c.col}"></i>`).join('')}</div>
    <div class="lg-labels">${CATS.map(c => `<span>${c.lab}${c.avg ? '<br><b>national average</b>' : ''}</span>`).join('')}</div>
    <div class="lg-ends"><span>◂ lower relative exposure</span><span>range ${sd(st.min)} to ${sd(st.max)} SD</span><span>higher relative exposure ▸</span></div>`;
  if (st.zeros) h += `<div class="lg-none"><i style="background:${ZERO_COL}"></i><span>No direct exposure in the underlying measure: ${st.zeros} regions</span></div>`;
  $('mapLegend').innerHTML = h;
}
function drawRef() {
  const st = STATS[mapV], mean = Math.abs(st.mean) < 0.005 ? 0 : st.mean;
  $('refPanel').innerHTML = `<div class="smallcap">NATIONAL REFERENCE · ${MEASURE[mapV].name.toUpperCase()}</div>
    <div class="ref-row"><div class="ref-num">${mean.toFixed(2)}<small>national average (SD)</small></div><div class="ref-num">${st.n}<small>microregions</small></div></div>
    <p>Standardized: the average is 0 <b>by construction</b>; +1 means one standard deviation above it.${mapV !== 'all' ? ' Each measure is standardized on its own.' : ''}</p>`;
  $('distFacts').innerHTML = `
    <li><span>Median microregion</span><b>${sd(st.median)} SD</b></li>
    <li><span>Microregions above the national average</span><b>${st.above} of ${st.n}</b></li>
    <li><span>Highest value</span><b>${esc(st.top.name)} (${esc(st.top.state)}), ${sd(st.top[mapV])}</b></li>
    ${st.zeros ? `<li><span>Raw index exactly 0</span><b>${st.zeros} regions</b></li>` : ''}
    <li class="note">The median is below the mean because a few highly exposed regions pull the average up: most regions are below the national average.</li>`;
}
function drawDetail() {
  const d = selected;
  if (!d) { $('mapDetail').innerHTML = '<div class="smallcap">SELECTED MICROREGION</div><p>Hover over the map, tap or click a microregion, or search for one by name.</p>'; return; }
  const v = d[mapV];
  $('mapDetail').innerHTML = `<div class="smallcap">SELECTED MICROREGION</div><h3>${esc(d.name)}</h3><div class="state">${esc(d.state)}</div>
    <dl class="det-grid"><dt>Exposure</dt><dd class="det-val">${sd(v, 3)} SD</dd>
    <dt>Compared with average</dt><dd>${compare(d, mapV)}</dd>
    <dt>Percentile rank</dt><dd>higher than ${pctBelow(d)}% of the 558 microregions</dd></dl>
    <p>Exposure to ${MEASURE[mapV].what}, not jobs created.</p>`;
}
// the n states with the most regions, plus any state tied with the last one; e.g. "A (12), B (9), C (5) and D (5)"
function topStates(counts, n) {
  const e = Object.entries(counts).sort((a, b) => b[1] - a[1] || a[0].localeCompare(b[0]));
  if (!e.length) return 'none';
  const cut = e[Math.min(n, e.length) - 1][1];
  const k = e.filter(x => x[1] > cut).map(([s, c]) => `${s} (${c})`), tied = e.filter(x => x[1] === cut);
  if (tied.length > 2) k.push(`${tied.length} states with ${cut} each`); else tied.forEach(([s, c]) => k.push(`${s} (${c})`));
  return k.length > 1 ? k.slice(0, -1).join(', ') + ' and ' + k[k.length - 1] : k[0];
}
function mapTakeaway() {
  const big = D.map.filter(d => d[mapV] > 1), counts = {};
  big.forEach(d => counts[d.state] = (counts[d.state] || 0) + 1);
  const top = topStates(counts, 3);
  const st = STATS[mapV];
  const below = D.map.filter(d => d[mapV] < 0).length, cAbove = CITIES.filter(d => d[mapV] > 0).length, nC = CITIES.length;
  const cities = cAbove === 0 ? `including all ${nC} major cities shown in the tour, from São Paulo to Manaus` : cAbove === nC ? `but all ${nC} major cities shown in the tour, from São Paulo to Manaus, are above it` : `including ${nC - cAbove} of the ${nC} major cities shown in the tour`;
  $('mapTakeaway').textContent = `${big.length} of 558 microregions are more than one standard deviation above the national average; the states with the most are ${top}. ` +
    `${below} of 558 are below the average, ${cities}.` + (mapV === 'soy_only' ? ` Soybean exposure is concentrated: ${st.zeros} regions have none at all.` : '');
}
const ns = 'http://www.w3.org/2000/svg';
function drawSelection() {
  const layer = $('selLayer'); if (!layer) return;
  layer.innerHTML = '';
  if (!selected) return;
  const p = document.querySelector(`#brazilMap path[data-id="${selected.id}"]`); if (!p) return;
  const bb = p.getBBox();
  const o = document.createElementNS(ns, 'path'); o.setAttribute('d', p.getAttribute('d')); o.setAttribute('class', 'sel-outline'); layer.appendChild(o);
  if (Math.max(bb.width, bb.height) < 28) {   // small regions also get a ring
    const r = Math.max(bb.width, bb.height) / 2 + 9;
    ['sel-ring2', 'sel-ring'].forEach(cls => { const c = document.createElementNS(ns, 'circle'); c.setAttribute('cx', bb.x + bb.width / 2); c.setAttribute('cy', bb.y + bb.height / 2); c.setAttribute('r', r); c.setAttribute('class', cls); layer.appendChild(c); });
  }
}
function select(d) { selected = d; drawSelection(); drawDetail(); }
function colourMap() {
  document.querySelectorAll('#brazilMap path[data-id]').forEach(p => p.style.fill = colorOf(byId.get(p.dataset.id)));
  $('mapTitle').textContent = MEASURE[mapV].title;
  drawLegend(); drawRef(); drawDetail(); mapTakeaway();
}
function initMap() {
  const svg = $('brazilMap');
  svg.setAttribute('viewBox', window.MAP_VIEWBOX);
  let h = '<g id="regions">';
  for (const [id, path] of Object.entries(window.MAP_SHAPES)) h += `<path d="${path}" data-id="${id}"></path>`;
  svg.innerHTML = h + '</g><g id="selLayer"></g><g id="annoLayer"></g>';
  const tt = $('mapTooltip'), wrap = svg.parentElement;
  svg.querySelectorAll('path[data-id]').forEach(p => {
    const d = byId.get(p.dataset.id);
    p.addEventListener('pointermove', e => {
      if (e.pointerType !== 'mouse') return;           // touch: tap selects instead
      const r = wrap.getBoundingClientRect(), x = e.clientX - r.left, y = e.clientY - r.top;
      tt.innerHTML = `<b>${esc(d.name)}</b><br>${esc(d.state)}<br><span class="tt-val">${sd(d[mapV], 3)} SD</span><br>${compare(d, mapV)}`;
      tt.hidden = false;
      const w = tt.offsetWidth, hh = tt.offsetHeight;
      let left = x + 16, top = y - hh - 10;
      if (left + w > r.width) left = x - w - 16;
      if (left < 0) left = 0;
      if (top < 0) top = y + 18;
      tt.style.left = left + 'px'; tt.style.top = top + 'px';
    });
    p.addEventListener('pointerleave', () => tt.hidden = true);
    p.addEventListener('click', () => select(d));
  });
  $('regionList').innerHTML = D.map.slice().sort((a, b) => a.name.localeCompare(b.name, 'pt')).map(d => `<option value="${esc(d.name)} (${esc(d.state)})"></option>`).join('');
  const search = $('mapSearch');
  const find = () => {
    const q = search.value.trim().toLowerCase(); if (!q) return;
    const d = D.map.find(x => `${x.name} (${x.state})`.toLowerCase() === q) || D.map.find(x => x.name.toLowerCase() === q) || D.map.find(x => x.name.toLowerCase().startsWith(q));
    if (d) select(d);
  };
  search.addEventListener('change', find);
  search.addEventListener('keydown', e => { if (e.key === 'Enter') { e.preventDefault(); find(); } });
  $('mapReset').addEventListener('click', () => { search.value = ''; select(null); });
  colourMap(); drawSelection();
}
toggleGroup('mv', v => { mapV = v; colourMap(); });

// ---------------- guided tour (optional) ----------------
(function mapTour() {
  const svg = $('brazilMap'), card = $('tourCard'); if (!card) return;
  const FULL = window.MAP_VIEWBOX.split(' ').map(Number);
  let vb = FULL.slice(), step = -1, anim = null;
  const pathOf = id => svg.querySelector(`path[data-id="${id}"]`);
  const cities = CITIES;
  const usHigh = D.map.filter(d => d.us > 1), ucnt = {}; usHigh.forEach(d => ucnt[d.state] = (ucnt[d.state] || 0) + 1);
  const usCitiesAbove = cities.filter(d => d.us > 0).length;
  const mtAll = D.map.filter(d => d.state === 'Mato Grosso'), mtSoy = mtAll.filter(d => d.soy_only > 1);
  const NE = ['Maranhão', 'Tocantins', 'Piauí', 'Bahia'], ne = D.map.filter(d => NE.includes(d.state) && d.soy_only > 1);
  const topSoy = D.map.reduce((m, d) => d.soy_only > m.soy_only ? d : m);
  const noSoyHigh = D.map.filter(d => d.without_soy > 1), cnt = {};
  noSoyHigh.forEach(d => cnt[d.state] = (cnt[d.state] || 0) + 1);
  const topNoSoy = topStates(cnt, 2);
  const soyHigh = D.map.filter(d => d.soy_only > 1), both = soyHigh.filter(d => d.all > 1).length;
  const cr = [Math.min(...cities.map(d => d.all)), Math.max(...cities.map(d => d.all))];
  const STEPS = [
    {t: "Major cities: little exposure to China's tariffs", m: 'all', r: cities, zoom: false, lab: cities, val: 'all',
     x: `Nine major metropolitan areas, from São Paulo to Manaus, all had <b>below-average</b> exposure to China's tariffs (between ${sd(cr[0])} and ${sd(cr[1])} SD).`},
    {t: 'US tariffs hit other places', m: 'us', r: usHigh, zoom: false, lab: cities, val: 'us',
     x: `Exposure to <b>US tariffs</b> on Chinese goods follows a different pattern: ${usHigh.length} microregions are above +1 SD; the states with the most are ${esc(topStates(ucnt, 2))}. ${usCitiesAbove === cities.length ? 'All' : usCitiesAbove + ' of the'} ${cities.length} major cities are above average here. This difference is what lets the paper separate the two tariffs.`},
    {t: 'Soybean exposure: Mato Grosso', m: 'soy_only', r: mtSoy, zoom: true, lab: [], val: 'soy_only',
     x: `With <b>soybeans only</b>, ${mtSoy.length} of Mato Grosso's ${mtAll.length} microregions are more than one standard deviation above the national average, more than in any other state.`},
    {t: 'The north-east interior', m: 'soy_only', r: ne, zoom: true, lab: [topSoy], val: 'soy_only',
     x: `In the interior of Maranhão, Tocantins, Piauí and Bahia, ${ne.length} microregions are more than one standard deviation above average in soybean exposure. <b>${esc(topSoy.name)}</b> (${esc(topSoy.state)}) has the highest value in Brazil (${sd(topSoy.soy_only)} SD).`},
    {t: 'Excluding soybeans, the pattern shifts', m: 'without_soy', r: noSoyHigh, zoom: false, lab: [], val: 'without_soy',
     x: `Excluding soybeans, ${noSoyHigh.length} microregions are above +1 SD; the states with the most are ${esc(topNoSoy)}. Their exposure comes from other products.`},
    {t: 'Why this matters for the results', m: 'all', r: soyHigh, zoom: false, lab: [], val: 'all',
     x: `Of the ${soyHigh.length} microregions with high soybean exposure, ${both} are also highly exposed overall. So the paper's comparison of more and less exposed regions leans heavily on soybean regions. <a href="#soybeans">See what happens without soybeans →</a>`}
  ];
  function box(list) {
    let x0 = Infinity, y0 = Infinity, x1 = -Infinity, y1 = -Infinity;
    list.forEach(d => { const b = pathOf(d.id).getBBox(); x0 = Math.min(x0, b.x); y0 = Math.min(y0, b.y); x1 = Math.max(x1, b.x + b.width); y1 = Math.max(y1, b.y + b.height); });
    const ar = FULL[2] / FULL[3]; let w = Math.max(x1 - x0, 160) * 1.5, h = Math.max(y1 - y0, 160) * 1.5;
    if (w / h > ar) h = w / ar; else w = h * ar;
    return [(x0 + x1) / 2 - w / 2, (y0 + y1) / 2 - h / 2, w, h];
  }
  function animateTo(target, done) {
    if (anim) cancelAnimationFrame(anim);
    const from = vb.slice(), t0 = performance.now(), dur = matchMedia('(prefers-reduced-motion: reduce)').matches ? 0 : 900;
    const ease = t => t < .5 ? 2 * t * t : 1 - Math.pow(-2 * t + 2, 2) / 2;
    const tick = now => { const k = dur ? Math.min(1, (now - t0) / dur) : 1; vb = from.map((v, i) => v + (target[i] - v) * ease(k)); svg.setAttribute('viewBox', vb.map(v => v.toFixed(1)).join(' ')); if (k < 1) anim = requestAnimationFrame(tick); else { anim = null; done && done(); } };
    anim = requestAnimationFrame(tick);
  }
  function labels(list, v) {
    const a = $('annoLayer'); a.innerHTML = ''; const fs = vb[2] / 48;
    list.forEach(d => {
      const b = pathOf(d.id).getBBox(), cx = b.x + b.width / 2, cy = b.y + b.height / 2, right = cx > vb[0] + vb[2] * 0.62;
      const c = document.createElementNS(ns, 'circle'); c.setAttribute('cx', cx); c.setAttribute('cy', cy); c.setAttribute('r', fs * .32); c.setAttribute('class', 'anno-dot'); c.setAttribute('stroke-width', fs * .1); a.appendChild(c);
      const t = document.createElementNS(ns, 'text'); t.setAttribute('x', right ? cx - fs * .6 : cx + fs * .6); t.setAttribute('y', cy + fs * .35); if (right) t.setAttribute('text-anchor', 'end');
      t.setAttribute('font-size', fs); t.setAttribute('stroke-width', fs * .28); t.setAttribute('class', 'anno-label'); t.textContent = `${d.name} ${sd(d[v])}`; a.appendChild(t);
    });
  }
  function show(i) {
    step = i; const s = STEPS[i];
    if (mapV !== s.m) setToggle('mv', s.m, v => { mapV = v; colourMap(); });
    svg.classList.add('touring');
    const ids = new Set(s.r.map(d => String(d.id)));
    svg.querySelectorAll('path[data-id]').forEach(p => p.classList.toggle('hl', ids.has(p.dataset.id)));
    $('selLayer').innerHTML = ''; $('annoLayer').innerHTML = '';
    $('tourStep').textContent = `GUIDED TOUR · ${i + 1} OF ${STEPS.length}`;
    $('tourTitle').textContent = s.t; $('tourText').innerHTML = s.x;
    $('tourDots').innerHTML = STEPS.map((_, j) => `<i class="${j === i ? 'on' : ''}"></i>`).join('');
    $('tourPrev').disabled = i === 0; $('tourNext').textContent = i === STEPS.length - 1 ? 'Finish' : 'Next →';
    animateTo(s.zoom ? box(s.r) : FULL, () => labels(s.lab, s.val));
  }
  const panels = ['refPanel', 'mapDetail', 'distDetails'];
  function start() { card.hidden = false; panels.forEach(id => $(id).hidden = true); $('tourStart').hidden = true; show(0); $('tourNext').focus(); }
  function exit() {
    if (step < 0) return;
    card.hidden = true; panels.forEach(id => $(id).hidden = false); $('tourStart').hidden = false;
    svg.classList.remove('touring'); svg.querySelectorAll('path.hl').forEach(p => p.classList.remove('hl')); $('annoLayer').innerHTML = '';
    animateTo(FULL, drawSelection); step = -1;
  }
  $('tourStart').addEventListener('click', start);
  $('tourExit').addEventListener('click', () => { exit(); $('tourStart').focus(); });
  $('tourPrev').addEventListener('click', () => step > 0 && show(step - 1));
  $('tourNext').addEventListener('click', () => step < STEPS.length - 1 ? show(step + 1) : exit());
  document.addEventListener('keydown', e => { if (step < 0) return; if (e.key === 'Escape') exit(); if (e.key === 'ArrowRight' && step < STEPS.length - 1) show(step + 1); if (e.key === 'ArrowLeft' && step > 0) show(step - 1); });
  svg.addEventListener('click', e => { if (step >= 0 && e.target.dataset && e.target.dataset.id) exit(); }, true);
})();

// =====================================================================
// 3) EVIDENCE CARDS + TABLE
// =====================================================================
function evCard(id, d, label) {
  $(id).innerHTML = `<span class="ev-num">${pct(d.b)}</span><span class="ev-lab">${label}</span><span class="ev-note">${sig(d.p) ? 'significant: unlikely to be due to chance' : 'not significant: could be due to chance'}</span>`;
}
evCard('evJobs', t1('A2', 'CH'), 'formal employment · China\'s tariffs');
evCard('evWage', t1('B2', 'CH'), 'wage bill · China\'s tariffs');
evCard('evUS', t1('A2', 'US'), 'formal employment · US tariffs');
evCard('evUSw', t1('B2', 'US'), 'wage bill · US tariffs');

// one cell of the replicated Table 1 (coefficient, stars, standard error)
function cell(x, label) {
  if (!x) return `<td class="empty" data-label="${label}">–</td>`;
  return `<td class="${x.ours_st ? '' : 'ns'}" data-label="${label}"><span class="cellv"><span class="b">${f3(x.ours_b)}<span class="st">${x.ours_st}</span></span><span class="se">(${f3(x.ours_se)})</span></span></td>`;
}
const rep1 = (panel, term, year) => D.replication.find(x => x.panel === panel && x.term === term && x.year === year);
let tOut = 'employment', tYear = 2021;
function drawTable() {
  const head = $('tableHead'), body = $('tableBody'), foot = $('tableFoot');
  const P = tOut === 'employment' ? 'A' : 'B', outName = tOut === 'employment' ? 'Formal employment' : 'Wage bill', pre = tYear < 2016;
  const C = [[`${P}.1`, 'Main specification'], [`${P}.2`, '+ US tariffs'], [`${P}.3`, '+ MFN tariff controls']];
  const lab = C.map(([p, n]) => `${p} ${n}`);
  const span = pre ? `${tYear} vs 2016 (placebo)` : `2016 → ${tYear}`;
  $('tableCaption').textContent = `${outName}, ${span}, paper's Table 1 (replicated)`;
  head.innerHTML = `<tr class="grp"><th></th><th colspan="3">${outName} · ${span}</th></tr><tr><th>Exposure to…</th>${C.map(([p, n]) => `<th>${p}<small>${n}</small></th>`).join('')}</tr>`;
  body.innerHTML = `<tr><td>China's tariffs on US goods</td>${[1, 2, 3].map((k, i) => cell(rep1(P + k, 'CH', tYear), lab[i])).join('')}</tr>` +
    `<tr><td>US tariffs on Chinese goods</td>${cell(null, lab[0])}${cell(rep1(P + 2, 'US', tYear), lab[1])}${cell(null, lab[2])}</tr>`;
  foot.innerHTML = (pre ? `<b>Placebo year</b> (${tYear} vs 2016, before any tariffs): should be close to zero. ` : '') +
    `0.021 ≈ 2.1% more growth per standard deviation more exposure. OLS with state fixed effects and 2016 controls, 558 microregions; standard errors in parentheses, clustered by mesoregion (137). * significant at 5%, ** at 1%; grey = not significant, which means “could be chance”, not “zero”. Source: paper's Table 1, reproduced exactly.`;
}
$('tableYear').addEventListener('change', e => { tYear = Number(e.target.value); drawTable(); });
toggleGroup('to', v => { tOut = v; drawTable(); });


// =====================================================================
// 4) SOYBEAN DOT-AND-WHISKER PLOT (centrepiece)
// =====================================================================
let soyOut = 'employment';
const SOY_ORDER = ['all', 'without_soy', 'soy_only'];
const soyAxis = (() => {   // one axis for both outcomes, so the toggle never changes the scale
  const r = ['employment', 'wage'].flatMap(o => SOY_ORDER.map(v => yr(v, 2021, o)));
  return niceAxis(Math.min(...r.map(d => d.b - 1.96 * d.se)), Math.max(...r.map(d => d.b + 1.96 * d.se)), 6);
})();
function drawSoy() {
  const rows = SOY_ORDER.map(v => yr(v, 2021, soyOut));
  const W = widthOf('soyChart', 1000, 240), small = W < 620;
  const L = small ? 6 : 200, R = small ? 10 : 190, rowH = small ? 104 : 84, T = 14, B = 50, H = T + rowH * 3 + B, ax = soyAxis;
  const sx = v => L + (v - ax.min) / (ax.max - ax.min) * (W - L - R);
  let s = `<svg viewBox="0 0 ${W} ${H}" xmlns="http://www.w3.org/2000/svg">`;
  ticks(ax).forEach(t => {
    const x = sx(t), z = t === 0;
    if (small && Math.round(t / ax.step) % 2) return;   // fewer labels on phones
    s += `<line x1="${x}" x2="${x}" y1="${T}" y2="${H - B}" stroke="${z ? '#2f4440' : '#e3e8e1'}" stroke-width="${z ? 2 : 1}"/><text x="${x}" y="${H - B + 19}" text-anchor="middle" font-size="12" fill="#5f6f6a">${z ? '0%' : pct(t, 0)}</text>`;
  });
  s += `<text x="${small ? L : (L + W - R) / 2}" y="${H - 6}" ${small ? '' : 'text-anchor="middle"'} font-size="12" fill="#4f5f5b">${small ? '≈ % growth difference, per 1 SD' : 'Coefficient ≈ % difference in growth, 2016–2021, per 1 SD more exposure'}</text>`;
  rows.forEach((d, i) => {
    const v = SOY_ORDER[i], yc = T + rowH * i + rowH / 2 + (small ? 12 : 0), col = COL[v];
    const lo = d.b - 1.96 * d.se, hi = d.b + 1.96 * d.se, isSig = sig(d.p);
    const tipTxt = `<b>${LABEL[v]}</b><br>Coefficient ${num3(d.b)} (SE ${num3(d.se)}) ≈ ${pct(d.b)}<br>95% CI: ${pct(lo)} to ${pct(hi)}<br>${isSig ? 'Significant at 5%' : 'Not statistically significant'}`;
    if (i) s += `<line x1="0" x2="${W}" y1="${T + rowH * i}" y2="${T + rowH * i}" stroke="#eef1ec"/>`;
    s += `<g data-tip="${esc(tipTxt)}" tabindex="0" role="img" aria-label="${LABEL[v]}: ${pct(d.b)}, 95% confidence interval ${pct(lo)} to ${pct(hi)}, ${isSig ? 'significant' : 'not significant'}"><rect x="0" y="${T + rowH * i}" width="${W}" height="${rowH}" fill="transparent"/>`;
    s += small ? `<text x="${L}" y="${yc - 22}" font-size="13.5" font-weight="700" fill="#24343a" stroke="#fffdf8" stroke-width="5" paint-order="stroke">${LABEL[v]}</text>`
               : `<text x="0" y="${yc + 5}" font-size="15.5" font-weight="700" fill="#24343a">${LABEL[v]}</text>`;
    s += `<line x1="${sx(lo)}" x2="${sx(hi)}" y1="${yc}" y2="${yc}" stroke="${col}" stroke-width="2.2"/><line x1="${sx(lo)}" x2="${sx(lo)}" y1="${yc - 7}" y2="${yc + 7}" stroke="${col}" stroke-width="2.2"/><line x1="${sx(hi)}" x2="${sx(hi)}" y1="${yc - 7}" y2="${yc + 7}" stroke="${col}" stroke-width="2.2"/>`;
    s += `<circle cx="${sx(d.b)}" cy="${yc}" r="${small ? 7 : 8.5}" fill="${isSig ? col : '#fff'}" stroke="${col}" stroke-width="2.6"/>`;
    if (small) {   // phones: value above the interval, CI and significance below it
      s += `<text x="${W - 2}" y="${yc - 22}" text-anchor="end" font-size="16" font-weight="700" fill="#1f2f2c">${pct(d.b)}</text>`;
      s += `<text x="${W - 2}" y="${yc + 24}" text-anchor="end" font-size="11" fill="#5f6f6a">CI ${pct(lo)} to ${pct(hi)} · <tspan font-weight="700" fill="${isSig ? '#245f53' : '#8a6f5f'}">${isSig ? 'significant' : 'not significant'}</tspan></text></g>`;
    } else {
      s += `<text x="${W - 2}" y="${yc - 6}" text-anchor="end" font-size="21" font-weight="700" fill="#1f2f2c">${pct(d.b)}</text>`;
      s += `<text x="${W - 2}" y="${yc + 12}" text-anchor="end" font-size="11.5" fill="#5f6f6a">CI ${pct(lo)} to ${pct(hi)}</text>`;
      s += `<text x="${W - 2}" y="${yc + 27}" text-anchor="end" font-size="11.5" font-weight="700" fill="${isSig ? '#245f53' : '#8a6f5f'}">${isSig ? 'significant' : 'not significant'}</text></g>`;
    }
  });
  $('soyChart').innerHTML = s + '</svg>'; bindTips($('soyChart'));
  const [a, w] = rows;
  $('soyHeadline').innerHTML = soyOut === 'employment'
    ? `Excluding soybeans reduces the estimated employment relationship from approximately <b>${pct(a.b)}</b> to <b>${pct(w.b)}</b>.`
    : `Excluding soybeans reduces the estimated wage-bill relationship from approximately <b>${pct(a.b)}</b> to <b>${pct(w.b)}</b>.`;
}
toggleGroup('so', v => { soyOut = v; drawSoy(); });
$('soyTable').innerHTML = `<caption>Our estimates, 2016 → 2021: coefficient (standard error)</caption><thead><tr><th>Exposure index</th><th>Formal employment</th><th>Wage bill</th></tr></thead><tbody>` +
  SOY_ORDER.map(v => `<tr><td>${LABEL[v]}</td>${['employment', 'wage'].map(o => { const d = yr(v, 2021, o); return `<td>${f3(d.b)}${stars(d.p)} (${f3(d.se)})</td>`; }).join('')}</tr>`).join('') + '</tbody>';

// =====================================================================
// 5) LIMITS: pre-war numbers and the supporting year-by-year chart
// =====================================================================
$('cvPaper').textContent = [2015, 2014, 2013, 2012].map(y => { const x = rep1('A1', 'CH', y); return `${y}: ${f3(x.paper_b)}${x.paper_st}`; }).join(', ');
$('cvSoy').textContent = [2013, 2014, 2015].map(y => { const d = yr('soy_only', y); return `${f3(d.b)} (${f3(d.se)}) in ${y}`; }).join(', ');

const yS = {outcome: 'employment', term: 'CH', version: 'all'};
const yearAxis = niceAxis(Math.min(...D.yearly.map(d => d.b - 1.96 * d.se)), Math.max(...D.yearly.map(d => d.b + 1.96 * d.se)), 7);
function drawYears() {
  const version = yS.term === 'US' ? 'all' : yS.version;   // US exposure is the same in every version
  document.querySelectorAll('[data-yv]').forEach(b => { b.disabled = yS.term === 'US'; b.title = b.disabled ? 'Only applies to China\'s tariffs' : ''; });
  const rows = D.yearly.filter(d => d.outcome === yS.outcome && d.term === yS.term && d.version === version).sort((a, b) => a.year - b.year);
  const W = widthOf('yearChart', 1000), small = W < 620, ax = yearAxis;
  const L = small ? 46 : 66, R = 12, T = 34, B = 66, H = small ? 340 : 410;
  const sx = y => L + (y - 2011.5) / 10 * (W - L - R), sy = v => T + (ax.max - v) / (ax.max - ax.min) * (H - T - B);
  const col = yS.term === 'US' ? COL.US : COL[version];
  let s = `<svg viewBox="0 0 ${W} ${H}" xmlns="http://www.w3.org/2000/svg">`;
  ticks(ax).forEach(v => { const y = sy(v), z = v === 0; s += `<line x1="${L}" x2="${W - R}" y1="${y}" y2="${y}" stroke="${z ? '#2f4440' : '#e6ebe4'}" stroke-width="${z ? 1.8 : 1}"/><text x="${L - 8}" y="${y + 4}" text-anchor="end" font-size="12" fill="#5f6f6a">${z ? '0%' : pct(v, 0)}</text>`; });
  s += `<text transform="translate(13 ${(T + H - B) / 2}) rotate(-90)" text-anchor="middle" font-size="11.5" fill="#4f5f5b">${small ? 'Coefficient vs 2016 (%)' : 'Coefficient: difference in growth vs 2016 (%)'}</text>`;
  const xd = sx(2017.5);
  s += `<line x1="${xd}" x2="${xd}" y1="${T - 10}" y2="${H - B}" stroke="#b8664a" stroke-dasharray="4 4" stroke-width="1.3"/><text x="${xd + 6}" y="${T - 14}" font-size="12" font-weight="700" fill="#b8664a">Tariffs begin (2018)</text>`;
  s += `<line x1="${sx(2016)}" x2="${sx(2016)}" y1="${T}" y2="${H - B}" stroke="#c3cec7" stroke-dasharray="2 4"/>`;
  for (let y = 2012; y <= 2021; y++) s += `<text x="${sx(y)}" y="${H - B + 20}" text-anchor="middle" font-size="12" fill="${y === 2016 ? '#8a9a95' : '#3f504c'}" ${y === 2016 ? 'font-style="italic"' : ''}>${small ? "'" + String(y).slice(2) : y}</text>`;
  s += `<text x="${sx(2016)}" y="${H - B + 36}" text-anchor="middle" font-size="11" fill="#7a8a85">reference year</text>`;
  s += `<text x="${L}" y="${H - 6}" font-size="11" fill="#6a7a75">◂ before the trade war</text><text x="${W - R}" y="${H - 6}" text-anchor="end" font-size="11" fill="#b8664a">during the trade war ▸</text>`;
  rows.forEach(d => {
    const x = sx(d.year), lo = d.b - 1.96 * d.se, hi = d.b + 1.96 * d.se, isSig = sig(d.p), hw = small ? 12 : 18;
    const t = `<b>${d.year} compared with 2016</b><br>Coefficient ${num3(d.b)} (SE ${num3(d.se)}) ≈ ${pct(d.b)}<br>95% CI: ${pct(lo)} to ${pct(hi)}<br>${isSig ? 'Significant at 5%' : 'Not statistically significant'}`;
    s += `<g data-tip="${esc(t)}" tabindex="0" role="img" aria-label="${d.year}: ${pct(d.b)}, ${isSig ? 'significant' : 'not significant'}"><rect x="${x - hw}" y="${T}" width="${2 * hw}" height="${H - T - B}" fill="transparent"/>`;
    s += `<line x1="${x}" x2="${x}" y1="${sy(lo)}" y2="${sy(hi)}" stroke="${col}" stroke-width="2"/><circle cx="${x}" cy="${sy(d.b)}" r="${small ? 5.5 : 7}" fill="${isSig ? col : '#fff'}" stroke="${col}" stroke-width="2.4"/></g>`;
  });
  $('yearChart').innerHTML = s + '</svg>'; bindTips($('yearChart'));
  const get = y => rows.find(d => d.year === y), r21 = get(2021), nPre = [2013, 2014, 2015].map(get).filter(d => sig(d.p)).length;
  const who = yS.term === 'CH' ? `China's tariffs (${LABEL[version].toLowerCase()})` : 'US tariffs';
  $('yearTakeaway').innerHTML = `<b>Takeaway:</b> For exposure to ${who}, the 2016–2021 coefficient is ${pct(r21.b)} (${sig(r21.p) ? 'significant' : 'not significant'}). ` +
    (nPre ? `${nPre === 3 ? 'All three' : nPre === 1 ? 'One' : 'Two'} of the 2013–2015 placebo estimates ${nPre === 1 ? 'is' : 'are'} already significant, before any tariffs, which complicates a causal interpretation.`
          : `None of the 2013–2015 placebo estimates is significant. That is consistent with parallel trends, but does not prove it.`);
}
toggleGroup('yo', v => { yS.outcome = v; drawYears(); });
toggleGroup('yt', v => { yS.term = v; drawYears(); });
toggleGroup('yv', v => { yS.version = v; drawYears(); });
$('yearDetails').addEventListener('toggle', () => { if ($('yearDetails').open) drawYears(); });

// =====================================================================
// 1) HERO ANIMATION: trade diversion (illustration, not data)
// =====================================================================
(function tradeAnimation() {
  const svg = $('tradeAnim'); if (!svg) return;
  const routeUS = $('routeUS'), routeBR = $('routeBR'), cargo = $('cargo');
  const lenUS = routeUS.getTotalLength(), lenBR = routeBR.getTotalLength();
  let wallAt = lenUS * 0.65;
  for (let l = 0; l < lenUS; l += 2) { if (routeUS.getPointAtLength(l).x >= 322) { wallAt = l; break; } }
  const cap = $('animCap'), year = $('animYear'), wall = $('wall'), glow = $('brGlow'), jobs = $('jobsQ'), btn = $('animToggle');
  const CYCLE = 15000;
  const PHASES = [
    {t: 0, year: '2017', cap: 'Before the trade war, China buys soybeans and other goods from both the US and Brazil.', us: 520, br: 1300, wall: 0, glow: 0},
    {t: 3800, year: '2018', cap: 'July 2018: China answers US tariffs with its own, including a 25% tariff on US soybeans.', us: 800, br: 1300, wall: 1, glow: 0},
    {t: 6800, year: '2019', cap: 'American goods become expensive in China, so Chinese buyers turn to other suppliers, like Brazil.', us: 1800, br: 380, wall: 1, glow: 0},
    {t: 10800, year: '2021', cap: 'Did this create jobs in the Brazilian regions that could sell more to China? That is what the study asks.', us: 0, br: 400, wall: 1, glow: 1}
  ];
  const BOAT = '<path d="M-10,0 H10 L6,5 H-7 Z" fill="#ec8e71"/><rect x="-6" y="-4" width="4" height="4" fill="#a7d4c6"/><rect x="-1.5" y="-6" width="4" height="6" fill="#e8c07d"/><rect x="3" y="-3.5" width="3.5" height="3.5" fill="#8fb7d6"/>';
  const makeBoat = () => { const g = document.createElementNS(ns, 'g'); g.setAttribute('class', 'boat'); g.innerHTML = BOAT; cargo.appendChild(g); return g; };
  const place = (el, route, pos, len) => { const a = route.getPointAtLength(pos), b = route.getPointAtLength(Math.min(len, pos + 2)); el.setAttribute('transform', `translate(${a.x.toFixed(1)} ${a.y.toFixed(1)}) rotate(${(Math.atan2(b.y - a.y, b.x - a.x) * 180 / Math.PI).toFixed(1)}) scale(1.5)`); };
  const reduce = matchMedia('(prefers-reduced-motion: reduce)').matches;
  let parts = [], start = null, last = 0, nextUS = 0, nextBR = 0, phase = -1, running = !reduce, visible = true, pausedAt = 0;
  function setPhase(i) {
    if (i === phase) return; phase = i; const p = PHASES[i];
    cap.classList.add('fade'); setTimeout(() => { cap.textContent = p.cap; cap.classList.remove('fade'); }, 250);
    year.textContent = p.year; wall.style.opacity = p.wall; glow.style.opacity = p.glow * .9; jobs.style.opacity = p.glow;
  }
  function frame(ts) {
    if (!running || !visible) { last = ts; requestAnimationFrame(frame); return; }
    if (start === null) start = ts;
    const dt = Math.min(64, ts - (last || ts)); last = ts;
    const t = (ts - start) % CYCLE;
    if (t < 50 && parts.length && phase === PHASES.length - 1) { parts.forEach(p => p.el.remove()); parts = []; nextUS = nextBR = 0; }
    let i = PHASES.length - 1; while (PHASES[i].t > t) i--;
    setPhase(i); const p = PHASES[i];
    if (p.us && t >= nextUS) { parts.push({el: makeBoat(), r: 'US', pos: 0, v: .11, blocked: false, f: 1}); nextUS = t + p.us; }
    if (p.br && t >= nextBR) { parts.push({el: makeBoat(), r: 'BR', pos: 0, v: .12, blocked: false, f: 1}); nextBR = t + p.br; }
    if (nextUS > t + 3000) nextUS = t; if (nextBR > t + 3000) nextBR = t;
    parts = parts.filter(q => {
      const route = q.r === 'US' ? routeUS : routeBR, len = q.r === 'US' ? lenUS : lenBR;
      if (!q.blocked) q.pos += q.v * dt;
      if (q.r === 'US' && PHASES[phase].wall && q.pos >= wallAt - 6 && q.pos < wallAt + 4) { q.blocked = true; q.pos = wallAt - 6; }
      if (q.blocked) q.f -= dt / 700;
      if (q.pos >= len || q.f <= 0) { q.el.remove(); return false; }
      place(q.el, route, Math.min(q.pos, len - 2), len); q.el.setAttribute('opacity', Math.max(0, q.f));
      return true;
    });
    requestAnimationFrame(frame);
  }
  if (reduce) {
    setPhase(PHASES.length - 1); [0.2, 0.4, 0.6, 0.8].forEach(f => place(makeBoat(), routeBR, lenBR * f, lenBR)); btn.hidden = true;
  } else {
    requestAnimationFrame(frame);
    btn.addEventListener('click', () => { running = !running; if (running) start += performance.now() - pausedAt; else pausedAt = performance.now(); btn.textContent = running ? 'Pause' : 'Play'; btn.setAttribute('aria-pressed', String(!running)); });
    if ('IntersectionObserver' in window) new IntersectionObserver(es => es.forEach(e => visible = e.isIntersecting)).observe(svg);
  }
})();

// ---------------- scroll progress ship ----------------
(function voyage() {
  const line = $('voyageLine'), ship = $('voyageShip'); if (!line) return;
  let ticking = false;
  const update = () => { const h = document.documentElement.scrollHeight - innerHeight, f = h > 0 ? Math.min(1, scrollY / h) : 0;
    line.style.width = (f * 100) + '%'; ship.style.left = `calc(${f * 100}% ${f < .03 ? '+ 16px' : f > .97 ? '- 16px' : ''})`; ship.style.opacity = scrollY > 80 ? 1 : 0; ticking = false; };
  addEventListener('scroll', () => { if (!ticking) { ticking = true; requestAnimationFrame(update); } }, {passive: true});
  update();
})();

// ---------------- quiz ----------------
document.querySelectorAll('.reveal').forEach(btn => btn.addEventListener('click', () => {
  const ans = btn.nextElementSibling, open = ans.hidden;
  ans.hidden = !open; btn.setAttribute('aria-expanded', String(open));
  btn.innerHTML = open ? 'Hide answer <span>−</span>' : 'Reveal answer <span>+</span>';
}));

// =====================================================================
// 7c) REPLICATION CHECK: paper's Table 1 vs our replication
// =====================================================================
(function replicationCheck() {
  const R = D.replication; if (!R) return;
  const match = x => r3(x.ours_b) === x.paper_b && r3(x.ours_se) === x.paper_se && x.ours_st === x.paper_st;
  const n = R.filter(match).length;
  $('repCount').innerHTML = `<b>${n} of ${R.length}</b> coefficients match the published table at its reported rounding precision.`;
  if ($('repCount1')) $('repCount1').textContent = n === R.length ? R.length : `${n} of ${R.length}`;
  const NAME = {A1_CH: 'Jobs · China\'s tariffs (A.1)', A2_CH: 'Jobs · China\'s tariffs, with US (A.2)', A2_US: 'Jobs · US tariffs (A.2)', A3_CH: 'Jobs · China\'s tariffs, MFN controls (A.3)',
    B1_CH: 'Wage bill · China\'s tariffs (B.1)', B2_CH: 'Wage bill · China\'s tariffs, with US (B.2)', B2_US: 'Wage bill · US tariffs (B.2)', B3_CH: 'Wage bill · China\'s tariffs, MFN controls (B.3)'};
  const keys = Object.keys(NAME);
  const get = (k, y) => R.find(x => `${x.panel}_${x.term}` === k && x.year === y);
  $('repMain').innerHTML = `<thead><tr><th>Result, 2016 → 2021</th><th>Paper</th><th>Ours</th><th>Match</th></tr></thead><tbody>` + keys.map(k => {
    const x = get(k, 2021), ok = match(x);
    return `<tr><td>${NAME[k]}</td><td data-label="Paper">${f3(x.paper_b)}${x.paper_st} <small>(${f3(x.paper_se)})</small></td><td data-label="Ours">${f3(r3(x.ours_b))}${x.ours_st} <small>(${f3(r3(x.ours_se))})</small></td><td data-label="Match" class="${ok ? 'rep-ok' : 'rep-no'}">${ok ? '✓ yes' : '✗ no'}</td></tr>`;
  }).join('') + '</tbody>';
  const years = [2021, 2020, 2019, 2018, 2017, 2015, 2014, 2013, 2012];
  $('repFull').innerHTML = `<table class="rep-grid"><thead><tr><th>Paper / <span style="font-weight:400">ours</span></th>${years.map(y => `<th>${y}</th>`).join('')}</tr></thead><tbody>` + keys.map(k =>
    `<tr><td>${NAME[k]}</td>${years.map(y => { const x = get(k, y), ok = match(x); return `<td data-label="${y}"><span class="${ok ? '' : 'rep-no'}">${f3(x.paper_b)}${x.paper_st} ${ok ? '✓' : '✗'}</span><span class="o">${f3(r3(x.ours_b))}${x.ours_st}</span></td>`; }).join('')}</tr>`).join('') +
    `</tbody></table>`;
})();

// ---------------- start ----------------
initMap(); drawTable(); drawSoy(); drawYears();
let rT, lastW = innerWidth;
addEventListener('resize', () => { if (innerWidth === lastW) return; lastW = innerWidth; clearTimeout(rT); rT = setTimeout(() => { drawSoy(); drawYears(); drawSelection(); }, 150); });
