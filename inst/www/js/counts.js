// Settings > Counts: what the table's values look like, and what they are.
// Four tiles (how many are not zero, whether they are whole numbers, their
// range, the samples' totals), a histogram of the values that are not zero
// (the values on a log scale when they span powers of ten; the bars' height
// on a log or a linear one), the first sample's first 20 values; then the
// data type, and, for counts, rarefying (the depth every page starts from,
// and its seed). Each change applies at once to the working copy
// (`js/autosave.js`); the page behind follows the project's state.

import { h, fill, icon, newId } from './dom.js';
import { call } from './api.js';
import { TYPES } from './pages/confirm.js';
import { depthControl } from './preparation.js';
import { saveState, savedNote, messageOf } from './autosave.js';
import { shortNumber, xTicks, xAt, barHeight, valuesKind } from './counts-model.js';
import * as store from './store.js';

const NS = 'http://www.w3.org/2000/svg';
const svgEl = (tag, attrs = {}, ...kids) => {
  const el = document.createElementNS(NS, tag);
  for (const [k, v] of Object.entries(attrs)) if (v !== null && v !== undefined) el.setAttribute(k, v);
  for (const k of kids.flat()) if (k !== null && k !== undefined) el.append(k instanceof Node ? k : document.createTextNode(String(k)));
  return el;
};

const num = v => Number(v).toLocaleString();

/** The histogram: bars of the values that are not zero. */
export function histogram(hist, yScale = 'log') {
  const W = 560, H = 170, L = 44, R = 10, T = 8, B = 26;
  const pw = W - L - R, ph = H - T - B;
  const counts = hist.counts || [], n = counts.length;
  const max = Math.max(0, ...counts);
  const svg = svgEl('svg', { viewBox: `0 0 ${W} ${H}`, class: 'chart counts-hist', role: 'img',
    'aria-label': `Histogram of the values that are not zero, ${hist.scale === 'log' ? 'on a log scale' : ''}` });
  // The bars' scale: a few ticks.
  const yt = yScale === 'log' ? [1, 10, 100, 1e3, 1e4, 1e5, 1e6, 1e7].filter(v => v <= max) : [0, max / 2, max].map(Math.round);
  for (const t of yt) {
    const y = T + ph - barHeight(t, max, yScale) * ph;
    svg.append(svgEl('line', { x1: L, x2: W - R, y1: y, y2: y, class: t === 0 ? 'axis' : 'grid' }),
      svgEl('text', { x: L - 6, y: y + 3.5, class: 'tick', 'text-anchor': 'end' }, shortNumber(t)));
  }
  svg.append(svgEl('line', { x1: L, x2: W - R, y1: T + ph, y2: T + ph, class: 'axis' }));
  const bw = pw / Math.max(1, n);
  counts.forEach((c, i) => {
    const hh = barHeight(c, max, yScale) * ph;
    if (hh <= 0) return;
    svg.append(svgEl('rect', { x: L + i * bw + 0.5, y: T + ph - hh, width: Math.max(1, bw - 1), height: hh, class: 'bar s1' },
      svgEl('title', {}, `${shortNumber(hist.breaks[i])} to ${shortNumber(hist.breaks[i + 1])}: ${num(c)}`)));
  });
  for (const t of xTicks(hist)) {
    const x = L + xAt(hist, t) * pw;
    svg.append(svgEl('line', { x1: x, x2: x, y1: T + ph, y2: T + ph + 4, class: 'axis' }),
      svgEl('text', { x, y: H - 8, class: 'tick', 'text-anchor': 'middle' }, shortNumber(t)));
  }
  return svg;
}

/** Draw the tab in `pane`. @return {{onBiom(biom, before)}} */
export function countsTab(pane) {

  let profile = null, asked = null, yScale = 'log';

  async function load() {
    const biom = store.get('biom');
    // Another table (a replacement, another project): its samples' totals change.
    const key  = JSON.stringify([biom.node_id, biom.n_samples, biom.n_features, (biom.depths || []).reduce((a, b) => a + Number(b), 0)]);
    if (asked === key && profile) return;
    asked = key;
    try { profile = (await call('/api/project/counts')).profile; }
    catch (err) { profile = null; fill(facts, h('p.empty', messageOf(err))); return; }
    drawFacts();
  }

  const facts = h('div.counts-facts', h('p.hint', 'Reading the values…'));
  const typeBox = h('section.counts-type');
  const rareBox = h('section.counts-rarefy');

  function tile(label, value, sub = null, title = null) {
    return h('div.count-tile', { title }, h('span.count-label', label), h('strong', value), sub ? h('span.count-sub', sub) : null);
  }

  function drawFacts() {
    const p = profile;
    if (!p) return;
    const pct = p.n_cells ? Math.round(1000 * p.n_nonzero / p.n_cells) / 10 : 0;
    const kind = valuesKind(p);
    const t = p.totals || {};
    const chart = h('div.counts-chart');
    const drawChart = () => fill(chart, histogram(p.hist, yScale));
    const scaleId = newId('yscale');
    const scaleSel = h('select.counts-yscale', { id: scaleId, onchange: e => { yScale = e.target.value; drawChart(); } },
      h('option', { value: 'log', selected: yScale === 'log' }, 'Log'),
      h('option', { value: 'linear', selected: yScale === 'linear' }, 'Linear'));
    drawChart();
    const first = p.first;
    fill(facts,
      h('div.count-tiles',
        tile('Non-zero values', num(p.n_nonzero), `of ${num(p.n_cells)} (${pct}%)`),
        tile('Whole numbers', p.integers ? 'Yes' : 'No', kind.why !== 'Whole numbers' ? kind.why : null),
        tile('Range', `${shortNumber(p.min)} – ${shortNumber(p.max)}`, `median ${shortNumber(p.median)}`, 'Of the values that are not zero'),
        tile('Sample totals', t.ones ? 'All 1' : t.hundreds ? 'All 100' : `${shortNumber(t.min)} – ${shortNumber(t.max)}`, `${num(p.n_samples)} samples`)),
      h('div.counts-chart-head', h('span', `Values${p.hist.scale === 'log' ? ' (log scale)' : ''}`),
        h('label', { for: scaleId }, 'Bars'), scaleSel),
      chart,
      first && first.values.length ? h('div.counts-first',
        h('span.count-label', { title: first.sample }, `First values of ${first.sample}`),
        h('div.counts-strip', first.values.map((v, i) => h('code', { title: first.features[i] }, String(+Number(v).toPrecision(6)))))) : null);
  }

  //___________________________________________________________________________
  // The data type

  const typeNote = savedNote();

  function drawType() {
    const biom = store.get('biom');
    const state = biom.state || {}, detected = biom.detected || {};
    const now = state.data_type || detected.data_type || 'counts';
    const name = newId('data-type');
    fill(typeBox,
      h('h3', { id: `${name}-h` }, 'Data type'),
      h('div.type-choices', { role: 'radiogroup', 'aria-labelledby': `${name}-h` },
        TYPES.map(t => {
          const off = t.id === 'counts' && detected.data_type !== 'counts';
          return h('label.choice', { class: off ? 'disabled' : '', title: off ? 'Some values are not whole numbers, so they are not counts.' : t.help },
            h('input', { type: 'radio', name, value: t.id, checked: now === t.id, disabled: off,
              onchange: () => setType(t.id, now) }),
            t.label, t.id === detected.data_type ? h('span.tag', { title: 'What the values look like' }, 'detected') : null);
        }),
        typeNote));
  }

  async function setType(type, before) {
    typeNote.clear();
    try {
      await saveState(state => {
        const prep = { ...(state.preparation || {}) };
        // Not counts: used as they are; counts again: atima's depth.
        if (type === 'counts') delete prep.depth; else prep.depth = { route: 'as_is' };
        return { ...state, confirmed: true, data_type: type, preparation: prep };
      });
      typeNote.saved(type === 'counts' ? 'Saved' : 'Saved: methods that need counts are hidden');
    }
    catch (err) {
      typeNote.failed(messageOf(err));
      const back = typeBox.querySelector(`input[value="${before}"]`);
      if (back) back.checked = true;
    }
  }

  //___________________________________________________________________________
  // Rarefying, for counts

  const rareNote = savedNote();

  function drawRarefy() {
    const biom = store.get('biom');
    const state = biom.state || {};
    if (state.data_type !== 'counts') { fill(rareBox); rareBox.hidden = true; return; }
    rareBox.hidden = false;
    const prep = state.preparation || {};
    const autoDepth = !((biom.stored || {}).preparation || {}).depth && (prep.depth || {}).route === 'rarefy';
    const dc = depthControl({ biom, depth: prep.depth, autoDepth, counts: true, samples: () => prep.samples || {} });
    let saved = JSON.stringify(dc.read() ?? null);
    const apply = async () => {
      const problem = dc.check();
      if (problem) { rareNote.failed(problem); return; }
      const d = dc.read();
      if (JSON.stringify(d ?? null) === saved) { rareNote.clear(); return; }
      rareNote.clear();
      try {
        await saveState(s => {
          const p = { ...(s.preparation || {}) };
          if (d) p.depth = d; else delete p.depth;
          return { ...s, preparation: p };
        });
        saved = JSON.stringify(d ?? null);
        rareNote.saved();
      }
      catch (err) { rareNote.failed(messageOf(err)); }
    };
    // Applied on a choice, and on a number when it is left or Enter is
    // pressed, not at each key.
    for (const el of dc.line.querySelectorAll('select, input')) {
      el.addEventListener('change', apply);
      el.addEventListener('keydown', e => { if (e.key === 'Enter') { e.preventDefault(); apply(); } });
    }
    fill(rareBox, h('h3', h('label', { for: dc.nId }, 'Rarefying')), h('div.counts-rarefy-line', dc.line, rareNote), dc.dropped, dc.selectedLine);
    dc.sayKept();
    dc.askKept();
  }

  fill(pane, h('div.page.settings-page.counts-page', facts, typeBox, rareBox));
  drawType();
  drawRarefy();
  load();

  return {
    // The state changed (here or elsewhere), or another project: drawn
    // again; the values are read again only for another file.
    onBiom(biom, before) {
      const other = !before || biom.node_id !== before.node_id || (biom.state || {}).data_type !== (before.state || {}).data_type;
      if (other) drawType();
      // Not under the user's typing, unless the type changed.
      if (other || !rareBox.contains(document.activeElement)) drawRarefy();
      load();
    },
  };
}
