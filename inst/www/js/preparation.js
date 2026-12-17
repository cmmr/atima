// The preparation every analysis page starts from (REVAMP.md, "Project
// state"): the samples kept, the rank the features are summed to,
// whether counts are rarefied, and the taxa left out for being found in too
// few samples. It is one line above a page's figure, and
// a click on it opens the editor. A change applies to every page (it is
// part of the project's state, saved with the project), or to the open
// page alone.

import { h, fill, icon, newId, debounce } from './dom.js';
import { call } from './api.js';
import { dialog, picker, showError, tip } from './widgets.js';
import * as S from './schema.js';
import * as P from './prep-conditions.js';
import * as store from './store.js';

/**
 * The line: a button that shows the preparation in a few words ("Genus |
 * 38 samples | Rarefied") and opens the editor; its tooltip says it in
 * full.
 * @param {string} text        What the server says the preparation is, in full.
 * @param {function} onclick
 * @param {object} [opts]       `short`: the same in a few words; `own`: a
 *   preparation for this page only; `notes`: how many notes the preparation
 *   has (samples it left out), which the editor shows; `facts`: the same
 *   as a list of exact facts, for the tooltip.
 */
export function prepLine(text, onclick, { short = null, own = false, notes = 0, facts = null } = {}) {
  const list = (facts || []).filter(Boolean);
  const full = list.length
    ? `The data every result on this page starts from: ${list.join('; ')}. Click to change it.`
    : `The data every result on this page starts from: ${String(text || '').replace(/\.?$/, '.')} ${notes
      ? 'It has notes: click to read them, or to change it.' : 'Click to change it.'}`;
  // Two lines: the table, and what was done to it. Samples left out by
  // rarefying are no warning: the second line counts them ("(58/100)").
  const lines = String(short || text || '').split('\n');
  // The tooltip lists the facts, one a line (the app's tooltip, which the
  // keyboard's focus shows too); a screen reader reads them as the label.
  const el = h('button.prep-line', { type: 'button', onclick, 'aria-label': full, class: own ? 'own' : '' },
    h('span.prep-text', lines.map(l => h('span.prep-text-line', l))),
    own ? h('span.prep-own', 'this page') : null,
    icon('filter'));
  return tip(el, list.length ? list.map(f => `\u2022 ${f}`).join('\n') : full);
}

/**
 * The editor. Resolves to `{scope: 'all'|'page', preparation}` or null.
 *
 * From the top: the rank the features are summed to, and rarefying, each
 * on one line; right under them, how many of the samples selected
 * rarefying leaves out, as the depth and the conditions change; then the
 * conditions that select the samples by their metadata. A condition is
 * added by picking its column (searched as typed: a project can have
 * hundreds), and is a row with an "x" to drop it: a categorical column's
 * values (each a chip with its own "x"), or a numeric column's range (two
 * handles on one track, and the ends typed); "Invert" keeps the samples
 * it does not select. All of them must hold.
 *
 * The depth's up and down (its spin buttons, the arrow keys) step from one
 * sample's reads to the next, among the samples selected; any number can
 * still be typed, and "auto" chosen.
 *
 * @param {object} prep   The preparation now in force.
 * @param {object} [opts] `allowPage`: offer "Only this page"; `notes`: what
 *   the last run said of the preparation (samples left out by rarefying),
 *   shown when the dialog cannot work it out itself; `autoDepth`: the depth
 *   is atima's choice (the project's default, which follows the samples
 *   and the roles), which the depth reads as "auto: <depth>" and which the
 *   user can go back to; `allTaxa`: why the page does not filter the taxa
 *   (a sentence), where it does not.
 */
export async function editPreparation(prep, { allowPage = true, notes = [], autoDepth = false, autoRank = false, autoRankName = undefined, rankFixed = false, allTaxa = null } = {}) {

  const biom   = store.get('biom');
  const state  = biom.state || {};
  const counts = state.data_type === 'counts';
  const ranks  = (biom.ranks || []).filter(r => r !== '.otu');

  // The columns samples can be chosen by: categorical ones by their values,
  // numeric ones by a range.
  const raw    = biom.fields || [];
  const fields = S.columns(biom).map(c => {
    const f = raw.find(x => x.name === c.name) || {};
    return { name: c.name, class: c.cls, levels: c.levels || [], min: f.min ?? null, max: f.max ?? null };
  }).filter(f => (f.class === 'categorical' && f.levels.length) || (f.class === 'numeric' && f.min !== null && f.max !== null));
  const fieldOf = col => fields.find(f => f.name === col);
  let conds = P.readConditions(prep.samples, fields);
  const samples = () => P.writeConditions(conds, fields);

  //___________________________________________________________________________
  // Features and depth.

  const rankId = newId('rank');
  // The rank: atima's ("auto: Genus", the rank with the most taxa, left out
  // of what is kept), the features as uploaded (".otu"), or one chosen.
  // What auto means on the page the dialog was opened from (the features on
  // a diversity page), else the project's.
  const autoR  = (biom.detected || {}).rank || null;
  const autoAs = autoRankName === undefined ? autoR : (autoRankName === '.otu' ? 'Features as uploaded' : autoRankName);
  // A page that always uses the features (the diversity pages,
  // Rarefaction) has no rank to choose: the row is left out.
  const rank   = rankFixed ? null
    : h('select.prep-rank', { id: rankId },
        autoR ? h('option', { value: '', selected: autoRank }, `auto: ${autoAs}`) : null,
        h('option', { value: autoR ? '.otu' : '', selected: !autoRank && !prep.rank }, 'Features as uploaded'),
        ranks.map(r => h('option', { value: r, selected: !autoRank && prep.rank === r }, r)));

  // Rarefying: its own control, which the upload's steps use too.
  const dc = depthControl({ biom, depth: prep.depth, autoDepth, counts, notes, samples });
  const { nId, dropped, selectedLine, askKept } = dc;

  // The taxa found in enough samples. A page that needs every taxon says why
  // in its place.
  const fc = allTaxa ? null : filterControl({ filter: prep.filter, counts, nSamples: Number(biom.n_samples) });

  //___________________________________________________________________________
  // The conditions on the samples.

  const condBox = h('div.prep-conds');
  const adder   = h('div.prep-add');
  const changed = () => { askKept(); };

  const removeButton = (label, onclick) => h('button.chip-x.prep-x', { type: 'button', title: label, 'aria-label': label, onclick }, icon('xmark'));

  function levelsControl(c, f) {
    const id = newId('keep');
    const el = picker({ id, multiple: true, placeholder: 'Choose values\u2026', label: `Values of ${c.col}`, value: c.values,
      options: f.levels.map(v => ({ value: v, label: v === '' ? '(empty)' : v })),
      onchange: v => { c.values = v; changed(); } });
    return { id, el: h('div.prep-cond-control', el, el.chips) };
  }

  function rangeControl(c, f) {
    const lo = Number(f.min), hi = Number(f.max);
    const step = Number.isInteger(lo) && Number.isInteger(hi) && hi - lo >= 20 ? 1 : 'any';
    const id = newId('range');
    const a = h('input.prep-range-lo', { type: 'range', min: lo, max: hi, step, value: c.min ?? lo, 'aria-label': `Lowest ${c.col} kept` });
    const b = h('input.prep-range-hi', { type: 'range', min: lo, max: hi, step, value: c.max ?? hi, 'aria-label': `Highest ${c.col} kept` });
    const ta = h('input.prep-bound', { id, type: 'number', step: 'any', value: c.min ?? lo, 'aria-label': `Lowest ${c.col} kept` });
    const tb = h('input.prep-bound', { type: 'number', step: 'any', value: c.max ?? hi, 'aria-label': `Highest ${c.col} kept` });
    const fillTrack = () => {
      const span = hi - lo || 1;
      track.style.setProperty('--lo', `${(100 * (Number(a.value) - lo)) / span}%`);
      track.style.setProperty('--hi', `${(100 * (Number(b.value) - lo)) / span}%`);
    };
    // A handle moved, or an end typed: the two stay in order.
    const set = (min, max) => {
      if (min > max) [min, max] = [max, min];
      c.min = min; c.max = max;
      a.value = min; b.value = max; ta.value = min; tb.value = max;
      fillTrack(); changed();
    };
    a.addEventListener('input', () => { if (Number(a.value) > Number(b.value)) a.value = b.value; c.min = Number(a.value); ta.value = a.value; fillTrack(); changed(); });
    b.addEventListener('input', () => { if (Number(b.value) < Number(a.value)) b.value = a.value; c.max = Number(b.value); tb.value = b.value; fillTrack(); changed(); });
    const typed = () => {
      const x = ta.value === '' ? lo : Number(ta.value), y = tb.value === '' ? hi : Number(tb.value);
      if (Number.isFinite(x) && Number.isFinite(y)) set(x, y);
    };
    ta.addEventListener('change', typed);
    tb.addEventListener('change', typed);
    const track = h('div.prep-track', a, b);
    fillTrack();
    return { id, el: h('div.prep-cond-control.prep-range',
      ta, h('div.prep-track-box', h('span.prep-end', P.bound(lo)), track, h('span.prep-end', P.bound(hi))), tb) };
  }

  function drawConds() {
    fill(condBox, conds.map(c => {
      const f = fieldOf(c.col);
      const ctl = c.kind === 'range' ? rangeControl(c, f) : levelsControl(c, f);
      const inv = h('input', { type: 'checkbox', checked: c.invert, onchange: e => { c.invert = e.target.checked; changed(); } });
      return h('div.prep-cond', { role: 'group', 'aria-label': `Samples by ${c.col}` },
        h('div.prep-cond-name',
          removeButton(`Stop choosing samples by ${c.col}`, () => { conds = conds.filter(x => x !== c); drawConds(); changed(); }),
          h('label', { for: ctl.id, title: c.col }, c.col)),
        ctl.el,
        h('label.inline.prep-invert', { title: 'Keep the samples this does not select' }, inv, 'Invert'));
    }));
    // The columns not chosen yet, searched as typed.
    const free = fields.filter(f => !conds.some(c => c.col === f.name));
    fill(adder, free.length ? picker({ placeholder: 'Choose samples by a column\u2026', label: 'Choose samples by a column',
      options: free.map(f => ({ value: f.name, label: f.name, note: f.class })),
      onchange: v => { const f = fieldOf(v); if (f) { conds = [...conds, P.newCondition(f)]; drawConds(); focusLast(); } } })
      : h('p.hint', fields.length ? 'Every column is in use.' : 'This project has no metadata columns to choose samples by.'));
  }
  const focusLast = () => {
    const rows = condBox.querySelectorAll('.prep-cond');
    const el = rows.length && rows[rows.length - 1].querySelector('.prep-cond-control button, .prep-cond-control input');
    if (el) el.focus();
  };

  drawConds();
  dc.sayKept();
  askKept();

  // "auto" leaves the depth out: atima's default, for the project or, for
  // this page only, the project's.
  const read = scope => {
    const d = dc.read();
    // The project's filter is kept as it is where it is not shown. "Every
    // taxon" for this page only is said, since the project may filter.
    const stored = ((biom.stored || {}).preparation || {}).filter;
    const f = fc ? fc.read() || (scope === 'page' && stored ? { detection: 0, prevalence: 0 } : null) : (scope === 'all' ? stored : null);
    // On a diversity page the project's own rank, if chosen, is kept as it is.
    const kept = rankFixed ? (((biom.stored || {}).preparation || {}).rank || '') : rank.value;
    return { samples: samples(), ...(kept ? { rank: kept } : {}), ...(d ? { depth: d } : {}), ...(f ? { filter: f } : {}) };
  };
  const check = () => dc.check() || (fc ? fc.check() : null);

  const scope = await dialog({
    title: 'Preparation', wide: true,
    body: [
      h('p.hint', 'What every result starts from. Changing it here changes it for every page of this project, and is saved with the project; or for this page only.'),
      rank ? h('div.prep-row', h('label', { for: rankId }, 'Sum to rank'), rank) : null,
      counts ? h('div.prep-row', h('label', { for: nId }, 'Rarefying'), dc.line)
        : h('p.hint', `This project holds ${state.data_type === 'proportions' ? 'proportions' : 'abundances that are not counts'}, which are used as they are.`),
      dropped,
      fc ? h('div.prep-row', h('label', { for: fc.id }, 'Taxa to keep'), fc.line) : h('p.hint', allTaxa),
      h('h3', 'Samples'),
      (state.roles || {}).control ? h('p.hint', 'Negative controls are left out, as the project\'s roles say. Until you choose a depth, the depth is the default, chosen from the other samples.') : null,
      condBox, adder, selectedLine ],
    buttons: [
      { label: 'Cancel', value: null },
      allowPage ? { label: 'Only this page', value: 'page', validate: check } : null,
      { label: 'All pages', value: 'all', kind: 'primary', validate: check } ].filter(Boolean) });

  return scope ? { scope, preparation: read(scope) } : null;
}

/**
 * The taxa to keep: every one, or those found in at least so many samples
 * (a share of them or a number), each with at least so much of the sample.
 * The server's `filter` (`check_prep_filter()` in R/project-state.R) has the
 * two numbers as mieco's filter_features() takes them: below 1 a share, else
 * a number; 100% of the samples is "all".
 * @param {object} opts  `filter`: `{detection, prevalence}` in force, or
 *   nothing; `counts`: the table holds counts; `nSamples`: the project's samples.
 * @return {{line, id, read(), check()}}  `read()`: the filter, or null for every taxon.
 */
export function filterControl({ filter = null, counts = true, nSamples = 0 }) {

  const f     = P.readFilter(filter);
  const id    = newId('filter');
  const which = h('select.prep-route', { id }, h('option', { value: '', selected: !f.on }, 'Every taxon'),
    h('option', { value: 'some', selected: f.on }, 'Those found in at least'));
  const n     = h('input.prep-share', { type: 'number', min: 0, step: 'any', value: f.n, 'aria-label': 'Samples a taxon must be found in' });
  const nUnit = h('select', { 'aria-label': 'Percent or number of samples' },
    h('option', { value: '%', selected: f.nUnit === '%' }, '% of samples'), h('option', { value: 'n', selected: f.nUnit === 'n' }, 'samples'));
  const a     = h('input.prep-share', { type: 'number', min: 0, step: 'any', value: f.a, 'aria-label': 'Abundance that counts as found; 0 for any',
    title: 'How abundant a taxon must be in a sample to count as found there. 0: any amount.' });
  const aUnit = h('select', { 'aria-label': 'Percent of the sample, or the table\u2019s units' },
    h('option', { value: '%', selected: f.aUnit === '%' }, '% of the sample'), h('option', { value: 'n', selected: f.aUnit === 'n' }, counts ? 'reads' : 'in its units'));
  const more  = h('span.prep-filter-more', h('span.prep-filter-pair', n, nUnit), h('span.prep-filter-pair', h('span.unit', 'with at least'), a, aUnit));
  const draw  = () => { more.hidden = !which.value; };
  which.addEventListener('change', draw);
  draw();

  const now = () => ({ n: n.value, nUnit: nUnit.value, a: a.value, aUnit: aUnit.value });
  return { id, line: h('div.prep-filter-line', which, more),
    read:  () => (which.value ? P.writeFilter(now()) : null),
    check: () => (which.value ? P.filterProblem(now(), { counts, nSamples }) : null) };
}

/**
 * Rarefying, as the Preparation dialog and the new project's steps show it:
 * "Rarefy to auto: <depth>", "Rarefy to" or "Counts as they are", the depth
 * and the seed on one line; under it, how many of the samples selected the
 * depth leaves out, and how many are selected. The new project's steps
 * (`suggest`) offer no "auto" and no seed: the suggested depth is filled in,
 * and continuing with it, or with another, is the user's choice.
 *
 * The depth's up and down (its spin buttons, the arrow keys) step from one
 * sample's reads to the next, among the samples selected (`samples()`, the
 * conditions on them, as the server reads them); any number can still be
 * typed, and "auto" chosen.
 *
 * @param {object} opts  `biom`: the project; `depth`: the depth in force
 *   (`{route, depth, seed}`); `autoDepth`: it is atima's choice; `counts`:
 *   the table holds counts (otherwise it is used as it is); `notes`: what
 *   the last run said of the preparation; `samples()`: the conditions on
 *   the samples; `suggest`: the new project's steps, without "auto" or a
 *   seed, the depth filled in with atima's suggestion.
 * @return {{line, nId, dropped, selectedLine, askKept(), sayKept(), read(), check()}}
 *   `read()`: the depth chosen, or undefined for "auto"; a depth to rarefy
 *   to is `chosen`, which the project keeps as the user's even when it is
 *   the suggested one (`depth_is_default()` in R/project-state.R);
 *   `check()`: what is wrong with it, or null.
 */
export function depthControl({ biom, depth: given = null, autoDepth = false, counts = true, notes = [], samples = () => ({}), suggest = false }) {

  const depth  = given || { route: 'as_is' };
  const depths = biom.depths || [];
  const nId    = newId('depth');
  const most   = depths.length ? Math.max(...depths) : 0;
  // The depth atima chooses: the one in force when it is atima's, else the
  // detected default.
  const autoN  = autoDepth && depth.route === 'rarefy' ? depth.depth : (biom.detected || {}).depth;
  if (suggest) autoDepth = false;
  const route  = h('select.prep-route', { 'aria-label': 'Rarefy or not', disabled: !counts },
    autoN && !suggest ? h('option', { value: 'auto', selected: autoDepth }, `Rarefy to auto: ${Number(autoN).toLocaleString()}`) : null,
    h('option', { value: 'rarefy', selected: !autoDepth && depth.route === 'rarefy' }, 'Rarefy to'),
    h('option', { value: 'as_is', selected: !autoDepth && depth.route !== 'rarefy' }, counts ? 'Counts as they are' : 'Values as they are'));
  const n      = h('input.prep-depth', { id: nId, type: 'number', min: 1, max: most, step: 1, 'aria-label': 'Reads to rarefy to',
    title: 'Up and down go to the next sample\u2019s reads; any number can be typed.',
    value: depth.route === 'rarefy' ? depth.depth : (autoN || '') });
  const seedId = newId('seed');
  const seed   = h('input.prep-seed', { id: seedId, type: 'number', min: 0, step: 1, value: depth.seed ?? 0, title: 'The seed of the random draws: the same seed, the same rarefied table' });
  const dropped = h('p.prep-dropped', { role: 'status', 'aria-live': 'polite' });
  const selectedLine = h('p.hint.prep-selected', { role: 'status', 'aria-live': 'polite' });

  // The samples the conditions select (less the controls), each with its
  // total: `biom.depths` has the totals without repeats, which cannot be
  // counted as samples. Asked for again when the conditions change.
  let keptNow = null, asked = 0;
  const askKept = debounce(async () => {
    const mine = ++asked;
    try {
      const got = await call('/api/project/depths', { samples: samples() });
      if (mine === asked) { keptNow = got; suggestNow(); sayKept(); }
    } catch (err) { if (mine === asked) { keptNow = null; sayKept(); } }
  }, 250);
  // The new project's steps: until the user types or steps a depth of
  // their own, it is atima's suggestion for the samples selected (the
  // controls named on that step left out), as the server would choose it.
  let own = false;
  const suggestNow = () => {
    if (!suggest || own || !keptNow || route.value !== 'rarefy') return;
    const d = P.suggestedDepth(keptNow.depths);
    if (d) { n.value = d; last = d; }
  };
  /** How many of the samples selected have at least `d` reads, or null until known. */
  const reaching = d => (keptNow ? [].concat(keptNow.depths).filter(x => x >= d).length : null);
  const sayKept = () => {
    const d = Number(n.value), c = reaching(d);
    const all = Number(biom.n_samples), nKept = keptNow ? Number(keptNow.n_kept) : null;
    selectedLine.textContent = nKept === null ? '' : nKept === all ? `All ${all.toLocaleString()} samples are selected.`
      : `${nKept.toLocaleString()} of the ${all.toLocaleString()} samples are selected.`;
    const left = route.value === 'as_is' || !(d > 0) || c === null || nKept === null ? 0 : nKept - c;
    dropped.hidden = left <= 0 && !(c === null && notes.length && route.value !== 'as_is');
    if (left > 0)
      fill(dropped, icon('triangle-exclamation'), ' ', `Rarefying to ${d.toLocaleString()} reads leaves out ${left.toLocaleString()} of the ${nKept.toLocaleString()} samples selected, which have fewer reads.`);
    else if (!dropped.hidden) fill(dropped, notes.map(w => h('span', icon('triangle-exclamation'), ' ', w)));
    n.disabled = seed.disabled = route.value !== 'rarefy';
    if (route.value === 'auto') n.value = autoN;
  };
  route.addEventListener('change', sayKept);

  // Up and down step to the next sample's reads. A spin button's click (or
  // the wheel) changes the value by one, with no typing: the change says
  // which way to step. Typing is left as it is.
  let last = Number(n.value);
  const stepTo = dir => {
    own = true;
    n.value = P.stepDepth(last, keptNow ? keptNow.depths : depths, dir);
    last = Number(n.value);
    sayKept();
  };
  n.addEventListener('keydown', e => {
    if (e.key !== 'ArrowUp' && e.key !== 'ArrowDown') return;
    e.preventDefault();
    stepTo(e.key === 'ArrowUp' ? 1 : -1);
  });
  n.addEventListener('input', e => {
    const v = Number(n.value);
    if (!e.inputType && Number.isFinite(v) && Math.abs(v - last) === 1) { n.value = last; stepTo(v > last ? 1 : -1); return; }
    own = true;
    last = v;
    sayKept();
  });


  // The seed apart from the depth, with a label of its own (not "reads seed").
  const line = h('div.prep-depth-line', route, n, h('span.unit', 'reads'),
    suggest ? null : h('span.prep-seed-box', h('label', { for: seedId }, 'Seed'), seed));

  const read = () => (route.value === 'auto' ? undefined
    : route.value === 'rarefy' ? { route: 'rarefy', depth: Math.round(Number(n.value)), seed: suggest ? 0 : Math.round(Number(seed.value) || 0), chosen: true }
    : { route: 'as_is' });

  const check = () => {
    if (route.value !== 'rarefy') return null;
    const d = Number(n.value);
    if (!Number.isInteger(d) || d < 1) return 'Enter a whole number of reads to rarefy to.';
    if (d > most) return `No sample has ${d.toLocaleString()} reads; the most is ${most.toLocaleString()}.`;
    if (reaching(d) !== null && reaching(d) < 2) return `Fewer than two of the samples selected have ${d.toLocaleString()} reads. Choose a lower depth.`;
    return null;
  };

  return { line, nId, dropped, selectedLine, askKept, sayKept, read, check };
}


/**
 * Store a preparation for every page: the project's state, with this
 * preparation. Resolves to true when it was stored.
 */
export async function savePreparation(preparation) {
  const state = { ...store.stateToSend(), preparation };
  try { await call('/api/project/state', { state }); return true; }
  catch (err) { showError(err); return false; }
}

