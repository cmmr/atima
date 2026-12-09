// The preparation every analysis page starts from (REVAMP.md, "Project
// state"): the samples kept, the rank the features are summed to, and
// whether counts are rarefied. It is one line above a page's figure, and
// a click on it opens the editor. A change applies to every page (it is
// part of the project's state, saved with the project), or to the open
// page alone.

import { h, icon, newId, debounce } from './dom.js';
import { call } from './api.js';
import { dialog, picker, showError, tip } from './widgets.js';
import * as S from './schema.js';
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
 * @param {object} prep   The preparation now in force.
 * @param {object} [opts] `allowPage`: offer "This page only"; `notes`: what
 *   the last run said of the preparation (samples left out by rarefying),
 *   which is said here rather than on every page; `autoDepth`: the depth
 *   is atima's choice (the project's default, which follows the samples
 *   and the roles), which the depth reads as "auto: <depth>" and which the
 *   user can go back to.
 */
export async function editPreparation(prep, { allowPage = true, notes = [], autoDepth = false } = {}) {

  const biom   = store.get('biom');
  const state  = biom.state || {};
  const counts = state.data_type === 'counts';
  const ranks  = (biom.ranks || []).filter(r => r !== '.otu');
  const depths = biom.depths || [];

  // Samples: for each categorical column, the values to keep (none: all).
  const samples = { ...(prep.samples || {}) };
  const keepRows = S.columns(biom, 'categorical').map(col => {
    const id = newId('keep');
    const el = picker({ id, multiple: true, placeholder: 'All', value: samples[col.name] || [],
      options: col.levels.map(v => ({ value: v, label: v === '' ? '(empty)' : v })),
      onchange: v => { if (v.length) samples[col.name] = v; else delete samples[col.name]; askKept(); } });
    return h('div.prep-row', h('label', { for: id }, col.name), h('div', el, el.chips));
  });

  const rankId = newId('rank');
  const rank   = h('select', { id: rankId },
    h('option', { value: '' }, 'Features as uploaded'),
    ranks.map(r => h('option', { value: r, selected: prep.rank === r }, r)));

  const depth  = prep.depth || { route: 'as_is' };
  const nId    = newId('depth');
  const most   = depths.length ? Math.max(...depths) : 0;
  // The depth atima chooses: the one in force when it is atima's, else the
  // detected default.
  const autoN  = autoDepth && depth.route === 'rarefy' ? depth.depth : (biom.detected || {}).depth;
  const route  = h('select', { 'aria-label': 'Rarefy or not', disabled: !counts },
    autoN ? h('option', { value: 'auto', selected: autoDepth }, `Rarefy to auto: ${Number(autoN).toLocaleString()}`) : null,
    h('option', { value: 'rarefy', selected: !autoDepth && depth.route === 'rarefy' }, 'Rarefy to'),
    h('option', { value: 'as_is', selected: !autoDepth && depth.route !== 'rarefy' }, counts ? 'Counts as they are' : 'Values as they are'));
  const n      = h('input', { id: nId, type: 'number', min: 1, max: most, step: 1,
    value: depth.route === 'rarefy' ? depth.depth : (autoN || '') });
  const seed   = h('input', { type: 'number', min: 0, step: 1, value: depth.seed ?? 0, 'aria-label': 'Seed' });
  const kept   = h('p.hint', { role: 'status' });
  // The samples the choices above keep, before rarefying (less the
  // controls), each with its total: `biom.depths` has the totals without
  // repeats, which cannot be counted as samples. Asked for again when the
  // samples to keep change.
  let keptNow = null, asked = 0;
  const askKept = debounce(async () => {
    if (!counts) return;
    const mine = ++asked;
    try {
      const got = await call('/api/project/depths', { samples });
      if (mine === asked) { keptNow = got; sayKept(); }
    } catch (err) { if (mine === asked) { keptNow = null; sayKept(); } }
  }, 250);
  /** How many of the samples kept have at least `d` reads, or null until known. */
  const reaching = d => (keptNow ? [].concat(keptNow.depths).filter(x => x >= d).length : null);
  const sayKept = () => {
    const d = Number(n.value), c = reaching(d);
    const all = Number(biom.n_samples), nKept = keptNow ? Number(keptNow.n_kept) : null;
    kept.textContent = route.value === 'as_is' || !(d > 0) || c === null ? ''
      : nKept === all ? `${c.toLocaleString()} of ${all.toLocaleString()} samples have at least ${d.toLocaleString()} reads.`
      : `${c.toLocaleString()} of the ${nKept.toLocaleString()} samples kept (of ${all.toLocaleString()}) have at least ${d.toLocaleString()} reads.`;
    n.disabled = seed.disabled = route.value !== 'rarefy';
    if (route.value === 'auto') n.value = autoN;
  };
  route.addEventListener('change', sayKept);
  n.addEventListener('input', sayKept);
  sayKept();
  askKept();

  // "auto" leaves the depth out: atima's default, for the project or, for
  // this page only, the project's.
  const read = () => ({
    samples,
    rank: rank.value || null,
    ...(route.value === 'auto' ? {} : {
      depth: route.value === 'rarefy' ? { route: 'rarefy', depth: Math.round(Number(n.value)), seed: Math.round(Number(seed.value) || 0) } : { route: 'as_is' } }) });

  const check = () => {
    if (route.value !== 'rarefy') return null;
    const d = Number(n.value);
    if (!Number.isInteger(d) || d < 1) return 'Enter a whole number of reads to rarefy to.';
    if (d > most) return `No sample has ${d.toLocaleString()} reads; the most is ${most.toLocaleString()}.`;
    if (reaching(d) !== null && reaching(d) < 2) return `Fewer than two of the samples kept have ${d.toLocaleString()} reads. Choose a lower depth.`;
    return null;
  };

  const scope = await dialog({
    title: 'Preparation', wide: true,
    body: [
      h('p.hint', 'What every result starts from. Changing it here changes it for every page of this project, and is saved with the project; or for this page only.'),
      notes.length ? h('div.page-warnings', { role: 'status' }, notes.map(w => h('p', icon('triangle-exclamation'), ' ', w))) : null,
      h('h3', 'Samples to keep'),
      keepRows.length ? keepRows : h('p.hint', 'This project has no categorical columns to choose samples by.'),
      (state.roles || {}).control ? h('p.hint', 'Control samples are left out, as the project\'s roles say. Until you choose a depth, the depth is the default, chosen from the samples that are not controls.') : null,
      h('h3', 'Features'),
      h('div.prep-row', h('label', { for: rankId }, 'Sum to rank'), rank),
      h('h3', 'Depth'),
      counts ? h('div.prep-row', h('label', { for: nId }, 'Rarefying'), h('div.control-pair', route, n, h('span.unit', 'reads'), seed, h('span.unit', 'seed')))
        : h('p.hint', `This project holds ${state.data_type === 'proportions' ? 'proportions' : 'abundances that are not counts'}, which are used as they are.`),
      kept ],
    buttons: [
      { label: 'Cancel', value: null },
      allowPage ? { label: 'This page only', value: 'page', validate: check } : null,
      { label: 'All pages', value: 'all', kind: 'primary', validate: check } ].filter(Boolean) });

  return scope ? { scope, preparation: read() } : null;
}

/**
 * Store a preparation for every page: the project's state, with this
 * preparation. Resolves to true when it was stored.
 */
export async function savePreparation(preparation) {
  const state = { ...(store.get('biom').state || {}), preparation };
  try { await call('/api/project/state', { state }); return true; }
  catch (err) { showError(err); return false; }
}

