// The confirmation screen (REVAMP.md, "Upload"): shown once after a file
// is uploaded, before any analysis. It says what kind of values the table
// holds and what the metadata columns are, as the server guessed them from
// the file, and lets the user correct both and give columns their roles
// (the sample groups, the subject, the controls, ...). Analysis pages take
// their defaults from the roles.
//
// "Confirm" stores what is on screen; "Skip for now" stores the detected
// data type and no roles. Either way the screen is not shown again. Later,
// the roles are changed in a dialog over whatever page is open
// (`openRoles()`), so that the user does not lose their place.

import { h, fill, icon, button, newId } from '../dom.js';
import { call } from '../api.js';
import { picker, showError, notify, dialog } from '../widgets.js';
import { go, confirmDue } from '../actions.js';
import { ROLES, askingOn, setAsking } from '../roles.js';
import * as store from '../store.js';

const TYPES = [
  { id: 'counts',      label: 'Counts',               help: 'Whole numbers of reads for each feature. They can be rarefied, and every method applies.' },
  { id: 'proportions', label: 'Relative abundances',  help: 'Proportions or percentages of each sample. Methods that need counts are not offered.' },
  { id: 'abundances',  label: 'Other abundances',     help: 'Values that are not counts and not proportions, such as normalised or absolute abundances.' } ];

const CLASSES = [
  { id: 'categorical', label: 'Categories' },
  { id: 'numeric',     label: 'Numbers' },
  { id: 'ignore',      label: 'Ignore' } ];


/**
 * What the screen and the dialog show: the data type, the roles and the
 * columns, as they are edited.
 * @return {{sections, stateFor(full), problem(), fresh}}
 */
function rolesEditor(biom) {

  const detected = biom.detected || {};
  const state    = biom.state || {};
  // Not confirmed yet: a new upload, or a project imported from an older
  // atima, whose stored state holds only its old rarefying depth.
  const fresh    = confirmDue(biom);
  const fields   = (biom.fields || []).filter(f => f.name !== '.sample');

  // What is on screen: the stored state, else what was guessed.
  let type    = state.data_type || detected.data_type || 'counts';
  const roles = structuredClone(fresh ? (detected.roles || {}) : (state.roles || {}));
  const kinds = { ...(detected.columns || {}), ...(state.columns || {}) };

  for (const r of ROLES.filter(r => r.kind === 'many'))
    if (typeof roles[r.id] === 'string') roles[r.id] = [roles[r.id]];

  //___________________________________________________________________________
  // The data type

  const typeBox = h('fieldset.choice-list',
    h('legend', 'The table holds'),
    TYPES.map(t => {
      const off = t.id === 'counts' && detected.data_type !== 'counts';
      return h('label.choice', { class: off ? 'disabled' : '', title: off ? 'Some values are not whole numbers, so they are not counts.' : null },
        h('input', { type: 'radio', name: 'data-type', value: t.id, checked: type === t.id, disabled: off,
          onchange: () => { type = t.id; } }),
        h('span', h('strong', t.label), h('span.hint', t.help)));
    }),
    h('p.hint', icon('wand-magic-sparkles'), ' ', `Detected from the file: ${(TYPES.find(t => t.id === detected.data_type) || TYPES[0]).label.toLowerCase()}.`));

  //___________________________________________________________________________
  // Columns and their classes

  const fieldClass = f => kinds[f.name] || f.class;
  const columnsOf  = cls => fields.filter(f => fieldClass(f) !== 'ignore' && (!cls || f.class === cls));
  const preview    = f => (f.class === 'numeric'
    ? `${f.min} to ${f.max}`
    : `${(f.levels || []).length} values: ${(f.levels || []).slice(0, 4).join(', ')}${(f.levels || []).length > 4 ? ', ...' : ''}`);

  const rolesBody = h('div.role-list');

  const columnRows = fields.map(f => h('tr',
    h('th', { scope: 'row' }, f.name),
    h('td.hint', preview(f)),
    h('td', h('select', { 'aria-label': `What ${f.name} holds`,
      onchange: e => { kinds[f.name] = e.target.value; drawRoles(); } },
      CLASSES.map(c => h('option', { value: c.id, selected: fieldClass(f) === c.id,
        disabled: c.id === 'numeric' && f.class !== 'numeric' }, c.label))))));

  //___________________________________________________________________________
  // Roles

  function roleRow(r) {
    const id   = newId('role');
    const cols = columnsOf(r.kind === 'levels' ? 'categorical' : r.cls);
    let editor;

    if (r.kind === 'many') {
      const el = picker({ id, multiple: true, placeholder: 'None',
        options: cols.map(c => ({ value: c.name, label: c.name })),
        value: (roles[r.id] || []).filter(n => cols.some(c => c.name === n)),
        onchange: v => { if (v.length) roles[r.id] = v; else delete roles[r.id]; } });
      editor = h('div', el, el.chips);
    }
    else if (r.kind === 'one') {
      editor = h('select', { id, onchange: e => { if (e.target.value) roles[r.id] = e.target.value; else delete roles[r.id]; } },
        h('option', { value: '' }, 'None'),
        cols.map(c => h('option', { value: c.name, selected: roles[r.id] === c.name }, c.name)));
    }
    else {
      const now    = roles[r.id] || null;
      const levels = h('div');
      const drawLevels = () => {
        const col = roles[r.id] && fields.find(f => f.name === roles[r.id].column);
        if (!col) { fill(levels); return; }
        const el = picker({ multiple: true, placeholder: 'Choose the values',
          options: (col.levels || []).map(v => ({ value: v, label: v })),
          value: roles[r.id].levels || [],
          onchange: v => { roles[r.id] = { column: col.name, levels: v }; } });
        fill(levels, el, el.chips);
      };
      const select = h('select', { id, onchange: e => {
        if (e.target.value) roles[r.id] = { column: e.target.value, levels: [] }; else delete roles[r.id];
        drawLevels();
      } },
        h('option', { value: '' }, 'None'),
        cols.map(c => h('option', { value: c.name, selected: !!now && now.column === c.name }, c.name)));
      editor = h('div', select, levels);
      setTimeout(drawLevels, 0);
    }

    const guessed = fresh && detected.roles && detected.roles[r.id] !== undefined;
    return h('div.prep-row',
      h('label', { for: id, title: r.help }, r.label, guessed ? h('span.tag', { title: 'Guessed from the column names and values' }, 'guess') : null),
      editor, h('p.hint.role-help', r.help));
  }

  function drawRoles() {
    // A role's column the user now ignores, or no longer has the class the role needs, goes.
    for (const r of ROLES) {
      const v = roles[r.id];
      if (v === undefined) continue;
      const ok = n => columnsOf(r.kind === 'levels' ? 'categorical' : r.cls).some(c => c.name === n);
      if (r.kind === 'many') { roles[r.id] = v.filter(ok); if (!roles[r.id].length) delete roles[r.id]; }
      else if (r.kind === 'one' && !ok(v)) delete roles[r.id];
      else if (r.kind === 'levels' && !ok(v.column)) delete roles[r.id];
    }
    fill(rolesBody,
      ROLES.filter(r => !r.more).map(roleRow),
      h('details.more-roles', h('summary', 'More roles'), ROLES.filter(r => r.more).map(roleRow)));
  }

  //___________________________________________________________________________
  // Storing

  // Skipping stores the detected data type and no roles; it counts as
  // confirmed all the same, so that the screen is not shown again.
  function stateFor(full) {
    const prep = state.preparation || {};
    const kind = full ? type : (detected.data_type || 'counts');
    return {
      confirmed: true, data_type: kind,
      roles: full ? Object.fromEntries(Object.entries(roles).filter(([, v]) => v && (!v.levels || v.levels.length))) : {},
      columns: full ? Object.fromEntries(fields.map(f => [f.name, fieldClass(f)])) : (state.columns || {}),
      preparation: kind === 'counts' ? prep : { ...prep, depth: { route: 'as_is' } } };
  }

  /** What is wrong with the roles on screen, or null. */
  function problem() {
    const missing = Object.entries(roles).find(([, v]) => v && v.levels && v.levels.length === 0);
    return missing
      ? `Choose which values of "${missing[1].column}" are the ${ROLES.find(r => r.id === missing[0]).label.toLowerCase()}, or set the role to None.`
      : null;
  }

  drawRoles();

  const sections = [
    h('section', h('h2', 'Values'), typeBox),
    h('section', h('h2', 'Roles of the metadata columns'), fields.length ? rolesBody : h('p.hint', 'This project has no metadata columns.')),
    fields.length ? h('section', h('h2', 'Metadata columns'),
      h('table.columns-table', h('thead', h('tr', h('th', 'Column'), h('th', 'Values'), h('th', 'Read as'))), h('tbody', columnRows))) : null ];

  return { sections, stateFor, problem, fresh };
}


/** The screen at #/confirm: after an upload, before any analysis. */
export function show(container) {

  const biom = store.get('biom');
  if (!biom) { fill(container, h('p.empty', 'No project is open.')); return {}; }

  const ed = rolesEditor(biom);

  async function store_(full) {
    const why = full ? ed.problem() : null;
    if (why) { notify(why, 'error'); return; }
    try {
      await call('/api/project/state', { state: ed.stateFor(full) });
      notify(full ? 'The roles were saved with your working copy.' : 'Skipped. The roles can be set later under Dataset, Roles.', 'ok');
      go('#/summary');
    }
    catch (err) { showError(err); }
  }

  fill(container, h('div.page.confirm',
    h('h1', ed.fresh ? `Check "${biom.title}"` : 'Data type and roles'),
    h('p.lead', 'The analysis pages take their defaults from what you say here. It was guessed from the file; correct what is wrong.'),
    ed.sections,
    h('div.button-row',
      ed.fresh ? button('Skip for now', () => store_(false), { title: 'Use what was detected, with no roles' }) : button('Cancel', () => go('#/summary')),
      button('Confirm', () => store_(true), { icon: 'check', kind: 'primary' }))));

  return {};
}


/**
 * The data type and the roles, in a dialog over the page that is open: a
 * page that depends on them follows the change (`onBiom`), keeping its own
 * settings. Saving confirms them, as the screen's "Confirm" does.
 * Resolves to true when the roles were saved.
 */
export async function openRoles() {

  const biom = store.get('biom');
  if (!biom) return false;

  const ed  = rolesEditor(biom);
  const ask = h('label.inline.role-ask', { title: 'When you choose a column for a control that a role sets, such as Groups' },
    h('input', { type: 'checkbox', checked: askingOn(), onchange: e => setAsking(e.target.checked) }),
    'Ask before a choice on a page changes these roles');

  const ok = await dialog({
    title: ed.fresh ? `Check "${biom.title}"` : 'Data type and roles', wide: true,
    body: h('div.confirm.roles-dialog',
      h('p.hint', 'The analysis pages take their defaults from what you say here. A change is saved with your working copy, and the page you are on follows it.'),
      ed.sections, ask),
    buttons: [
      { label: 'Cancel', value: false },
      { label: 'Save', value: true, kind: 'primary', validate: () => ed.problem() } ] });
  if (!ok) return false;

  try {
    await call('/api/project/state', { state: ed.stateFor(true) });
    notify('The roles were saved with your working copy.', 'ok');
    return true;
  }
  catch (err) { showError(err); return false; }
}
