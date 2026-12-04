// The confirmation screen (REVAMP.md, "Upload"): shown once after a file
// is uploaded, before any analysis. It says what kind of values the table
// holds and what the metadata columns are, as the server guessed them from
// the file, and lets the user correct both and give columns their roles
// (the sample groups, the subject, the controls, ...). Analysis pages take
// their defaults from the roles.
//
// "Confirm" stores what is on screen; "Skip for now" stores the detected
// data type and no roles. Either way the screen is not shown again, and it
// stays at #/confirm for whoever wants to change the roles later.

import { h, fill, icon, button, newId } from '../dom.js';
import { call } from '../api.js';
import { picker, showError, notify } from '../widgets.js';
import { go, confirmDue } from '../actions.js';
import * as store from '../store.js';

const TYPES = [
  { id: 'counts',      label: 'Counts',               help: 'Whole numbers of reads for each feature. They can be rarefied, and every method applies.' },
  { id: 'proportions', label: 'Relative abundances',  help: 'Proportions or percentages of each sample. Methods that need counts are not offered.' },
  { id: 'abundances',  label: 'Other abundances',     help: 'Values that are not counts and not proportions, such as normalised or absolute abundances.' } ];

// The roles, as the screen offers them: the first ones always shown, the
// rest under "More roles". `kind`: one column, several columns, or a
// column and some of its values.
const ROLES = [
  { id: 'group',      kind: 'many',   label: 'Sample groups',  help: 'What the samples are compared by: a treatment, a body site, a disease status.' },
  { id: 'subject',    kind: 'one',    label: 'Subject',        help: 'The individual each sample came from, when there are several samples per individual.' },
  { id: 'time',       kind: 'one',    label: 'Time',           help: 'When each sample was taken.' },
  { id: 'batch',      kind: 'one',    label: 'Batch',          help: 'The sequencing run, plate or extraction batch.' },
  { id: 'control',    kind: 'levels', label: 'Controls',       help: 'Negative controls (blanks), which analyses leave out. The default rarefying depth is chosen from the other samples.' },
  { id: 'covariates', kind: 'many',   label: 'Covariates',     help: 'Other columns a model should take into account, such as age.' },
  { id: 'concentration', kind: 'one', label: 'DNA concentration', cls: 'numeric', more: true, help: 'For finding contaminants by their frequency.' },
  { id: 'load',       kind: 'one',    label: 'Microbial load', cls: 'numeric', more: true, help: 'Total microbial load, for absolute abundances.' },
  { id: 'latitude',   kind: 'one',    label: 'Latitude',       cls: 'numeric', more: true, help: 'Where each sample was taken.' },
  { id: 'longitude',  kind: 'one',    label: 'Longitude',      cls: 'numeric', more: true, help: 'Where each sample was taken.' },
  { id: 'source',     kind: 'levels', label: 'Source samples', more: true, help: 'For source tracking: the samples that may have contributed.' },
  { id: 'sink',       kind: 'levels', label: 'Sink samples',   more: true, help: 'For source tracking: the samples whose sources are sought.' } ];

const CLASSES = [
  { id: 'categorical', label: 'Categories' },
  { id: 'numeric',     label: 'Numbers' },
  { id: 'ignore',      label: 'Ignore' } ];


export function show(container) {

  const biom = store.get('biom');
  if (!biom) { fill(container, h('p.empty', 'No project is open.')); return {}; }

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

  async function store_(full) {
    const missing = Object.entries(roles).find(([, v]) => v && v.levels && v.levels.length === 0);
    if (full && missing) {
      notify(`Choose which values of "${missing[1].column}" are the ${ROLES.find(r => r.id === missing[0]).label.toLowerCase()}, or set the role to None.`, 'error');
      return;
    }
    try {
      await call('/api/project/state', { state: stateFor(full) });
      notify(full ? 'The roles were saved with your working copy.' : 'Skipped. The roles can be set later from the project\'s summary.', 'ok');
      go('#/summary');
    }
    catch (err) { showError(err); }
  }

  drawRoles();

  fill(container, h('div.page.confirm',
    h('h1', fresh ? `Check "${biom.title}"` : 'Data type and roles'),
    h('p.lead', 'The analysis pages take their defaults from what you say here. It was guessed from the file; correct what is wrong.'),
    h('section', h('h2', 'Values'), typeBox),
    h('section', h('h2', 'Roles of the metadata columns'), fields.length ? rolesBody : h('p.hint', 'This project has no metadata columns.')),
    fields.length ? h('section', h('h2', 'Metadata columns'),
      h('table.columns-table', h('thead', h('tr', h('th', 'Column'), h('th', 'Values'), h('th', 'Read as'))), h('tbody', columnRows))) : null,
    h('div.button-row',
      fresh ? button('Skip for now', () => store_(false), { title: 'Use what was detected, with no roles' }) : button('Cancel', () => go('#/summary')),
      button('Confirm', () => store_(true), { icon: 'check', kind: 'primary' }))));

  return {};
}
