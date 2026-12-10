// The data type and the roles of the metadata columns (REVAMP.md,
// "Upload"): what kind of values the table holds, as the server guessed it
// from the file, and the roles of the columns (the sample groups, the
// subject, the controls, ...), which the analysis pages take their
// defaults from. Whether a column holds numbers or categories is set on
// the Metadata page.
//
// A new upload confirms them among its steps (`upload.js`, which uses the
// editor here); afterwards they are changed in a dialog over whatever page
// is open (`openRoles()`, the Roles button under the project's title), so
// that the user does not lose their place. A project that was never
// confirmed (one imported from an older atima) opens on that dialog, with
// "Skip for now": the detected data type and no roles, and it is not asked
// again.

import { h, fill, icon, newId } from '../dom.js';
import { call } from '../api.js';
import { picker, showError, notify, dialog } from '../widgets.js';
import { confirmDue } from '../actions.js';
import { ROLES, askingOn, setAsking } from '../roles.js';
import * as store from '../store.js';

export const TYPES = [
  { id: 'counts',      label: 'Counts',               help: 'Whole numbers of reads for each feature. They can be rarefied, and every method applies.' },
  { id: 'proportions', label: 'Relative abundances',  help: 'Proportions or percentages of each sample. Methods that need counts are not offered.' },
  { id: 'abundances',  label: 'Other abundances',     help: 'Values that are not counts and not proportions, such as normalised or absolute abundances.' } ];


/**
 * What the screen and the dialog show: the data type and the roles, as
 * they are edited. Each is a row: its name, its control, and what it is.
 * @return {{sections, typeSection, rolesSection, stateFor(full), problem(),
 *   fresh, setType(type)}}
 */
export function rolesEditor(biom) {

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

  // The choice's help, under the choices, follows the one chosen.
  const typeHelp = h('p.hint.role-help');
  const sayType  = () => {
    const t = TYPES.find(x => x.id === type) || TYPES[0];
    fill(typeHelp, t.help, ' ', h('span.type-detected', icon('wand-magic-sparkles'), ' ',
      `Detected: ${(TYPES.find(x => x.id === detected.data_type) || TYPES[0]).label.toLowerCase()}.`));
  };
  const typeId  = newId('data-type');
  const typeBox = h('div.role-row.type-row',
    h('span.role-name', { id: typeId }, 'The table holds'),
    h('div.type-choices', { role: 'radiogroup', 'aria-labelledby': typeId },
      TYPES.map(t => {
        const off = t.id === 'counts' && detected.data_type !== 'counts';
        return h('label.choice', { class: off ? 'disabled' : '', title: off ? 'Some values are not whole numbers, so they are not counts.' : null },
          h('input', { type: 'radio', name: typeId, value: t.id, checked: type === t.id, disabled: off,
            onchange: () => { type = t.id; sayType(); } }),
          t.label);
      })),
    typeHelp);
  sayType();

  //___________________________________________________________________________
  // The columns a role can name

  const fieldClass = f => kinds[f.name] || f.class;
  const columnsOf  = cls => fields.filter(f => fieldClass(f) !== 'ignore' && (!cls || f.class === cls));

  const rolesBody = h('div.role-list');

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
    return h('div.role-row',
      h('label.role-name', { for: id }, r.label, guessed ? h('span.tag', { title: 'Guessed from the column names and values' }, 'guess') : null),
      h('div.role-control', editor), h('p.hint.role-help', r.help));
  }

  function drawRoles() {
    // A role's column that is ignored, or no longer has the class the role needs, goes.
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
      columns: state.columns || {},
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

  const typeSection  = h('section', h('h2', 'Values'), typeBox);
  const rolesSection = h('section', h('h2', 'Roles of the metadata columns'), fields.length ? rolesBody : h('p.hint', 'This project has no metadata columns.'));

  // The upload's steps choose the data type with a control of their own.
  const setType = t => { if (TYPES.some(x => x.id === t)) type = t; };

  return { sections: [typeSection, rolesSection], typeSection, rolesSection, stateFor, problem, fresh, setType };
}


/**
 * The data type and the roles, in a dialog over the page that is open: a
 * page that depends on them follows the change (`onBiom`), keeping its own
 * settings. Saving confirms them. A project never confirmed is offered
 * "Skip for now" too, which stores the detected data type and no roles.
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
      ed.fresh ? { label: 'Skip for now', value: 'skip' } : { label: 'Cancel', value: false },
      { label: 'Save', value: true, kind: 'primary', validate: () => ed.problem() } ] });
  if (!ok) return false;

  try {
    await call('/api/project/state', { state: ed.stateFor(ok === true) });
    notify(ok === true ? 'The roles were saved with your working copy.' : 'Skipped. The roles can be set later under Roles, beneath the project\'s title.', 'ok');
    return true;
  }
  catch (err) { showError(err); return false; }
}
