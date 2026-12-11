// The roles of the metadata columns (the sample groups, the subject, the
// time, ...) and the controls of the analysis pages that take their
// defaults from them (a page's `role_args`, by argument: `R/schema.R`).
//
// A column chosen for such a control (Groups, say) is offered to the role:
// a role that is not set yet takes it, and every page then starts from it;
// a role that is set to another column is changed only if the user says
// so, and they can say not to be asked again. The roles are part of the
// project's state, saved with the working copy, as the Roles dialog saves
// them (`pages/confirm.js`).

import { h } from './dom.js';
import { call } from './api.js';
import { dialog, notify, showError } from './widgets.js';
import * as S from './schema.js';
import * as store from './store.js';

// The roles, as the Roles screen offers them: the first ones always shown,
// the rest under "More roles". `kind`: one column, several columns, or a
// column and some of its values.
export const ROLES = [
  { id: 'group',      kind: 'many',   label: 'Sample groups',  help: 'What the samples are compared by: a treatment, a body site, a disease status.' },
  { id: 'subject',    kind: 'one',    label: 'Subject',        help: 'The individual each sample came from, when there are several samples per individual.' },
  { id: 'time',       kind: 'one',    label: 'Time',           help: 'When each sample was taken.' },
  { id: 'batch',      kind: 'one',    label: 'Batch',          help: 'The sequencing run, plate or extraction batch.' },
  { id: 'control',    kind: 'levels', label: 'Negative controls', help: 'Blanks processed alongside the samples \u2014 water, extraction-kit or no-template controls \u2014 used to find contaminants introduced during sample preparation. Analyses leave them out, and the default rarefying depth is chosen from the other samples. Not mock communities, and not a study\u2019s control group.' },
  { id: 'covariates', kind: 'many',   label: 'Covariates',     help: 'Other columns a model should take into account, such as age.' },
  { id: 'concentration', kind: 'one', label: 'DNA concentration', cls: 'numeric', more: true, help: 'For finding contaminants by their frequency.' },
  { id: 'load',       kind: 'one',    label: 'Microbial load', cls: 'numeric', more: true, help: 'Total microbial load, for absolute abundances.' },
  { id: 'latitude',   kind: 'one',    label: 'Latitude',       cls: 'numeric', more: true, help: 'Where each sample was taken.' },
  { id: 'longitude',  kind: 'one',    label: 'Longitude',      cls: 'numeric', more: true, help: 'Where each sample was taken.' },
  { id: 'source',     kind: 'levels', label: 'Source samples', more: true, help: 'For source tracking: the samples that may have contributed.' },
  { id: 'sink',       kind: 'levels', label: 'Sink samples',   more: true, help: 'For source tracking: the samples whose sources are sought.' } ];


//_____________________________________________________________________________
// Whether to ask before a choice on a page changes a role. Kept in this
// browser; the Roles dialog can switch it back on.

const ASK_KEY = 'atima.askRoles';

/** Is the user asked before a choice on a page changes a role that is set? */
export function askingOn() {
  try { return window.localStorage.getItem(ASK_KEY) !== 'no'; } catch { return true; }
}

export function setAsking(on) {
  try { if (on) window.localStorage.removeItem(ASK_KEY); else window.localStorage.setItem(ASK_KEY, 'no'); } catch { /* not remembered */ }
}


//_____________________________________________________________________________
// A role's columns

/** The columns a role holds now, in order (none: []). */
function roleColumns(biom, role) {
  const v = (((biom && biom.state) || {}).roles || {})[role];
  if (v && typeof v === 'object' && !Array.isArray(v)) return v.column ? [v.column] : [];
  return [].concat(v || []).filter(x => typeof x === 'string');
}

/**
 * What a role gives an argument, as the server has it (`role_value()`):
 * the role's first column (`all`: all of them), of the class asked for.
 * @return {string|string[]|null}
 */
export function roleDefault(biom, link) {
  let cols = roleColumns(biom, link.role);
  if (link.class) {
    const of = new Set(S.columns(biom, link.class).map(c => c.name));
    cols = cols.filter(c => of.has(c));
  }
  if (!cols.length) return null;
  return link.all ? cols : cols[0];
}

/** The roles, with the columns chosen for an argument made the role's. */
function rolesWith(biom, link, cols) {
  const roles = { ...(((biom && biom.state) || {}).roles || {}) };
  const role  = ROLES.find(r => r.id === link.role);
  if (role.kind !== 'many') { roles[link.role] = cols[0]; return roles; }
  const had = roleColumns(biom, link.role);
  if (link.all) {
    // The columns of the class the argument takes are the ones chosen; the
    // role's others stay.
    const of = link.class ? new Set(S.columns(biom, link.class).map(c => c.name)) : null;
    roles[link.role] = [...cols, ...had.filter(c => !cols.includes(c) && of && !of.has(c))];
  }
  else roles[link.role] = [cols[0], ...had.filter(c => c !== cols[0])];
  return roles;
}

const quoted = cols => cols.map(c => `"${c}"`).join(', ');

/**
 * Confirm a role that atima guessed (the sample groups of a project whose
 * roles nobody confirmed), with the column the user confirmed on a page:
 * that role only, as choosing a column for it on a page does
 * (`followChoice()`), so that no other page asks again.
 * @return {Promise<boolean>} whether it was saved.
 */
export async function confirmRole(roleId, cols) {
  const biom = store.get('biom');
  if (!biom || !ROLES.some(r => r.id === roleId)) return false;
  const state = { ...(biom.state || {}), roles: rolesWith(biom, { role: roleId, all: false }, [].concat(cols)) };
  try { await call('/api/project/state', { state }); }
  catch (err) { showError(err); return false; }
  return true;
}


//_____________________________________________________________________________
// A choice on a page

/**
 * The user chose a value for an argument of a page. If a role gives that
 * argument its default, offer the column(s) to the role: take them at once
 * when the role is not set, and ask when it is set to others.
 *
 * @param {object} schema  The page schema (its `role_args`).
 * @param {string} name    The argument.
 * @param {*} value        The value chosen; UNSET (undefined) or null are not offered.
 * @return {Promise<boolean>} true when the role now gives this value, so
 *   that the page can put the control back to its default.
 */
export async function followChoice(schema, name, value) {

  const link = ((schema && schema.role_args) || {})[name];
  const role = link && ROLES.find(r => r.id === link.role && r.kind !== 'levels');
  if (!role) return false;

  const cols = [].concat(value ?? []);
  if (!cols.length || !cols.every(c => typeof c === 'string' && c !== '')) return false;
  if (!link.all && cols.length > 1) return false;

  const biom = store.get('biom');
  if (!biom) return false;
  const now = roleDefault(biom, link);
  if (S.same(now, link.all ? cols : cols[0])) return false;

  const label = role.label.toLowerCase();
  if (now !== null) {
    if (!askingOn()) return false;
    const never = h('input', { type: 'checkbox' });
    const yes = await dialog({
      title: `Make ${quoted(cols)} the default?`,
      body: [
        h('p', `The project's ${label} ${[].concat(now).length > 1 ? 'are' : 'is'} ${quoted([].concat(now))}, which every analysis page starts from.`),
        h('p', `Make ${quoted(cols)} the ${label} instead, so that the other pages start from ${cols.length > 1 ? 'them' : 'it'} too?`),
        h('label.inline.role-ask', never, 'Don\'t ask me again'),
        h('p.hint', 'The roles are under Settings \u203a Roles (the cog beside the project\'s title), where asking can be switched back on.') ],
      buttons: [
        { label: 'Only this page', value: false },
        { label: 'Make it the default', value: true, kind: 'primary' } ] });
    if (never.checked) setAsking(false);
    if (!yes) return false;
  }

  const state = { ...(biom.state || {}), roles: rolesWith(biom, link, cols) };
  try { await call('/api/project/state', { state }); }
  catch (err) { showError(err); return false; }
  notify(now === null
    ? `${quoted(cols)} ${cols.length > 1 ? 'are' : 'is'} now the project's ${label}: every page starts from ${cols.length > 1 ? 'them' : 'it'}. Change it under Settings \u203a Roles.`
    : `The project's ${label} ${cols.length > 1 ? 'are' : 'is'} now ${quoted(cols)}.`, 'ok');
  return true;
}
