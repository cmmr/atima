// The roles of the metadata columns (the sample groups, the subject, the
// time, ...) and the controls of the analysis pages that take their
// defaults from them (a page's `role_args`, by argument: `R/schema.R`).
//
// A column chosen for such a control (Groups, say) is offered to the role:
// a role that is not set yet takes it, and every page then starts from it;
// a role that is set to another column is changed only if the user says
// so, in a small box beside the control's label (`offerDefault()`), which
// goes by itself, and they can say once for all: always, or never. The
// roles are part of the project's state, saved with the working copy, as
// the Roles tab of the settings saves them (`settings.js`).

import { h, icon } from './dom.js';
import { call } from './api.js';
import { notify, showError } from './widgets.js';
import * as S from './schema.js';
import * as store from './store.js';

// The roles, as the Roles screen offers them: the first ones always shown,
// the rest under "More roles". `kind`: one column, several columns, or a
// column and some of its values.
export const ROLES = [
  { id: 'group',      kind: 'many',   label: 'Sample groups',  hint: 'Compared by', help: 'What the samples are compared by: a treatment, a body site, a disease status.' },
  { id: 'subject',    kind: 'one',    label: 'Subject',        hint: 'One per individual', help: 'The individual each sample came from, when there are several samples per individual.' },
  { id: 'time',       kind: 'one',    label: 'Time',           hint: 'When sampled', help: 'When each sample was taken.' },
  { id: 'batch',      kind: 'one',    label: 'Batch',          hint: 'Run, plate or batch', help: 'The sequencing run, plate or extraction batch.' },
  { id: 'control',    kind: 'levels', label: 'Negative controls', hint: 'Blanks, left out', help: 'Blanks processed alongside the samples \u2014 water, extraction-kit or no-template controls \u2014 used to find contaminants introduced during sample preparation. Analyses leave them out, and the default rarefying depth is chosen from the other samples. Not mock communities, and not a study\u2019s control group.' },
  { id: 'covariates', kind: 'many',   label: 'Covariates',     hint: 'Adjusted for', help: 'Other columns a model should take into account, such as age.' },
  { id: 'concentration', kind: 'one', label: 'DNA concentration', cls: 'numeric', more: true, hint: 'Finds contaminants', help: 'For finding contaminants by their frequency.' },
  { id: 'load',       kind: 'one',    label: 'Microbial load', cls: 'numeric', more: true, hint: 'For absolute abundances', help: 'Total microbial load, for absolute abundances.' },
  { id: 'latitude',   kind: 'one',    label: 'Latitude',       cls: 'numeric', more: true, hint: 'Where sampled', help: 'Where each sample was taken.' },
  { id: 'longitude',  kind: 'one',    label: 'Longitude',      cls: 'numeric', more: true, hint: 'Where sampled', help: 'Where each sample was taken.' },
  { id: 'source',     kind: 'levels', label: 'Source samples', more: true, hint: 'Source tracking', help: 'For source tracking: the samples that may have contributed.' },
  { id: 'sink',       kind: 'levels', label: 'Sink samples',   more: true, hint: 'Source tracking', help: 'For source tracking: the samples whose sources are sought.' } ];


//_____________________________________________________________________________
// What to do when a choice on a page differs from a role that is set:
// "ask" (the default), "always" make it the role, or "never". Kept in this
// browser, as the user's other choices of how the app behaves are; the
// Roles tab of the settings changes it.

const ASK_KEY = 'atima.askRoles';

/** "ask", "always" or "never". (An older "no", don't ask, is "never".) */
export function roleChoice() {
  let v = null;
  try { v = window.localStorage.getItem(ASK_KEY); } catch { /* not remembered */ }
  return v === 'always' ? 'always' : v === 'never' || v === 'no' ? 'never' : 'ask';
}

export function setRoleChoice(v) {
  try { if (v === 'always' || v === 'never') window.localStorage.setItem(ASK_KEY, v); else window.localStorage.removeItem(ASK_KEY); } catch { /* not remembered */ }
}

/** The choices, as the Roles tab offers them. */
export const ROLE_CHOICES = [
  { id: 'ask',    label: 'Ask' },
  { id: 'always', label: 'Always make it the default' },
  { id: 'never',  label: 'Never' } ];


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
 * @param {function(): ?Element} anchor  The control's label, for the box that asks.
 * @return {Promise<boolean>} true when the role now gives this value, so
 *   that the page can put the control back to its default.
 */
export async function followChoice(schema, name, value, anchor = () => null) {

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
    const choice = roleChoice();
    if (choice === 'never') return false;
    if (choice === 'ask') {
      const said = `Make ${quoted(cols)} the project's ${label}, which every page starts from? It is ${quoted([].concat(now))} now.`;
      if (!(await offerDefault(anchor, said))) return false;
    }
  }

  const state = { ...(biom.state || {}), roles: rolesWith(biom, link, cols) };
  try { await call('/api/project/state', { state }); }
  catch (err) { showError(err); return false; }
  notify(now === null
    ? `${quoted(cols)} ${cols.length > 1 ? 'are' : 'is'} now the project's ${label}: every page starts from ${cols.length > 1 ? 'them' : 'it'}. Change it under Settings \u203a Roles.`
    : `The project's ${label} ${cols.length > 1 ? 'are' : 'is'} now ${quoted(cols)}.`, 'ok');
  return true;
}


//_____________________________________________________________________________
// The box that offers a choice to the role

let shown = null;   // the box on screen: {el, done(result)}

/** Take the box away, if any, as its "x" does: this page only, ask again next time. */
export function closeOffer() { if (shown) shown.done(false); }

/**
 * A small box to the left of a control's label, pointing at it, that
 * offers to make the choice the default ("Make default"), or not ("x").
 * It is not modal: nothing waits for it, it takes no focus, and the page
 * goes on under it. It goes by itself after 5 seconds, which a ring round
 * its "x" counts down, unless the pointer (or the keyboard) comes to it,
 * which keeps it until it is answered. On it, a second row says once for
 * all: "Never", "Always". One at a time: a newer box answers the older's
 * "x". Escape, inside it, is its "x".
 *
 * @param {function(): ?Element} anchor  The control's label (asked again as the controls are drawn again).
 * @param {string} said      What it offers, for screen readers and its tooltip.
 * @return {Promise<boolean>} true to make it the default.
 */
export function offerDefault(anchor, said) {
  closeOffer();
  if (!anchor()) return Promise.resolve(false);

  return new Promise(resolve => {
    const SECONDS = 5;
    let timer = null, held = false, finished = false;

    const NS   = 'http://www.w3.org/2000/svg';
    const svg  = document.createElementNS(NS, 'svg');
    const dial = document.createElementNS(NS, 'circle');
    svg.setAttribute('viewBox', '0 0 24 24');
    for (const [k, v] of [['cx', 12], ['cy', 12], ['r', 10.5]]) dial.setAttribute(k, v);
    svg.append(dial);
    const ring = h('span.role-offer-ring', { 'aria-hidden': 'true' }, svg);
    const x     = h('button.role-offer-x', { type: 'button', title: 'Not now: this page only', 'aria-label': 'Not now: this page only',
      onclick: () => done(false) }, ring, icon('xmark'));
    const make  = h('button.role-offer-make', { type: 'button', title: said, onclick: () => done(true) }, 'Make default');
    const never = h('button.role-offer-more', { type: 'button', title: 'Never make a choice on a page the default, and do not ask again',
      onclick: () => { setRoleChoice('never'); done(false); } }, 'Never');
    const always = h('button.role-offer-more', { type: 'button', title: 'Always make a choice on a page the default, without asking',
      onclick: () => { setRoleChoice('always'); done(true); } }, 'Always');
    const el = h('div.role-offer', { role: 'group', 'aria-label': 'Make it the default?' },
      h('span.sr-only', { 'aria-live': 'polite' }, said),
      h('div.role-offer-row', x, make),
      h('div.role-offer-row.role-offer-second', never, always));

    // The pointer or the keyboard on it keeps it: the countdown stops for good.
    const hold = () => { if (held) return; held = true; clearTimeout(timer); el.classList.add('held'); };
    el.addEventListener('mouseenter', hold);
    el.addEventListener('focusin', hold);
    el.addEventListener('keydown', e => { if (e.key === 'Escape') { e.preventDefault(); e.stopPropagation(); done(false); } });

    function place() {
      const at = anchor();
      if (!at) { done(false); return; }
      const r = at.getBoundingClientRect(), w = el.offsetWidth, hgt = el.offsetHeight;
      const left = r.left - w - 10;
      // To the left of the label, pointing at it; below it when there is no room.
      if (left >= 4) {
        el.classList.remove('below');
        Object.assign(el.style, { left: `${left}px`, top: `${Math.max(4, r.top + r.height / 2 - 16)}px` });
      } else {
        el.classList.add('below');
        Object.assign(el.style, { left: `${Math.max(4, Math.min(r.left, window.innerWidth - w - 4))}px`, top: `${Math.min(r.bottom + 10, window.innerHeight - hgt - 4)}px` });
      }
    }
    const moved = () => place();

    function done(result) {
      if (finished) return;
      finished = true;
      clearTimeout(timer);
      window.removeEventListener('scroll', moved, true);
      window.removeEventListener('resize', moved);
      el.remove();
      if (shown && shown.el === el) shown = null;
      resolve(result);
    }

    document.body.append(el);
    place();
    window.addEventListener('scroll', moved, true);
    window.addEventListener('resize', moved);
    // The controls are drawn again as results come (the label moves, or is
    // another element): it follows them, a frame at a time, while it shows.
    const follow = () => { if (finished) return; place(); requestAnimationFrame(follow); };
    requestAnimationFrame(follow);
    timer = setTimeout(() => done(false), SECONDS * 1000);
    shown = { el, done };
  });
}
