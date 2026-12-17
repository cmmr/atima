// Importing projects from an older atima. The administrator has saved the
// old installation's database. Someone who signs in with the email address
// and password they had there needs none of this: their projects come over
// by themselves, and this file only follows them (`watchImport()`). Anybody
// else who is signed in proves who they were there with their old email
// address and password, and picks the projects to bring over.
//
// The import itself runs on the server, in the background: this page hands
// over the list and can be left. watchImport() asks how far it has come,
// from whichever page is open, and says so when it is done.
//
// The old password is sent with "find my projects" and with "import". This
// page keeps it in memory until the page is left, so that an import can be
// started without typing it twice; the server keeps it only while an import
// runs. Project titles come from the old database: they are inserted as
// text.

import { h, fill, icon, button, newId } from '../dom.js';
import { call } from '../api.js';
import { showError, spinner, notify, dialog } from '../widgets.js';
import { signIn } from '../actions.js';
import * as store from '../store.js';

const listText = {
  new:    '',
  shared: 'Someone you shared it with has imported it. You will be added to their copy.',
  have:   'Already in your projects.',
};

const stateText = {
  queued:        'Waiting',
  running:       'Importing...',
  imported:      'Imported',
  added:         'Added to your projects',
  have:          'Already in your projects',
  failed:        'Not imported',
  cancelled:     'Cancelled',
};

const stateIcon = {
  queued: 'clock', imported: 'circle-check', added: 'circle-check', have: 'circle-check',
  failed: 'triangle-exclamation', cancelled: 'ban',
};


//_____________________________________________________________________________
// Following an import, from any page.

const watchers = new Set();     // called with each status
let   timer    = null;
let   note     = null;          // the "importing" notice
let   wasActive = false;
let   arrived  = -1;            // projects that had arrived at the last look

function count(status, ...states) {
  return status.projects.filter(p => states.includes(p.state)).length;
}

function report(status) {

  for (const fn of watchers) fn(status);

  if (status.active) {
    const done = status.projects.length - count(status, 'queued', 'running');
    const text = `Importing from ${status.source}: ${done} of ${status.projects.length} done`;
    if (!note || !note.isConnected) { note = notify(text, 'info', { ms: 0 }); note.classList.add('working'); }
    else note.querySelector('div > div').textContent = text;
  } else {
    if (note) note.remove();
    note = null;
    // Say how it ended, once, wherever the person is by now.
    if (wasActive) {
      const added   = count(status, 'imported', 'added');
      const trouble = count(status, 'failed');
      notify(`Import finished: ${added} project${added === 1 ? '' : 's'} added` +
        (trouble ? `, ${trouble} not imported. See "Import from an older atima".` : '.'), trouble ? 'info' : 'ok', { ms: 12000 });
    }
  }

  wasActive = status.active;
}

/** Ask the server how the import is doing, and keep asking while it runs. */
export async function watchImport() {
  clearTimeout(timer);
  try {
    let status = await call('/api/legacy/status');
    // A project has arrived: ask again with the project tree, which call()
    // puts in the store, so that the list of projects shows it.
    const now = count(status, 'imported', 'added');
    if (arrived >= 0 && now > arrived) status = await call('/api/legacy/status', { tree: true });
    arrived = now;
    report(status);
    if (status.active) timer = setTimeout(watchImport, 3000);
    return status;
  } catch (err) {
    // Not worth a message every few seconds; try again more slowly.
    if (wasActive) timer = setTimeout(watchImport, 15000);
    return null;
  }
}


//_____________________________________________________________________________
// Offered at sign-in, when the account's address had projects in an older
// installation that did not come over, because the password there was
// another: the server says so (`/api/legacy/offer`, once per sign-in). The
// dialog starts with that address, which can be changed (they may have used
// another one there), asks for the old password, checks the two as the
// page does, and hands over to the page with the list of projects shown.

let handover = null;    // {login, projects} for the page to start from
let takeOver = null;    // the open page's way of taking a handover

const blocked = () => !!document.querySelector('dialog[open]');
const pause   = ms => new Promise(resolve => setTimeout(resolve, ms));

/** Offer the import, once, when no other window is open. */
export async function offerImport() {

  if (window.self !== window.top) return;
  if (window.location.hash.startsWith('#/legacy')) return;

  // Not over another window (the upload's steps, a project's roles to
  // confirm): wait for it to close, for a few minutes at most.
  for (let i = 0; i < 200 && blocked(); i++) await pause(1500);
  if (blocked()) return;

  let offer;
  try { offer = await call('/api/legacy/offer'); } catch { return; }
  if (!offer || !offer.sources || offer.sources.length === 0) return;
  if (blocked()) return;

  // Every installation can be chosen: an address typed in may be one
  // that was used in another.
  let all;
  try { all = (await call('/api/legacy/sources')).sources; } catch { return; }
  if (blocked()) return;

  const matched  = offer.sources;
  const ids      = { source: newId('offer'), email: newId('offer'), password: newId('offer') };
  const picker   = all.length > 1
    ? h('select', { id: ids.source }, all.map(s => h('option', { value: s.id, selected: s.id === matched[0].id }, s.label)))
    : null;
  // The account's address to start with. Someone may have used another one
  // there: it can be changed, and is checked with the password.
  const email    = h('input', { id: ids.email, type: 'email', autocomplete: 'off', spellcheck: false, value: offer.email });
  const password = h('input', { id: ids.password, type: 'password', autocomplete: 'off' });

  let working = false;
  let result  = null;

  async function check() {
    if (working) return 'Checking...';
    const login = { source: picker ? picker.value : matched[0].id, email: email.value.trim(), password: password.value };
    if (login.email.length < 3 || !login.password) return 'Enter the email address and password you used there.';
    working = true;
    try {
      const data = await call('/api/legacy/list', login);
      result = { login, projects: data.projects };
      return null;
    } catch (err) {
      if (err.code === 'wrong_credentials' || err.status === 429) return err.message;
      showError(err);
      return 'Your projects there could not be listed.';
    } finally { working = false; }
  }

  // Enter in either box does what the main button does.
  for (const input of [email, password])
    input.addEventListener('keydown', e => {
      if (e.key !== 'Enter') return;
      e.preventDefault();
      input.closest('dialog')?.querySelector('.dialog-buttons-end button:last-child')?.click();
    });

  const where = matched.length > 1 ? 'an older ATIMA' : matched[0].label;

  const asked = dialog({
    title: `You may have projects in ${where}`,
    body: [
      h('p', `The address you signed in with had projects in ${where} that are not in this account yet. ` +
        'To bring them into this account, enter your password from there.'),
      h('p.hint', 'If you used another email address there, type that one instead.'),
      h('form.form-grid', { onsubmit: e => e.preventDefault() },
        picker ? h('label', { for: ids.source }, 'Installation') : null, picker,
        h('label', { for: ids.email }, 'Email address there'), email,
        h('label', { for: ids.password }, 'Password there'), password),
      h('p.hint', 'Your old password is used to unlock your old projects while they are copied. It is not stored.') ],
    buttons: [
      { label: 'Not now', value: null },
      { label: 'Don\'t ask again', value: 'never' },
      { label: 'Find my projects', kind: 'primary', validate: check, value: () => 'found' } ] });

  // The address is filled in already: the password is what is missing.
  if (offer.email) password.focus();
  const answer = await asked;

  password.value = '';

  if (answer === 'never') {
    // Kept with the account only: not a preference of this browser.
    call('/api/prefs/set', { key: 'legacy_offer', value: 'never' })
      .then(() => notify('You will not be asked again. "Import older projects" is in your account\'s menu.', 'info'))
      .catch(showError);
    return;
  }

  if (answer !== 'found' || !result) return;

  // The page, with the list to tick and "Import selected".
  handover = result;
  result   = null;
  if (takeOver) takeOver();
  else window.location.hash = '#/legacy';
}


//_____________________________________________________________________________
// The page

export function show(container) {

  const conf = store.get('conf');

  if (!conf.legacy) {
    fill(container, h('div.page.narrow', h('h1', 'Import from an older atima'),
      h('p.empty', 'This server has no older installation to import from.')));
    return {};
  }

  if (!store.hasAccount()) {
    fill(container, h('div.page.narrow',
      h('h1', 'Import from an older atima'),
      h('div.card',
        h('p', 'Sign in first. The projects you import are added to your account.'),
        h('div.card-actions', button('Sign in', signIn, { icon: 'right-to-bracket', kind: 'primary' })))));
    return {};
  }

  let login   = null;     // {source, email, password} once the server has accepted them
  let working = false;    // a request of this page is under way
  let running = false;    // an import is running on the server

  const ids      = { source: newId('legacy'), email: newId('legacy'), password: newId('legacy') };
  const source   = h('select', { id: ids.source });
  const email    = h('input', { id: ids.email, type: 'email', autocomplete: 'off', spellcheck: false });
  const password = h('input', { id: ids.password, type: 'password', autocomplete: 'off' });
  const problem  = h('p.form-problem', { hidden: true, role: 'alert' });
  const find     = button('Find my projects', check, { icon: 'magnifying-glass', kind: 'primary' });
  const progress = h('div');
  const found    = h('div');

  // Enter in either box does what the button does.
  for (const input of [email, password])
    input.addEventListener('keydown', e => { if (e.key === 'Enter') { e.preventDefault(); check(); } });

  const form = h('form.form-grid', { onsubmit: e => e.preventDefault() },
    h('label', { for: ids.source }, 'Installation'), source,
    h('label', { for: ids.email }, 'Email address there'), email,
    h('label', { for: ids.password }, 'Password there'), password);

  function complain(message) {
    problem.textContent = message || '';
    problem.hidden = !message;
  }

  /** A wrong password, or too many of them, is said next to the form. */
  function failed(err) {
    if (err.code === 'wrong_credentials' || err.status === 429) { login = null; complain(err.message); }
    else showError(err);
  }

  /** Check the old email address and password, and list that account's projects. */
  async function check() {

    if (working) return;
    complain('');

    const attempt = typed();
    if (!source.value) return;
    if (!attempt) { complain('Enter the email address and password you used there.'); return; }

    working = true;
    find.disabled = true;
    fill(found, spinner('Checking...'));

    try {
      const data = await call('/api/legacy/list', attempt);
      login = attempt;
      list(data.projects);
    } catch (err) {
      fill(found);
      failed(err);
    } finally {
      working = false;
      find.disabled = false;
    }
  }

  /** What is typed in the form, if it is complete. */
  function typed() {
    const attempt = { source: source.value, email: email.value.trim(), password: password.value };
    return attempt.source && attempt.email.length >= 3 && attempt.password ? attempt : null;
  }

  /** Hand the server a list of projects to import. */
  async function start(projects, who = login) {
    if (working || !who || projects.length === 0) return;
    working = true;
    complain('');
    try {
      report(await call('/api/legacy/start', { ...who, projects }));
      login = who;
      fill(found);
      watchImport();
    } catch (err) { failed(err); }
    finally { working = false; }
  }

  /** The old account's projects, with a box to tick for each that can be imported. */
  function list(projects) {

    if (projects.length === 0) {
      fill(found, h('div.card', h('p.empty', 'That account has no projects to import.')));
      return;
    }

    const rows = projects.map(project => {
      const box = h('input', { type: 'checkbox', checked: project.status !== 'have', disabled: project.status === 'have',
        'aria-label': `Import ${project.title}` });
      return { project, box, row: h('tr',
        h('td', box),
        h('td', h('strong', project.title), ' ', h('span.hint', listText[project.status] || '')),
        h('td', project.created || ''),
        h('td', h('span.tag', project.level === 'editor' ? 'can edit' : 'can view'))) };
    });

    const open = rows.filter(r => !r.box.disabled);
    const all  = h('input', { type: 'checkbox', checked: true, 'aria-label': 'Select all',
      onchange: () => { for (const r of open) r.box.checked = all.checked; } });

    const go = button('Import selected', () => {
      if (running) { complain('An import is already running. Wait for it to finish, or cancel it.'); return; }
      start(open.filter(r => r.box.checked).map(r => r.project.id));
    }, { icon: 'file-import', kind: 'primary' });

    fill(found, h('div.card',
      h('h2', 'Your projects there'),
      h('p.hint', 'Each project is imported once. A project you could only view there, you can only view here; "Save a copy" makes one you can change.'),
      h('table.data.wrap', h('thead', h('tr', h('th', open.length > 1 ? all : ''), h('th', 'Project'), h('th', 'Created'), h('th', 'Access'))),
        h('tbody', rows.map(r => r.row))),
      h('div.card-actions', go,
        h('span.hint', 'The import runs in the background. You can keep working, or leave this page.'))));
  }

  /** The import that is running, or the last one that ran. */
  function drawProgress(status) {

    running = status.active;

    if (status.projects.length === 0) { fill(progress); return; }

    const left = status.projects.filter(p => p.state === 'queued' || p.state === 'running').length;

    fill(progress, h('div.card',
      h('h2', status.active ? `Importing from ${status.source}` : `Last import from ${status.source}`),
      status.active ? h('p.hint', { role: 'status' }, `${left} of ${status.projects.length} still to do. You can keep working, or leave this page.`) : null,
      h('table.data.wrap', h('tbody', status.projects.map(p => h('tr',
        h('td', p.state === 'running' ? icon('spinner', 'fa-spin') : icon(stateIcon[p.state] || 'circle')),
        h('td', h('strong', p.title), ' ',
          h('span', { class: p.state === 'failed' ? 'hint problem' : 'hint' },
            stateText[p.state] || p.state, p.state === 'failed' && p.message ? `: ${p.message}` : '')))))),
      h('div.card-actions',
        status.active ? button('Cancel', () => call('/api/legacy/cancel').then(report).catch(showError), { icon: 'ban' }) : null)));
  }

  fill(container, h('div.page.narrow',
    h('h1', 'Import from an older atima'),
    progress,
    h('div.card',
      h('p', 'If you had an account on an earlier version of this site, you can bring its projects into the account you are signed in with now.'),
      h('p.hint', 'Your old password is used to unlock your old projects while they are copied. It is not stored.'),
      form, problem,
      h('div.card-actions', find)),
    found));

  // Handed over by the dialog offered at sign-in: the form filled in as it
  // was there, and the projects listed.
  function take() {
    if (!handover) return;
    const given = handover;
    handover = null;
    source.value   = given.login.source;
    email.value    = given.login.email;
    password.value = given.login.password;
    login = given.login;
    complain('');
    list(given.projects);
  }

  call('/api/legacy/sources')
    .then(data => {
      fill(source, data.sources.map(s => h('option', { value: s.id }, s.label)));
      // The account's own address to start with; it can be changed.
      if (data.email && !email.value) email.value = data.email;
      take();
    })
    .catch(showError);

  watchers.add(drawProgress);
  watchImport();
  takeOver = () => { if (source.options.length) take(); };

  return {
    // The open project changing has nothing to do with this page.
    onBiom: () => {},
    destroy: () => { watchers.delete(drawProgress); login = null; password.value = ''; takeOver = null; handover = null; },
  };
}
