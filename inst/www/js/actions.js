// Things the user can do to the open project or their account from more
// than one page: upload, save, publish, a new share link, sign in and out.

import { h, fill, icon, button, serverHtml, newId, topLayer } from './dom.js';
import { call, startSession, rememberForSignIn, ApiError } from './api.js';
import { dialog, confirm, notify, showError } from './widgets.js';
import * as store from './store.js';

/** Go to a page of the app. */
export function go(hash) { window.location.hash = hash; }

/**
 * Where a project opens: the first analysis page, in the Data check area
 * (REVAMP.md, "Upload"). The Home page if there is none.
 */
export function landing() {
  for (const area of (store.get('schema') || {}).areas || [])
    for (const page of area.pages || []) if (page.built) return `#/page/${page.id}`;
  return '#/home';
}

/** The address of the open project, with a key that is safe to show. */
export function projectUrl(key) { return `${window.location.origin}/${key}`; }

/**
 * Are the data type and roles of a project still to be confirmed? Until
 * they are confirmed (or skipped), which a project imported from an older
 * atima has not been: an import keeps its old rarefying depth in the
 * stored state, but nothing is confirmed. An upload confirms them among
 * its steps (`upload.js`).
 */
export function confirmDue(biom) { return !!biom && !(biom.stored && biom.stored.confirmed); }

/** Let the user choose a file. Resolves to a File, or null. */
export function chooseFile(accept = '') {
  return new Promise(resolve => {
    const input = h('input', { type: 'file', accept, style: { display: 'none' } });
    input.addEventListener('change', () => { resolve(input.files[0] || null); input.remove(); });
    input.addEventListener('cancel', () => { resolve(null); input.remove(); });
    topLayer().append(input);
    input.click();
  });
}

/** Run something slow behind a "busy" notice; report failures. Resolves to its result, or null. */
export async function busy(message, work) {
  const note = notify(message, 'info', { ms: 0 });
  note.classList.add('working');
  try { return await work(); }
  catch (err) { showError(err); return null; }
  finally { note.remove(); }
}

//_____________________________________________________________________________
// Uploads. What a file may be is said in one place, `uploadHelp()`, which
// the pages put beside their upload button.

/** The largest file the server accepts, in megabytes. */
const maxUploadMb = () => store.get('conf').max_upload_mb || 50;

/** What can be uploaded as a new project, how large, and files to start from. */
export function uploadHelp() {
  const template = (file, text) => h('a', { href: `/www/templates/${file}`, download: file }, text);
  return h('p.hint.upload-help',
    'A project starts from a BIOM file or a table of counts as tab-separated text (taxa in rows, samples in columns). ',
    'QIIME 2 artifacts and mothur files cannot be read yet: export them as BIOM first. ',
    `Files can be up to ${maxUploadMb()} MB. `,
    'Sample metadata, taxonomy and a tree can be added with it, or later. Templates: ',
    template('counts-template.tsv', 'counts with a taxonomy column'), ', ',
    template('metadata-template.csv', 'sample metadata'), '.');
}

/**
 * What to say of a file that is more than the server accepts, one point to
 * a line; null when it is not.
 */
export function sizeProblem(file) {
  if (file.size <= maxUploadMb() * 1024 * 1024) return null;
  return [`"${file.name}" is ${Math.ceil(file.size / 1024 / 1024).toLocaleString()} MB. This server accepts files up to ${maxUploadMb()} MB.`,
    'A BIOM file is smaller when it is compressed (.gz), and atima reads it as it is.'];
}

/** Is the file more than the server accepts? Says so if it is. */
function tooLarge(file) {
  const lines = sizeProblem(file);
  if (!lines) return false;
  dialog({ title: 'This file is too large', body: [h('p', lines[0]), h('p.hint', lines[1])] });
  return true;
}

/**
 * Why the server refused a file, one point to a line, or null when the
 * request failed for another reason (which `showError()` reports). The
 * server's message says what is wrong with the file, and its first line
 * says only that the file was refused, which a title can say instead.
 */
export function refusalLines(err) {
  if (err instanceof ApiError && err.status === 413) return [`This server accepts files up to ${maxUploadMb()} MB.`];
  if (!(err instanceof ApiError) || err.status !== 400) return null;
  const lines = String(err.message).split('\n').filter(Boolean);
  return lines.length > 1 ? lines.slice(1) : lines;
}

/**
 * Show why a file was refused. The server's message can be long: it is
 * shown in a dialog, which stays until it is closed.
 */
function fileRefused(title, err) {
  if (err && err.superseded) return;
  const lines = refusalLines(err);
  if (!lines) { showError(err); return; }
  console.error(err);
  dialog({ title, wide: true, body: [
    lines.map(line => h('p', line)),
    err.id ? h('p.hint', `Error id: ${err.id}`) : null ] });
}

/** Show what the server noted about a file it accepted, such as samples it dropped. */
function fileNotes(title, notes, after = null) {
  return dialog({ title, wide: true, body: [notes.map(line => h('p', line)), after ? h('p.hint', after) : null] });
}

/**
 * What replacing a part of the project with a file would take away, as the
 * server worked it out without changing anything (`changes` of
 * `/api/project/upload_component` with `check`): one line each.
 */
export function changeLines(component, c) {
  if (!c) return [];
  const list  = (names, n) => (names && names.length ? ` (${names.map(x => `"${x}"`).join(', ')}${n > names.length ? ', ...' : ''})` : '');
  const count = (n, one, many) => `${Number(n).toLocaleString()} ${n === 1 ? one : many}`;
  const lines = [];
  if (c.n_samples_lost > 0)
    lines.push(`${count(c.n_samples_lost, 'of the project\'s samples is', 'of the project\'s samples are')} not in this file${list(c.samples_lost, c.n_samples_lost)}: ` +
      `${c.n_samples_lost === 1 ? 'it leaves' : 'they leave'} the project, which keeps ${count(c.n_samples_after, 'sample', 'samples')} of ${Number(c.n_samples_before).toLocaleString()}.`);
  if (c.n_features_lost > 0)
    lines.push(`${count(c.n_features_lost, 'of the project\'s features is', 'of the project\'s features are')} not in this file${list(c.features_lost, c.n_features_lost)}: ` +
      `${c.n_features_lost === 1 ? 'it leaves' : 'they leave'} the project, which keeps ${count(c.n_features_after, 'feature', 'features')} of ${Number(c.n_features_before).toLocaleString()}.`);
  if (c.columns_lost && c.columns_lost.length)
    lines.push(`The ${component === 'taxonomy' ? 'rank' : 'column'}${c.columns_lost.length === 1 ? '' : 's'} ${c.columns_lost.map(x => `"${x}"`).join(', ')} ${c.columns_lost.length === 1 ? 'is' : 'are'} not in this file: ` +
      'roles, colors and page settings that use them go back to their defaults.');
  return lines;
}

/**
 * Replace the working copy's metadata, taxonomy or tree with a file (or
 * add a tree). The server reads it first without changing anything; when
 * the file would take samples, features or columns away, the user is told
 * which and asked before anything changes. Resolves to true when replaced.
 */
export async function uploadComponent(component) {

  const file = await chooseFile();
  if (!file || tooLarge(file)) return false;

  const send = check => {
    const form = new FormData();
    form.append('component', component);
    form.append('component_file', file, file.name);
    if (check) form.append('check', 'true');
    return call('/api/project/upload_component', {}, { form });
  };
  const working = text => { const note = notify(text, 'info', { ms: 0 }); note.classList.add('working'); return note; };

  // Read, and changed nothing yet.
  let note = working(`Reading ${file.name}...`);
  let seen;
  try { seen = await send(true); }
  catch (err) { fileRefused(`The ${component} was not replaced`, err); return false; }
  finally { note.remove(); }

  const lost = changeLines(component, seen.changes);
  if (lost.length) {
    const go_on = await dialog({
      title: `Replace the ${component} with "${file.name}"?`, wide: true,
      body: [lost.map(line => h('p', icon('triangle-exclamation'), ' ', line)),
        h('p.hint', `Only your working copy changes: the saved project keeps its ${component} until you save.`)],
      buttons: [{ label: 'Cancel', value: false }, { label: 'Replace', value: true, kind: 'primary' }] });
    if (!go_on) return false;
  }

  note = working(`Replacing the ${component}...`);
  try {
    const done  = await send(false);
    const saved = `The ${component} was ${component === 'tree' && !seen.had ? 'added to' : 'replaced in'} your working copy. Save to keep it.`;
    if (done.notes && done.notes.length) fileNotes(`The ${component} was replaced. Please note:`, done.notes, 'This changed your working copy only. Save to keep it.');
    else notify(saved, 'ok');
    return true;
  }
  catch (err) { fileRefused(`The ${component} was not replaced`, err); return false; }
  finally { note.remove(); }
}

/** A small rich-text box for descriptions. The server sanitizes what it is sent. */
function descriptionEditor(html) {
  const box = serverHtml(h('div.rich-text', { contentEditable: 'true', role: 'textbox', 'aria-multiline': 'true', 'aria-label': 'Description' }), html);
  const cmd = (name, arg) => () => { box.focus(); document.execCommand(name, false, arg); };
  const bar = h('div.rich-bar',
    button('', cmd('bold'), { icon: 'bold', title: 'Bold' }),
    button('', cmd('italic'), { icon: 'italic', title: 'Italic' }),
    button('', cmd('insertUnorderedList'), { icon: 'list-ul', title: 'List' }),
    button('', () => {
      const url = window.prompt('Link address (https://...)');
      if (url && /^(https?:\/\/|mailto:)/i.test(url)) cmd('createLink', url)();
    }, { icon: 'link', title: 'Link' }));
  return { el: h('div.rich', bar, box), html: () => box.innerHTML };
}

/**
 * Save the working copy over the project, or (with `copy`) as a new private
 * project. The same dialog is where a project's title and description are
 * changed; `details` opens it for that, worded accordingly.
 */
export async function saveProject({ copy = false, details = false } = {}) {

  const biom  = store.get('biom');
  const id    = newId('title');
  const title = h('input', { id, type: 'text', maxLength: 100, value: copy ? `Copy of ${biom.title}`.slice(0, 100) : biom.title });
  const desc  = descriptionEditor(biom.description);

  const ok = await dialog({
    title: copy ? 'Save a copy' : details ? 'Edit title and description' : 'Save project',
    wide: true,
    body: [
      h('p.hint', copy
        ? 'The copy is a new private project of yours, made from your working copy.'
        : !details ? 'This replaces the saved project with your working copy.'
        : biom.is_saved ? 'This changes the saved project\'s title and description.'
        : 'Your working copy has changes that are not saved. Saving the title and description saves those changes too.'),
      h('label', { for: id }, 'Title'), title,
      h('label', 'Description'), desc.el ],
    buttons: [
      { label: 'Cancel', value: false },
      { label: copy ? 'Save a copy' : 'Save', kind: 'primary', value: true,
        validate: () => (title.value.trim().length < 3 ? 'The title needs at least 3 characters.' : null) } ],
  });
  if (!ok) return;

  const done = await busy('Saving...', () => call(copy ? '/api/project/save_as' : '/api/project/save',
    { title: title.value.trim(), description: desc.html() }));
  if (done) {
    // The tree shows titles too.
    const b = store.get('biom'), tree = store.get('tree');
    store.set('tree', { public: tree.public, private: tree.private.map(n =>
      (n.id === b.node_id ? { ...n, text: b.title, info: { ...n.info, description: b.description } } : n)) });
    notify(copy ? 'Saved as a new project.' : 'Saved.', 'ok');
  }
}

/**
 * The open project's title and description, for someone who cannot change
 * them (its editors change them with `saveProject({ details: true })`).
 */
export async function showDetails() {
  const biom = store.get('biom');
  await dialog({
    title: biom.title, wide: true,
    body: [serverHtml(h('div.description'), biom.description || '<p><em>No description.</em></p>'),
      h('p.hint', 'Only its editors can change these. Save a copy (under Projects) to have one of your own.')],
    buttons: [{ label: 'Close', value: true, kind: 'primary' }] });
}

/** Publish, change or unpublish the open project. For signed-in editors. */
export async function publishProject() {

  const biom = store.get('biom');
  const tree = store.get('tree');
  const mine = biom.access_key !== null;

  const keyId = newId('key'), colId = newId('col');
  const key = h('input', { id: keyId, type: 'text', maxLength: 20, value: biom.public_key || '', placeholder: 'e.g. gut-study-2026', autocomplete: 'off' });

  const current = (tree.public.find(n => n.id === biom.node_id || n.info && n.info.access_key === biom.public_key) || {}).parent;
  const collection = h('select', { id: colId },
    h('option', { value: '' }, 'Top of the public list'),
    tree.public.filter(n => n.id.startsWith('C')).map(n =>
      h('option', { value: n.id.slice(1), selected: n.id === current }, n.text)));

  const choice = await dialog({
    title: biom.is_public ? 'Public project' : 'Publish this project',
    body: [
      h('p', 'A public project can be opened and downloaded by anyone who visits this server. It appears in the public list as soon as you publish it.'),
      h('label', { for: keyId }, 'Public address'),
      h('div.control-pair', h('span.unit', `${window.location.origin}/`), key),
      h('p.hint', '4 to 20 lower-case letters, digits and hyphens.'),
      h('label', { for: colId }, 'List it under'), collection,
      biom.is_public && !mine ? h('p.warning', icon('triangle-exclamation'),
        ' If nobody has this project among their own projects, unpublishing leaves it with no owner and it will be deleted.') : null ],
    buttons: [
      { label: 'Cancel', value: null },
      biom.is_public ? { label: 'Unpublish', value: 'unpublish', kind: 'danger' } : null,
      { label: biom.is_public ? 'Update' : 'Publish', value: 'publish', kind: 'primary',
        validate: () => (/^[a-z0-9][a-z0-9-]{2,18}[a-z0-9]$/.test(key.value.trim()) ? null
          : 'The address needs 4 to 20 lower-case letters, digits and hyphens, starting and ending with a letter or digit.') },
    ].filter(Boolean),
  });
  if (!choice) return;

  if (choice === 'unpublish') {
    const sure = await confirm('Unpublish this project?',
      'It will no longer be in the public list, and its public address will stop working. Share links keep working.',
      { ok: 'Unpublish', danger: true });
    if (!sure) return;
  }

  const body = choice === 'unpublish' ? { is_public: false } : { is_public: true, public_key: key.value.trim() };
  if (choice === 'publish' && collection.value) body.collection_id = Number(collection.value);

  const done = await busy('Updating...', () => call('/api/project/publish', body));
  if (done) notify(choice === 'unpublish' ? 'The project is private again.' : 'The project is public.', 'ok');
}

/** Replace the project's share link. Every older link stops working. */
export async function newShareLink() {
  const sure = await confirm('Make a new share link?', [
    'Every link to this project that was handed out before will stop working, for everyone.',
    'People you shared the project with by name keep their access.' ], { ok: 'Make a new link', danger: true });
  if (!sure) return;
  const done = await busy('Making a new link...', () => call('/api/project/new_key'));
  if (!done) return;
  const biom = store.get('biom');
  store.set('biom', { ...biom, access_key: done.access_key, project_key: biom.is_public ? biom.project_key : done.access_key });
  notify('The old links no longer work.', 'ok');
}

/** Copy text to the clipboard. */
export async function copyText(text, what = 'Copied.') {
  try { await navigator.clipboard.writeText(text); notify(what, 'ok', { ms: 2500 }); }
  catch (err) { notify('Copying is not allowed here; select the text and copy it yourself.', 'error'); }
}

/**
 * Go to the sign-in page. The server moves this browser's tabs, with their
 * working copies and unsaved changes, to the account; this tab notes its
 * session so that it takes it up again when it comes back.
 */
export function signIn() {
  const conf = store.get('conf');
  rememberForSignIn(conf && conf.is_guest);
  const here = /^\/[A-Za-z0-9-]{0,40}$/.test(window.location.pathname) ? window.location.pathname : '/';
  window.location.assign('/auth/login?return_to=' + encodeURIComponent(here));
}

/**
 * After the page loads: if this tab is back from signing in with its own
 * session, go back to the page it showed and say what was kept; and tell
 * the browser's other tabs, which go on under the new cookie, to take up
 * their sessions again so that they show the account.
 */
export function afterSignIn(data) {
  const was = data && data.remembered;
  if (!was || !data.resumed) {
    if (was && data.CONF && !data.CONF.is_guest && was.guest)
      notify('You have signed in. What you had as a guest is in your account; this tab opened the project afresh.', 'info');
    return;
  }
  if (was.hash && !window.location.hash) window.history.replaceState(null, '', window.location.pathname + was.hash);
  if (was.guest && data.CONF && !data.CONF.is_guest) {
    const unsaved = data.BIOM && !data.BIOM.is_saved;
    notify(unsaved
      ? 'You have signed in, and this tab kept its working copy with its unsaved changes. Save, or Save as, to keep them in a project.'
      : 'You have signed in, and this tab kept its working copy. What you had as a guest is now in your account.', 'ok', { ms: 10000 });
  }
  if (tabs) tabs.postMessage({ signedIn: true });
}

// The browser's other tabs of this site. (A channel does not hear its own
// messages.) Old browsers have none: their other tabs catch up on reload.
const tabs = (() => { try { return new BroadcastChannel('atima'); } catch { return null; } })();

/** Another tab signed in: take up this tab's session again, to show the account. */
export function followSignIns() {
  if (!tabs) return;
  tabs.onmessage = e => {
    const key = store.get('sessionKey');
    if (e.data && e.data.signedIn && key) startSession({ resume: key }).catch(() => {});
  };
}

/** Sign out, then load the page again as a guest. */
export async function signOut() {
  const biom = store.get('biom');
  if (biom && !biom.is_saved) {
    const sure = await confirm('Sign out now?', 'Your working copy has changes that are not saved. They are lost when you sign out.',
      { ok: 'Sign out anyway', danger: true });
    if (!sure) return;
  }
  try { await call('/api/account/sign_out'); } catch (err) { /* signed out or not, start again */ }
  window.location.assign('/');
}

/**
 * Open another project from the tree. The page on screen follows it; from
 * the Home page the project opens on its first analysis page. A project of
 * the user's own that was never confirmed (one imported from an older
 * atima) opens with its data type and roles to check (`checkRoles`, the
 * caller's `openRoles()`); whoever cannot save it is not asked.
 */
export async function openProject(nodeId, checkRoles = null) {
  const done = await busy('Opening...', () => call('/api/tree/select', { node_id: nodeId }));
  if (!done) return false;
  const biom = store.get('biom');
  if ((store.get('route') || {}).page === 'home') go(landing());
  if (checkRoles && biom && biom.is_editor && confirmDue(biom)) checkRoles();
  return true;
}

/** After the open project was removed from the user's tree: open whatever the server offers. */
export async function reopenDefault() {
  window.history.replaceState(null, '', '/' + window.location.hash);
  try { await startSession(); } catch (err) { showError(err); }
}
