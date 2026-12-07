// Small interface parts used by every page: dialogs, notices, a searchable
// picker, tabs. All text is inserted as text.

import { h, fill, icon, button, newId } from './dom.js';
import { call } from './api.js';
import * as store from './store.js';

//_____________________________________________________________________________
// Dialogs, on the browser's own <dialog> element.

/**
 * Show a dialog and wait for it to close.
 * @param {object} opts  `title`; `body` (nodes or text); `buttons`: a list of
 *                       `{label, value, kind, validate}`. A button's `value`
 *                       may be a function, called for the result; if
 *                       `validate` returns a string, it is shown and the
 *                       dialog stays open.
 * @return {Promise<*>}  The pressed button's value; `null` if dismissed.
 */
export function dialog({ title, body, buttons = [{ label: 'Close', value: null }], wide = false }) {
  return new Promise(resolve => {

    const problem = h('p.dialog-problem', { hidden: true, role: 'alert' });
    let result = null;

    const footer = h('div.dialog-buttons', buttons.map(b => button(b.label, async () => {
      const complaint = b.validate ? await b.validate() : null;
      if (typeof complaint === 'string') { problem.textContent = complaint; problem.hidden = false; return; }
      result = typeof b.value === 'function' ? b.value() : b.value;
      el.close();
    }, { kind: b.kind || '' })));

    const el = h('dialog', { class: wide ? 'wide' : '' },
      h('h2', title), h('div.dialog-body', body), problem, footer);

    el.addEventListener('close', () => { el.remove(); resolve(result); });
    document.body.append(el);
    el.showModal();
  });
}

/** Ask a yes/no question. Resolves to true or false. */
export function confirm(title, message, { ok = 'OK', danger = false } = {}) {
  return dialog({
    title,
    body: [].concat(message).map(line => h('p', line)),
    buttons: [
      { label: 'Cancel', value: false },
      { label: ok, value: true, kind: danger ? 'danger' : 'primary' } ],
  }).then(Boolean);
}

/** Ask for one line of text. Resolves to the text, or null. */
export function prompt(title, { label = '', value = '', ok = 'OK', check = null, hint = null } = {}) {
  const id    = newId('prompt');
  const input = h('input', { id, type: 'text', value, autocomplete: 'off' });
  const done  = dialog({
    title,
    body: [h('label', { for: id }, label), input, hint ? h('p.hint', hint) : null],
    buttons: [
      { label: 'Cancel', value: null },
      { label: ok, kind: 'primary', value: () => input.value.trim(),
        validate: () => (check ? check(input.value.trim()) : null) } ],
  });
  input.addEventListener('keydown', e => {
    if (e.key === 'Enter') { e.preventDefault(); input.closest('dialog').querySelector('.btn.primary').click(); }
  });
  input.select();
  return done;
}

//_____________________________________________________________________________
// Notices at the bottom of the window.

function notices() {
  let box = document.getElementById('notices');
  if (!box) { box = h('div', { id: 'notices', role: 'status', 'aria-live': 'polite' }); document.body.append(box); }
  return box;
}

/** Show a short message. `kind` is "info", "ok" or "error". */
export function notify(message, kind = 'info', { detail = null, ms = kind === 'error' ? 12000 : 5000 } = {}) {
  const el = h('div', { class: `notice ${kind}` },
    icon(kind === 'error' ? 'triangle-exclamation' : kind === 'ok' ? 'circle-check' : 'circle-info'),
    h('div', h('div', message), detail ? h('div.notice-detail', detail) : null),
    h('button.notice-close', { type: 'button', title: 'Dismiss', onclick: () => el.remove() }, icon('xmark')));
  notices().append(el);
  const timer = ms ? setTimeout(() => el.remove(), ms) : null;
  // A notice whose details the user opens stays until they close it.
  el.addEventListener('toggle', () => clearTimeout(timer), true);
  return el;
}

/**
 * Is this error ATIMA's own failure rather than something the user can
 * fix: the server's internal errors (500, a worker that failed or stopped)
 * and the page's own (not a request's)? 503 (busy) and 504 (too long) are
 * not; nor is a server that could not be reached.
 */
export function isFailure(err) {
  if (!err || err.superseded) return false;
  if (typeof err.status !== 'number') return true;
  return err.status >= 500 && err.status !== 503 && err.status !== 504;
}

/** What to tell the user about an error, plainly: ATIMA's failures say only that something went wrong. */
export function errorText(err) {
  if (!isFailure(err)) return (err && err.message) || 'Something went wrong.';
  return typeof err.status === 'number' ? 'Something went wrong on the server. Please try again.'
    : 'Something went wrong on this page. Please try again, or reload the page.';
}

const ISSUES = 'https://github.com/cmmr/atima/issues';

/**
 * The report of an error, for a bug report: the server's own report of an
 * internal error (`error_details()` in R/errors.R), or the error's message
 * and stack, then the page and its settings, the versions and the browser.
 */
function reportText(err) {
  const foot   = document.querySelector('.nav-foot');
  const hash   = window.location.hash || '#/';
  const parts  = hash.split('/');
  let settings = null;
  try { settings = parts[3] ? JSON.parse(atob(parts[3].replace(/-/g, '+').replace(/_/g, '/'))) : null; } catch { settings = null; }
  const own = err && err.report ? [String(err.report)] : [
    err && err.id ? `Error id: ${err.id}` : null,
    err && typeof err.status === 'number' ? `Status: ${err.status}` : null,
    `Message: ${(err && err.message) || String(err)}`,
    err && err.stack ? `Stack:\n${String(err.stack).split(window.location.origin).join('')}` : null,
    foot ? `Versions: atima ${foot.dataset.atima}, mieco ${foot.dataset.mieco}` : null ];
  return [...own,
    `Page: ${parts.slice(0, 3).join('/')}`,
    settings ? `Settings: ${JSON.stringify(settings)}` : null,
    `Browser: ${navigator.userAgent}` ].filter(x => x !== null).join('\n');
}

/**
 * "Report this problem", folded away: opened, it says to open an issue on
 * GitHub, and shows the report to include, with a button to copy it and a
 * link to a new issue that already holds it. The user sees all of it on
 * GitHub before sending anything.
 */
export function bugReport(err) {
  const text  = reportText(err);
  const title = `Error: ${String((err && err.message) || err || '').slice(0, 90)}`;
  const body  = ['**What I was doing**', '', '', '', '**Error report**', '', '```', text.slice(0, 5000), '```'].join('\n');
  const url   = `${ISSUES}/new?${new URLSearchParams({ title, body })}`;
  const copy  = button('Copy report', async () => {
    try { await navigator.clipboard.writeText(text); copy.querySelector('span').textContent = 'Copied'; }
    catch { window.getSelection().selectAllChildren(pre); }
  }, { icon: 'copy', kind: 'small' });
  const pre = h('pre.bug-report-text', text);
  return h('details.bug-report',
    h('summary', 'Report this problem'),
    // Kept in the server's record (R/errors-record.R): its id finds it.
    err && err.recorded && err.id ? h('p', 'This server keeps a record of the error, as ', h('strong', err.id), '. ',
      'If you write to the people who run it, this id is all they need to find it.') : null,
    h('p', 'If you think this is a bug in ATIMA, please open an issue on GitHub and include this report. ',
      'It says what went wrong and where, which helps find the cause.'),
    pre,
    h('div.bug-report-actions', copy,
      h('a.btn.small', { href: url, target: '_blank', rel: 'noopener noreferrer' }, icon('arrow-up-right-from-square'), h('span', 'Open an issue on GitHub'))));
}

/**
 * Show a failed request, unless it was only replaced or stopped. A
 * message written for the user is shown as it is; ATIMA's own failures
 * say only that something went wrong, with the report folded under it.
 */
export function showError(err) {
  if (err && err.superseded) return;
  console.error(err);
  const bug = isFailure(err);
  notify(errorText(err), 'error', {
    detail: bug ? bugReport(err) : (err && err.id ? `Error id: ${err.id}` : null),
    ms:     bug ? 20000 : 12000 });
}

let lastCrash = { text: '', at: 0 };

/**
 * Show an error in the page's own code, which would otherwise only reach
 * the console: a control that would not draw, a click that did nothing.
 * The same one is shown once, not once per event.
 */
export function showCrash(err) {
  if (err && err.superseded) return;
  const text = String((err && err.message) || err || 'Unknown error');
  const now  = Date.now();
  if (text === lastCrash.text && now - lastCrash.at < 10000) return;
  lastCrash = { text, at: now };
  if (err && typeof err.status === 'number') { showError(err); return; }   // a request nobody showed
  const shown = err instanceof Error ? err : new Error(text);
  record(shown).finally(() => showError(shown));
}

/**
 * Send an error in the page's own code to the server's record, where
 * there is one (`POST /api/error`, on a shared server only), and note the
 * id it was kept as. Never fails, and gives up after a few seconds.
 */
async function record(err) {
  const conf = store.get('conf') || {};
  if (!conf.usage || !store.get('sessionKey')) return;
  const parts = (window.location.hash || '#/').split('/');
  const sent  = call('/api/error', {
    message: String(err.message || err).slice(0, 2000),
    stack:   err.stack ? String(err.stack).split(window.location.origin).join('').slice(0, 10000) : undefined,
    page:    parts.slice(0, 3).join('/').slice(0, 200),
    settings: parts[3] ? parts[3].slice(0, 10000) : undefined });
  const late = new Promise(resolve => setTimeout(() => resolve(null), 4000));
  try {
    const resp = await Promise.race([sent, late]);
    if (resp && resp.id) { err.id = resp.id; err.recorded = !!resp.recorded; }
  } catch { /* not kept: the report says what it was */ }
}

//_____________________________________________________________________________
// A picker: a searchable drop-down for one value or several.

/**
 * @param {object} opts
 *   options      [{value, label, group?, note?, swatch?: [colors], image?: url}]
 *   value        the selected value, or an array of them when `multiple`
 *   multiple     choose several; the face says how many, and each shows as
 *                a removable chip, in order, in `.chips` (below the face,
 *                unless the caller puts that element somewhere else)
 *   iconOnly     the face shows only the chosen option's picture or swatch
 *   placeholder  shown when nothing is selected
 *   label        what is being chosen, for screen readers, when no <label> is tied to `id`
 *   onchange     called with the new value (array when `multiple`)
 * @return {HTMLElement} with `.setOptions(options, value)`, `.value` and, when `multiple`, `.chips`.
 */
export function picker({ options = [], value = null, multiple = false, iconOnly = false, placeholder = 'Choose...', label = null, onchange = () => {}, id = null }) {

  const same  = (a, b) => JSON.stringify(a) === JSON.stringify(b);
  const find  = v => options.find(o => same(o.value, v));
  let selected = multiple ? [...(value || [])] : value;
  let open = false, cursor = 0, shown = [];

  const face   = h('button.picker-face', { type: 'button', id, 'aria-haspopup': 'listbox', 'aria-label': label });
  const chips  = multiple ? h('div.chips', { hidden: true }) : null;
  const search = h('input.picker-search', { type: 'search', placeholder: 'Search...', autocomplete: 'off', 'aria-label': 'Search' });
  const list   = h('ul.picker-list', { role: 'listbox' });
  const popup  = h('div.picker-popup', { hidden: true }, search, list);
  const root   = h('div.picker', { class: [multiple ? 'multiple' : '', iconOnly ? 'icon-only' : ''].join(' ').trim() }, face, popup, chips);

  const optionFace = o => [
    o.swatch ? h('span.swatch', o.swatch.map(c => h('i', { style: { background: c } }))) : null,
    o.image  ? h('img.picker-image', { src: o.image, alt: '' }) : null,
    h('span.picker-label', o.label),
    o.note ? h('span.picker-note', o.note) : null ];

  function drawFace() {
    if (multiple) {
      fill(face, selected.length
        ? h('span.picker-label', `${selected.length} chosen`)
        : h('span.picker-placeholder', placeholder), icon('caret-down', 'picker-caret'));
      face.title = selected.map(v => (find(v) || { label: String(v) }).label).join(', ');
      chips.hidden = selected.length === 0;
      fill(chips, selected.map(v => {
        const o = find(v) || { value: v, label: String(v) };
        return h('span.chip', { title: o.label }, optionFace(o), h('button.chip-x', {
          type: 'button', title: `Remove ${o.label}`, onclick: () => choose(v) }, icon('xmark')));
      }));
    } else {
      const o = selected === null || selected === undefined ? null : find(selected);
      const shown = o && iconOnly ? optionFace(o).slice(0, 2) : o ? optionFace(o) : h('span.picker-placeholder', placeholder);
      fill(face, shown, icon('caret-down', 'picker-caret'));
      // A long value is cut short on the face; this shows it whole.
      face.title = o ? o.label : '';
    }
  }

  function drawList() {
    const q = search.value.trim().toLowerCase();
    const hits = options.filter(o => !q || o.label.toLowerCase().includes(q) || String(o.value).toLowerCase().includes(q));
    shown  = hits.slice(0, 200);
    cursor = Math.min(cursor, Math.max(shown.length - 1, 0));
    let group = null;
    const rows = [];
    shown.forEach((o, i) => {
      if (o.group && o.group !== group) rows.push(h('li.picker-group', o.group));
      group = o.group || null;
      const on = multiple ? selected.some(v => same(v, o.value)) : same(selected, o.value);
      rows.push(h('li', {
        role: 'option', 'aria-selected': String(on), class: (on ? 'on ' : '') + (i === cursor ? 'cursor' : ''),
        onmousedown: e => { e.preventDefault(); choose(o.value); },
      }, multiple ? icon(on ? 'square-check' : 'square', 'picker-check') : null, optionFace(o)));
    });
    if (!shown.length) rows.push(h('li.picker-none', 'Nothing matches.'));
    if (hits.length > shown.length) rows.push(h('li.picker-none', `${hits.length - shown.length} more: type to narrow.`));
    fill(list, rows);
    const at = list.querySelector('.cursor');
    if (at) at.scrollIntoView({ block: 'nearest' });
  }

  function choose(v) {
    if (multiple) {
      selected = selected.some(x => same(x, v)) ? selected.filter(x => !same(x, v)) : [...selected, v];
      drawFace(); drawList();
      onchange([...selected]);
    } else {
      selected = v;
      drawFace(); close();
      onchange(v);
    }
  }

  function show() {
    if (open) return;
    open = true; cursor = 0;
    popup.hidden = false;
    search.value = '';
    search.hidden = options.length < 8;
    drawList();
    // Open upwards when there is no room below.
    const box = root.getBoundingClientRect();
    popup.classList.toggle('up', window.innerHeight - box.bottom < 260 && box.top > 260);
    // And leftwards when it would pass the window's right edge.
    popup.classList.remove('left');
    popup.classList.toggle('left', popup.getBoundingClientRect().right > document.documentElement.clientWidth - 4);
    (search.hidden ? face : search).focus();
    document.addEventListener('mousedown', outside, true);
  }

  function close() {
    if (!open) return;
    open = false;
    popup.hidden = true;
    document.removeEventListener('mousedown', outside, true);
  }

  function outside(e) { if (!root.contains(e.target)) close(); }

  function keys(e) {
    if (e.key === 'Escape') { if (open) { e.stopPropagation(); close(); face.focus(); } return; }
    if (!open) { if (['ArrowDown', 'Enter', ' '].includes(e.key)) { e.preventDefault(); show(); } return; }
    if (e.key === 'ArrowDown')    { e.preventDefault(); cursor = Math.min(cursor + 1, shown.length - 1); drawList(); }
    else if (e.key === 'ArrowUp') { e.preventDefault(); cursor = Math.max(cursor - 1, 0); drawList(); }
    else if (e.key === 'Enter')   { e.preventDefault(); if (shown[cursor]) choose(shown[cursor].value); }
    else if (e.key === 'Tab')     { close(); }
  }

  face.addEventListener('click', () => (open ? close() : show()));
  root.addEventListener('keydown', keys);
  search.addEventListener('input', () => { cursor = 0; drawList(); });

  root.setOptions = (next, nextValue) => {
    options  = next;
    selected = multiple ? [...(nextValue || [])] : nextValue;
    drawFace();
    if (open) drawList();
  };
  Object.defineProperty(root, 'value', { get: () => (multiple ? [...selected] : selected) });
  root.chips = chips;

  drawFace();
  return root;
}

//_____________________________________________________________________________
// A menu: a button that opens a short list of things to do.

/**
 * @param {object} opts
 *   face      what the button shows (nodes or text)
 *   label     what the button is, for screen readers and as its tooltip
 *   kind      extra classes for the button
 *   header    nodes shown above the items, or a function returning them
 *             (called each time the menu opens), or null
 *   items     [{label, icon, onclick} | {label, icon, href, outside} | 'divider']
 * @return {HTMLElement}
 */
export function menu({ face, label, kind = '', header = null, items = [] }) {

  const id    = newId('menu');
  const btn   = h('button.menu-button', { type: 'button', class: kind, title: label, 'aria-label': label,
    'aria-haspopup': 'menu', 'aria-expanded': 'false', 'aria-controls': id }, face, icon('caret-down', 'menu-caret'));
  const head  = h('div.menu-header');
  const list  = h('div.menu-items', { role: 'menu', id, 'aria-label': label });
  const popup = h('div.menu-popup', { hidden: true }, head, list);
  const root  = h('div.menu', btn, popup);

  const entries = () => [...list.querySelectorAll('[role="menuitem"]')];

  function close(refocus = false) {
    if (popup.hidden) return;
    popup.hidden = true;
    btn.setAttribute('aria-expanded', 'false');
    document.removeEventListener('mousedown', outside, true);
    if (refocus) btn.focus();
  }

  function open() {
    fill(head, typeof header === 'function' ? header() : header);
    head.hidden = !head.childNodes.length;
    fill(list, items.filter(Boolean).map(item => {
      if (item === 'divider') return h('div.menu-divider', { role: 'separator' });
      const inside = [item.icon ? icon(item.icon) : h('i'), h('span', item.label),
        item.outside ? icon('arrow-up-right-from-square', 'menu-outside') : null];
      return item.href
        ? h('a', { role: 'menuitem', href: item.href, tabindex: -1, onclick: () => close(),
            ...(item.outside ? { target: '_blank', rel: 'noopener noreferrer' } : {}) }, inside)
        : h('button', { type: 'button', role: 'menuitem', tabindex: -1, onclick: () => { close(true); item.onclick(); } }, inside);
    }));
    popup.hidden = false;
    btn.setAttribute('aria-expanded', 'true');
    document.addEventListener('mousedown', outside, true);
  }

  function outside(e) { if (!root.contains(e.target)) close(); }

  btn.addEventListener('click', () => (popup.hidden ? open() : close()));

  root.addEventListener('keydown', e => {
    const all = entries(), at = all.indexOf(document.activeElement);
    if (e.key === 'Escape' && !popup.hidden) { e.stopPropagation(); close(true); }
    else if (e.key === 'ArrowDown') { e.preventDefault(); if (popup.hidden) open(); const now = entries(); now[(at + 1) % now.length].focus(); }
    else if (e.key === 'ArrowUp' && !popup.hidden) { e.preventDefault(); all[(at - 1 + all.length) % all.length].focus(); }
    else if (e.key === 'Home' && !popup.hidden) { e.preventDefault(); all[0].focus(); }
    else if (e.key === 'End' && !popup.hidden)  { e.preventDefault(); all[all.length - 1].focus(); }
    else if (e.key === 'Tab') close();
  });

  return root;
}

//_____________________________________________________________________________
// Tabs.

/**
 * @param {Array} tabs  [{id, label, icon, panel: HTMLElement}]
 * @param {function} onshow  Called with a tab's id when it is shown.
 * @return {HTMLElement} with `.show(id)` and `.current`.
 */
export function tabs(items, onshow = () => {}) {
  const bar  = h('div.tabs', { role: 'tablist' });
  const root = h('div.tabbed', bar, items.map(t => t.panel));
  let current = null;

  root.show = id => {
    current = id;
    for (const t of items) {
      t.button.setAttribute('aria-selected', String(t.id === id));
      t.panel.hidden = t.id !== id;
    }
    onshow(id);
  };

  for (const t of items) {
    t.panel.setAttribute('role', 'tabpanel');
    t.button = h('button', { type: 'button', role: 'tab', onclick: () => root.show(t.id) },
      t.icon ? icon(t.icon) : null, h('span', t.label));
    bar.append(t.button);
  }

  Object.defineProperty(root, 'current', { get: () => current });
  root.bar = bar;
  root.show(items[0].id);
  return root;
}

/** A section that opens and closes. `badge` is a node shown beside the title. */
export function section(title, content, { open = false, badge = null } = {}) {
  return h('details.section', { open },
    h('summary', icon('chevron-right', 'section-arrow'), h('span.section-title', title), badge),
    h('div.section-body', content));
}

/** A spinner with a message. */
export function spinner(message = 'Working...') {
  return h('div.spinner', h('i.spin'), h('span', message));
}
