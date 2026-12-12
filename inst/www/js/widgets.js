// Small interface parts used by every page: dialogs, notices, a searchable
// picker, tabs. All text is inserted as text.

import { h, fill, icon, button, newId } from './dom.js';
import { call } from './api.js';
import * as store from './store.js';
import { starredFirst } from './stars-model.js';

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
export function dialog({ title, body, buttons = [{ label: 'Close', value: null }], wide = false, fit = false }) {
  return new Promise(resolve => {

    const problem = h('p.dialog-problem', { hidden: true, role: 'alert' });
    let result = null;

    // One layout for every dialog: the button that dismisses it (Cancel,
    // Close: `null` or `false`) at the lower left, quiet; the others at the
    // lower right, in their order, the primary last.
    const make = b => button(b.label, async () => {
      const complaint = b.validate ? await b.validate() : null;
      if (typeof complaint === 'string') { problem.textContent = complaint; problem.hidden = false; return; }
      result = typeof b.value === 'function' ? b.value() : b.value;
      el.close();
    }, { kind: b.kind || '' });
    const shown    = buttons.filter(Boolean);
    const dismiss  = shown.filter(b => (b.value === null || b.value === false) && !b.validate);
    const actions  = shown.filter(b => !dismiss.includes(b));
    const ordered  = [...actions.filter(b => b.kind !== 'primary' && b.kind !== 'danger'), ...actions.filter(b => b.kind === 'primary' || b.kind === 'danger')];
    const dismissEls = dismiss.map(make), actionEls = ordered.map(make);
    const footer = h('div.dialog-buttons', h('div.dialog-buttons-start', dismissEls), h('div.dialog-buttons-end', actionEls));

    // The x in the corner dismisses it, as Escape does (`null`). It comes
    // last, so that the keyboard starts where it did before it was there.
    const x = h('button.dialog-x', { type: 'button', title: 'Close', 'aria-label': 'Close',
      onclick: () => { result = null; el.close(); } }, icon('xmark'));

    // `fit`: as wide as its content needs, within the window (the palette's).
    const el = h('dialog', { class: fit ? 'fit' : wide ? 'wide' : '' },
      h('h2', title), h('div.dialog-body', body), problem, footer, x);

    // A click outside the dialog, on the page behind it, closes it as
    // Escape does (dismissed, `null`). A press that starts inside, such as
    // selecting text and letting go outside, does not.
    const outside = e => {
      const r = el.getBoundingClientRect();
      return e.target === el && (e.clientX < r.left || e.clientX > r.right || e.clientY < r.top || e.clientY > r.bottom);
    };
    let pressedOutside = false;
    el.addEventListener('mousedown', e => { pressedOutside = outside(e); });
    el.addEventListener('click', e => {
      if (pressedOutside && outside(e)) { result = null; el.close(); }
      pressedOutside = false;
    });

    el.addEventListener('close', () => { el.remove(); resolve(result); });
    document.body.append(el);
    el.showModal();
    // The focus: the first field, else the main action, but never one that
    // destroys something (then the way out).
    const field = el.querySelector('.dialog-body input:not([type=hidden]), .dialog-body select, .dialog-body textarea, .dialog-body [contenteditable="true"]');
    const main  = ordered.length ? actionEls[actionEls.length - 1] : null;
    const danger = ordered.length && ordered[ordered.length - 1].kind === 'danger';
    (field || (main && !danger ? main : dismissEls[0] || main))?.focus();
  });
}

/**
 * A window over the page for work that takes a while: a project's Sharing,
 * its Metadata, the Projects, the upload's steps. A title with an x to
 * close it, a body that scrolls when its content is long, and a foot for
 * buttons (hidden until something is put in it). The x, Escape and a
 * click on the page behind it close it, unless `canClose()` says no. The
 * keyboard's focus goes back where it was when it closes.
 *
 * @param {object} opts  `title`; `size`: 'large' (tables, the Report),
 *   'wide' or 'medium'; `className`; `canClose()`: false keeps it open;
 *   `onclose()`: called once, when it has closed.
 * @return {{el, body, foot, close(), tryClose(), setTitle(text)}}
 */
export function modal({ title, size = 'large', className = '', canClose = null, onclose = null }) {

  const titleId = newId('modal-title');
  const heading = h('h2.modal-title', { id: titleId }, title);
  const body    = h('div.modal-body');
  const foot    = h('div.modal-foot', { hidden: true });
  const x       = h('button.modal-x', { type: 'button', title: 'Close', 'aria-label': 'Close' }, icon('xmark'));
  const el      = h('dialog.modal', { class: `${size} ${className}`.trim(), 'aria-labelledby': titleId },
    h('div.modal-head', heading, x), body, foot);

  const tryClose = () => { if (canClose && canClose() === false) return false; el.close(); return true; };

  x.addEventListener('click', tryClose);
  // Escape: the browser's "cancel", which would close it without asking.
  // (A file chooser that was cancelled sends one too, which bubbles here.)
  el.addEventListener('cancel', e => { if (e.target !== el) return; e.preventDefault(); tryClose(); });

  // A click on the page behind it, as in `dialog()`: a press that starts
  // inside and ends outside does not count.
  const outside = e => {
    const r = el.getBoundingClientRect();
    return e.target === el && (e.clientX < r.left || e.clientX > r.right || e.clientY < r.top || e.clientY > r.bottom);
  };
  let pressedOutside = false;
  el.addEventListener('mousedown', e => { pressedOutside = outside(e); });
  el.addEventListener('click', e => {
    if (pressedOutside && outside(e)) tryClose();
    pressedOutside = false;
  });

  let closed = false;
  el.addEventListener('close', () => {
    if (closed) return;
    closed = true;
    el.remove();
    if (onclose) onclose();
  });

  document.body.append(el);
  el.showModal();

  return { el, body, foot, tryClose, close: () => el.close(), setTitle: text => { heading.textContent = text; } };
}

/** Ask a yes/no question. Resolves to true or false. */
export function confirm(title, message, { ok = 'Continue', danger = false } = {}) {
  return dialog({
    title,
    body: [].concat(message).map(line => h('p', line)),
    buttons: [
      { label: 'Cancel', value: false },
      { label: ok, value: true, kind: danger ? 'danger' : 'primary' } ],
  }).then(Boolean);
}

/** Ask for one line of text. Resolves to the text, or null. */
export function prompt(title, { label = '', value = '', ok = 'Continue', check = null, hint = null } = {}) {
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
 *   options      [{value, label, group?, note?, swatch?: [colors], image?: url,
 *                short?, desc?, disabled?, warn?}]: `short` is what the face
 *                shows of a chosen option (`label` in the list, beside it);
 *                `desc` a line under it in the list, saying what it is for;
 *                `disabled` (why it cannot be chosen) and `warn` (what makes
 *                it doubtful) take that line's place
 *   value        the selected value, or an array of them when `multiple`
 *   multiple     choose several; the face says how many, and each shows as
 *                a removable chip, in order, in `.chips` (below the face,
 *                unless the caller puts that element somewhere else)
 *   iconOnly     the face shows only the chosen option's picture or swatch
 *   wide         the list opens wider than the face, over the page, with
 *                room for each option's description
 *   placeholder  shown when nothing is selected
 *   label        what is being chosen, for screen readers, when no <label> is tied to `id`
 *   onchange     called with the new value (array when `multiple`)
 *   star         `{on(value), toggle(value)}`: the options with `star: true`
 *                (a test, method or metric) have a star in the corner of
 *                their row, which stars them without choosing them or
 *                closing the list; the starred ones are listed first,
 *                under "Starred", from the next time the list opens
 * @return {HTMLElement} with `.setOptions(options, value)`, `.value` and, when `multiple`, `.chips`.
 */
export function picker({ options = [], value = null, multiple = false, iconOnly = false, wide = false, placeholder = 'Choose...', label = null, onchange = () => {}, id = null, star = null }) {

  const same  = (a, b) => JSON.stringify(a) === JSON.stringify(b);
  const find  = v => options.find(o => same(o.value, v));
  let selected = multiple ? [...(value || [])] : value;
  let open = false, cursor = 0, shown = [];
  // The options in the order the open list shows them: the starred first,
  // as they were when it opened (a star clicked in it moves nothing).
  let ordered = options;
  const starrable = o => !!(star && o.star);
  const reorder = () => { ordered = star ? starredFirst(options, o => starrable(o) && star.on(o.value)) : options; };

  const face   = h('button.picker-face', { type: 'button', id, 'aria-haspopup': 'listbox', 'aria-label': label });
  const chips  = multiple ? h('div.chips', { hidden: true }) : null;
  const search = h('input.picker-search', { type: 'search', placeholder: 'Search...', autocomplete: 'off', 'aria-label': 'Search' });
  const list   = h('ul.picker-list', { role: 'listbox' });
  const popup  = h('div.picker-popup', { hidden: true, class: wide ? 'wide' : '' }, search, list);
  const root   = h('div.picker', { class: [multiple ? 'multiple' : '', iconOnly ? 'icon-only' : ''].join(' ').trim() }, face, popup, chips);

  const optionFace = (o, short = false) => [
    o.swatch ? h('span.swatch', o.swatch.map(c => h('i', { style: { background: c } }))) : null,
    o.gradient ? h('span.picker-gradient', { style: { background: o.gradient }, 'aria-hidden': 'true' }) : null,
    o.image  ? h('img.picker-image', { src: o.image, alt: '' }) : null,
    h('span.picker-label', short && o.short ? o.short : o.label),
    o.note ? h('span.picker-note', o.note) : null ];

  // An option in the list, with its long name and what it is for (a
  // "rich" option): or why it cannot be chosen, or what makes it doubtful.
  const rich = o => !!(o.short || o.desc || o.disabled || o.warn);
  const optionRow = o => {
    if (!rich(o)) return optionFace(o);
    const long = o.short && o.short.toLowerCase() !== String(o.label).toLowerCase() ? o.label : null;
    const line = o.disabled || o.warn || o.desc;
    return h('span.picker-option',
      h('span.picker-head', h('span.picker-label', o.short || o.label), long ? h('span.picker-long', long) : null),
      line ? h('span.picker-desc', { class: o.disabled ? 'off' : o.warn ? 'warn' : '' },
        o.disabled ? [icon('ban'), ' Not available: '] : o.warn ? [icon('triangle-exclamation'), ' '] : null, line) : null);
  };

  const choosable = o => !o.disabled;

  // An option's star, in the corner of its row: it stars the option, and
  // neither chooses it nor closes the list.
  function starToggle(o) {
    const b = h('button.picker-star', { type: 'button', tabindex: -1, title: 'Remember for later',
      onmousedown: e => { e.preventDefault(); e.stopPropagation(); },
      onclick: e => { e.preventDefault(); e.stopPropagation(); star.toggle(o.value); mark(); } }, icon('star'));
    const mark = () => {
      const on = star.on(o.value);
      b.classList.toggle('on', on);
      b.setAttribute('aria-pressed', String(on));
      b.setAttribute('aria-label', `${on ? 'Unstar' : 'Star'} ${o.label}`);
    };
    mark();
    return b;
  }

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
      const shown = o && iconOnly ? optionFace(o).slice(0, 2) : o ? optionFace(o, true) : h('span.picker-placeholder', placeholder);
      fill(face, shown, icon('caret-down', 'picker-caret'));
      // A long value is cut short on the face; this shows it whole. A short
      // name has its long one in the list, where the user chooses.
      face.title = o && !o.short ? o.label : '';
    }
  }

  function drawList() {
    const q = search.value.trim().toLowerCase();
    const hits = ordered.filter(o => !q || [o.label, o.short, o.desc, String(o.value)].some(t => t && t.toLowerCase().includes(q)));
    shown  = hits.slice(0, 200);
    cursor = Math.min(cursor, Math.max(shown.length - 1, 0));
    let group = null;
    const rows = [];
    shown.forEach((o, i) => {
      if (o.group && o.group !== group) rows.push(h('li.picker-group', { role: 'presentation' }, o.group));
      group = o.group || null;
      const on = multiple ? selected.some(v => same(v, o.value)) : same(selected, o.value);
      rows.push(h('li', {
        role: 'option', 'aria-selected': String(on), 'aria-disabled': o.disabled ? 'true' : null,
        class: (on ? 'on ' : '') + (i === cursor ? 'cursor ' : '') + (o.disabled ? 'disabled ' : '') + (rich(o) ? 'rich ' : '') + (starrable(o) ? 'starrable' : ''),
        onmousedown: e => { e.preventDefault(); if (choosable(o)) choose(o.value); },
      }, multiple ? icon(on ? 'square-check' : 'square', 'picker-check') : null, optionRow(o),
        on && !multiple && rich(o) ? icon('check', 'picker-on') : null,
        starrable(o) ? starToggle(o) : null));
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

  /** Put a wide list over the page, beside the face, where there is room. */
  function place() {
    const r     = face.getBoundingClientRect();
    const vw    = document.documentElement.clientWidth, vh = window.innerHeight;
    const width = Math.min(380, vw - 16);
    const below = vh - r.bottom - 8, above = r.top - 8;
    const up    = below < 300 && above > below;
    Object.assign(popup.style, {
      width: `${width}px`,
      left: `${Math.max(8, Math.min(r.right - width, vw - width - 8))}px`,
      top: up ? 'auto' : `${r.bottom + 2}px`,
      bottom: up ? `${vh - r.top + 2}px` : 'auto' });
    list.style.maxHeight = `${Math.max(160, Math.min(420, (up ? above : below) - (search.hidden ? 8 : 44)))}px`;
  }

  function show() {
    if (open) return;
    open = true;
    reorder();
    // Start at the chosen option.
    cursor = multiple ? 0 : Math.max(0, ordered.findIndex(o => same(o.value, selected)));
    popup.hidden = false;
    search.value = '';
    search.hidden = options.length < 8;
    if (wide) place();
    drawList();
    if (!wide) {
      // Open upwards when there is no room below.
      const box = root.getBoundingClientRect();
      popup.classList.toggle('up', window.innerHeight - box.bottom < 260 && box.top > 260);
      // And leftwards when it would pass the window's right edge.
      popup.classList.remove('left');
      popup.classList.toggle('left', popup.getBoundingClientRect().right > document.documentElement.clientWidth - 4);
    }
    (search.hidden ? face : search).focus();
    document.addEventListener('mousedown', outside, true);
    if (wide) { window.addEventListener('scroll', scrolled, true); window.addEventListener('resize', close); }
  }

  function close() {
    if (!open) return;
    open = false;
    popup.hidden = true;
    document.removeEventListener('mousedown', outside, true);
    window.removeEventListener('scroll', scrolled, true);
    window.removeEventListener('resize', close);
  }

  function outside(e) { if (!root.contains(e.target)) close(); }

  // A wide list stays where it was put: the page scrolling under it closes it.
  function scrolled(e) { if (!popup.contains(e.target)) close(); }

  // The next option that can be chosen, from the cursor, in a direction.
  function step(dir) {
    for (let i = cursor + dir; i >= 0 && i < shown.length; i += dir)
      if (choosable(shown[i])) { cursor = i; return; }
  }

  function keys(e) {
    if (e.key === 'Escape') { if (open) { e.preventDefault(); e.stopPropagation(); close(); face.focus(); } return; }
    if (!open) { if (['ArrowDown', 'Enter', ' '].includes(e.key)) { e.preventDefault(); show(); } return; }
    if (e.key === 'ArrowDown')    { e.preventDefault(); step(1); drawList(); }
    else if (e.key === 'ArrowUp') { e.preventDefault(); step(-1); drawList(); }
    else if (e.key === 'Enter')   { e.preventDefault(); if (shown[cursor] && choosable(shown[cursor])) choose(shown[cursor].value); }
    else if (e.key === 'Tab')     { close(); }
  }

  face.addEventListener('click', () => (open ? close() : show()));
  root.addEventListener('keydown', keys);
  search.addEventListener('input', () => { cursor = 0; drawList(); });

  root.setOptions = (next, nextValue) => {
    options  = next;
    reorder();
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

  const entries = () => [...list.querySelectorAll('[role="menuitem"], [role="menuitemradio"]')];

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
      // An item that is one of a set of choices (`checked`) is ticked when it is the one chosen.
      const choice = item.checked !== undefined;
      const inside = [choice ? (item.checked ? icon('check') : h('i')) : item.icon ? icon(item.icon) : h('i'), h('span', item.label),
        item.outside ? icon('arrow-up-right-from-square', 'menu-outside') : null];
      return item.href
        ? h('a', { role: 'menuitem', href: item.href, tabindex: -1, onclick: () => close(),
            ...(item.outside ? { target: '_blank', rel: 'noopener noreferrer' } : {}) }, inside)
        : h('button', { type: 'button', role: choice ? 'menuitemradio' : 'menuitem', tabindex: -1, 'aria-checked': choice ? String(!!item.checked) : null,
            onclick: () => { close(true); item.onclick(); } }, inside);
    }));
    popup.hidden = false;
    btn.setAttribute('aria-expanded', 'true');
    document.addEventListener('mousedown', outside, true);
  }

  function outside(e) { if (!root.contains(e.target)) close(); }

  btn.addEventListener('click', () => (popup.hidden ? open() : close()));

  root.addEventListener('keydown', e => {
    const all = entries(), at = all.indexOf(document.activeElement);
    if (e.key === 'Escape' && !popup.hidden) { e.preventDefault(); e.stopPropagation(); close(true); }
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

//_____________________________________________________________________________
// Tooltips: one box, shared, shown over the page.

const TIP_DELAY = 350;   // ms of hovering before a tooltip shows
let tipBox = null, tipTimer = null, tipOwner = null;

/**
 * Give an element a tooltip: shown after a moment of hovering, or at once
 * while it has the keyboard's focus, and gone when the pointer leaves, a
 * key is pressed or the page scrolls. The element gets the class `has-tip`
 * (a label shows it can be asked about: a dotted underline and the help
 * cursor on hover). Screen readers get the text from the caller, as the
 * description of the control it is about.
 * @return {HTMLElement} the element
 */
export function tip(el, text) {
  if (!text) return el;
  el.classList.add('has-tip');
  el.dataset.tip = text;
  el.addEventListener('mouseenter', () => {
    clearTimeout(tipTimer);
    tipTimer = setTimeout(() => showTip(el), tipBox && !tipBox.hidden ? 0 : TIP_DELAY);
  });
  el.addEventListener('mouseleave', hideTip);
  el.addEventListener('focus', () => showTip(el));
  el.addEventListener('blur', hideTip);
  return el;
}

function showTip(el) {
  if (!el.isConnected || !el.dataset.tip) return;
  if (!tipBox) {
    tipBox = h('div.tooltip', { role: 'tooltip', hidden: true });
    document.body.append(tipBox);
    window.addEventListener('scroll', hideTip, true);
    window.addEventListener('hashchange', hideTip);
    document.addEventListener('keydown', hideTip, true);
    document.addEventListener('mousedown', hideTip, true);
    // The pointer is over something else now, or the element was drawn
    // again (or the page changed) under the pointer: the tooltip goes.
    document.addEventListener('mouseover', e => {
      if (tipOwner && !(tipOwner.isConnected && tipOwner.contains(e.target))) hideTip();
    }, true);
  }
  tipOwner = el;
  tipBox.textContent = el.dataset.tip;
  tipBox.hidden = false;
  // Under the element, its left edges in line, kept in the window; above
  // it when there is no room below.
  const r  = el.getBoundingClientRect(), b = tipBox.getBoundingClientRect();
  const vw = document.documentElement.clientWidth, vh = window.innerHeight;
  const up = r.bottom + 6 + b.height > vh - 4 && r.top - 6 - b.height > 4;
  tipBox.style.left = `${Math.max(4, Math.min(r.left, vw - b.width - 4))}px`;
  tipBox.style.top  = `${up ? r.top - 6 - b.height : r.bottom + 6}px`;
}

function hideTip() {
  clearTimeout(tipTimer);
  tipOwner = null;
  if (tipBox) tipBox.hidden = true;
}
