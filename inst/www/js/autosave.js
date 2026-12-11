// Settings that apply as they change (the Settings tabs): each change goes
// to the working copy at once, one request after another, so that quick
// changes arrive in order; the control it came from shows a quiet tick
// that fades, or what was wrong, which stays until the next change.

import { h, fill, icon } from './dom.js';
import { call } from './api.js';
import * as store from './store.js';

let last = Promise.resolve();

/** Run `fn` after every change asked for before it; resolves to its result. */
export function inTurn(fn) {
  const run = last.then(fn, fn);
  last = run.catch(() => null);
  return run;
}

/**
 * Store the working copy's state as `change(state)` makes it, from the
 * state as it is when the change's turn comes (`inTurn`). Resolves to true
 * when it was stored; throws what the server said.
 */
export function saveState(change) {
  return inTurn(async () => {
    const state = change(structuredClone((store.get('biom') || {}).state || {}));
    await call('/api/project/state', { state });
    return true;
  });
}

/**
 * The note beside a control: `.saved()` a tick and "Saved" that fades,
 * `.failed(message)` the problem, `.clear()`.
 * @return {HTMLElement & {saved(), failed(msg), clear()}}
 */
export function savedNote() {
  const el = h('span.autosave-note', { role: 'status', 'aria-live': 'polite' });
  let timer = null;
  el.saved = (text = 'Saved') => {
    clearTimeout(timer);
    el.className = 'autosave-note ok';
    fill(el, icon('check'), ' ', text);
    timer = setTimeout(() => { el.className = 'autosave-note ok fading'; timer = setTimeout(() => fill(el), 600); }, 1800);
  };
  el.failed = msg => {
    clearTimeout(timer);
    el.className = 'autosave-note error';
    fill(el, icon('triangle-exclamation'), ' ', msg);
  };
  el.clear = () => { clearTimeout(timer); fill(el); el.className = 'autosave-note'; };
  return el;
}

/** The message of an error, for a note. */
export const messageOf = err => String((err && (err.message || err)) || 'This could not be saved.');
