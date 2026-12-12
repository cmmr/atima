// A person's preferences (R/prefs.R): kept with their account, a guest's
// too, and sent with the session (`PREFS`, the store's `prefs`), so that a
// new session, on any browser, starts with them. This browser keeps a copy
// (`atima.prefs`): a preference the account does not have yet is given to
// it once from there (as after signing in for the first time); one it has
// wins. A change is kept here at once and sent a moment later; a failed
// send keeps the value here and is tried again, quietly.
//
// Kept: plot_size (every plot's size set by hand), download (a figure's
// format and resolution), ask_roles (a page's choice for a role),
// plot_about (how much of a figure's description shows), report_tried,
// export (the export chosen last), last_plot (the plot last viewed on each
// page), recent_rows (rows of recent pages). legacy_offer ("Don't ask
// again" to the import offered at sign-in) is the account's alone: it is
// set with the server directly (pages/legacy.js), not kept here.

import { call } from './api.js';
import * as store from './store.js';

const LOCAL_KEY = 'atima.prefs';
const SEND_MS   = 600;
const RETRY_MS  = 30000;

function local() {
  try { const v = JSON.parse(window.localStorage.getItem(LOCAL_KEY)); return v && typeof v === 'object' ? v : {}; } catch { return {}; }
}

function keepLocal(key, value) {
  try {
    const all = local();
    if (value === null || value === undefined) delete all[key]; else all[key] = value;
    window.localStorage.setItem(LOCAL_KEY, JSON.stringify(all));
  } catch { /* no storage: the account keeps it */ }
}

const has = (obj, key) => !!obj && Object.prototype.hasOwnProperty.call(obj, key);

/** A preference: the account's, else this browser's, else `fallback`. */
export function getPref(key, fallback = null) {
  const server = store.get('prefs');
  if (has(server, key)) return server[key];
  const mine = local();
  return has(mine, key) ? mine[key] : fallback;
}

// Sends waiting, by key: the newest value of each, sent after a moment.
const waiting = new Map();
let timer = null;

function sendSoon(ms = SEND_MS) {
  clearTimeout(timer);
  timer = setTimeout(flush, ms);
}

async function flush() {
  timer = null;
  for (const [key, value] of [...waiting]) {
    try {
      await call('/api/prefs/set', { key, value });
      if (waiting.get(key) === value) waiting.delete(key);
    }
    catch (err) {
      // Refused (a value the server does not take): dropped. Otherwise (no
      // connection, a server restarting) tried again later.
      if (err && err.status === 400) waiting.delete(key);
      else { sendSoon(RETRY_MS); return; }
    }
  }
}

/** Keep a preference (`null` takes it away): here at once, with the account a moment later. */
export function setPref(key, value) {
  const v = value === undefined ? null : value;
  const server = store.get('prefs');
  if (server && typeof server === 'object') { if (v === null) delete server[key]; else server[key] = v; }
  keepLocal(key, v);
  waiting.set(key, v);
  sendSoon();
}

// A session's preferences arrived: the account's win here too, and what
// only this browser has is given to the account, once.
store.on('prefs', prefs => {
  if (!prefs || typeof prefs !== 'object') return;
  const mine = local();
  for (const [key, value] of Object.entries(mine))
    if (!has(prefs, key) && value !== null) { prefs[key] = value; waiting.set(key, value); }
  for (const [key, value] of Object.entries(prefs)) keepLocal(key, value);
  if (waiting.size) sendSoon();
});
