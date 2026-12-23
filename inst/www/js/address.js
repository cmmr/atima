// The part of the address after #: which page is on screen and, for an
// analysis page, the settings its result was made with, so that a reload
// or a bookmark comes back to the same result:
//
//   #/page/ordination              the page and its argument
//   #/page/ordination/eyJ2Ijp7...  and the page's settings
//
// The settings are JSON, written in the letters an address may hold
// (base64url). This file is pure (no page, no imports), so the tests can
// run it.

const LETTERS = 'ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_';

// The settings in an address are no longer than this. Longer ones (very
// many samples or features chosen by hand) are left out, and the address
// then names the page alone.
export const STATE_MAX = 6000;

/** Text as base64url. */
function toLetters(text) {
  // One character per byte of the text's UTF-8.
  const bytes = unescape(encodeURIComponent(text));
  let out = '';
  for (let i = 0; i < bytes.length; i += 3) {
    const a = bytes.charCodeAt(i), b = bytes.charCodeAt(i + 1), c = bytes.charCodeAt(i + 2);
    out += LETTERS[a >> 2] + LETTERS[(a & 3) << 4 | (b || 0) >> 4];
    if (i + 1 < bytes.length) out += LETTERS[(b & 15) << 2 | (c || 0) >> 6];
    if (i + 2 < bytes.length) out += LETTERS[c & 63];
  }
  return out;
}

/** base64url back to text. Throws on what is not. */
function fromLetters(letters) {
  let bytes = '';
  for (let i = 0; i < letters.length; i += 4) {
    const n = [0, 1, 2, 3].map(k => (i + k < letters.length ? LETTERS.indexOf(letters[i + k]) : 0));
    if (n.includes(-1)) throw new Error('not base64url');
    bytes += String.fromCharCode(n[0] << 2 | n[1] >> 4);
    if (i + 2 < letters.length) bytes += String.fromCharCode((n[1] & 15) << 4 | n[2] >> 2);
    if (i + 3 < letters.length) bytes += String.fromCharCode((n[2] & 3) << 6 | n[3]);
  }
  return decodeURIComponent(escape(bytes));
}

/**
 * A page's settings as they go into the address.
 * @param {object} state  `{v, o, p, q, r, b, f}`: the steps' values, the optional
 *   steps switched on or off, the plot on screen, the plots' values, a
 *   preparation for this page only, the second project borrowed, by its
 *   number (which opens nothing), and what the page is split by. Whatever is
 *   empty is left out.
 * @return {string} '' when there is nothing to keep, or too much.
 */
export function encodeState(state) {
  const kept = {};
  for (const [key, value] of Object.entries(state || {})) {
    if (value === undefined || value === null) continue;
    if (typeof value === 'object' && !Array.isArray(value) && JSON.stringify(value) === '{}') continue;
    kept[key] = value;
  }
  if (Object.keys(kept).length === 0) return '';
  const text = toLetters(JSON.stringify(kept));
  return text.length > STATE_MAX ? '' : text;
}

/**
 * The settings in an address, or null when it has none or they cannot be
 * read (a link cut short, or written by hand).
 */
export function decodeState(text) {
  if (typeof text !== 'string' || text === '' || text.length > STATE_MAX) return null;
  try {
    const state = JSON.parse(fromLetters(text));
    return state !== null && typeof state === 'object' && !Array.isArray(state) ? state : null;
  } catch { return null; }
}

/**
 * Settings read from an address, in the shapes the rest of the app counts
 * on. An address can be written by anyone, so whatever is not of the
 * right shape is dropped here; whether a value suits the page and the open
 * project is for `schema.js` (`prune()`) and, in the end, the server to say.
 *
 * @return {{values, on, plot, plotValues, preparation, second, size, split}}  `values`: {step:
 *   {control: value}}; `on`: {step: boolean}; `plot`: {step, type} or null;
 *   `plotValues`: {"step/type": {control: value}}; `preparation`: an object
 *   or null; `second`: {project}, a project's number, or null; `split`: {by,
 *   adjust, level}, or null.
 */
export function cleanState(state) {

  const isObject = x => x !== null && typeof x === 'object' && !Array.isArray(x);
  const entries  = x => (isObject(x) ? Object.entries(x) : []);
  const source   = isObject(state) ? state : {};
  const word     = x => typeof x === 'string' && /^[A-Za-z0-9_.]{1,40}$/.test(x);

  const nested = x => Object.fromEntries(entries(x).filter(([, v]) => isObject(v)).map(([k, v]) => [k, { ...v }]));

  const on = {};
  for (const [step, value] of entries(source.o)) if (typeof value === 'boolean') on[step] = value;

  const p    = isObject(source.p) ? source.p : {};
  const plot = word(p.step) && word(p.type) ? { step: p.step, type: p.type } : null;

  // The plot's size set by hand (`js/plot-size.js`): CSS pixels and zoom.
  const s    = isObject(source.s) ? source.s : {};
  const num  = (x, lo, hi) => typeof x === 'number' && Number.isFinite(x) && x >= lo && x <= hi;
  const size = num(s.w, 150, 4000) && num(s.h, 150, 4000) && (s.z === undefined || num(s.z, 0.25, 4))
    ? { w: Math.round(s.w), h: Math.round(s.h), z: s.z === undefined ? 1 : s.z } : null;

  return {
    values:      nested(source.v),
    on,
    plot,
    plotValues:  Object.fromEntries(Object.entries(nested(source.q)).filter(([k]) => /^[A-Za-z0-9_.]+\/[A-Za-z0-9_.]+$/.test(k))),
    preparation: isObject(source.r) ? source.r : null,
    second:      Number.isInteger(source.b) && source.b > 0 ? { project: source.b } : null,
    size,
    split:       cleanSplit(source.f) };
}

/** A split as it is kept (`splitOf()` in `schema.js`), or null for what is not one. */
function cleanSplit(x) {
  const text = v => typeof v === 'string' && v.length > 0 && v.length <= 300;
  if (x === null || typeof x !== 'object' || Array.isArray(x) || !text(x.by)) return null;
  return { by: x.by, ...(x.adjust === 'level' ? { adjust: 'level' } : {}), ...(text(x.level) ? { level: x.level } : {}) };
}

/** "#/page/ordination/eyJ..." -> {page, arg, state}; state is still text. */
export function parseHash(hash) {
  const [, page = 'home', arg = null, state = null] = (hash || '#/home').split('/');
  let name = arg;
  try { name = arg ? decodeURIComponent(arg) : null; } catch { /* as it is */ }
  return { page: page || 'home', arg: name, state: state || null };
}

/** The address of a page; with `state`, with its settings. */
export function buildHash(page, arg = null, state = '') {
  return '#/' + [page, arg === null ? null : encodeURIComponent(arg), state || null].filter(part => part !== null).join('/');
}

/**
 * A page's settings (`cleanState()`'s shape) as they are kept: in the
 * address, and as a guided workflow's progress (`{v, o, p, q, r}`, `b`
 * with a second project, and `f` with a split).
 */
export function storedState(st) {
  const s = st || {};
  return { v: s.values || {}, o: s.on || {}, p: s.plot || null, q: s.plotValues || {}, r: s.preparation || null,
    ...(s.second && s.second.project ? { b: s.second.project } : {}),
    ...(s.split && s.split.by ? { f: s.split } : {}) };
}

/**
 * Settings in one form that does not depend on the order of their keys,
 * with what is empty left out: for telling whether two sets of settings are
 * the same.
 */
export function canonical(x) {
  if (Array.isArray(x)) return x.map(canonical);
  if (x === null || typeof x !== 'object') return x;
  const out = {};
  for (const key of Object.keys(x).sort()) {
    const v = canonical(x[key]);
    if (v === null || v === undefined) continue;
    if (typeof v === 'object' && !Array.isArray(v) && Object.keys(v).length === 0) continue;
    out[key] = v;
  }
  return out;
}

/** Are two pages' settings (`cleanState()`'s shape) the same? */
export function sameState(a, b) {
  return JSON.stringify(canonical(storedState(a))) === JSON.stringify(canonical(storedState(b)));
}
