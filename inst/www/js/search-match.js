// Searching the index of what the analysis pages offer (R/search.R): the
// matching and the ranking, and where a result leads. Pure (no page, no
// imports), so that the tests can run it; the search box is `search.js`.
//
// A query and the names it is matched against are compared without case,
// punctuation, underscores and hyphens: "bray curtis", "Bray-Curtis" and
// "bray_curtis" are the same, and "braycurtis" matches them too. A name
// matches exactly, at its start, at the start of one of its words, or
// anywhere; the line that says what a method is for ("ALDEx2-style") is
// searched last; a query of four letters or more also matches a word one
// letter off. Pages and methods come before deeper options.

/** Lower case, letters and digits only, words split by one space. */
export function normalize(text) {
  return String(text ?? '').toLowerCase().normalize('NFKD').replace(/[̀-ͯ]/g, '')
    .replace(/[^a-z0-9]+/g, ' ').trim();
}

/** `normalize()` without the spaces. */
export function compact(text) { return normalize(text).replace(/ /g, ''); }

// What each kind of entry is called on its badge, and how far up it comes.
export const KINDS = {
  page:     { badge: 'Page',     weight: 8 },
  method:   { badge: 'Method',   weight: 6 },
  metric:   { badge: 'Metric',   weight: 6 },
  plot:     { badge: 'Plot',     weight: 5 },
  function: { badge: 'Function', weight: 3 },
  option:   { badge: 'Option',   weight: 0 } };

/**
 * The index's entries, ready to search: each with the names it is matched
 * against, normalized once.
 * @param {Array} entries   As the server sends them.
 * @param {function} plotLabel  A plot type's name for its tab (`schema.js`).
 */
export function prepare(entries, plotLabel = t => t) {
  return (entries || []).map(e => {
    const label = e.kind === 'plot' ? plotLabel(e.id, e.plot && e.plot.kind) : e.label;
    const names = [label, e.id, ...(e.also || [])].filter(Boolean);
    // Other names (mieco's aliases: "aldex", "adonis"), matched as names are.
    const aliases = (e.aliases || []).filter(Boolean);
    return { ...e, label,
      _names: [...names.map(n => ({ norm: normalize(n), flat: compact(n) })),
               ...aliases.map(n => ({ norm: normalize(n), flat: compact(n), alias: n }))],
      _about: normalize(e.about || '') };
  });
}

/** Is `a` at most one edit (a letter changed, added, dropped or two swapped) from `b`? */
export function oneOff(a, b) {
  if (a === b) return true;
  const la = a.length, lb = b.length;
  if (Math.abs(la - lb) > 1) return false;
  let i = 0;
  while (i < la && i < lb && a[i] === b[i]) i++;
  if (la === lb) return a.slice(i + 1) === b.slice(i + 1) ||
    (a[i] === b[i + 1] && a[i + 1] === b[i] && a.slice(i + 2) === b.slice(i + 2));
  return la > lb ? a.slice(i + 1) === b.slice(i) : a.slice(i) === b.slice(i + 1);
}

/** How well one of an entry's names matches a query (`normalize()`d): 0 for none. */
export function nameScore(e, q) {
  const flat = q.replace(/ /g, '');
  let best = 0;
  for (const n of e._names) {
    if (n.norm === q || n.flat === flat) best = Math.max(best, 100);
    else if (n.flat.startsWith(flat)) best = Math.max(best, 80);
    else if ((' ' + n.norm).includes(' ' + q)) best = Math.max(best, 60);
    else if (n.flat.includes(flat)) best = Math.max(best, 40);
    else if (flat.length >= 4 && oneOff(n.flat, flat)) best = Math.max(best, 30);
    else if (flat.length >= 4 && n.norm.split(' ').some(w => w.length >= 3 && oneOff(w, flat))) best = Math.max(best, 25);
  }
  return best;
}

/**
 * The alias that matched a query, when the entry's own names did not:
 * shown in its row, so that the user sees why ("aldex -> Dirichlet-
 * multinomial t-test"). Null otherwise.
 */
export function matchedAlias(e, q) {
  const own = nameScore({ _names: e._names.filter(n => !n.alias) }, q);
  let best = 0, which = null;
  for (const n of e._names.filter(n => n.alias)) {
    const s = nameScore({ _names: [n] }, q);
    if (s > best) { best = s; which = n.alias; }
  }
  return best > 0 && own === 0 ? which : null;
}

/** Does the line that says what a method is for have a word that starts with the query? */
export function aboutMatches(e, q) { return !!e._about && (' ' + e._about).includes(' ' + q); }

/**
 * How well one entry matches a query (`normalize()`d): 0 for not at all.
 * Its names first; what it is for last. Pages and methods come first among
 * equals, and the controls shown before those under "More options".
 */
export function score(e, q) {
  if (!q) return 0;
  const best = nameScore(e, q) || (aboutMatches(e, q) ? 20 : 0);
  if (!best) return 0;
  return best + (KINDS[e.kind] || KINDS.option).weight + (e.tier === 'more' ? 0 : 1);
}

/**
 * Where an entry leads, in words: its area and page, then the control
 * ("Differential abundance › Test › Test"), the plot or the step.
 */
export function where(e) {
  if (e.kind === 'page') return e.area_label || 'Page';
  const page = e.area_label ? `${e.area_label} › ${e.page_label}` : e.page_label;
  if (e.kind === 'plot') return `${page} › Plot`;
  if (e.kind === 'function') return `${page} › ${e.step_title}`;
  return `${page} › ${e.plot ? 'Plot › ' : ''}${e.param_label}`;
}

/**
 * The best matches of a query, best first: no more than `max`, and one row
 * per place (the same thing on several pages is a row for each page).
 */
export function search(index, query, max = 10) {
  const q = normalize(query);
  if (!q) return [];
  const hits = [];
  for (const e of index) {
    const s = score(e, q);
    // Found by what the method is for, not by its name, or by another of
    // its names: the row says so.
    if (!s) continue;
    const alias = matchedAlias(e, q);
    hits.push({ e: !nameScore(e, q) ? { ...e, via: e.about } : alias ? { ...e, alias } : e, s });
  }
  hits.sort((a, b) => b.s - a.s || a.e.label.length - b.e.label.length || a.e.label.localeCompare(b.e.label));
  // One thing on many pages does not crowd out another that matches as
  // well ("unifrac": weighted and unweighted): each gets no more than
  // `share` rows while another matches as well; a better match keeps all
  // of its pages ("shannon").
  const best = new Map();
  for (const { e, s } of hits) if (!best.has(e.label)) best.set(e.label, s);
  const share = Math.ceil(max / 2);
  const crowded = label => [...best].some(([other, s]) => other !== label && s >= best.get(label));
  const seen = new Set(), count = new Map(), out = [];
  for (const { e } of hits) {
    const key = [e.page, e.step, e.param, e.value, e.plot && e.plot.type, e.kind].join('|');
    if (seen.has(key)) continue;
    const n = count.get(e.label) || 0;
    if (n >= share && crowded(e.label)) continue;
    seen.add(key);
    count.set(e.label, n + 1);
    out.push(e);
    if (out.length >= max) break;
  }
  return out;
}

/**
 * Where in a label the query is, for highlighting it: `[start, end]`, or
 * null. Letters and digits are matched; what lies between them in the
 * label (a hyphen, a space) is taken in.
 */
export function highlight(label, query) {
  const want = compact(query);
  if (!want) return null;
  const text = String(label);
  for (let start = 0; start < text.length; start++) {
    let k = 0, i = start;
    if (!/[a-z0-9]/i.test(text[start])) continue;
    while (i < text.length && k < want.length) {
      const c = text[i].toLowerCase();
      if (/[a-z0-9]/.test(c)) { if (c !== want[k]) break; k++; }
      i++;
    }
    if (k === want.length) return [start, i];
  }
  return null;
}

/**
 * The settings an entry's page opens with, in the shape the address
 * keeps them (`address.js`, `storedState()`): the value in its control,
 * the method it belongs to, its step switched on, its plot on screen.
 */
export function destination(e) {
  const st = { v: {}, o: {}, p: null, q: {} };
  const step = e.plot ? e.plot.step : e.step;
  if (e.method) st.v[step] = { [e.method.param]: e.method.value };
  if (e.on && step) st.o[step] = true;
  if (e.plot) st.p = { step: e.plot.step, type: e.plot.type };
  if (e.param && e.value !== undefined) {
    const value = e.multiple ? [e.value] : e.value;
    if (e.plot) st.q[`${e.plot.step}/${e.plot.type}`] = { [e.param]: value };
    else st.v[e.step] = { ...(st.v[e.step] || {}), [e.param]: value };
  }
  return st;
}
