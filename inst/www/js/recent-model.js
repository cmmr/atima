// The bar of recent pages as data (`js/recent.js` draws it): a list of
// tabs, in the order they were first opened, each `{id, plot, label, seen}`:
// a page (`plot` null), or a starred plot of a page ("<step>/<type>", with
// its tab's `label`), when it was last seen. A page with a starred plot in
// the bar has no tab of its own: its starred plots stand for it, one tab
// each. Pure (no page, no imports), so that the tests can run it.

/** The list as kept, with what is not a tab left out. */
export function clean(list) {
  return Array.isArray(list) ? list.filter(x => x && typeof x.id === 'string' && Number.isFinite(x.seen) &&
    (x.plot === null || x.plot === undefined || typeof x.plot === 'string')).map(x => ({ ...x, plot: x.plot || null })) : [];
}

const hasPlots = (list, id) => list.some(x => x.id === id && x.plot);

/**
 * A page was opened (`plot` null), or shows a plot. A starred plot has a
 * tab of its own, which takes the place of its page's tab; any other plot,
 * or the page itself, counts for the page's tab, unless the page has
 * starred plots in the bar, which stand for it.
 * @param {boolean} starred  Is the plot starred?
 */
export function visit(list, id, now, plot = null, label = null, starred = false) {
  const out = list.map(x => ({ ...x }));
  if (plot && starred) {
    const at = out.find(x => x.id === id && x.plot === plot);
    if (at) { at.seen = now; if (label) at.label = label; return out; }
    const page = out.findIndex(x => x.id === id && !x.plot);
    const tab  = { id, plot, label, seen: now };
    if (page >= 0) out[page] = tab; else out.push(tab);
    return out;
  }
  if (hasPlots(out, id)) return out;
  const at = out.find(x => x.id === id && !x.plot);
  if (at) at.seen = now; else out.push({ id, plot: null, label: null, seen: now });
  return out;
}

/**
 * The tabs of plots that are no longer starred go; a page left with none
 * of its plots gets its own tab back, where its first one was. A page's
 * tab beside its plots' goes too.
 * @param {function(string, string): boolean} starred  Is a page's plot starred?
 */
export function reconcile(list, starred) {
  const kept = list.filter(x => !x.plot || starred(x.id, x.plot));
  const out  = [];
  for (const x of list) {
    if (x.plot && starred(x.id, x.plot)) { out.push(x); continue; }
    if (hasPlots(kept, x.id) || out.some(y => y.id === x.id && !y.plot)) continue;
    out.push({ id: x.id, plot: null, label: null, seen: x.seen });
  }
  return out;
}

/** Take a tab away: a page's, or a starred plot's. */
export function remove(list, id, plot = null) {
  return list.filter(x => !(x.id === id && (x.plot || null) === (plot || null)));
}

/** At most `max` tabs: past it, the least recently seen go. */
export function trim(list, max) {
  const out = [...list];
  while (out.length > max) {
    const oldest = out.reduce((a, b) => (b.seen < a.seen ? b : a));
    out.splice(out.indexOf(oldest), 1);
  }
  return out;
}

/**
 * The plot a page shows when it opens, as the user last viewed it there
 * ("<step>/<type>" in `last`, by page), as `{step, type}`; null for none.
 */
export function lastPlotOf(last, id) {
  const key = last && typeof last === 'object' ? last[id] : null;
  if (typeof key !== 'string' || !/^[^/]+\/[^/]+$/.test(key)) return null;
  const [step, type] = key.split('/');
  return { step, type };
}
