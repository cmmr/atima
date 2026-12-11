// The stars as data, and the rules they keep (R/stars.R keeps the same on
// the server): a starred plot's page is starred; unstarring a page unstars
// its plots; an area is starred while one of its pages is. Plots are named
// by their page and their tab, "<step>/<type>"; a control's choice (a test,
// method or metric) by the control's name and its id. Pure (no page, no
// imports), so that the tests can run it.

/** No stars. */
export function empty() { return { pages: [], plots: [], choices: [] }; }

/** The server's answer (`/api/stars/list`, `/api/stars/set`) as kept here. */
export function fromServer(x) {
  return {
    pages: [...new Set((x && x.pages) || [])],
    plots: ((x && x.plots) || []).map(p => `${p.page}|${p.plot}`),
    choices: ((x && x.choices) || []).map(c => `${c.param}|${c.choice}`) };
}

export const choiceStarred = (s, param, id) => (s.choices || []).includes(`${param}|${id}`);

/** Star or unstar a control's choice. */
export function setChoice(s, param, id, on) {
  const k = `${param}|${id}`, list = (s.choices || []).filter(x => x !== k);
  return { ...s, choices: on ? [...list, k] : list };
}

/**
 * The options of a list in the order shown: the starred ones first (under
 * "Starred"), then the others, each in its own order; a list with nothing
 * starred is as it was. `starred(option)` says whether one is.
 */
export function starredFirst(options, starred) {
  const on  = options.filter(o => starred(o));
  if (!on.length) return options;
  const off = options.filter(o => !starred(o));
  return [...on.map(o => ({ ...o, group: 'Starred' })), ...off.map(o => ({ ...o, group: o.group || 'Others' }))];
}

/** Plots in tab order, the starred ones first (each kept in its own order). */
export function plotsStarredFirst(s, page, plots) {
  const key = p => `${p.step}/${p.type}`;
  return [...plots.filter(p => plotStarred(s, page, key(p))), ...plots.filter(p => !plotStarred(s, page, key(p)))];
}

export const pageStarred = (s, id) => s.pages.includes(id);
export const plotStarred = (s, page, key) => s.plots.includes(`${page}|${key}`);
export const areaStarred = (s, pages) => pages.some(id => s.pages.includes(id));

/** Star or unstar a page; unstarring it unstars its plots. */
export function setPage(s, id, on) {
  if (on) return pageStarred(s, id) ? s : { ...s, pages: [...s.pages, id] };
  return { ...s, pages: s.pages.filter(p => p !== id), plots: s.plots.filter(k => !k.startsWith(`${id}|`)) };
}

/** Star or unstar a plot; starring it stars its page. */
export function setPlot(s, page, key, on) {
  const k = `${page}|${key}`;
  if (!on) return { ...s, plots: s.plots.filter(x => x !== k) };
  const t = setPage(s, page, true);
  return t.plots.includes(k) ? t : { ...t, plots: [...t.plots, k] };
}

/** Unstar several pages (an area's). */
export function unstarPages(s, ids) {
  return ids.reduce((t, id) => setPage(t, id, false), s);
}

/**
 * The plot a page opens on: the one the address or the user chose (`asked`)
 * if there is one; else the first starred plot, in the order of its tabs,
 * that the page can draw now; else none (the result's first).
 * @param {Array} plots  The page's plots, `{step, type}`, in tab order.
 * @param {function} available  Can the page draw this plot now?
 */
export function openingPlot(s, page, plots, asked = null, available = () => true) {
  if (asked) return asked;
  const starred = (plots || []).find(p => available(p) && plotStarred(s, page, `${p.step}/${p.type}`));
  return starred ? { step: starred.step, type: starred.type } : null;
}
