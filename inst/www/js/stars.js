// Stars: the analysis pages and plots the user keeps at hand (R/stars.R).
// A page's star is in the navigation, beside its link: outlined while the
// pointer or the keyboard is on the line, filled once starred. An area's
// star is filled while it has a starred page, and unstars them all. A
// plot's star is beside the page's bookmark and download buttons, and a
// starred plot has a star on its tab instead of the chart; a page opens on
// its first starred plot, unless the address names one.
//
// The stars are the user's, in every project, kept on the server: a change
// shows at once and is put back if the server refuses it.

import { call } from './api.js';
import { showError } from './widgets.js';
import * as store from './store.js';
import * as K from './stars-model.js';

/** Fetch the user's stars (at the start, and after signing in). */
export async function loadStars() {
  try { store.set('stars', K.fromServer(await call('/api/stars/list'))); }
  catch (err) { /* no stars shown: nothing else depends on them */ }
}

const now = () => store.get('stars') || K.empty();

export const pageStarred = id => K.pageStarred(now(), id);
export const plotStarred = (page, key) => K.plotStarred(now(), page, key);
export const areaStarred = pages => K.areaStarred(now(), pages);

/** Change the stars: at once on screen, then on the server; back if it refuses. */
async function change(next, body) {
  const before = now();
  store.set('stars', next);
  try { store.set('stars', K.fromServer(await call('/api/stars/set', body))); }
  catch (err) { store.set('stars', before); showError(err); }
}

export function togglePage(id) {
  const on = !pageStarred(id);
  return change(K.setPage(now(), id, on), { page: id, on });
}

export function togglePlot(page, key) {
  const on = !plotStarred(page, key);
  return change(K.setPlot(now(), page, key, on), { page, plot: key, on });
}

/** Unstar every page of an area (its star only shows that it has some). */
export function unstarArea(area, pages) {
  return change(K.unstarPages(now(), pages), { area, on: false });
}
