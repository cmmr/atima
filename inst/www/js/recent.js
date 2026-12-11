// The analysis pages visited lately, as tabs under the page on screen, so
// that the user can go back and forth between them; and the starred plots
// seen lately, a tab each, with a star, in place of their page's tab
// (`recent-model.js` keeps the rules). They are kept in this browser, in
// the order they were first opened; each has an "x" to take it away. A
// page also remembers the plot last viewed on it, and opens on it. The bar
// has as many rows as the user chose with its "^" and "v" buttons, down to
// none (only "^" is left). When the tabs do not fit, the least recently
// visited are hidden and "more..." adds a row, as "^" does.

import { h, fill, icon } from './dom.js';
import * as store from './store.js';
import { getPref, setPref } from './prefs.js';
import * as R from './recent-model.js';
import { plotStarred } from './stars.js';

const LIST_KEY = 'atima.recent';
// The rows shown and the plot last viewed on each page are preferences of
// the person's (js/prefs.js); the list of tabs is this browser's.
const ROWS_KEY = 'recent_rows';
const PLOT_KEY = 'last_plot';
const MAX_TABS = 30;    // tabs remembered
const MAX_ROWS = 6;
// Said to this tab's bars when the list changes here (another browser tab
// says so with a storage event).
const CHANGED  = 'atima-recent';

function read(key, fallback) {
  try { const v = JSON.parse(window.localStorage.getItem(key)); return v ?? fallback; } catch { return fallback; }
}

function write(key, value) {
  try { window.localStorage.setItem(key, JSON.stringify(value)); } catch { /* not remembered */ }
}

/** The tabs remembered, the plots no longer starred put back as their pages. */
function tabs() {
  return R.reconcile(R.clean(read(LIST_KEY, [])), (id, plot) => plotStarred(id, plot));
}

function save(list) {
  write(LIST_KEY, R.trim(list, MAX_TABS));
  window.dispatchEvent(new Event(CHANGED));
}

function rows() {
  const n = Number(getPref(ROWS_KEY, 1));
  return Number.isInteger(n) ? Math.max(0, Math.min(MAX_ROWS, n)) : 1;
}

/** The analysis page with this id, from the schema, if it is one that is built. */
function pageInfo(id) {
  for (const area of (store.get('schema') || {}).areas || [])
    for (const page of area.pages || [])
      if (page.id === id && page.built) return { label: page.label, area: area.label };
  return null;
}

/** An analysis page was opened: it is the most recently visited. */
export function visited(id) {
  if (!pageInfo(id)) return;
  save(R.visit(tabs(), id, Date.now()));
}

/**
 * A page shows a plot ("<step>/<type>", named `label` on its tab): the
 * page opens on it next time; a starred one has its own tab in the bar.
 */
export function viewedPlot(id, plot, label) {
  if (!pageInfo(id)) return;
  setPref(PLOT_KEY, { ...(getPref(PLOT_KEY, {}) || {}), [id]: plot });
  save(R.visit(tabs(), id, Date.now(), plot, label, plotStarred(id, plot)));
}

/** The plot last viewed on a page, `{step, type}`, or null. */
export function lastPlot(id) { return R.lastPlotOf(getPref(PLOT_KEY, {}) || {}, id); }

/**
 * Open a page on a plot: the page's settings in this tab and the plot it
 * opens on next say so, then the page is shown.
 */
function openOn(id, plot) {
  const [step, type] = plot.split('/');
  setPref(PLOT_KEY, { ...(getPref(PLOT_KEY, {}) || {}), [id]: plot });
  const pages = store.get('pages');
  store.set('pages', { ...pages, [id]: { ...(pages[id] || {}), plot: { step, type } } });
}


/**
 * The bar of tabs, for the analysis page `current`.
 * @param {object} opts  `plot()`: the plot shown ("<step>/<type>"), and
 *   `choose(plot)`: show another of the page's plots (a starred plot's tab
 *   of the page on screen).
 * @return {{el: HTMLElement, destroy()}}
 */
export function recentBar(current, { plot = () => null, choose = () => {} } = {}) {

  const tabsBox = h('div.recent-tabs');
  const more    = h('button.link-button.recent-more', { type: 'button', onclick: () => setRows(rows() + 1) }, 'more\u2026');
  const up      = h('button.recent-rows', { type: 'button', onclick: () => setRows(rows() + 1) }, icon('chevron-up'));
  const down    = h('button.recent-rows', { type: 'button', title: 'Fewer rows of recent pages',
    'aria-label': 'Fewer rows of recent pages', onclick: () => setRows(rows() - 1) }, icon('chevron-down'));
  const el      = h('nav.recent-bar', { 'aria-label': 'Recently visited pages' }, tabsBox, h('div.recent-tools', up, down));

  let shown = [];   // [{id, plot, seen, el}]

  function setRows(n) {
    setPref(ROWS_KEY, Math.max(0, Math.min(MAX_ROWS, n)));
    layout();
  }

  function draw() {
    const here = plot();
    shown = tabs().map(t => ({ ...t, info: pageInfo(t.id) })).filter(t => t.info).map(t => {
      const on    = t.id === current && (!t.plot || t.plot === here);
      const name  = t.plot ? `${t.info.label}: ${t.label || t.plot}` : t.info.label;
      const title = t.plot ? `${t.info.area}: ${t.info.label}, its starred plot ${t.label || t.plot}` : `${t.info.area}: ${t.info.label}`;
      const link  = h('a.recent-link', { href: `#/page/${t.id}`, title, 'aria-current': on ? 'page' : null,
        onclick: e => {
          if (!t.plot) return;
          if (t.id === current) { e.preventDefault(); choose(t.plot); return; }
          openOn(t.id, t.plot);
        } }, t.plot ? [icon('star', 'recent-star'), ' '] : null, h('span', name));
      t.el = h('div.recent-tab', { class: [on ? 'on' : '', t.plot ? 'plot' : ''].join(' ').trim(), dataset: { id: t.id, plot: t.plot || '' } },
        link,
        h('button.recent-x', { type: 'button', title: `Take ${name} off this bar`, 'aria-label': `Close ${name}`,
          onclick: () => save(R.remove(tabs(), t.id, t.plot)) }, icon('xmark')));
      return t;
    });
    fill(tabsBox, shown.map(t => t.el), more);
    layout();
  }

  /** Show what fits in the rows chosen: the most recently visited first. */
  function layout() {
    const n = rows();
    el.classList.toggle('closed', n === 0);
    tabsBox.hidden = n === 0;
    down.hidden = n === 0;
    tabsBox.style.maxHeight = `calc(${n} * var(--recent-row))`;

    for (const t of shown) t.el.hidden = false;
    more.hidden = true;

    let hidden = 0;
    if (n > 0 && el.isConnected) {
      const over = () => tabsBox.scrollHeight > tabsBox.clientHeight + 1;
      if (over()) {
        more.hidden = false;
        // The least recently visited first; the page on screen stays.
        const byAge = shown.filter(t => !t.el.classList.contains('on')).sort((a, b) => a.seen - b.seen);
        for (const t of byAge) {
          if (!over()) break;
          t.el.hidden = true;
          hidden++;
        }
      }
      more.hidden = hidden === 0;
      more.title = `${hidden} more recent page${hidden === 1 ? '' : 's'}: show another row`;
    }

    const room = n === 0 || (hidden > 0 && n < MAX_ROWS);
    up.disabled = !room;
    up.title = n === 0 ? 'Show the recently visited pages' : room ? 'More rows of recent pages' : 'Every recent page is shown';
    up.setAttribute('aria-label', up.title);
  }

  const watcher = new ResizeObserver(() => layout());
  watcher.observe(el);
  const others = e => { if (e.key === LIST_KEY || e.key === ROWS_KEY) draw(); };
  window.addEventListener('storage', others);
  window.addEventListener(CHANGED, draw);
  // A plot starred or unstarred: its tab comes, or its page's comes back.
  const offStars = store.on('stars', draw);

  draw();

  return {
    el,
    destroy() { watcher.disconnect(); window.removeEventListener('storage', others); window.removeEventListener(CHANGED, draw); offStars(); },
  };
}
