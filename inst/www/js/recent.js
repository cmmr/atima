// The analysis pages visited lately, as tabs under the page on screen, so
// that the user can go back and forth between them. They are kept in this
// browser, in the order they were first opened; each has an "x" to take it
// away. The bar has as many rows as the user chose with its "^" and "v"
// buttons, down to none (only "^" is left). When the tabs do not fit, the
// least recently visited are hidden and "more..." adds a row, as "^" does.

import { h, fill, icon } from './dom.js';
import * as store from './store.js';

const LIST_KEY = 'atima.recent';
const ROWS_KEY = 'atima.recentRows';
const MAX_TABS = 30;    // pages remembered
const MAX_ROWS = 6;

function read(key, fallback) {
  try { const v = JSON.parse(window.localStorage.getItem(key)); return v ?? fallback; } catch { return fallback; }
}

function write(key, value) {
  try { window.localStorage.setItem(key, JSON.stringify(value)); } catch { /* not remembered */ }
}

/** The pages remembered: [{id, seen}], in the order they were first opened. */
function pages() {
  const list = read(LIST_KEY, []);
  return Array.isArray(list) ? list.filter(x => x && typeof x.id === 'string' && Number.isFinite(x.seen)) : [];
}

function rows() {
  const n = Number(read(ROWS_KEY, 1));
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
  const list = pages();
  const at   = list.find(x => x.id === id);
  if (at) at.seen = Date.now(); else list.push({ id, seen: Date.now() });
  // Past the most there can be, the least recently visited go.
  while (list.length > MAX_TABS) {
    const oldest = list.reduce((a, b) => (b.seen < a.seen ? b : a));
    list.splice(list.indexOf(oldest), 1);
  }
  write(LIST_KEY, list);
}


/**
 * The bar of tabs, for the analysis page `current`.
 * @return {{el: HTMLElement, destroy()}}
 */
export function recentBar(current) {

  const tabsBox = h('div.recent-tabs');
  const more    = h('button.link-button.recent-more', { type: 'button', onclick: () => setRows(rows() + 1) }, 'more…');
  const up      = h('button.recent-rows', { type: 'button', onclick: () => setRows(rows() + 1) }, icon('chevron-up'));
  const down    = h('button.recent-rows', { type: 'button', title: 'Fewer rows of recent pages',
    'aria-label': 'Fewer rows of recent pages', onclick: () => setRows(rows() - 1) }, icon('chevron-down'));
  const el      = h('nav.recent-bar', { 'aria-label': 'Recently visited pages' }, tabsBox, h('div.recent-tools', up, down));

  let tabs = [];   // [{id, seen, el}]

  function setRows(n) {
    write(ROWS_KEY, Math.max(0, Math.min(MAX_ROWS, n)));
    layout();
  }

  function remove(id) {
    write(LIST_KEY, pages().filter(x => x.id !== id));
    draw();
  }

  function draw() {
    tabs = pages().map(p => ({ ...p, info: pageInfo(p.id) })).filter(p => p.info).map(p => {
      const on = p.id === current;
      p.el = h('div.recent-tab', { class: on ? 'on' : '', dataset: { id: p.id } },
        h('a.recent-link', { href: `#/page/${p.id}`, title: `${p.info.area}: ${p.info.label}`, 'aria-current': on ? 'page' : null }, p.info.label),
        h('button.recent-x', { type: 'button', title: `Take ${p.info.label} off this bar`, 'aria-label': `Close ${p.info.label}`,
          onclick: () => remove(p.id) }, icon('xmark')));
      return p;
    });
    fill(tabsBox, tabs.map(t => t.el), more);
    layout();
  }

  /** Show what fits in the rows chosen: the most recently visited first. */
  function layout() {
    const n = rows();
    el.classList.toggle('closed', n === 0);
    tabsBox.hidden = n === 0;
    down.hidden = n === 0;
    tabsBox.style.maxHeight = `calc(${n} * var(--recent-row))`;

    for (const t of tabs) t.el.hidden = false;
    more.hidden = true;

    let hidden = 0;
    if (n > 0 && el.isConnected) {
      const over = () => tabsBox.scrollHeight > tabsBox.clientHeight + 1;
      if (over()) {
        more.hidden = false;
        // The least recently visited first; the page on screen stays.
        const byAge = tabs.filter(t => t.id !== current).sort((a, b) => a.seen - b.seen);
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

  draw();

  return {
    el,
    destroy() { watcher.disconnect(); window.removeEventListener('storage', others); },
  };
}
