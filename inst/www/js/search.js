// The search box above the navigation: what the analysis pages offer
// (pages, methods, metrics, other options, plots and mieco's functions),
// searched as the user types (`search-match.js`), from an index the server
// makes from the pages and mieco's schema (`/api/search/index`, R/search.R).
//
// A result opens its page with the thing chosen, through the page's
// address as a bookmark does (so the page checks the settings as it checks
// any: what does not suit the project is said there), and lights its
// control up for a moment, as "Show me" does.
//
// The keyboard: "/" or Ctrl+K (Cmd+K) goes to the box, opening the
// navigation when it is folded away; up and down move through the results,
// Enter opens one, Escape closes the list and then clears the box. The box
// is an ARIA combobox and the list its listbox.

import { h, fill, icon, debounce, newId } from './dom.js';
import { call } from './api.js';
import { plotLabel } from './schema.js';
import { buildHash, encodeState } from './address.js';
import * as M from './search-match.js';

let index = null;      // the entries, prepared, once loaded
let loading = null;    // the request for them

/** The index: asked for once, and kept. */
export function loadIndex() {
  if (index) return Promise.resolve(index);
  if (!loading) loading = call('/api/search/index')
    .then(r => { index = M.prepare(r.entries, plotLabel); return index; })
    .catch(err => { loading = null; throw err; });
  return loading;
}

/**
 * Put the box into `holder`. `openNav()` opens the navigation when it is
 * folded away, so that the box can be seen.
 */
export function startSearch(holder, { openNav = () => {}, onGo = () => {} } = {}) {

  const listId = newId('search-list');
  const input  = h('input.search-input', { type: 'search', placeholder: 'Search methods...', autocomplete: 'off', spellcheck: false,
    role: 'combobox', 'aria-expanded': 'false', 'aria-controls': listId, 'aria-autocomplete': 'list',
    'aria-label': 'Search the analysis pages: methods, metrics, plots and functions', title: 'Search (/ or Ctrl+K)' });
  const list   = h('ul.search-list', { id: listId, role: 'listbox', 'aria-label': 'Matches', hidden: true });
  fill(holder, h('div.search', icon('magnifying-glass', 'search-icon'), input, h('kbd.search-key', { 'aria-hidden': 'true' }, '/')), list);

  let results = [], cursor = -1;

  function close() {
    list.hidden = true;
    input.setAttribute('aria-expanded', 'false');
    input.removeAttribute('aria-activedescendant');
  }

  /**
   * The list goes over the page, under the box: as wide as its longest row
   * (its badge included), at least as wide as the box, and at most 420
   * pixels (or the window's width), beyond which a row is cut short.
   */
  function place() {
    const r = input.getBoundingClientRect();
    const most = Math.max(r.width, Math.min(420, document.documentElement.clientWidth - r.left - 8));
    Object.assign(list.style, { left: `${r.left}px`, top: `${r.bottom + 4}px`, width: 'max-content',
      minWidth: `${r.width}px`, maxWidth: `${most}px`, maxHeight: `${Math.max(160, window.innerHeight - r.bottom - 16)}px` });
  }

  function marked(label, query) {
    const at = M.highlight(label, query);
    if (!at) return label;
    return [label.slice(0, at[0]), h('mark', label.slice(at[0], at[1])), label.slice(at[1])];
  }

  function draw(message = null) {
    const q = input.value;
    place();
    list.hidden = false;
    input.setAttribute('aria-expanded', 'true');
    if (message) { fill(list, h('li.search-none', { role: 'presentation' }, message)); return; }
    if (!results.length) { fill(list, h('li.search-none', { role: 'presentation' }, `No matches for "${q.trim()}".`)); return; }
    fill(list, results.map((e, i) => {
      const kind = M.KINDS[e.kind] || M.KINDS.option;
      return h('li.search-item', {
        id: `${listId}-${i}`, role: 'option', 'aria-selected': String(i === cursor), class: i === cursor ? 'cursor' : '',
        onmousedown: ev => { ev.preventDefault(); choose(e); },
        onmousemove: () => { if (cursor !== i) { cursor = i; mark(); } } },
        h('span.search-main', h('span.search-label', e.alias ? h('span.search-alias', marked(e.alias, q), ' \u2192 ') : null, marked(e.label, q),
          // Found by its id ("cca"), which its name does not show: the id too.
          !M.highlight(e.label, q) && M.highlight(e.id, q) ? h('span.search-id', ' ', marked(e.id, q)) : null),
          h('span', { class: `search-badge kind-${e.kind}` }, kind.badge)),
        h('span.search-where', M.where(e)),
        e.via ? h('span.search-via', marked(e.via, q)) : null);
    }));
    mark();
  }

  function mark() {
    [...list.querySelectorAll('.search-item')].forEach((li, i) => {
      li.classList.toggle('cursor', i === cursor);
      li.setAttribute('aria-selected', String(i === cursor));
    });
    if (cursor >= 0) {
      input.setAttribute('aria-activedescendant', `${listId}-${cursor}`);
      list.querySelector('.cursor')?.scrollIntoView({ block: 'nearest' });
    } else input.removeAttribute('aria-activedescendant');
  }

  const update = debounce(async () => {
    const q = input.value;
    if (!M.normalize(q)) { results = []; close(); return; }
    if (!index) {
      draw('Loading the list of methods...');
      try { await loadIndex(); } catch (err) { draw('The search could not be loaded. Try again in a moment.'); return; }
      if (input.value !== q) return;
    }
    results = M.search(index, q, 10);
    cursor = results.length ? 0 : -1;
    draw();
  }, 60);

  function choose(e) {
    close();
    input.value = '';
    input.blur();
    go(e);
    onGo();
  }

  input.addEventListener('input', update);
  input.addEventListener('focus', () => { loadIndex().catch(() => {}); if (input.value.trim()) update(); });
  input.addEventListener('blur', () => setTimeout(close, 100));
  input.addEventListener('keydown', e => {
    if (e.key === 'ArrowDown' || e.key === 'ArrowUp') {
      e.preventDefault();
      if (list.hidden) { update(); return; }
      if (!results.length) return;
      cursor = (cursor + (e.key === 'ArrowDown' ? 1 : -1) + results.length) % results.length;
      mark();
    }
    else if (e.key === 'Enter') { e.preventDefault(); if (results[cursor] && !list.hidden) choose(results[cursor]); }
    else if (e.key === 'Escape') {
      e.preventDefault(); e.stopPropagation();
      if (!list.hidden) close(); else { input.value = ''; results = []; }
    }
  });
  window.addEventListener('resize', () => { if (!list.hidden) place(); });

  // "/" (not while typing elsewhere) and Ctrl+K or Cmd+K.
  window.addEventListener('keydown', e => {
    const typing = e.target.closest && e.target.closest('input, textarea, select, [contenteditable="true"]');
    const slash  = e.key === '/' && !typing && !e.ctrlKey && !e.metaKey && !e.altKey;
    const k      = (e.ctrlKey || e.metaKey) && !e.altKey && e.key.toLowerCase() === 'k';
    if (!slash && !k) return;
    if (document.querySelector('dialog[open]')) return;
    e.preventDefault();
    openNav();
    input.focus();
    input.select();
  });

  // Fetched while the user does something else, so that it is there when
  // they type.
  setTimeout(() => loadIndex().catch(() => {}), 2500);

  return { input };
}


/**
 * Open a result's page with its thing chosen, then light up its control
 * (or its plot's tab) once the page has drawn it.
 */
export function go(e) {
  const state = M.destination(e);
  window.location.hash = buildHash('page', e.page, encodeState(state));
  if (e.kind === 'page') return;
  const step = e.plot ? '.plot' : e.step;
  const param = e.param || (e.method && e.method.param) || null;
  const find = () => {
    const aside = document.querySelector('#main .plot-controls');
    return aside && (param
      ? aside.querySelector(`.step[data-step="${CSS.escape(step)}"] .control[data-param="${CSS.escape(param)}"]`)
      : aside.querySelector(`.step[data-step="${CSS.escape(step)}"]`));
  };
  // The page draws its controls, then again once mieco has said what the
  // settings allow: the control is lit when it has been there a moment,
  // and lit again if it was drawn anew meanwhile.
  let tries = 0;
  const look = () => {
    if (!find()) { if (++tries < 60) setTimeout(look, 150); return; }
    setTimeout(() => {
      const el = find();
      if (!el) return;
      light(el);
      setTimeout(() => { const again = find(); if (again && again !== el) light(again); }, 900);
    }, 500);
  };
  setTimeout(look, 150);
}

/** Light an element up for a moment, as "Show me" does, opening "More options" around it. */
function light(el) {
  const fold = el.closest('details.more-options');
  if (fold) fold.open = true;
  el.scrollIntoView({ block: 'center', behavior: 'smooth' });
  el.classList.remove('shown');
  void el.offsetWidth;
  el.classList.add('shown');
  setTimeout(() => el.classList.remove('shown'), 1800);
}
