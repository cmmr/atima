// The colors, symbols and order of a metadata field (the palette button
// beside a control that picks one column, and the Metadata tab of the
// settings): one dialog. A categorical field's groups are put in order
// (dragged, or Alt+Up/Down on a row) and each given a color: a palette
// first (R's palettes, Okabe-Ito first, as mieco's default is), whose colors
// go to the groups in order, then any group's color changed among the
// palette's; or "Custom", any color, by a color picker or its hex code. Two
// groups of one color are marked. With "Symbols by group", each group a
// plotting symbol too (the plots that take `pch`). A numeric field is
// given a gradient (mieco's, as the heat maps offer them).
//
// "Save" keeps them in the project's working copy, for every page
// (`/api/metadata/level_order`, `/api/metadata/colors`); "Only this page"
// gives them to the page's plot only (its `colors` and `pch`), and does not take a
// new order (the order is the project's: a page's own would need the data
// changed for it); "Use the project's" takes the page's own away.

import { h, fill, icon, newId } from './dom.js';
import { call } from './api.js';
import { dialog, picker } from './widgets.js';
import { busy } from './actions.js';
import { groupColorsOf, sharedColors, paletteFor } from './group-colors.js';
import * as store from './store.js';

const hex = c => String(c || '').slice(0, 7).toUpperCase();

/**
 * The dialog for field `f` (from the project's summary: `levels`, `colors`,
 * `palette`, or `class` "numeric" and `gradient`).
 * @param {object} opts  `page`: the page's own in force (`{colors,
 *   symbols}`, by group, or a gradient's id), or null; `allowPage`: offer
 *   "Only this page".
 * @return {Promise<null|{scope: 'save'|'page'|'project', colors?, symbols?, gradient?}>}
 *   `save` is done here; `page` (the page's own) and `project` (the
 *   page's own taken away) are for the caller.
 */
export async function editPalette(f, { page = null, allowPage = false } = {}) {
  return f.class === 'numeric' ? editGradient(f, { page, allowPage }) : editGroups(f, { page, allowPage });
}


//_____________________________________________________________________________
// Symbols: R's plotting symbols (`pch`) that mieco's plots take, drawn

/** The symbols offered, in the order the plots give them to groups. */
export const SYMBOLS = [16, 17, 15, 18, 1, 2, 0, 5, 6, 3, 4, 8];
const SYMBOL_NAMES = { 0: 'Open square', 1: 'Open circle', 2: 'Open triangle', 3: 'Plus', 4: 'Cross', 5: 'Open diamond',
  6: 'Open triangle, down', 8: 'Asterisk', 15: 'Square', 16: 'Circle', 17: 'Triangle', 18: 'Diamond' };

const NS = 'http://www.w3.org/2000/svg';
function svgEl(tag, attrs) {
  const el = document.createElementNS(NS, tag);
  for (const [k, v] of Object.entries(attrs)) el.setAttribute(k, v);
  return el;
}

/** A plotting symbol drawn, 16 px, in `color`. */
export function symbolGlyph(pch, color = '#333333') {
  const svg = svgEl('svg', { viewBox: '0 0 16 16', width: 16, height: 16, 'aria-hidden': 'true', class: 'symbol-glyph' });
  const line = { fill: 'none', stroke: color, 'stroke-width': 1.6 };
  const fill = { fill: color, stroke: color, 'stroke-width': 1 };
  const shape = {
    0: () => svgEl('rect', { x: 3, y: 3, width: 10, height: 10, ...line }),
    1: () => svgEl('circle', { cx: 8, cy: 8, r: 5, ...line }),
    2: () => svgEl('polygon', { points: '8,2.5 13.5,13 2.5,13', ...line }),
    3: () => svgEl('path', { d: 'M8 2.5V13.5M2.5 8H13.5', ...line }),
    4: () => svgEl('path', { d: 'M3.5 3.5L12.5 12.5M12.5 3.5L3.5 12.5', ...line }),
    5: () => svgEl('polygon', { points: '8,2 14,8 8,14 2,8', ...line }),
    6: () => svgEl('polygon', { points: '2.5,3 13.5,3 8,13.5', ...line }),
    8: () => svgEl('path', { d: 'M8 2.5V13.5M2.5 8H13.5M4 4L12 12M12 4L4 12', ...line }),
    15: () => svgEl('rect', { x: 3, y: 3, width: 10, height: 10, ...fill }),
    16: () => svgEl('circle', { cx: 8, cy: 8, r: 5, ...fill }),
    17: () => svgEl('polygon', { points: '8,2.5 13.5,13 2.5,13', ...fill }),
    18: () => svgEl('polygon', { points: '8,3 13,8 8,13 3,8', ...fill }) }[pch] || (() => svgEl('circle', { cx: 8, cy: 8, r: 5, ...fill }));
  svg.append(shape());
  return svg;
}

/** A strip striped with `colors`, as a CSS background (the palette picker's). */
export function stripes(colors) {
  const cs = (colors || []).filter(Boolean).slice(0, 12);
  if (!cs.length) return null;
  const w = 100 / cs.length;
  return `linear-gradient(to right, ${cs.map((c, i) => `${c} ${(i * w).toFixed(2)}% ${((i + 1) * w).toFixed(2)}%`).join(', ')})`;
}


//_____________________________________________________________________________
// A categorical field: order, colors and symbols

async function editGroups(f, { page, allowPage }) {

  const schema   = store.get('schema') || {};
  const palettes = schema.palettes || [];
  const order    = [...f.levels];
  // The page's own (a plot's "Only this page"): colors, symbols, by group.
  const pageColors  = page && typeof page === 'object' && page.colors && typeof page.colors === 'object' ? page.colors : null;
  const pageSymbols = page && typeof page === 'object' && page.symbols && typeof page.symbols === 'object' ? page.symbols : null;
  const shown    = groupColorsOf(f, pageColors);
  const colors   = Object.fromEntries(order.map(l => [l, hex(shown[l])]));
  let   paletteId = Object.keys(f.colors || {}).length || pageColors ? 'custom' : 'default';
  // Under "Default" the colors go by position, as the plots give them, but
  // a group's color picked by hand stays with the group.
  const picked = new Set();
  // The groups' symbols: by group (the project's or the page's), or the
  // same for all (nothing shown: what most people want).
  const ownSymbols = pageSymbols || f.symbols || null;
  let bySymbol = !!(ownSymbols && Object.keys(ownSymbols).length);
  const defaults = f.default_symbols || SYMBOLS;
  const symbols = Object.fromEntries(order.map((l, i) => [l, Number((ownSymbols || {})[l] ?? defaults[i % defaults.length])]));

  const choices = [
    { id: 'default', name: 'Default', colors: f.palette || [] },
    ...palettes.map(p => ({ id: p.id, name: p.name, colors: p.colors || [] })),
    { id: 'custom', name: 'Custom', colors: [] } ];
  // Each palette's colors as a striped strip; Custom's, the colors now.
  const paletteOptions = () => choices.map(c => ({ value: c.id, label: c.name,
    gradient: stripes(c.id === 'custom' ? order.map(l => colors[l]) : c.colors) }));
  const palettePick = picker({
    label: 'Palette', value: paletteId, options: paletteOptions(),
    onchange: id => {
      paletteId = id;
      picked.clear();
      const p = choices.find(c => c.id === id);
      // A palette gives its colors to the groups in order; Custom keeps them.
      if (p && p.colors.length) paletteFor(p.colors, order.length).forEach((c, i) => { colors[order[i]] = hex(c); });
      draw();
    } });

  const symbolsId  = newId('by-symbol');
  const symbolsBox = h('input', { id: symbolsId, type: 'checkbox', checked: bySymbol, onchange: e => { bySymbol = e.target.checked; draw(); } });
  const list  = h('ol.palette-groups');
  const said  = h('p.visually-hidden', { role: 'status', 'aria-live': 'polite' });
  let dragFrom = null;

  function move(i, j) {
    if (j < 0 || j >= order.length) return;
    const [x] = order.splice(i, 1);
    order.splice(j, 0, x);
    if (paletteId === 'default')
      paletteFor(f.palette || [], order.length).forEach((c, k) => { if (!picked.has(order[k])) colors[order[k]] = hex(c); });
    draw(j);
    said.textContent = `${x === '' ? '(empty)' : x}: ${j + 1} of ${order.length}`;
  }

  function swatch(level) {
    const name = level === '' ? '(empty)' : level;
    if (paletteId === 'custom') {
      const text  = h('input.palette-hex', { type: 'text', value: colors[level], maxLength: 7, 'aria-label': `Hex code for "${name}"`,
        onchange: e => { const v = e.target.value.trim(); if (/^#?[0-9a-f]{6}$/i.test(v)) { colors[level] = ('#' + v.replace('#', '')).toUpperCase(); draw(); } else e.target.value = colors[level]; } });
      const color = h('input.palette-color', { type: 'color', value: colors[level].toLowerCase(), 'aria-label': `Color for "${name}"`,
        oninput: e => { colors[level] = e.target.value.toUpperCase(); text.value = colors[level]; mark(); } });
      return h('span.palette-custom', color, text);
    }
    // A palette's colors, to choose among for this group.
    const p = choices.find(c => c.id === paletteId) || choices[0];
    const menu = h('div.palette-choices', { hidden: true },
      [...new Set(p.colors.map(hex))].map(c => h('button.palette-choice', { type: 'button', title: c, 'aria-label': c,
        style: { background: c }, onclick: () => { colors[level] = c; picked.add(level); menu.hidden = true; draw(); } })));
    return h('span.palette-pick',
      h('button.palette-swatch', { type: 'button', style: { background: colors[level] }, title: `${colors[level]}: choose another of the palette's colors`,
        'aria-label': `Color of "${name}": ${colors[level]}`, onclick: () => { menu.hidden = !menu.hidden; } }),
      menu);
  }

  // A group's symbol: the symbol drawn, and a small menu of the others.
  function symbolPick(level) {
    const name = level === '' ? '(empty)' : level;
    const menu = h('div.palette-choices.symbol-choices', { hidden: true },
      SYMBOLS.map(s => h('button.symbol-choice', { type: 'button', title: SYMBOL_NAMES[s], 'aria-label': SYMBOL_NAMES[s],
        'aria-pressed': String(symbols[level] === s), onclick: () => { symbols[level] = s; menu.hidden = true; draw(); } },
        symbolGlyph(s, colors[level]))));
    return h('span.palette-pick',
      h('button.symbol-swatch', { type: 'button', title: `${SYMBOL_NAMES[symbols[level]] || 'Symbol'}: choose another`,
        'aria-label': `Symbol of "${name}": ${SYMBOL_NAMES[symbols[level]] || symbols[level]}`, onclick: () => { menu.hidden = !menu.hidden; } },
        symbolGlyph(symbols[level], colors[level])),
      menu);
  }

  function mark() {
    const shared = sharedColors(order.map(l => colors[l]));
    [...list.children].forEach((li, i) => li.querySelector('.palette-same').hidden = !shared[i]);
    palettePick.setOptions(paletteOptions(), paletteId);
  }

  function draw(focus = null) {
    list.classList.toggle('with-symbols', bySymbol);
    fill(list, order.map((level, i) => {
      const name = level === '' ? '(empty)' : level;
      // Dragged into place; or, with the row in focus, Alt+Up and Alt+Down.
      return h('li', { draggable: 'true', tabindex: 0, 'aria-label': `${name}, ${i + 1} of ${order.length}. Alt+Up or Alt+Down moves it.`,
        onkeydown: e => { if (e.altKey && (e.key === 'ArrowUp' || e.key === 'ArrowDown')) { e.preventDefault(); move(i, i + (e.key === 'ArrowUp' ? -1 : 1)); } },
        ondragstart: e => { dragFrom = i; e.dataTransfer.effectAllowed = 'move'; e.dataTransfer.setData('text/plain', String(i)); },
        ondragover: e => { e.preventDefault(); },
        ondrop: e => { e.preventDefault(); if (dragFrom !== null) move(dragFrom, i); dragFrom = null; } },
        h('span.palette-handle', { 'aria-hidden': 'true' }, icon('grip-vertical')),
        swatch(level),
        bySymbol ? symbolPick(level) : null,
        h('span.level-name', { title: name }, name),
        h('span.palette-same', { title: 'Another group has this color too', role: 'img', 'aria-label': 'Same color as another group' }, icon('triangle-exclamation')));
    }));
    mark();
    // The moved group keeps the focus.
    if (focus !== null) list.children[focus]?.focus();
  }
  draw();

  const changedOrder = () => order.some((l, i) => l !== f.levels[i]);
  const pageOwn = !!((pageColors && Object.keys(pageColors).length) || (pageSymbols && Object.keys(pageSymbols).length));
  const choice = await dialog({
    title: `Colors and order of "${f.name}"`, fit: true,
    body: h('div.palette-dialog',
      h('div.palette-head', h('label', 'Palette'), palettePick,
        h('label.inline.palette-by-symbol', { for: symbolsId }, symbolsBox, 'Symbols by group')),
      list, said,
      allowPage ? h('p.hint', 'Only this page keeps the colors and symbols for this page\u2019s figure; a new order is the project\u2019s (Save).') : null),
    buttons: [
      ...(pageOwn ? [{ label: 'Use the project\u2019s', value: 'project' }] : []),
      { label: 'Cancel', value: null },
      ...(allowPage ? [{ label: 'Only this page', value: 'page' }] : []),
      { label: 'Save', value: 'save', kind: 'primary' } ] });

  if (!choice) return null;
  const chosen = Object.fromEntries(order.map(l => [l, colors[l]]));
  const chosenSymbols = bySymbol ? Object.fromEntries(order.map(l => [l, symbols[l]])) : null;
  if (choice === 'project') return { scope: 'project' };
  if (choice === 'page') return { scope: 'page', colors: chosen, symbols: chosenSymbols };
  // "Default" with nothing picked by hand is no colors of the project's
  // own: the plots' palette, by position.
  const plain = paletteId === 'default' && picked.size === 0;
  const done = await busy('Saving the colors...', async () => {
    if (changedOrder()) await call('/api/metadata/level_order', { field: f.name, levels: order });
    const own = Object.keys(f.colors || {}).length > 0;
    const before = groupColorsOf(f);
    if (plain ? own : (!own || order.some(l => hex(before[l]) !== chosen[l])))
      await call('/api/metadata/colors', plain ? { field: f.name, reset: true } : { field: f.name, colors: chosen });
    // The symbols: by group, or none of the project's (the same for all).
    const had = f.symbols && Object.keys(f.symbols).length ? f.symbols : null;
    if (chosenSymbols ? JSON.stringify(had) !== JSON.stringify(chosenSymbols) : !!had)
      await call('/api/metadata/colors', { field: f.name, symbols: chosenSymbols || {} });
    return true;
  });
  return done ? { scope: 'save', colors: chosen, symbols: chosenSymbols } : null;
}


//_____________________________________________________________________________
// A numeric field: a gradient

async function editGradient(f, { page, allowPage }) {

  const grads = (store.get('schema') || {}).gradients || [];
  let chosen  = (typeof page === 'string' && page) || f.gradient || null;
  const named = { sequential: 'Sequential', diverging: 'Diverging' };
  const kinds = ['sequential', 'diverging'];
  const opts  = [{ value: null, label: 'Default', title: 'The plot\u2019s own gradient' },
    ...[...grads].sort((a, b) => kinds.indexOf(a.kind) - kinds.indexOf(b.kind)).map(g => ({ value: g.id, label: g.name || g.id,
      group: named[g.kind] || 'Other', gradient: `linear-gradient(to right, ${(g.colors || []).join(', ')})` }))];
  const id = newId('gradient');
  const pick = picker({ id, label: 'Gradient', options: opts, value: chosen, placeholder: 'Default', onchange: v => { chosen = v; } });
  const pageOwn = typeof page === 'string' && !!page;

  const choice = await dialog({
    title: `Colors of "${f.name}"`,
    body: h('div.palette-dialog',
      h('div.palette-head', h('label', { for: id }, 'Gradient'), pick),
      h('p.hint', 'Figures that color points by this column draw them in this gradient (scatter plots).')),
    buttons: [
      ...(pageOwn ? [{ label: 'Use the project\u2019s', value: 'project' }] : []),
      { label: 'Cancel', value: null },
      ...(allowPage ? [{ label: 'Only this page', value: 'page' }] : []),
      { label: 'Save', value: 'save', kind: 'primary' } ] });

  if (!choice) return null;
  if (choice === 'project') return { scope: 'project' };
  if (choice === 'page') return chosen ? { scope: 'page', gradient: chosen } : { scope: 'project' };
  const done = await busy('Saving the gradient...', () => call('/api/metadata/colors', { field: f.name, gradient: chosen || '' }));
  return done ? { scope: 'save', gradient: chosen } : null;
}
