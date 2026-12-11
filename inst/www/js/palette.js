// The colors and order of a metadata field (the palette button beside a
// control that picks one column, a plot's "Colors", and the Metadata tab of
// the settings): one dialog. A categorical field's groups are put in order
// (dragged, or moved with the arrows) and each given a color: a palette
// first (R's palettes, Okabe-Ito first, as mieco's default is), whose colors
// go to the groups in order, then any group's color changed among the
// palette's; or "Custom", any color, by a color picker or its hex code. Two
// groups of one color are marked. A numeric field is given a gradient
// (mieco's, as the heat maps offer them).
//
// "Save" keeps them in the project's working copy, for every page
// (`/api/metadata/level_order`, `/api/metadata/colors`); "Only this page"
// gives them to the page's plot only (its `colors`), and does not take a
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
 * @param {object} opts  `page`: the page's own colors in force (by group, or
 *   a gradient's id), or null; `allowPage`: offer "Only this page".
 * @return {Promise<null|{scope: 'save'|'page'|'project', colors?, gradient?}>}
 *   `save` is done here; `page` (the page's own) and `project` (the
 *   page's own taken away) are for the caller.
 */
export async function editPalette(f, { page = null, allowPage = false } = {}) {
  return f.class === 'numeric' ? editGradient(f, { page, allowPage }) : editGroups(f, { page, allowPage });
}


//_____________________________________________________________________________
// A categorical field: order and colors

async function editGroups(f, { page, allowPage }) {

  const schema   = store.get('schema') || {};
  const palettes = schema.palettes || [];
  const order    = [...f.levels];
  const shown    = groupColorsOf(f, page && typeof page === 'object' ? page : null);
  const colors   = Object.fromEntries(order.map(l => [l, hex(shown[l])]));
  let   paletteId = Object.keys(f.colors || {}).length || (page && typeof page === 'object') ? 'custom' : 'default';
  // Under "Default" the colors go by position, as the plots give them, but
  // a group's color picked by hand stays with the group.
  const picked = new Set();

  const choices = [
    { id: 'default', name: 'Default', colors: f.palette || [] },
    ...palettes.map(p => ({ id: p.id, name: p.name, colors: p.colors || [] })),
    { id: 'custom', name: 'Custom', colors: [] } ];
  const strip = cs => h('span.palette-strip', cs.slice(0, 12).map(c => h('i', { style: { background: c } })));
  const palettePick = picker({
    label: 'Palette', value: paletteId,
    options: choices.map(c => ({ value: c.id, label: c.name, swatch: c.colors.length ? c.colors.slice(0, 8) : null })),
    onchange: id => {
      paletteId = id;
      picked.clear();
      const p = choices.find(c => c.id === id);
      // A palette gives its colors to the groups in order; Custom keeps them.
      if (p && p.colors.length) paletteFor(p.colors, order.length).forEach((c, i) => { colors[order[i]] = hex(c); });
      draw();
    } });

  const list = h('ol.palette-groups');
  let dragFrom = null;

  function move(i, j) {
    if (j < 0 || j >= order.length) return;
    const [x] = order.splice(i, 1);
    order.splice(j, 0, x);
    if (paletteId === 'default')
      paletteFor(f.palette || [], order.length).forEach((c, k) => { if (!picked.has(order[k])) colors[order[k]] = hex(c); });
    draw([j, j - i]);
  }

  function swatch(level, i) {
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

  function mark() {
    const shared = sharedColors(order.map(l => colors[l]));
    [...list.children].forEach((li, i) => li.querySelector('.palette-same').hidden = !shared[i]);
  }

  function draw(focus = null) {
    fill(list, order.map((level, i) => {
      const name = level === '' ? '(empty)' : level;
      const up   = h('button.palette-move', { type: 'button', title: 'Earlier', 'aria-label': `Move "${name}" earlier`, onclick: () => { if (i > 0) move(i, i - 1); } }, icon('arrow-up'));
      const down = h('button.palette-move', { type: 'button', title: 'Later', 'aria-label': `Move "${name}" later`, onclick: () => move(i, i + 1) }, icon('arrow-down'));
      if (i === 0) up.setAttribute('aria-disabled', 'true');
      if (i === order.length - 1) down.setAttribute('aria-disabled', 'true');
      return h('li', { draggable: 'true',
        // Alt+Up and Alt+Down move the group whose button has the focus.
        onkeydown: e => { if (e.altKey && (e.key === 'ArrowUp' || e.key === 'ArrowDown')) { e.preventDefault(); move(i, i + (e.key === 'ArrowUp' ? -1 : 1)); } },
        ondragstart: e => { dragFrom = i; e.dataTransfer.effectAllowed = 'move'; e.dataTransfer.setData('text/plain', String(i)); },
        ondragover: e => { e.preventDefault(); },
        ondrop: e => { e.preventDefault(); if (dragFrom !== null) move(dragFrom, i); dragFrom = null; } },
        h('span.palette-handle', { 'aria-hidden': 'true' }, icon('grip-vertical')),
        swatch(level, i),
        h('span.level-name', name),
        h('span.palette-same', { title: 'Another group has this color too', role: 'img', 'aria-label': 'Same color as another group' }, icon('triangle-exclamation')),
        h('span.palette-moves', up, down));
    }));
    mark();
    // The moved group keeps the focus, on the arrow it was moved by (the
    // other at the end of the list).
    if (focus) {
      const [up, down] = list.children[focus[0]]?.querySelectorAll('.palette-move') || [];
      const want = focus[1] < 0 ? up : down, other = focus[1] < 0 ? down : up;
      (want && want.getAttribute('aria-disabled') !== 'true' ? want : other)?.focus();
    }
  }
  draw();

  const changedOrder = () => order.some((l, i) => l !== f.levels[i]);
  const pageOwn = !!(page && typeof page === 'object' && Object.keys(page).length);
  const choice = await dialog({
    title: `Colors and order of "${f.name}"`, wide: true,
    body: h('div.palette-dialog',
      h('div.palette-head', h('label', 'Palette'), palettePick),
      list,
      allowPage ? h('p.hint', 'Only this page keeps the colors for this page\u2019s figure; a new order is the project\u2019s (Save).') : null),
    buttons: [
      ...(pageOwn ? [{ label: 'Use the project\u2019s', value: 'project' }] : []),
      { label: 'Cancel', value: null },
      ...(allowPage ? [{ label: 'Only this page', value: 'page' }] : []),
      { label: 'Save', value: 'save', kind: 'primary' } ] });

  if (!choice) return null;
  const chosen = Object.fromEntries(order.map(l => [l, colors[l]]));
  if (choice === 'project') return { scope: 'project' };
  if (choice === 'page') return { scope: 'page', colors: chosen };
  // "Default" with nothing picked by hand is no colors of the project's
  // own: the plots' palette, by position.
  const plain = paletteId === 'default' && picked.size === 0;
  const done = await busy('Saving the colors...', async () => {
    if (changedOrder()) await call('/api/metadata/level_order', { field: f.name, levels: order });
    const own = Object.keys(f.colors || {}).length > 0;
    const before = groupColorsOf(f);
    if (plain ? own : (!own || order.some(l => hex(before[l]) !== chosen[l])))
      await call('/api/metadata/colors', plain ? { field: f.name, reset: true } : { field: f.name, colors: chosen });
    return true;
  });
  return done ? { scope: 'save', colors: chosen } : null;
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
