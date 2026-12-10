// The colors of a categorical field's groups: one editor, on the Sample
// metadata page (a field's "Colors" button) and in a plot's "Colors"
// control. Saved for the project, every figure colored by the field uses
// them (`R/colors.R`); "This page only" keeps them as the plot's own. A
// group with no color of its own starts at the default palette's
// (`palette`, mieco's: Okabe-Ito, then "Dark 3" for 9 groups or more).

import { h } from './dom.js';
import { call } from './api.js';
import { dialog } from './widgets.js';
import { busy } from './actions.js';

/** The color a group is drawn in when it has none of its own. */
function paletteOf(f) {
  const own = Array.isArray(f.palette) ? f.palette : [];
  return f.levels.map((_, i) => own[i] || '#999999');
}

/** A field's colors as a figure draws them: its own, else the palette's; by group. */
export function groupColorsOf(f, page = null) {
  const own = f.colors || {}, dflt = paletteOf(f);
  return Object.fromEntries(f.levels.map((level, i) => [level, String((page && page[level]) || own[level] || dflt[i]).slice(0, 7).toLowerCase()]));
}

/**
 * The editor. Resolves to `{scope: 'all', colors}` (saved for the project,
 * done here), `{scope: 'page', colors}` (for the caller to keep),
 * `{scope: 'reset'}`, or null.
 * @param {object} f   The field, as the project's summary has it (`levels`,
 *   `colors`, `palette`).
 * @param {object} [opts]  `allowPage`: offer "This page only"; `page`: the
 *   page's own colors in force, by group.
 */
export async function editGroupColors(f, { allowPage = false, page = null } = {}) {

  const own    = f.colors || {};
  const shown  = groupColorsOf(f, page);
  const picked = f.levels.map(level => shown[level]);

  const list = h('ul.group-colors', f.levels.map((level, i) => {
    const name  = level === '' ? '(empty)' : level;
    const input = h('input', { type: 'color', value: picked[i], 'aria-label': `Color for "${name}"`,
      oninput: e => { picked[i] = e.target.value; } });
    return h('li', h('label', input, h('span.level-name', name)));
  }));

  const hasOwn = Object.keys(own).length > 0 || !!page;

  const choice = await dialog({
    title: `Colors of "${f.name}"`,
    body: [
      h('p.hint', 'Every figure colored by this field uses these colors. Saving keeps the color shown for each group, ' +
        'so that the same group has the same color in every figure; or for this page only.'),
      list ],
    buttons: [
      ...(hasOwn ? [{ label: 'Back to the defaults', value: 'reset' }] : []),
      { label: 'Cancel', value: false },
      ...(allowPage ? [{ label: 'This page only', value: 'page' }] : []),
      { label: allowPage ? 'All pages' : 'Save', value: 'save', kind: 'primary' } ],
  });

  // A group with no name cannot be given a color.
  const colors = Object.fromEntries(f.levels.map((level, i) => [level, picked[i]]).filter(([level]) => level !== ''));

  if (choice === 'reset') {
    if (Object.keys(own).length) await busy('Changing the colors...', () => call('/api/metadata/colors', { field: f.name, reset: true }));
    return { scope: 'reset' };
  }
  if (choice === 'page') return { scope: 'page', colors };
  if (choice !== 'save' || !Object.keys(colors).length) return null;

  const same = f.levels.every((level, i) => level === '' || (own[level] || '').slice(0, 7).toLowerCase() === picked[i]);
  if (!same) await busy('Changing the colors...', () => call('/api/metadata/colors', { field: f.name, colors }));
  return { scope: 'all', colors };
}
