// The project's phylogenetic tree, drawn by mieco's plot_tree() in a
// worker (`/api/project/tree_plot`, R/files.r), in the layout chosen: the
// layouts are mieco's own (its schema's choices for `type`), which the
// server lists with the figure. Its editors replace the tree or, when the
// project has none, add one; anyone who can open the project downloads it.

import { h, fill, icon, button } from '../dom.js';
import { call } from '../api.js';
import { showError, spinner } from '../widgets.js';
import { componentButtons } from './datatable.js';
import * as store from '../store.js';

const LABELS = [
  { id: 'auto', label: 'Auto', title: 'Every tip\'s name when there are at most 60 tips; none above' },
  { id: 'all',  label: 'All',  title: 'Every tip\'s name' },
  { id: 'none', label: 'None', title: 'No tip names' } ];

const cap = s => String(s).charAt(0).toUpperCase() + String(s).slice(1);

export function show(container) {

  let type = null, labels = 'auto', types = [], seq = 0, gone = false;

  const figure   = h('div.tree-figure');
  // The layout and tip names on the left; replacing and downloading the
  // tree at the right of the same row.
  const controls = h('span.tree-selects');

  function drawControls() {
    if (!types.length) { fill(controls); return; }
    fill(controls,
      h('label', { for: 'tree-type' }, 'Layout'),
      h('select', { id: 'tree-type', onchange: e => { type = e.target.value; render(); } },
        types.map(t => h('option', { value: t, selected: t === type }, cap(t)))),
      h('label', { for: 'tree-labels' }, 'Tip names'),
      h('select', { id: 'tree-labels', onchange: e => { labels = e.target.value; render(); } },
        LABELS.map(l => h('option', { value: l.id, selected: l.id === labels, title: l.title }, l.label))));
  }

  async function render() {
    const mine = ++seq;
    fill(figure, spinner('Drawing the tree...'));
    try {
      const r = await call('/api/project/tree_plot', type ? { type, labels } : { labels });
      if (gone || mine !== seq) return;
      types = r.types || [];
      type  = r.type;
      drawControls();
      // A drawing about as tall as it is wide fits the window; a tall one
      // (every tip named) is read by scrolling.
      const img = h('img.tree-image', { src: r.image_url, alt: `The project's phylogenetic tree, as a ${r.type}, with ${Number(r.n_tips).toLocaleString()} tips.`,
        onload: () => img.classList.toggle('fit', img.naturalHeight <= 1.3 * img.naturalWidth) });
      fill(figure,
        img,
        h('p.hint', `${Number(r.n_tips).toLocaleString()} tips. Drawn with mieco's plot_tree(type = "${r.type}").`));
    }
    catch (err) {
      if (gone || mine !== seq || err.superseded) return;
      fill(figure, h('p.warning', icon('triangle-exclamation'), ' ', err.message));
      if (!(err.status >= 400 && err.status < 500)) showError(err);
    }
  }

  function draw() {
    const biom = store.get('biom');
    fill(container, h('div.page.tree-page',
      biom.tree
        ? [h('div.tree-controls', controls, h('span.table-tools-end', componentButtons('tree', biom))), figure]
        : h('div.card.tree-none',
            h('p', icon('circle-info'), ' This project has no phylogenetic tree.'),
            h('p.hint', biom.is_editor
              ? 'Add one to use UniFrac, Faith\'s PD and the other methods that need a tree: a Newick file with a tip for every feature of the project, named as its features are.'
              : 'Only its editors can add one. UniFrac, Faith\'s PD and the other methods that need a tree are not offered without it.'),
            h('div.card-actions', componentButtons('tree', biom)))));
    if (biom.tree) render();
  }

  draw();

  return {
    // A tree added or replaced, or another project: draw it again (the
    // server keeps each drawing of a file, so an unchanged tree is quick).
    onBiom: draw,
    destroy() { gone = true; },
  };
}
