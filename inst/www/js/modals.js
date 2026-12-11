// The open project's parts, each in a window over the page (`modal()`)
// rather than a page of its own, so that the analysis on screen keeps its
// place: its Metadata, Taxonomy and Tree, its Sharing (and Export) and its
// Report; and the Projects. The title and description are the project
// title's, in the bar (`saveProject({ details: true })`, `showDetails()`). The row of buttons under the project's title,
// in the bar across the top, opens them (`projectButtons()`), with Roles,
// which is a dialog of its own (`openRoles()`).
//
// Each shows what its page module draws (`show(container)`), and follows
// the project as a page does (`onBiom`, `destroy`). One is open at a time:
// opening another, or going to another page, closes it.

import { h, fill } from './dom.js';
import { modal, showError } from './widgets.js';
import * as store from './store.js';
import * as datatable from './pages/datatable.js';
import * as tree      from './pages/tree.js';
import * as sharing   from './pages/sharing.js';
import * as report    from './pages/report.js';
import * as projects  from './pages/projects.js';
import { openRoles } from './pages/confirm.js';

const PARTS = {
  metadata: { title: 'Sample metadata', show: c => datatable.show(c, 'metadata') },
  taxonomy: { title: 'Taxonomy',        show: c => datatable.show(c, 'taxonomy') },
  tree:     { title: 'Phylogenetic tree', show: c => tree.show(c) },
  sharing:  { title: 'Sharing',         show: c => sharing.show(c), size: 'wide' },
  report:   { title: 'Report',          show: c => report.show(c) },
  projects: { title: 'Projects',        show: c => projects.show(c) } };

let open = null;   // {id, m}: the part on screen

/** Open one of the parts: 'metadata', 'taxonomy', 'tree', 'sharing', 'report' or 'projects'. */
export function openPart(id) {

  const part = PARTS[id];
  if (!part) return;
  if (open) { if (open.id === id) return; open.m.close(); }

  let api = {}, off = null;
  const leave = () => me.m.close();
  const me = {
    id,
    m: modal({ title: part.title, size: part.size || 'large', className: `part part-${id}`,
      onclose: () => {
        if (open === me) open = null;
        window.removeEventListener('hashchange', leave);
        if (off) off();
        if (api.destroy) api.destroy();
      } }) };
  open = me;

  try { api = part.show(me.m.body) || {}; }
  catch (err) { fill(me.m.body, h('p.empty', 'This could not be shown.')); showError(err); }

  // The project changed (another opened, or this one saved): follow it.
  off = store.on('biom', (biom, before) => { if (biom && api.onBiom) api.onBiom(biom, before); });
  // A link in it to another page (a result in the Report, Guided Analysis)
  // goes there: the window closes.
  window.addEventListener('hashchange', leave);
}

/** Close the part on screen, if any. */
export function closePart() { if (open) open.m.close(); }

/**
 * The row of quiet buttons under the project's title. Metadata, Taxonomy
 * and Tree are there whether the project has them or not: that is where
 * they are added. Sharing is always there: it exports the project too,
 * and on a server without accounts that is all it holds (with the public
 * address of a public project).
 */
export function projectButtons(biom) {
  if (!biom) return null;
  const item = (id, label, title, onclick = () => openPart(id)) =>
    h('button.project-part', { type: 'button', title, onclick, dataset: { part: id } }, label);
  return h('nav.project-parts', { 'aria-label': 'The open project' },
    item('metadata', 'Metadata', 'The sample metadata: see it, set the order and colors of groups, replace it'),
    item('taxonomy', 'Taxonomy', 'The taxonomy of the features: see it, replace it'),
    item('tree', 'Tree', biom.tree ? 'The phylogenetic tree: see it, replace it' : 'This project has no phylogenetic tree yet: add one'),
    item('roles', 'Roles', 'The kind of values the table holds, and the roles of the metadata columns', () => openRoles()),
    item('sharing', 'Sharing', store.hasAccounts() ? 'Export the project; the people who have it, its share link' : 'Export the project'),
    item('report', 'Report', 'The results kept for this project\'s report'));
}
