// Windows over the page (`modal()`) rather than pages of their own, so
// that the analysis on screen keeps its place: the open project's Settings
// (`js/settings.js`: its description, metadata, taxonomy, tree, roles and
// sharing), which its title and cog in the top bar open; its Report, from
// the save button's menu; and the Projects.
//
// Each shows what its module draws (`show(container)`), and follows the
// project as a page does (`onBiom`, `destroy`). One is open at a time:
// opening another, or going to another page, closes it.

import { h, fill } from './dom.js';
import { modal, showError } from './widgets.js';
import * as store from './store.js';
import * as settings  from './settings.js';
import * as report    from './pages/report.js';
import * as projects  from './pages/projects.js';

const PARTS = {
  settings: { title: 'Project settings', show: (c, opts) => settings.show(c, opts) },
  report:   { title: 'Report',           show: c => report.show(c) },
  projects: { title: 'Projects',         show: c => projects.show(c) } };

let open = null;   // {id, m, api}: the part on screen

/**
 * Open one of the parts: 'settings' (with `{ tab }`), 'report' or
 * 'projects'. The settings, open already, go to the tab.
 */
export function openPart(id, opts = {}) {

  const part = PARTS[id];
  if (!part) return;
  if (open) {
    if (open.id === id) { if (opts.tab && open.api.showTab) open.api.showTab(opts.tab); return; }
    open.m.close();
  }

  let off = null, leaving = false;
  const leave = () => me.m.close();
  const me = {
    id, api: {},
    m: modal({ title: part.title, size: part.size || 'large', className: `part part-${id}`,
      // Settings with changes typed and not saved ask first.
      canClose: () => {
        const dirty = me.api.dirty ? me.api.dirty() : [];
        if (!dirty.length || leaving) return true;
        settings.leaveUnsaved(dirty).then(ok => { if (ok) { leaving = true; me.m.close(); } });
        return false;
      },
      onclose: () => {
        if (open === me) open = null;
        if (id === 'settings') store.set('pageHold', false);
        window.removeEventListener('hashchange', leave);
        if (off) off();
        if (me.api.destroy) me.api.destroy();
      } }) };
  open = me;
  // The page behind follows the settings' changes once, when they close (js/main.js).
  if (id === 'settings') store.set('pageHold', true);

  try { me.api = part.show(me.m.body, opts) || {}; }
  catch (err) { fill(me.m.body, h('p.empty', 'This could not be shown.')); showError(err); }

  // The project changed (another opened, or this one saved): follow it.
  off = store.on('biom', (biom, before) => { if (biom && me.api.onBiom) me.api.onBiom(biom, before); });
  // A link in it to another page (a result in the Report, Guided Analysis)
  // goes there: the window closes.
  window.addEventListener('hashchange', leave);
}

/** The open project's settings, on a tab ('description', 'metadata', 'taxonomy', 'tree', 'roles', 'sharing'). */
export function openSettings(tab = 'description') { openPart('settings', { tab }); }

/** Close the part on screen, if any; with `id`, only if it is that one. */
export function closePart(id = null) { if (open && (!id || open.id === id)) open.m.close(); }
